package org.skyve.impl.archive.job;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.same;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.io.File;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

import org.apache.logging.log4j.LogManager;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.objenesis.ObjenesisStd;
import org.skyve.archive.support.ArchiveableBean;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Interface;
import org.skyve.persistence.DocumentFilter;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.persistence.SQL;

import jakarta.enterprise.inject.Instance;

@SuppressWarnings("static-method")
class ExportDocumentsToArchiveJobTest {
	private static final String ORIGINAL_CONTENT_DIRECTORY = UtilImpl.CONTENT_DIRECTORY;
	private static final Instant TARGET_TIME_IN_THE_PAST = Instant.parse("2000-01-01T00:00:00Z");
	private static final Instant TARGET_TIME_IN_THE_FUTURE = Instant.parse("2999-01-01T00:00:00Z");

	@TempDir
	Path tempDir;

	@AfterEach
	void restoreContentDirectory() {
		UtilImpl.CONTENT_DIRECTORY = ORIGINAL_CONTENT_DIRECTORY;
	}

	@Test
	void validateExportedTypeAcceptsDocumentsImplementingArchiveableBean() {
		ExportDocumentsToArchiveJob job = newJob();
		Document document = documentWithInterfaces(interfaceNamed(ArchiveableBean.class.getName()));

		job.validateExportedType(document);
	}

	@Test
	void validateExportedTypeRejectsDocumentsWithoutArchiveableBeanInterface() {
		ExportDocumentsToArchiveJob job = newJob();
		Document document = documentWithInterfaces(interfaceNamed("example.Other"));
		when(document.toString()).thenReturn("sales.Order");

		IllegalArgumentException thrown = assertThrows(IllegalArgumentException.class,
				() -> job.validateExportedType(document));

		assertEquals("Document type sales.Order does not implement interface "
				+ ArchiveableBean.class.getName()
				+ " and cannot be archived", thrown.getMessage());
		assertEquals(List.of(thrown.getMessage()), job.getLog());
	}

	@Test
	void executeStopsImmediatelyWhenBatchSizeIsInvalid() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		setField(job, "batchSize", Integer.valueOf(0));

		job.execute();

		assertEquals(List.of("Invalid batch size configured, job ending"), job.getLog());
	}

	@Test
	void timesUpReflectsTargetEndTime() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		setField(job, "targetEndTime", TARGET_TIME_IN_THE_PAST);

		assertTrue(job.timesUp());
	}

	@Test
	void jobSubstanceCreatesSoftDeleteUpdateStatement() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Object substance = newJobSubstance(job, persistentDocument("orders_table"),
											new ArchiveDocConfig("sales", "Order", "orders", 30));

		Method method = substance.getClass().getDeclaredMethod("createUpdateStatement");
		method.setAccessible(true);

		assertEquals("""
				update orders_table
				  set  archiveTimestamp = :time
				      ,archiveFilename  = :file
				where bizId = :id""", method.invoke(substance));
	}

	@Test
	void jobSubstanceSoftDeleteDocumentBindsArchiveColumnsAndExecutes() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Persistence persistence = mock(Persistence.class);
		SQL sql = mock(SQL.class);
		when(persistence.newSQL(any(String.class))).thenReturn(sql);
		when(sql.putParameter(eq("time"), any(Timestamp.class))).thenReturn(sql);
		when(sql.putParameter("file", "orders-2026-06-05.archive", false)).thenReturn(sql);
		when(sql.putParameter("id", "order-123", false)).thenReturn(sql);
		setField(job, "persistence", persistence);
		Object substance = newJobSubstance(job, persistentDocument("orders_table"),
											new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("softDeleteDocument", DynamicBean.class, Timestamp.class, String.class);
		method.setAccessible(true);
		DynamicBean bean = mock(DynamicBean.class);
		when(bean.getBizId()).thenReturn("order-123");
		Timestamp timestamp = new Timestamp();

		method.invoke(substance, bean, timestamp, "orders-2026-06-05.archive");

		verify(persistence).newSQL("""
				update orders_table
				  set  archiveTimestamp = :time
				      ,archiveFilename  = :file
				where bizId = :id""");
		verify(sql).putParameter("time", timestamp);
		verify(sql).putParameter("file", "orders-2026-06-05.archive", false);
		verify(sql).putParameter("id", "order-123", false);
		verify(sql).execute();
	}

	@Test
	void jobSubstanceLogOnceSuppressesConsecutiveDuplicateMessages() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Object substance = newJobSubstance(job, persistentDocument("orders_table"),
											new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("logOnce", String.class);
		method.setAccessible(true);

		method.invoke(substance, "Exporting documents");
		method.invoke(substance, "Exporting documents");
		method.invoke(substance, "Done");

		assertEquals(List.of("Exporting documents", "Done"), job.getLog());
	}

	@Test
	void jobSubstanceArchiveFileUsesLowerCaseDocumentNameAndDatedArchiveFile() throws Exception {
		UtilImpl.CONTENT_DIRECTORY = tempDir.toString();
		ExportDocumentsToArchiveJob job = newJob();
		Object substance = newJobSubstance(job, persistentDocument("orders_table"),
											new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("getArchiveFile");
		method.setAccessible(true);

		File result = (File) method.invoke(substance);

		assertTrue(result.getName()
						.matches("order-\\d{4}-\\d{2}-\\d{2}\\.archive"));
		assertEquals(tempDir.resolve("archive")
							.resolve("orders")
							.toFile(), result.getParentFile());
	}

	@Test
	void jobSubstanceGetDocumentsToExportBuildsNullArchiveTimestampQuery() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Persistence persistence = mock(Persistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		DynamicBean bean = mock(DynamicBean.class);
		Document document = persistentDocument("orders_table");
		when(persistence.newDocumentQuery(document)).thenReturn(query);
		when(query.setMaxResults(7)).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		when(filter.addNull(ArchiveableBean.archiveTimestampPropertyName)).thenReturn(filter);
		doReturn(List.of(bean)).when(query)
								.projectedResults();
		setField(job, "persistence", persistence);
		Object substance = newJobSubstance(job, document, new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("getDocumentsToExport", int.class);
		method.setAccessible(true);

		assertEquals(List.of(bean), method.invoke(substance, Integer.valueOf(7)));
		verify(filter).addNull(ArchiveableBean.archiveTimestampPropertyName);
	}

	@Test
	void jobSubstanceGetDocumentsToExportAddsTheConvertersRestrictionBeforeReadingTheRows() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Persistence persistence = mock(Persistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		Document document = persistentDocument("orders_table");
		when(persistence.newDocumentQuery(document)).thenReturn(query);
		when(query.setMaxResults(7)).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		doReturn(List.of()).when(query)
							.projectedResults();
		setField(job, "persistence", persistence);
		DocumentConverter restricting = converterFor("sales", "Order");
		doAnswer(invocation -> {
			DocumentFilter restricted = invocation.getArgument(0);
			restricted.addLessThan("createdTime", invocation.<Timestamp> getArgument(1));
			return null;
		}).when(restricting).restrictExport(any(DocumentFilter.class), any(Timestamp.class));
		setField(job, "documentConverters", converters(restricting));
		Object substance = newJobSubstance(job, document, new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("getDocumentsToExport", int.class);
		method.setAccessible(true);
		// a Timestamp has whole seconds
		long before = (System.currentTimeMillis() / 1000L) * 1000L;

		method.invoke(substance, Integer.valueOf(7));

		long after = System.currentTimeMillis();
		ArgumentCaptor<Timestamp> now = ArgumentCaptor.forClass(Timestamp.class);
		InOrder order = inOrder(filter, restricting, query);
		order.verify(filter).addNull(ArchiveableBean.archiveTimestampPropertyName);
		order.verify(restricting).restrictExport(same(filter), now.capture());
		order.verify(filter).addLessThan("createdTime", now.getValue());
		order.verify(query).projectedResults();
		assertTrue((now.getValue().getTime() >= before) && (now.getValue().getTime() <= after), now.getValue().toString());
	}

	@Test
	void jobSubstanceGetDocumentsToExportWithADefaultConverterSelectsEveryRowNotYetExported() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Persistence persistence = mock(Persistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		Document document = persistentDocument("orders_table");
		when(persistence.newDocumentQuery(document)).thenReturn(query);
		when(query.setMaxResults(7)).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		doReturn(List.of()).when(query)
							.projectedResults();
		setField(job, "persistence", persistence);
		DocumentConverter defaults = mock(DocumentConverterDouble.class, withSettings().defaultAnswer(CALLS_REAL_METHODS));
		doReturn(Boolean.TRUE).when(defaults).handles("sales", "Order");
		setField(job, "documentConverters", converters(defaults));
		Object substance = newJobSubstance(job, document, new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("getDocumentsToExport", int.class);
		method.setAccessible(true);

		method.invoke(substance, Integer.valueOf(7));

		verify(defaults).restrictExport(same(filter), any(Timestamp.class));
		verify(filter).addNull(ArchiveableBean.archiveTimestampPropertyName);
		verifyNoMoreInteractions(filter);
	}

	@Test
	void jobSubstanceGetDeletableBeansBuildsArchivedBeforeCutoffQuery() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		setField(job, "batchSize", Integer.valueOf(5));
		Persistence persistence = mock(Persistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		Document document = persistentDocument("orders_table");
		when(persistence.newDocumentQuery(document)).thenReturn(query);
		when(query.setMaxResults(5)).thenReturn(query);
		when(query.addBoundProjection("bizId")).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		when(filter.addLessThanOrEqualTo(eq(ArchiveableBean.archiveTimestampPropertyName), any(Timestamp.class))).thenReturn(filter);
		when(query.scalarResults(String.class)).thenReturn(List.of("order-1"));
		setField(job, "persistence", persistence);
		Object substance = newJobSubstance(job, document, new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("getDeletableBeans");
		method.setAccessible(true);

		assertEquals(List.of("order-1"), method.invoke(substance));
		verify(query).addBoundProjection("bizId");
		verify(filter).addLessThanOrEqualTo(eq(ArchiveableBean.archiveTimestampPropertyName), any(Timestamp.class));
	}

	@Test
	@SuppressWarnings("boxing")
	void jobSubstanceDeleteExportedDocumentsDeletesBatchesUntilNoIdsRemain() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		setField(job, "batchSize", Integer.valueOf(2));
		setField(job, "targetEndTime", TARGET_TIME_IN_THE_FUTURE);
		Persistence persistence = mock(Persistence.class);
		DocumentQuery firstQuery = mock(DocumentQuery.class);
		DocumentQuery emptyQuery = mock(DocumentQuery.class);
		DocumentFilter firstFilter = mock(DocumentFilter.class);
		DocumentFilter emptyFilter = mock(DocumentFilter.class);
		SQL sql = mock(SQL.class);
		Document document = persistentDocument("orders_table");
		when(persistence.newDocumentQuery(document)).thenReturn(firstQuery, emptyQuery);
		when(firstQuery.setMaxResults(2)).thenReturn(firstQuery);
		when(firstQuery.addBoundProjection("bizId")).thenReturn(firstQuery);
		when(firstQuery.getFilter()).thenReturn(firstFilter);
		when(firstFilter.addLessThanOrEqualTo(eq(ArchiveableBean.archiveTimestampPropertyName), any(Timestamp.class))).thenReturn(firstFilter);
		when(firstQuery.scalarResults(String.class)).thenReturn(List.of("order-1", "order-2"));
		when(emptyQuery.setMaxResults(2)).thenReturn(emptyQuery);
		when(emptyQuery.addBoundProjection("bizId")).thenReturn(emptyQuery);
		when(emptyQuery.getFilter()).thenReturn(emptyFilter);
		when(emptyFilter.addLessThanOrEqualTo(eq(ArchiveableBean.archiveTimestampPropertyName), any(Timestamp.class))).thenReturn(emptyFilter);
		when(emptyQuery.scalarResults(String.class)).thenReturn(List.of());
		when(persistence.newSQL("delete from orders_table where bizId in :ids")).thenReturn(sql);
		when(sql.putParameter("ids", List.of("order-1", "order-2"), org.skyve.metadata.model.Attribute.AttributeType.collection)).thenReturn(sql);
		when(sql.execute()).thenReturn(Integer.valueOf(2));
		setField(job, "persistence", persistence);
		Object substance = newJobSubstance(job, document, new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("deleteExportedDocuments");
		method.setAccessible(true);

		assertEquals(Integer.valueOf(2), method.invoke(substance));
		verify(persistence).begin();
		verify(persistence).commit(false);
		verify(sql).execute();
	}

	@Test
	void jobSubstanceExecuteReturnsZeroWhenNoDocumentsAreAvailable() throws Exception {
		UtilImpl.CONTENT_DIRECTORY = tempDir.toString();
		ExportDocumentsToArchiveJob job = newJob();
		setField(job, "batchSize", Integer.valueOf(5));
		setField(job, "targetEndTime", TARGET_TIME_IN_THE_FUTURE);
		setField(job, "repo", org.skyve.impl.archive.support.FileLockRepo.getInstance());
		Persistence persistence = mock(Persistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		Document document = persistentDocument("orders_table");
		when(persistence.newDocumentQuery(document)).thenReturn(query);
		when(query.setMaxResults(5)).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		when(filter.addNull(ArchiveableBean.archiveTimestampPropertyName)).thenReturn(filter);
		doReturn(List.of()).when(query)
							.projectedResults();
		setField(job, "persistence", persistence);
		Object substance = newJobSubstance(job, document, new ArchiveDocConfig("sales", "Order", "orders", 30));
		Method method = substance.getClass()
								.getDeclaredMethod("execute");
		method.setAccessible(true);

		assertEquals(Integer.valueOf(0), method.invoke(substance));
		assertEquals(1, job.getLog()
							.size());
		assertTrue(job.getLog()
						.get(0)
						.startsWith("Exporting documents to order-"));
		assertTrue(job.getLog()
						.get(0)
						.endsWith(".archive"));
		verify(filter).addNull(ArchiveableBean.archiveTimestampPropertyName);
	}

	@Test
	void jobSubstancePrepareForArchiveUsesMatchingConverterOnly() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		DocumentConverter other = mock(DocumentConverter.class);
		DocumentConverter matching = mock(DocumentConverter.class);
		when(Boolean.valueOf(other.handles("sales", "Order"))).thenReturn(Boolean.FALSE);
		when(Boolean.valueOf(matching.handles("sales", "Order"))).thenReturn(Boolean.TRUE);
		Instance<DocumentConverter> converters = mock(Instance.class);
		when(converters.stream()).thenAnswer(invocation -> Stream.of(other, matching));
		setField(job, "documentConverters", converters);
		Object substance = newJobSubstance(job, persistentDocument("orders_table"), new ArchiveDocConfig("sales", "Order", "orders", 30));
		Map<String, Object> values = new HashMap<>();
		values.put("bizId", "order-1");
		DynamicBean bean = new DynamicBean("sales", "Order", values);
		Method method = substance.getClass()
								.getDeclaredMethod("prepareForArchive", DynamicBean.class);
		method.setAccessible(true);

		method.invoke(substance, bean);

		verify(matching).prepareForArchive(bean);
		verify(other, never()).prepareForArchive(any(Bean.class));
	}

	@Test
	void aDocumentsConverterIsLookedUpOnceForAllTheCustomersPasses() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Instance<DocumentConverter> converters = converters(converterFor("sales", "Order"));
		setField(job, "documentConverters", converters);
		ArchiveDocConfig config = new ArchiveDocConfig("sales", "Order", "orders", 30);

		// each customer's pass makes the document's job substance
		newJobSubstance(job, persistentDocument("orders_table"), config);
		newJobSubstance(job, persistentDocument("orders_table"), config);

		verify(converters, times(1)).stream();
	}

	@Test
	void jobSubstancePrepareForArchiveIsNoOpWhenNoConverterMatches() throws Exception {
		ExportDocumentsToArchiveJob job = newJob();
		Object substance = newJobSubstance(job, persistentDocument("orders_table"), new ArchiveDocConfig("sales", "Order", "orders", 30));
		Map<String, Object> values = new HashMap<>();
		values.put("bizId", "order-1");
		DynamicBean bean = new DynamicBean("sales", "Order", values);
		Method method = substance.getClass()
								.getDeclaredMethod("prepareForArchive", DynamicBean.class);
		method.setAccessible(true);

		method.invoke(substance, bean);

		assertEquals("order-1", bean.get("bizId"));
	}

	/**
	 * A converter that handles only the given document.
	 */
	private static DocumentConverter converterFor(String module, String document) {
		DocumentConverter result = mock(DocumentConverter.class);
		when(Boolean.valueOf(result.handles(module, document))).thenReturn(Boolean.TRUE);
		return result;
	}

	/**
	 * The CDI instance of the given converters.
	 */
	private static Instance<DocumentConverter> converters(DocumentConverter... converters) {
		Instance<DocumentConverter> result = mock(Instance.class);
		when(result.stream()).thenAnswer(invocation -> Stream.of(converters));
		return result;
	}

	/** Lets Mockito's subclass mock maker call the converter interface's default methods for real. */
	private abstract static class DocumentConverterDouble implements DocumentConverter {
		// no state
	}

	private static ExportDocumentsToArchiveJob newJob() {
		ExportDocumentsToArchiveJob job = new ObjenesisStd().newInstance(ExportDocumentsToArchiveJob.class);
		try {
			setField(job, "logger", LogManager.getLogger(ExportDocumentsToArchiveJob.class));
			setSuperclassField(job, "log", new ArrayList<>());
			setField(job, "converters", new HashMap<>());
			Instance<DocumentConverter> noConverters = mock(Instance.class);
			when(noConverters.stream()).thenAnswer(invocation -> Stream.empty());
			setField(job, "documentConverters", noConverters);
		}
		catch (Exception e) {
			throw new IllegalStateException("Could not initialise allocated export job", e);
		}
		return job;
	}

	private static Object newJobSubstance(ExportDocumentsToArchiveJob job, Document document, ArchiveDocConfig config)
	throws Exception {
		Class<?> clazz = Class.forName("org.skyve.impl.archive.job.ExportDocumentsToArchiveJob$JobSubstance");
		Constructor<?> constructor = clazz.getDeclaredConstructor(ExportDocumentsToArchiveJob.class, Document.class,
																	ArchiveDocConfig.class);
		constructor.setAccessible(true);
		return constructor.newInstance(job, document, config);
	}

	private static Document persistentDocument(String tableName) {
		Document document = mock(Document.class);
		Persistent persistent = new Persistent();
		persistent.setName(tableName);
		when(document.getPersistent()).thenReturn(persistent);
		when(document.getName()).thenReturn("Order");
		return document;
	}

	private static Document documentWithInterfaces(Interface... interfaces) {
		Document document = mock(Document.class);
		doReturn(List.of(interfaces)).when(document).getInterfaces();
		return document;
	}

	private static Interface interfaceNamed(String interfaceName) {
		Interface result = mock(Interface.class);
		when(result.getInterfaceName()).thenReturn(interfaceName);
		return result;
	}

	private static void setField(Object target, String name, Object value) throws Exception {
		Field field = target.getClass()
							.getDeclaredField(name);
		field.setAccessible(true);
		field.set(target, value);
	}

	private static void setSuperclassField(Object target, String name, Object value) throws Exception {
		Class<?> clazz = target.getClass();
		while (clazz != null) {
			try {
				Field field = clazz.getDeclaredField(name);
				field.setAccessible(true);
				field.set(target, value);
				return;
			}
			catch (@SuppressWarnings("unused") NoSuchFieldException e) {
				clazz = clazz.getSuperclass();
			}
		}
		throw new NoSuchFieldException(name);
	}
}
