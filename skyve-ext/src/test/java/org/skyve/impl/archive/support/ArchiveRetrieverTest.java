package org.skyve.impl.archive.support;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.stream.Stream;

import org.apache.lucene.analysis.Analyzer;
import org.apache.lucene.analysis.core.KeywordTokenizerFactory;
import org.apache.lucene.analysis.core.LowerCaseFilterFactory;
import org.apache.lucene.analysis.custom.CustomAnalyzer;
import org.apache.lucene.analysis.standard.StandardAnalyzer;
import org.apache.lucene.document.Document;
import org.apache.lucene.document.Field.Store;
import org.apache.lucene.document.SortedDocValuesField;
import org.apache.lucene.document.StoredField;
import org.apache.lucene.document.StringField;
import org.apache.lucene.document.TextField;
import org.apache.lucene.index.IndexWriter;
import org.apache.lucene.index.IndexWriterConfig;
import org.apache.lucene.index.Term;
import org.apache.lucene.search.Query;
import org.apache.lucene.search.Sort;
import org.apache.lucene.search.SortField;
import org.apache.lucene.search.TermQuery;
import org.apache.lucene.store.ByteBuffersDirectory;
import org.apache.lucene.store.Directory;
import org.apache.lucene.util.BytesRef;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.impl.archive.job.IndexArchivesJob;
import org.skyve.impl.archive.list.LuceneFilter;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;

@SuppressWarnings({"static-method", "boxing"})
class ArchiveRetrieverTest {
	private static final String ORIGINAL_CONTENT_DIRECTORY = UtilImpl.CONTENT_DIRECTORY;

	private static final String THREAD_ID = "threadId";
	private static final String CREATED_TIME = "createdTime";
	private static final String CUSTOMER = "bizhub";
	private static final String THREAD = "01a21cbb-0000-7000-8000-000000000001";
	private static final String OTHER_THREAD = "01a21cbb-0000-7000-8000-000000000002";
	private static final Date TEN = date("2026-11-27T10:00:00Z");
	private static final Date ONE_SECOND_LATER = date("2026-11-27T10:00:01Z");
	private static final Date TWO_SECONDS_LATER = date("2026-11-27T10:00:02Z");
	private static final Date THREE_SECONDS_LATER = date("2026-11-27T10:00:03Z");
	/** The message ids, in the order they sort; each message is indexed with its number as its offset. */
	private static final String[] IDS = {null,
											"01a21cbb-0537-73c7-b185-403889195001",
											"01a21cbb-0537-73c7-b185-403889195002",
											"01a21cbb-0537-73c7-b185-403889195003",
											"01a21cbb-0537-73c7-b185-403889195004",
											"01a21cbb-0537-73c7-b185-403889195005",
											"01a21cbb-0537-73c7-b185-403889195006",
											"01a21cbb-0537-73c7-b185-403889195007"};
	/** Newest first by created time, then by bizId, as a thread is paged. */
	private static final Sort NEWEST_FIRST = new Sort(new SortField(DocumentConverter.toSortBinding(CREATED_TIME), SortField.Type.STRING, true),
														new SortField(DocumentConverter.toSortBinding(Bean.DOCUMENT_ID), SortField.Type.STRING, true));

	@TempDir
	Path tempDir;

	private static final String ORIGINAL_CUSTOMER = UtilImpl.CUSTOMER;

	/**
	 * Searches as a single-customer installation, which these tests' indexes are (they have no customer field),
	 * so that no search is restricted to a reading user's customer.
	 */
	@BeforeEach
	void singleCustomer() {
		UtilImpl.CUSTOMER = CUSTOMER;
	}

	@AfterEach
	void restoreContentDirectory() {
		UtilImpl.CONTENT_DIRECTORY = ORIGINAL_CONTENT_DIRECTORY;
		UtilImpl.CUSTOMER = ORIGINAL_CUSTOMER;
	}

	@Test
	void aSingleCustomerInstallationsSearchIsNotRestricted() {
		Query query = new TermQuery(new Term(THREAD_ID, THREAD));

		assertSame(query, ArchiveRetriever.forTheReadersCustomer(query));
	}

	@Test
	void aLineThatNamesNoCustomerIsRefused() {
		assertAll(Stream.of("{\"bizModule\":\"admin\",\"bizDocument\":\"Audit\",\"bizId\":\"a-1\"}",
							"{\"bizModule\":\"admin\",\"bizDocument\":\"Audit\",\"bizId\":\"a-1\",\"bizCustomer\":\"\"}",
							"[\"a-1\"]")
						.map(line -> () -> assertThrows(IllegalArgumentException.class, () -> ArchiveRetriever.unmarshallLine(line), line)));
	}

	@Test
	void archiveEntryCacheKeyIncludesDocumentTypeFileOffsetAndLength() throws Exception {
		Object entry = newArchiveEntry(new ArchiveDocConfig("sales", "Order", "orders", 30), "orders.archive", 12L, 34L);

		Method method = entry.getClass().getDeclaredMethod("cacheKey");
		method.setAccessible(true);

		assertEquals("sales-Order-orders.archive-12-34", method.invoke(entry));
	}

	@Test
	void readLineReturnsRequestedBytesUsingArchiveCharset() throws Exception {
		Path archiveFile = tempDir.resolve("sample.archive");
		Files.writeString(archiveFile, "alpha\nbeta\ngamma", ArchiveUtils.ARCHIVE_CHARSET);
		Method method = ArchiveRetriever.class.getDeclaredMethod("readLine", Path.class, long.class, long.class);
		method.setAccessible(true);

		assertEquals("beta", method.invoke(ArchiveRetriever.getInstance(), archiveFile, 6L, 4L));
	}

	@Test
	void readLineRejectsLengthsThatCannotFitByteArray() throws Exception {
		Path archiveFile = tempDir.resolve("sample.archive");
		Files.writeString(archiveFile, "alpha", ArchiveUtils.ARCHIVE_CHARSET);
		Method method = ArchiveRetriever.class.getDeclaredMethod("readLine", Path.class, long.class, long.class);
		method.setAccessible(true);

		assertThrows(ArithmeticException.class,
				() -> invokeReadLine(method, archiveFile, 0L, ((long) Integer.MAX_VALUE) + 1));
	}

	@Test
	void getArchiveFilePathReturnsExistingConfiguredArchiveFile() throws Exception {
		UtilImpl.CONTENT_DIRECTORY = tempDir.toString();
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);
		Files.createDirectories(docConfig.getArchiveDirectory());
		Path archiveFile = docConfig.getArchiveDirectory()
									.resolve("orders.archive");
		Files.writeString(archiveFile, "{}", ArchiveUtils.ARCHIVE_CHARSET);
		Object entry = newArchiveEntry(docConfig, archiveFile.getFileName().toString(), 0L, 2L);
		Method method = ArchiveRetriever.class.getDeclaredMethod("getArchiveFilePath", entry.getClass());
		method.setAccessible(true);

		assertEquals(archiveFile, method.invoke(ArchiveRetriever.getInstance(), entry));
	}

	@Test
	void getArchiveFilePathRejectsMissingArchiveFile() throws Exception {
		UtilImpl.CONTENT_DIRECTORY = tempDir.toString();
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);
		Object entry = newArchiveEntry(docConfig, "missing.archive", 0L, 2L);
		Method method = ArchiveRetriever.class.getDeclaredMethod("getArchiveFilePath", entry.getClass());
		method.setAccessible(true);

		assertThrows(IllegalArgumentException.class,
				() -> invokeGetArchiveFilePath(method, entry));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void searchIndexReturnsEmptyListWhenNoDocumentsMatch() throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);
		LuceneFilter filter = new LuceneFilter();
		filter.addEquals(Bean.DOCUMENT_ID, "missing");
		Method method = searchIndexMethod();

		try (Directory directory = new ByteBuffersDirectory()) {
			writeArchiveIndex(directory, archiveDocument("order-1", "orders.archive", 12L, 34L));
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			@SuppressWarnings("unchecked")
			List<Object> result = (List<Object>) method.invoke(ArchiveRetriever.getInstance(), docConfig, filter, null, Integer.valueOf(10));

			assertTrue(result.isEmpty());
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void searchIndexReturnsArchiveEntriesForMatchedDocuments() throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);
		LuceneFilter filter = new LuceneFilter();
		filter.addEquals(Bean.DOCUMENT_ID, "order-1");
		Method method = searchIndexMethod();

		try (Directory directory = new ByteBuffersDirectory()) {
			writeArchiveIndex(directory,
								archiveDocument("order-1", "orders.archive", 12L, 34L),
								archiveDocument("order-2", "other.archive", 56L, 78L));
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			@SuppressWarnings("unchecked")
			List<Object> result = (List<Object>) method.invoke(ArchiveRetriever.getInstance(), docConfig, filter, null, Integer.valueOf(10));

			assertEquals(1, result.size());
			Object entry = result.get(0);
			assertEquals(docConfig, invokeRecordAccessor(entry, "docConfig"));
			assertEquals("orders.archive", invokeRecordAccessor(entry, "fileName"));
			assertEquals(Long.valueOf(12L), invokeRecordAccessor(entry, "offset"));
			assertEquals(Long.valueOf(34L), invokeRecordAccessor(entry, "length"));
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void retrieveByBizIdReturnsEmptyWhenIndexHasNoMatchingDocument() throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);

		try (Directory directory = new ByteBuffersDirectory()) {
			writeArchiveIndex(directory, archiveDocument("order-1", "orders.archive", 12L, 34L));
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			assertFalse(ArchiveRetriever.getInstance()
											.retrieveByBizId(docConfig, "missing")
											.isPresent());
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void retrieveByBizIdReturnsEmptyWhenIndexIsMissing() throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);

		try (Directory directory = new ByteBuffersDirectory()) {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			assertFalse(ArchiveRetriever.getInstance()
											.retrieveByBizId(docConfig, "missing")
											.isPresent());
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void retrieveAllReturnsEmptyWhenIndexHasNoMatchingDocuments() throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);
		LuceneFilter filter = new LuceneFilter();
		filter.addEquals(Bean.DOCUMENT_ID, "missing");

		try (Directory directory = new ByteBuffersDirectory()) {
			writeArchiveIndex(directory, archiveDocument("order-1", "orders.archive", 12L, 34L));
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			assertTrue(ArchiveRetriever.getInstance()
										.retrieveAll(docConfig, filter, 10)
										.isEmpty());
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void retrieveAllReturnsEmptyWhenIndexIsMissing() throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("sales", "Order", "orders", 30);
		LuceneFilter filter = new LuceneFilter();
		filter.addEquals(Bean.DOCUMENT_ID, "missing");

		try (Directory directory = new ByteBuffersDirectory()) {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			assertTrue(ArchiveRetriever.getInstance()
										.retrieveAll(docConfig, filter, 10)
										.isEmpty());
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	@Test
	void sortedSearchReturnsTheNewestHitsFirstUpToTheLimit() throws Exception {
		assertEquals(List.of(Long.valueOf(5L), Long.valueOf(4L), Long.valueOf(3L)), searchMessages(threadFilter(), 3));
	}

	@Test
	void sortedSearchLeavesOutTheIdsOfANotInClause() throws Exception {
		LuceneFilter filter = threadFilter();
		filter.addNotIn(Bean.DOCUMENT_ID, IDS[5], IDS[4]);

		assertEquals(List.of(Long.valueOf(3L), Long.valueOf(2L), Long.valueOf(1L)), searchMessages(filter, 10));
	}

	@Test
	void sortedSearchWithAKeysetConditionReturnsOnlyTheMessagesStrictlyOlderByTimeThenId() {
		assertAll(() -> assertEquals(List.of(Long.valueOf(3L), Long.valueOf(2L), Long.valueOf(1L)),
										searchMessages(olderThan(TWO_SECONDS_LATER, IDS[4]), 10),
										"equal time, lower id"),
					() -> assertEquals(List.of(Long.valueOf(2L), Long.valueOf(1L)),
										searchMessages(olderThan(TWO_SECONDS_LATER, IDS[3]), 10),
										"the lowest id of its time"),
					() -> assertEquals(List.of(Long.valueOf(5L), Long.valueOf(4L), Long.valueOf(3L), Long.valueOf(2L), Long.valueOf(1L)),
										searchMessages(olderThan(date("2026-11-27T10:00:04Z"), IDS[1]), 10),
										"newer than every message"),
					() -> assertEquals(List.of(), searchMessages(olderThan(TEN, IDS[1]), 10), "the oldest message"));
	}

	@Test
	void sortedSearchWithAnInClauseOverManyThreadsFindsTheMessagesOfEach() throws Exception {
		List<Object> threadIds = new ArrayList<>();
		// more than Lucene's 1,024 boolean clauses, which a TermInSetQuery is not limited by
		for (int i = 0; i < 1500; i++) {
			threadIds.add(String.format("01a21cbb-1111-7000-8000-%012d", Integer.valueOf(i)));
		}
		threadIds.add(THREAD);
		threadIds.add(OTHER_THREAD);
		LuceneFilter filter = new LuceneFilter();
		filter.addIn(THREAD_ID, threadIds.toArray());
		filter.addEquals(Bean.CUSTOMER_NAME, CUSTOMER);

		assertEquals(List.of(Long.valueOf(6L), Long.valueOf(5L), Long.valueOf(4L), Long.valueOf(3L), Long.valueOf(2L), Long.valueOf(1L)),
						searchMessages(filter, 10));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void sortedRetrieveAllReturnsEmptyWhenIndexHasNoMatchingDocuments() throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("admin", "Message", "message-archive", 7);
		LuceneFilter filter = new LuceneFilter();
		filter.addEquals(THREAD_ID, "missing");

		try (Directory directory = new ByteBuffersDirectory()) {
			writeKeywordIndex(directory, messages());
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			assertTrue(ArchiveRetriever.getInstance()
										.retrieveAll(docConfig, filter, NEWEST_FIRST, 10)
										.isEmpty());
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	/**
	 * The thread's messages of the customer, as every message query starts.
	 */
	private static LuceneFilter threadFilter() {
		LuceneFilter result = new LuceneFilter();
		result.addEquals(THREAD_ID, THREAD);
		result.addEquals(Bean.CUSTOMER_NAME, CUSTOMER);
		return result;
	}

	/**
	 * The thread's messages strictly older than the given message by (created time, bizId), the keyset condition
	 * built as a filter of its own and joined with {@code addAnd}, because {@code addOr} ORs with every clause already
	 * added.
	 */
	private static LuceneFilter olderThan(Date before, String beforeId) {
		LuceneFilter keyset = new LuceneFilter();
		keyset.addLessThan(CREATED_TIME, before);
		LuceneFilter sameTimeLowerId = new LuceneFilter();
		sameTimeLowerId.addEquals(CREATED_TIME, before);
		sameTimeLowerId.addLessThan(Bean.DOCUMENT_ID, beforeId);
		keyset.addOr(sameTimeLowerId);

		LuceneFilter result = threadFilter();
		result.addAnd(keyset);
		return result;
	}

	/**
	 * Searches an index of {@link #messages()} newest first, and answers the offset, which is the message's number,
	 * of each hit in order.
	 */
	@SuppressWarnings("null") // passes null on purpose
	private static List<Long> searchMessages(LuceneFilter filter, int maxResults) throws Exception {
		ArchiveDocConfig docConfig = new ArchiveDocConfig("admin", "Message", "message-archive", 7);
		try (Directory directory = new ByteBuffersDirectory()) {
			writeKeywordIndex(directory, messages());
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.put(docConfig, new ArchiveLuceneIndexerSingleton.LuceneConfig(null, directory));

			@SuppressWarnings("unchecked")
			List<Object> entries = (List<Object>) searchIndexMethod().invoke(ArchiveRetriever.getInstance(), docConfig, filter, NEWEST_FIRST, Integer.valueOf(maxResults));
			List<Long> result = new ArrayList<>(entries.size());
			for (Object entry : entries) {
				result.add((Long) invokeRecordAccessor(entry, "offset"));
			}
			return result;
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(docConfig);
		}
	}

	/**
	 * Messages 1 to 5 of the thread, two of them (3 and 4) created in the same second; message 6 of another thread
	 * and message 7 of the thread in another customer, both newer than all the others. They are indexed out of order.
	 */
	private static Document[] messages() {
		return new Document[] {message(4, THREAD, CUSTOMER, TWO_SECONDS_LATER),
								message(7, THREAD, "demo", THREE_SECONDS_LATER),
								message(1, THREAD, CUSTOMER, TEN),
								message(5, THREAD, CUSTOMER, THREE_SECONDS_LATER),
								message(3, THREAD, CUSTOMER, TWO_SECONDS_LATER),
								message(6, OTHER_THREAD, CUSTOMER, THREE_SECONDS_LATER),
								message(2, THREAD, CUSTOMER, ONE_SECOND_LATER)};
	}

	/**
	 * A message's Lucene document as a message converter indexes it: text fields, with doc values for sorting.
	 */
	private static Document message(int number, String threadId, String customerName, Date created) {
		String createdTime = DocumentConverter.dateToString(created);
		Document document = new Document();
		document.add(new TextField(Bean.DOCUMENT_ID, IDS[number], Store.YES));
		document.add(new SortedDocValuesField(DocumentConverter.toSortBinding(Bean.DOCUMENT_ID), new BytesRef(IDS[number])));
		document.add(new TextField(Bean.CUSTOMER_NAME, customerName, Store.YES));
		document.add(new TextField(THREAD_ID, threadId, Store.YES));
		document.add(new TextField(CREATED_TIME, createdTime, Store.YES));
		document.add(new SortedDocValuesField(DocumentConverter.toSortBinding(CREATED_TIME), new BytesRef(createdTime)));
		document.add(new StringField(IndexArchivesJob.FILENAME_FIELD, "message.archive", Store.YES));
		document.add(new StoredField(IndexArchivesJob.OFFSET_FIELD, (long) number));
		document.add(new StoredField(IndexArchivesJob.LENGTH_FIELD, 1L));
		return document;
	}

	private static Date date(String instant) {
		return Date.from(Instant.parse(instant));
	}

	private static Method searchIndexMethod() throws Exception {
		Method result = ArchiveRetriever.class.getDeclaredMethod("searchIndex", ArchiveDocConfig.class, LuceneFilter.class, Sort.class, int.class);
		result.setAccessible(true);
		return result;
	}

	private static Object newArchiveEntry(ArchiveDocConfig docConfig, String fileName, long offset, long length)
	throws Exception {
		Class<?> clazz = Class.forName("org.skyve.impl.archive.support.ArchiveRetriever$ArchiveEntry");
		Constructor<?> constructor = clazz.getDeclaredConstructor(ArchiveDocConfig.class, String.class, long.class, long.class);
		constructor.setAccessible(true);
		return constructor.newInstance(docConfig, fileName, Long.valueOf(offset), Long.valueOf(length));
	}

	private static Object invokeReadLine(Method method, Path file, long offset, long length) throws Throwable {
		try {
			return method.invoke(ArchiveRetriever.getInstance(), file, Long.valueOf(offset), Long.valueOf(length));
		}
		catch (ReflectiveOperationException e) {
			throw e.getCause();
		}
	}

	private static Object invokeGetArchiveFilePath(Method method, Object entry) throws Throwable {
		try {
			return method.invoke(ArchiveRetriever.getInstance(), entry);
		}
		catch (ReflectiveOperationException e) {
			throw e.getCause();
		}
	}

	private static Document archiveDocument(String bizId, String fileName, long offset, long length) {
		Document document = new Document();
		document.add(new StringField(Bean.DOCUMENT_ID, bizId, Store.YES));
		document.add(new StringField(IndexArchivesJob.FILENAME_FIELD, fileName, Store.YES));
		document.add(new StoredField(IndexArchivesJob.OFFSET_FIELD, offset));
		document.add(new StoredField(IndexArchivesJob.LENGTH_FIELD, length));
		return document;
	}

	private static void writeArchiveIndex(Directory directory, Document... documents) throws Exception {
		try (Analyzer analyzer = new StandardAnalyzer()) {
			writeArchiveIndex(directory, analyzer, documents);
		}
	}

	/**
	 * Writes an index with the analyzer of the archive indexes, which makes each field's whole value, lower cased,
	 * one term.
	 */
	private static void writeKeywordIndex(Directory directory, Document... documents) throws Exception {
		try (Analyzer analyzer = CustomAnalyzer.builder()
												.addTokenFilter(LowerCaseFilterFactory.NAME)
												.withTokenizer(KeywordTokenizerFactory.NAME)
												.build()) {
			writeArchiveIndex(directory, analyzer, documents);
		}
	}

	private static void writeArchiveIndex(Directory directory, Analyzer analyzer, Document... documents) throws Exception {
		try (IndexWriter writer = new IndexWriter(directory, new IndexWriterConfig(analyzer))) {
			for (Document document : documents) {
				writer.addDocument(document);
			}
			writer.commit();
		}
	}

	private static Object invokeRecordAccessor(Object entry, String name) throws Exception {
		Method method = entry.getClass()
								.getDeclaredMethod(name);
		method.setAccessible(true);
		return method.invoke(entry);
	}
}
