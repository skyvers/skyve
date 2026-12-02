package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.UUID;

import org.apache.poi.ss.usermodel.Cell;
import org.apache.poi.ss.usermodel.DataFormatter;
import org.apache.poi.ss.usermodel.Row;
import org.apache.poi.ss.usermodel.Sheet;
import org.apache.poi.ss.usermodel.Workbook;
import org.apache.poi.ss.usermodel.WorkbookFactory;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.bizport.BizPortColumn;
import org.skyve.bizport.BizPortSheet;
import org.skyve.bizport.SheetKey;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.DynamicPersistentBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.UploadException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bizport.POIWorkbook;
import org.skyve.impl.bizport.StandardGenerator;
import org.skyve.impl.bizport.StandardLoader;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentCollection;
import org.skyve.metadata.model.document.fluent.FluentDynamic;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;

/**
 * Tests that a BizPort export and import of a bean with relations inherited from another module's document are of the document
 * that each relation names within the module of the document that declares it.
 */
class DocumentHierarchyBizPortH2Test extends AbstractDocumentHierarchyH2Test {
	private static final String EMBEDDED_TEXT = "embedded";
	/** The row of a sheet that has the bindings of its columns. */
	private static final int BINDING_ROW = 1;

	/** The sheet of the document at the bottom has the columns of the documents related, and their values. */
	@Test
	void anExportHasTheColumnsAndTheValuesOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			POIWorkbook workbook = new POIWorkbook(true);
			DynamicPersistentBean bean = exported();

			byte[] exported = export(workbook, bean);

			Map<String, String> row = row(exported, bottom.getLocalisedSingularAlias(), bean.getBizId());
			assertEquals(EMBEDDED_TEXT, row.get("topEmbedded.targetText"), row::toString);
			assertEquals(((Bean) Objects.requireNonNull(bean.getDynamic("topLink"))).getBizId(), row.get("topLink"), row::toString);
			BizPortSheet sheet = Objects.requireNonNull(workbook.getSheet(new SheetKey("test", BOTTOM)));
			BizPortColumn column = Objects.requireNonNull(sheet.getColumn("topLink"));
			assertEquals(new SheetKey("admin", TARGET), column.getReferencedSheet());
		});
	}

	/** A workbook exported is imported with the relations of the bean at the bottom linked to the beans of the documents related. */
	@Test
	void anImportLinksTheRelationsToTheBeansOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			// what is exported does not depend on the names
			related(Names.REFERRED_TO);
			DynamicPersistentBean bean = exported();
			byte[] exported = export(new POIWorkbook(true), bean);
			makeTheRepository();
			related(names);

			UploadException problems = new UploadException();
			List<Bean> imported;
			try (Workbook file = WorkbookFactory.create(new ByteArrayInputStream(exported))) {
				imported = new BeanMaker(new POIWorkbook(customer, file, problems), problems).populate(CORE.getPersistence());
			}

			assertFalse(problems.hasProblems(), () -> String.valueOf(problems.getErrors()) + problems.getWarnings());
			assertEquals(1, imported.size());
			DynamicBean read = (DynamicBean) imported.get(0);
			Bean link = (Bean) Objects.requireNonNull(read.getDynamic("topLink"));
			assertEquals(((Bean) Objects.requireNonNull(bean.getDynamic("topLink"))).getBizId(), link.getBizId());
			assertEquals("admin", link.getBizModule());
			List<?> links = (List<?>) Objects.requireNonNull(read.getDynamic("topLinks"));
			assertEquals(1, links.size());
			assertEquals(elements(bean).get(0).getBizId(), ((Bean) links.get(0)).getBizId());
		});
	}

	/** Exports the bean into a new workbook, and writes it. */
	private byte[] export(POIWorkbook workbook, Bean bean) throws Exception {
		StandardGenerator generator = new StandardGenerator(customer, bottom);
		generator.generateStructure(workbook);
		workbook.materialise();
		generator.generateData(workbook, List.of(bean));
		try (ByteArrayOutputStream result = new ByteArrayOutputStream()) {
			workbook.write(result);
			return result.toByteArray();
		}
	}

	/** Reads the row of a bean from a sheet of a workbook written, as the values of the cells by the bindings of their columns. */
	private static Map<String, String> row(byte[] workbook, String title, String bizId) throws Exception {
		try (Workbook file = WorkbookFactory.create(new ByteArrayInputStream(workbook))) {
			Sheet sheet = Objects.requireNonNull(file.getSheet(title));
			DataFormatter formatter = new DataFormatter();
			Map<Integer, String> bindings = new TreeMap<>();
			for (Cell cell : sheet.getRow(BINDING_ROW)) {
				bindings.put(Integer.valueOf(cell.getColumnIndex()), cell.getStringCellValue());
			}
			for (Row row : sheet) {
				Map<String, String> result = new TreeMap<>();
				bindings.forEach((index, binding) -> result.put(binding, formatter.formatCellValue(row.getCell(index.intValue()))));
				if ((row.getRowNum() > BINDING_ROW) && bizId.equals(result.get(Bean.DOCUMENT_ID))) {
					return result;
				}
			}
		}
		throw new AssertionError("No row of " + bizId + " in sheet " + title);
	}

	/** Makes a bean of the document at the bottom with a value in each of its inherited relations. */
	private DynamicPersistentBean exported() {
		Document target = admin.getDocument(customer, TARGET);
		DynamicPersistentBean result = bean(bottom);
		result.putDynamic("topLink", bean(target));
		Map<String, Object> embedded = new TreeMap<>();
		embedded.put(Bean.DOCUMENT_ID, UUID.randomUUID().toString());
		embedded.put("targetText", EMBEDDED_TEXT);
		result.putDynamic("topEmbedded", new DynamicBean("admin", TARGET, embedded));
		elements(result).add(bean(target));
		return result;
	}

	@SuppressWarnings("unchecked")
	private static List<Bean> elements(Bean bean) {
		return (List<Bean>) Objects.requireNonNull(((DynamicBean) bean).getDynamic("topLinks"));
	}

	/** Makes a dynamic bean of a document, with each of its attributes. */
	private DynamicPersistentBean bean(Document document) {
		Map<String, Object> values = new TreeMap<>();
		for (String name : new String[] {Bean.CUSTOMER_NAME,
											Bean.DATA_GROUP_ID,
											Bean.USER_ID,
											Bean.BIZ_KEY,
											PersistentBean.VERSION_NAME,
											PersistentBean.LOCK_NAME,
											PersistentBean.FLAG_COMMENT_NAME,
											PersistentBean.TAGGED_NAME}) {
			values.put(name, null);
		}
		for (Attribute attribute : document.getAllAttributes(customer)) {
			values.put(attribute.getName(), (attribute instanceof Collection) ? new ArrayList<>() : null);
		}
		values.put(Bean.DOCUMENT_ID, UUID.randomUUID().toString());
		DynamicPersistentBean result = new DynamicPersistentBean(document.getOwningModuleName(), document.getName(), values);
		result.setBizCustomer(CUSTOMER);
		return result;
	}

	/** Puts the hierarchy into the repository, with an aggregated, an embedded and a collected relation at the top to a dynamic document. */
	private void related(Names names) {
		hierarchy(names);
		repository.putDocument(admin, text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText").get());
		repository.putDocument(admin, text(document(TOP, "ADM"), "topText")
				.addAssociation(new FluentAssociation().name("topLink").displayName("Top Link").documentName(TARGET).type(AssociationType.aggregation))
				.addAssociation(new FluentAssociation().name("topEmbedded").displayName("Top Embedded").documentName(TARGET).type(AssociationType.embedded))
				.addCollection(new FluentCollection().name("topLinks")
														.displayName("Top Links")
														.documentName(TARGET)
														.type(CollectionType.aggregation)
														.minCardinality(0)).get());
	}

	/** A loader that makes the beans of the rows, as the hierarchy's documents have no tables to retrieve them from. */
	private final class BeanMaker extends StandardLoader {
		private final UploadException problems;

		private BeanMaker(POIWorkbook workbook, UploadException problems) {
			super(workbook, problems);
			this.problems = problems;
		}

		@Override
		@SuppressWarnings("unchecked")
		protected <T extends Bean> T getBeanForRow(Persistence persistence, User user, Document document, BizPortSheet sheet) {
			String id = sheet.getValue(Bean.DOCUMENT_ID, AttributeType.text, problems);
			if (id == null) {
				return null;
			}
			DynamicPersistentBean result = bean(document);
			BindUtil.set(result, Bean.DOCUMENT_ID, id);
			return (T) result;
		}
	}
}
