package modules.admin;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.support.ArchiveRetriever;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Audit;
import modules.admin.domain.Audit.Operation;
import modules.admin.domain.Contact;
import util.AbstractH2Test;

/**
 * Tests the three audit columns of decision 25 ({@code actedBy}, {@code actionName}, {@code conversationId}): they
 * are nullable columns of {@code ADM_Audit} after the schema is made; {@link RDBMSAuditInterceptor} records who acted
 * for the user ({@link org.skyve.metadata.user.User#getActedBy()}) on an insert, an update and a delete, and leaves it
 * null when the user acted; the other two stay null; and an archived audit line written before the columns existed
 * reads back with the three null.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AuditActedByH2Test extends AbstractH2Test {
	private static final String ACTED_BY = "agent token Claude Desktop (3f9c1a2b)";

	@AfterEach
	void userActsAgain() {
		((UserImpl) CORE.getPersistence().getUser()).setActedBy(null);
	}

	@Test
	void theThreeColumnsAreNullableColumnsOfTheAuditTable() {
		List<String> nullable = values("select upper(COLUMN_NAME), IS_NULLABLE from INFORMATION_SCHEMA.COLUMNS " +
										"where upper(TABLE_NAME) = 'ADM_AUDIT' " +
										"and upper(COLUMN_NAME) in ('ACTEDBY', 'ACTIONNAME', 'CONVERSATIONID') " +
										"order by upper(COLUMN_NAME)");

		assertEquals(List.of("ACTEDBY", "YES", "ACTIONNAME", "YES", "CONVERSATIONID", "YES"), nullable);
	}

	@Test
	void aSaveAndADeleteByAUserWithActedBySetRecordWhoActed() throws Exception {
		Persistence p = CORE.getPersistence();
		((UserImpl) p.getUser()).setActedBy(ACTED_BY);

		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));
		contact.setName("Changed by an agent");
		contact = save(contact);
		RDBMSAuditInterceptor interceptor = new RDBMSAuditInterceptor();
		Document document = contact.getDocumentMetaData();
		p.delete(contact);
		interceptor.afterDelete(document, contact);

		List<String> audits = values("select operation, actedBy, actionName, conversationId from ADM_Audit " +
										"where auditBizId = '" + contact.getBizId() + "' order by millis, operation");
		assertEquals(List.of("I", ACTED_BY, "null", "null",
								"U", ACTED_BY, "null", "null",
								"D", ACTED_BY, "null", "null"),
						sortedByOperation(audits));
	}

	@Test
	void aSaveByAUserActingForThemselvesLeavesTheThreeNull() throws Exception {
		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));

		List<String> audits = values("select operation, actedBy, actionName, conversationId, userName from ADM_Audit " +
										"where auditBizId = '" + contact.getBizId() + "'");

		assertEquals(List.of("I", "null", "null", "null", CORE.getPersistence().getUser().getName()), audits);
	}

	@Test
	void anArchivedLineWrittenBeforeTheColumnsReadsBackWithTheThreeNull() throws Exception {
		Customer customer = CORE.getCustomer();
		Audit audit = Audit.newInstance();
		audit.setAuditModuleName(Contact.MODULE_NAME);
		audit.setAuditDocumentName(Contact.DOCUMENT_NAME);
		audit.setAuditBizId("contact-1");
		audit.setAuditBizKey("Acme");
		audit.setOperation(Operation.update);
		long millis = System.currentTimeMillis();
		audit.setMillis(Long.valueOf(millis));
		audit.setTimestamp(new Timestamp(millis));
		audit.setUserName("admin");
		audit.setAuditDetail("{}");
		String line = JSON.marshall(customer, audit);
		String oldLine = line.replaceAll(",?\"(actedBy|actionName|conversationId)\":(null|\"\")", "");
		audit.setActedBy(ACTED_BY);
		String newLine = JSON.marshall(customer, audit);

		Audit old = (Audit) ArchiveRetriever.unmarshallLine(oldLine);
		Audit current = (Audit) ArchiveRetriever.unmarshallLine(newLine);

		assertAll(() -> assertTrue(line.contains("\"actedBy\""), line),
					() -> assertFalse(oldLine.contains("actedBy") || oldLine.contains("actionName") || oldLine.contains("conversationId"), oldLine),
					() -> assertEquals("admin", old.getUserName()),
					() -> assertEquals("Acme", old.getAuditBizKey()),
					() -> assertNull(old.getActedBy()),
					() -> assertNull(old.getActionName()),
					() -> assertNull(old.getConversationId()),
					() -> assertEquals(ACTED_BY, current.getActedBy()));
	}

	/**
	 * Saves a bean as an audited customer would: through the audit interceptor around the save.
	 */
	private static Contact save(Contact contact) throws Exception {
		RDBMSAuditInterceptor interceptor = new RDBMSAuditInterceptor();
		Document document = contact.getDocumentMetaData();
		interceptor.beforeSave(document, contact);
		Contact result = CORE.getPersistence().save(contact);
		interceptor.afterSave(document, result);
		return result;
	}

	/**
	 * Orders the audits' values (four a row) insert, update, then delete, as the millis of fast saves can tie.
	 */
	private static List<String> sortedByOperation(List<String> values) {
		List<String> result = new ArrayList<>(values.size());
		for (String operation : List.of("I", "U", "D")) {
			for (int i = 0; i < values.size(); i += 4) {
				if (operation.equals(values.get(i))) {
					result.addAll(values.subList(i, i + 4));
				}
			}
		}
		return result;
	}

	/**
	 * Returns every value of every row of a query, as text.
	 */
	private static List<String> values(String sql) {
		List<String> result = new ArrayList<>();
		for (Object[] row : CORE.getPersistence().newSQL(sql).tupleResults()) {
			for (Object value : row) {
				result.add(String.valueOf(value));
			}
		}
		return result;
	}
}
