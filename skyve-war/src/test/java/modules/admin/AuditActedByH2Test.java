package modules.admin;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.sql.Connection;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.backup.DDL;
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
 * Tests the four agent audit columns, the three of decision 25 ({@code actedBy}, {@code actionName},
 * {@code conversationId}) and P13's {@code taskRun}: they are nullable columns of {@code ADM_Audit} after the schema is
 * made, and the DDL sync adds {@code taskRun} to a table without it; {@link RDBMSAuditInterceptor} records who acted
 * for the user ({@link org.skyve.metadata.user.User#getActedBy()}) on an insert, an update and a delete, and leaves it
 * null when the user acted; the other three stay null; and an archived audit line written before the columns existed
 * reads back with the four null.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AuditActedByH2Test extends AbstractH2Test {
	private static final String ACTED_BY = "agent token Claude Desktop (3f9c1a2b)";
	/** An agent task run: the run's id, then its outermost task's key. */
	private static final String TASK_RUN = "0193a3c5-0000-7000-8000-000000000002 kitchensink.FileClaim";

	@AfterEach
	void userActsAgain() {
		((UserImpl) CORE.getPersistence().getUser()).setActedBy(null);
	}

	@Test
	void theFourColumnsAreNullableColumnsOfTheAuditTable() {
		List<String> nullable = values("select upper(COLUMN_NAME), IS_NULLABLE, CHARACTER_MAXIMUM_LENGTH from INFORMATION_SCHEMA.COLUMNS " +
										"where upper(TABLE_NAME) = 'ADM_AUDIT' " +
										"and upper(COLUMN_NAME) in ('ACTEDBY', 'ACTIONNAME', 'CONVERSATIONID', 'TASKRUN') " +
										"order by upper(COLUMN_NAME)");

		assertEquals(List.of("ACTEDBY", "YES", "254", "ACTIONNAME", "YES", "128", "CONVERSATIONID", "YES", "36", "TASKRUN", "YES", "254"), nullable);
	}

	/**
	 * The DDL sync adds {@code taskRun} to an {@code ADM_Audit} without it, as on a database made before P13: the
	 * update DDL it makes ({@link DDL#sync(boolean)}: the schema migration a {@code ddlSync} startup runs, then Skyve's
	 * own) adds the nullable column of 254 characters, and once it has run nothing is left to add. The DDL runs on a
	 * connection of its own, as {@code DDL.sync(true)} would commit the test's transaction (which the count of committed
	 * test users, before and after, would show), and the column is put back whatever fails.
	 */
	@Test
	void theDdlSyncAddsTheTaskRunColumnToATableWithoutIt() throws Exception {
		List<String> added;
		List<String> column;
		List<String> after;
		int committedBefore;
		int committedAfter;
		String userName = CORE.getPersistence().getUser().getName();
		try (Connection connection = EXT.getDataStoreConnection(); Statement statement = connection.createStatement()) {
			connection.setAutoCommit(true);
			try {
				committedBefore = committedUsers(statement, userName);
				statement.execute("alter table ADM_Audit drop column taskRun");
				added = taskRunDDL(DDL.sync(false));
				for (String update : added) {
					statement.execute(update);
				}
				column = values("select IS_NULLABLE, CHARACTER_MAXIMUM_LENGTH from INFORMATION_SCHEMA.COLUMNS " +
									"where upper(TABLE_NAME) = 'ADM_AUDIT' and upper(COLUMN_NAME) = 'TASKRUN'");
				after = taskRunDDL(DDL.sync(false));
				// the test's user, saved in the test's transaction, is seen outside it no more than before the DDL
				committedAfter = committedUsers(statement, userName);
			}
			finally {
				statement.execute("alter table ADM_Audit add column if not exists taskRun varchar(254)");
			}
		}
		assertAll(() -> assertEquals(List.of("alter table adm_audit add column taskrun varchar(254)"), added),
					() -> assertEquals(List.of("YES", "254"), column),
					() -> assertEquals(List.of(), after),
					() -> assertEquals(committedBefore, committedAfter, "the DDL committed the test's transaction"));
	}

	/**
	 * Counts the users of a name that a connection other than the test's sees: those committed.
	 */
	private static int committedUsers(Statement statement, String userName) throws SQLException {
		try (ResultSet users = statement.executeQuery("select count(*) from ADM_SecurityUser where userName = '" + userName + "'")) {
			users.next();
			return users.getInt(1);
		}
	}

	/**
	 * Returns the statements of an update DDL that name {@code ADM_Audit}'s {@code taskRun} column, in lower case.
	 */
	private static List<String> taskRunDDL(List<String> updates) {
		List<String> result = new ArrayList<>();
		for (String update : updates) {
			String lower = update.toLowerCase(Locale.ROOT);
			if (lower.contains("adm_audit") && lower.contains("taskrun")) {
				result.add(lower);
			}
		}
		return result;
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

		List<String> audits = values("select operation, actedBy, actionName, conversationId, taskRun from ADM_Audit " +
										"where auditBizId = '" + contact.getBizId() + "' order by millis, operation");
		assertEquals(List.of("I", ACTED_BY, "null", "null", "null",
								"U", ACTED_BY, "null", "null", "null",
								"D", ACTED_BY, "null", "null", "null"),
						sortedByOperation(audits));
	}

	@Test
	void aSaveByAUserActingForThemselvesLeavesTheFourNull() throws Exception {
		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));

		List<String> audits = values("select operation, actedBy, actionName, conversationId, taskRun, userName from ADM_Audit " +
										"where auditBizId = '" + contact.getBizId() + "'");

		assertEquals(List.of("I", "null", "null", "null", "null", CORE.getPersistence().getUser().getName()), audits);
	}

	@Test
	void anArchivedLineWrittenBeforeTheColumnsReadsBackWithTheFourNull() throws Exception {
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
		String oldLine = line.replaceAll(",?\"(actedBy|actionName|conversationId|taskRun)\":(null|\"\")", "");
		audit.setActedBy(ACTED_BY);
		audit.setTaskRun(TASK_RUN);
		String newLine = JSON.marshall(customer, audit);

		Audit old = (Audit) ArchiveRetriever.unmarshallLine(oldLine);
		Audit current = (Audit) ArchiveRetriever.unmarshallLine(newLine);

		assertAll(() -> assertTrue(line.contains("\"actedBy\""), line),
					() -> assertTrue(line.contains("\"taskRun\""), line),
					() -> assertFalse(oldLine.contains("actedBy") || oldLine.contains("actionName") || oldLine.contains("conversationId") ||
										oldLine.contains("taskRun"), oldLine),
					() -> assertEquals("admin", old.getUserName()),
					() -> assertEquals("Acme", old.getAuditBizKey()),
					() -> assertNull(old.getActedBy()),
					() -> assertNull(old.getActionName()),
					() -> assertNull(old.getConversationId()),
					() -> assertNull(old.getTaskRun()),
					() -> assertEquals(ACTED_BY, current.getActedBy()),
					() -> assertEquals(TASK_RUN, current.getTaskRun()));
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
	 * Orders the audits' values (five a row) insert, update, then delete, as the millis of fast saves can tie.
	 */
	private static List<String> sortedByOperation(List<String> values) {
		List<String> result = new ArrayList<>(values.size());
		for (String operation : List.of("I", "U", "D")) {
			for (int i = 0; i < values.size(); i += 5) {
				if (operation.equals(values.get(i))) {
					result.addAll(values.subList(i, i + 5));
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
