package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.annotation.Nonnull;
import modules.admin.RDBMSAuditInterceptor;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;
import util.AbstractH2Test;

/**
 * Tests the parity audit reader against the H2 test database through its own JDBC connection, as it reads the
 * deployed server's: the rows the audit interceptor writes after a watermark are read with every column and the parsed
 * detail, in the order they were written (those of one millisecond included), and only the customer's; a leg that wrote none fails loudly; a detail that
 * is not the interceptor's JSON fails loudly; and only a customer with the audit interceptor can be compared.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AuditReaderTest extends AbstractH2Test {
	/** The H2 test database, as {@code InternalBaseH2Test} configures it. */
	private static final String URL = "jdbc:h2:mem:test";
	/** Who acted for the user in the agent's save. */
	private static final String ACTED_BY = "agent token parity (3f9c1a2b)";
	/** The agent task run of the agent's save: the run's id, then its outermost task's key. */
	private static final String TASK_RUN = "0193a3c5-0000-7000-8000-000000000002 kitchensink.FileClaim";

	/**
	 * Returns a reader of the test customer's rows.
	 *
	 * @return the reader; never {@code null}
	 */
	private static @Nonnull AuditReader reader() {
		return new AuditReader(URL, "user", "password", CUSTOMER);
	}

	/**
	 * Saves a contact as an audited customer would, through the audit interceptor around the save.
	 *
	 * @param contact the contact; never {@code null}
	 * @return the saved contact; never {@code null}
	 * @throws Exception if the interceptor or the save fails
	 */
	private static @Nonnull Contact save(@Nonnull Contact contact) throws Exception {
		RDBMSAuditInterceptor interceptor = new RDBMSAuditInterceptor();
		Document document = contact.getDocumentMetaData();
		interceptor.beforeSave(document, contact);
		Contact result = CORE.getPersistence().save(contact);
		interceptor.afterSave(document, result);
		return result;
	}

	/**
	 * Commits what the test wrote, so that the reader's own connection sees it, and begins again.
	 */
	private static void commit() {
		Persistence persistence = CORE.getPersistence();
		persistence.commit(false);
		persistence.begin();
	}

	/**
	 * The rows of an insert and an agent's update after the watermark are read in order, each with its columns (the
	 * update's task run included) and its detail parsed into bindings; the watermark is then the update's time, after
	 * which there is nothing.
	 *
	 * @throws Exception if the save fails
	 */
	@Test
	void theRowsAfterTheWatermarkAreReadWithTheirColumnsAndDetail() throws Exception {
		AuditReader reader = reader();
		long before = reader.watermark();
		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));
		AbstractPersistence persistence = AbstractPersistence.get();
		UserImpl user = (UserImpl) persistence.getUser();
		user.setActedBy(ACTED_BY);
		persistence.setAuditContext(null, null, TASK_RUN);
		try {
			contact.setName("Changed by an agent");
			contact = save(contact);
		}
		finally {
			persistence.setAuditContext(null, null, null);
			user.setActedBy(null);
		}
		commit();

		List<AuditRow> rows = reader.written(before, "browser");
		AuditRow insert = rows.get(0);
		AuditRow update = rows.get(rows.size() - 1);
		Map<String, Object> saved = update.detail().get("");
		String bizId = contact.getBizId();
		long after = reader.watermark();
		assertAll(() -> assertEquals(2, rows.size(), rows.toString()),
					() -> assertEquals("I", insert.operation()),
					() -> assertEquals("U", update.operation()),
					() -> assertEquals(bizId, update.auditBizId()),
					() -> assertEquals(Contact.MODULE_NAME, update.moduleName()),
					() -> assertEquals(Contact.DOCUMENT_NAME, update.documentName()),
					() -> assertEquals(USER, update.userName()),
					() -> assertNull(insert.actedBy()),
					() -> assertEquals(ACTED_BY, update.actedBy()),
					() -> assertNull(insert.taskRun()),
					() -> assertEquals(TASK_RUN, update.taskRun()),
					() -> assertEquals("Changed by an agent", saved.get(Contact.namePropertyName)),
					() -> assertEquals(bizId, saved.get("bizId")),
					() -> assertTrue(insert.millis() <= update.millis()),
					() -> assertEquals(update.millis(), after),
					() -> assertEquals(List.of(), reader.since(after)));
	}

	/**
	 * The rows of one millisecond are read in the order they were written, which an order by bizId would reverse here:
	 * a contact's insert and update and then another contact's insert, given one {@code millis} and bizIds that sort
	 * backwards. The order the reader gives any other database (an insert before an update before a delete, then
	 * bizId) keeps the one contact's rows in order, read here through H2 from the same rows.
	 *
	 * @throws Exception if a save fails
	 */
	@Test
	void theRowsOfOneMillisecondAreReadInTheOrderTheyWereWritten() throws Exception {
		AuditReader reader = reader();
		long before = reader.watermark();
		Contact first = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));
		first.setName("Changed in the same millisecond");
		first = save(first);
		Contact second = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));
		String firstId = first.getBizId();
		String secondId = second.getBizId();
		long millis = before + 1;
		sameMillisecond(firstId, "I", "zzzzzzzz-0000-0000-0000-000000000000", millis);
		sameMillisecond(firstId, "U", "mmmmmmmm-0000-0000-0000-000000000000", millis);
		sameMillisecond(secondId, "I", "aaaaaaaa-0000-0000-0000-000000000000", millis);
		commit();

		List<String> written = new ArrayList<>();
		for (AuditRow row : reader.since(before)) {
			written.add(row.auditBizId() + ' ' + row.operation());
		}
		assertAll(() -> assertEquals(List.of(firstId + " I", firstId + " U", secondId + " I"), written),
					() -> assertEquals(List.of(secondId + " I", firstId + " I", firstId + " U"),
										read(AuditReader.since("PostgreSQL"), before)));
	}

	/**
	 * Gives the audit row of a record's operation a bizId and a time.
	 *
	 * @param auditBizId the audited record's bizId; never {@code null}
	 * @param operation the row's operation code; never {@code null}
	 * @param bizId the row's new bizId; never {@code null}
	 * @param millis the row's new time
	 */
	private static void sameMillisecond(@Nonnull String auditBizId, @Nonnull String operation, @Nonnull String bizId, long millis) {
		int updated = CORE.getPersistence().newSQL("update ADM_Audit set bizId = :bizId, millis = :millis where auditBizId = :auditBizId and operation = :operation")
								.putParameter("bizId", bizId, false)
								.putParameter("millis", Long.valueOf(millis))
								.putParameter("auditBizId", auditBizId, false)
								.putParameter("operation", operation, false)
								.execute();
		assertEquals(1, updated);
	}

	/**
	 * Reads the test customer's audit rows after a time through a statement of the reader's, as its own connection
	 * would.
	 *
	 * @param sql the statement, whose parameters are the customer and the time; never {@code null}
	 * @param watermark the time
	 * @return each row's audited bizId and operation code, in the statement's order; never {@code null}
	 * @throws SQLException if the database cannot be read
	 */
	private static @Nonnull List<String> read(@Nonnull String sql, long watermark) throws SQLException {
		List<String> result = new ArrayList<>();
		try (Connection connection = DriverManager.getConnection(URL, "user", "password"); PreparedStatement statement = connection.prepareStatement(sql)) {
			statement.setString(1, CUSTOMER);
			statement.setLong(2, watermark);
			try (ResultSet rows = statement.executeQuery()) {
				while (rows.next()) {
					result.add(rows.getString(6) + ' ' + rows.getString(3));
				}
			}
		}
		return result;
	}

	/**
	 * A leg that wrote no audit row fails, naming the leg and the customer, rather than comparing nothing.
	 */
	@Test
	void aLegThatWroteNothingFails() {
		AuditReader reader = reader();
		long watermark = reader.watermark();

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> reader.written(watermark, "engine"));
		String message = e.getMessage();
		assertTrue(message.startsWith("The engine leg wrote no audit rows for customer " + CUSTOMER), message);
	}

	/**
	 * A row whose detail is not the interceptor's JSON object of bindings fails the read, quoting the detail.
	 *
	 * @throws Exception if the save fails
	 */
	@Test
	void aDetailThatIsNotTheInterceptorsFails() throws Exception {
		AuditReader reader = reader();
		long watermark = reader.watermark();
		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));
		CORE.getPersistence().newSQL("update ADM_Audit set auditDetail = :detail where auditBizId = :bizId")
				.putParameter("detail", "{\"\": \"not an object\"}", false)
				.putParameter("bizId", contact.getBizId(), false)
				.execute();
		commit();

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> reader.since(watermark));
		String message = e.getMessage();
		assertAll(() -> assertTrue(message.contains("binding  is not an object"), message),
					() -> assertTrue(message.contains("not an object\"}"), message),
					() -> assertThrows(IllegalStateException.class, () -> AuditReader.detail("not JSON")),
					() -> assertThrows(IllegalStateException.class, () -> AuditReader.detail(null)));
	}

	/**
	 * Only a customer with the audit interceptor can be compared: demo has it, bizhub has not.
	 */
	@Test
	void onlyACustomerWithTheAuditInterceptorCanBeCompared() {
		Customer bizhub = Objects.requireNonNull(CORE.getRepository().getCustomer(CUSTOMER));
		Customer demo = Objects.requireNonNull(CORE.getRepository().getCustomer("demo"));
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> AuditReader.requireAuditInterceptor(bizhub));
		String message = e.getMessage();
		assertAll(() -> assertTrue(message.startsWith("Customer bizhub has no modules.admin.RDBMSAuditInterceptor"), message),
					() -> assertDoesNotThrow(() -> AuditReader.requireAuditInterceptor(demo)));
	}
}
