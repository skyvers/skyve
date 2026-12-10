package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.metadata.user.UserImpl;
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
 * detail, in the order they were written, and only the customer's; a leg that wrote none fails loudly; a detail that
 * is not the interceptor's JSON fails loudly; and only a customer with the audit interceptor can be compared.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AuditReaderTest extends AbstractH2Test {
	/** The H2 test database, as {@code InternalBaseH2Test} configures it. */
	private static final String URL = "jdbc:h2:mem:test";
	/** Who acted for the user in the agent's save. */
	private static final String ACTED_BY = "agent token parity (3f9c1a2b)";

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
	 * The rows of an insert and an agent's update after the watermark are read in order, each with its columns and
	 * its detail parsed into bindings; the watermark is then the update's time, after which there is nothing.
	 *
	 * @throws Exception if the save fails
	 */
	@Test
	void theRowsAfterTheWatermarkAreReadWithTheirColumnsAndDetail() throws Exception {
		AuditReader reader = reader();
		long before = reader.watermark();
		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));
		UserImpl user = (UserImpl) CORE.getPersistence().getUser();
		user.setActedBy(ACTED_BY);
		try {
			contact.setName("Changed by an agent");
			contact = save(contact);
		}
		finally {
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
					() -> assertEquals("Changed by an agent", saved.get(Contact.namePropertyName)),
					() -> assertEquals(bizId, saved.get("bizId")),
					() -> assertTrue(insert.millis() <= update.millis()),
					() -> assertEquals(update.millis(), after),
					() -> assertEquals(List.of(), reader.since(after)));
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
