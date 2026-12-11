package modules.admin;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

import java.util.ArrayList;
import java.util.List;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Audit;
import modules.admin.domain.Contact;
import util.AbstractH2Test;

/**
 * Tests that {@link RDBMSAuditInterceptor} records the persistence's audit context
 * ({@link AbstractPersistence#setAuditContext(String, String, String)}): an insert, an update and a delete made while
 * it is set record its action name and conversation id, and a save once it is cleared records neither; and that a save
 * made under {@code new SuperUser(user)}, as a bizlet that elevates does, keeps who acted for the user and the context.
 * Also that the audit list ({@code admin.qAudits}) shows who acted.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AuditActionContextH2Test extends AbstractH2Test {
	private static final String ACTED_BY = "agent token Claude Desktop (3f9c1a2b)";
	private static final String ACTION_NAME = "Approve";

	private AbstractPersistence persistence;
	private User user;

	@BeforeEach
	void rememberTheUser() {
		persistence = AbstractPersistence.get();
		user = persistence.getUser();
	}

	@AfterEach
	void clearTheContextAndActAgain() {
		persistence.setAuditContext(null, null, null);
		persistence.setUser(user);
		((UserImpl) user).setActedBy(null);
	}

	@Test
	void anInsertUpdateAndDeleteWithTheContextSetRecordItAndASaveWithoutItRecordsNeither() throws Exception {
		String conversationId = UUID.randomUUID().toString();
		persistence.setAuditContext(ACTION_NAME, conversationId, null);
		String actionName = persistence.getAuditActionName();
		String conversation = persistence.getAuditConversationId();

		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));
		contact.setName("Changed in a conversation");
		contact = save(contact);
		Document document = contact.getDocumentMetaData();
		persistence.delete(contact);
		new RDBMSAuditInterceptor().afterDelete(document, contact);

		persistence.setAuditContext(null, null, null);
		String clearedActionName = persistence.getAuditActionName();
		String clearedConversation = persistence.getAuditConversationId();
		Contact other = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));

		List<String> audits = values("select operation, actionName, conversationId from ADM_Audit " +
										"where auditBizId = '" + contact.getBizId() + "' order by operation");
		List<String> otherAudits = values("select operation, actionName, conversationId from ADM_Audit " +
											"where auditBizId = '" + other.getBizId() + "'");
		assertAll(() -> assertEquals(ACTION_NAME, actionName),
					() -> assertEquals(conversationId, conversation),
					() -> assertEquals(List.of("D", ACTION_NAME, conversationId,
												"I", ACTION_NAME, conversationId,
												"U", ACTION_NAME, conversationId),
										audits),
					() -> assertNull(clearedActionName),
					() -> assertNull(clearedConversation),
					() -> assertEquals(List.of("I", "null", "null"), otherAudits));
	}

	@Test
	void aSaveUnderANewSuperUserKeepsWhoActedAndTheContext() throws Exception {
		((UserImpl) user).setActedBy(ACTED_BY);
		String conversationId = UUID.randomUUID().toString();
		persistence.setAuditContext(ACTION_NAME, conversationId, null);
		persistence.setUser(new SuperUser(user));

		Contact contact = save(new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT));

		List<String> audits = values("select userName, actedBy, actionName, conversationId from ADM_Audit " +
										"where auditBizId = '" + contact.getBizId() + "'");
		assertEquals(List.of(user.getName(), ACTED_BY, ACTION_NAME, conversationId), audits);
	}

	@Test
	@SuppressWarnings("static-method") // tests are instance methods
	void theAuditListShowsWhoActed() {
		MetaDataQueryDefinition audits = CORE.getCustomer().getModule(AdminDocument.AUDIT.moduleName()).getMetaDataQuery("qAudits");
		assertNotNull(audits);
		List<MetaDataQueryColumn> actedBy = audits.getColumns().stream()
												.filter(c -> Audit.actedByPropertyName.equals(c.getBinding()))
												.toList();
		assertAll(() -> assertEquals(1, actedBy.size()),
					() -> assertFalse(actedBy.get(0).isHidden(), "actedBy is hidden in qAudits"));
	}

	/**
	 * Saves a bean as an audited customer would: through the audit interceptor around the save.
	 */
	private Contact save(Contact contact) throws Exception {
		RDBMSAuditInterceptor interceptor = new RDBMSAuditInterceptor();
		Document document = contact.getDocumentMetaData();
		interceptor.beforeSave(document, contact);
		Contact result = persistence.save(contact);
		interceptor.afterSave(document, result);
		return result;
	}

	/**
	 * Returns every value of every row of a query, as text.
	 */
	private List<String> values(String sql) {
		List<String> result = new ArrayList<>();
		for (Object[] row : persistence.newSQL(sql).tupleResults()) {
			for (Object value : row) {
				result.add(String.valueOf(value));
			}
		}
		return result;
	}
}
