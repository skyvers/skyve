package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.claim;

import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.function.UnaryOperator;

import org.ehcache.Cache;
import org.hibernate.internal.util.SerializationHelper;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.impl.metadata.model.AbstractAttribute;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingConfirmation;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Document;

import modules.admin.User.UserExtension;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.EscapingFixture;
import modules.kitchensink.domain.ModelLookupFixture;
import modules.kitchensink.domain.ModelLookupRow;
import modules.test.AbstractSkyveTest;

/**
 * Tests the confirmations of the conversation tools through the agent service: an action, a save or a delete with a
 * confirmation text is refused {@value AgentRefusal#CONFIRMATION_REQUIRED} until the agent confirms it; a confirmed
 * delete is held for the person ({@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED}) with its text and title, and runs
 * only through {@link org.skyve.agent.AgentService#confirm}, once, for the agent that asked, before it expires, and
 * while the record is as it was when the person was asked.
 */
class AgentConfirmH2Test extends AbstractSkyveTest {
	private static final String AGENT_FIXTURE = AgentFixture.DOCUMENT_NAME;
	private static final String APPROVE = "Approve";
	private static final String EXPIRED = AgentRefusal.CONFIRMATION_EXPIRED;
	private static final String MODEL_LOOKUP_FIXTURE = ModelLookupFixture.DOCUMENT_NAME;
	private static final String ESCAPING_FIXTURE = EscapingFixture.DOCUMENT_NAME;
	/** The escaping fixture's Save's confirmation text, {@code Escaped <i>save confirm</i>}, as plain text. */
	private static final String SAVE_CONFIRM = "Escaped save confirm";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private UserExtension agentUser;
	private AgentConversationClient client;
	private AgentFixtureCategory fares;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixture's view, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		agentUser = agentUser(AGENT_USER, DEV);
		client = new AgentConversationClient(u, agentUser);
		fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true);
	}

	/**
	 * Restores access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * An action with a confirmation text does nothing until the agent confirms it, and is refused with the text and
	 * the action, as an agent then asks its user, or reads the text itself.
	 */
	@Test
	void anActionWithAConfirmationIsRefusedUntilConfirmed() {
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, claim(fares).getBizId()))));
		AgentAnswer unconfirmed = client.action(conversation, APPROVE);
		AgentAnswer refused = client.call(AgentToolNames.ACTION, args(conversation, AgentToolNames.NAME_KEY, APPROVE, AgentToolNames.CONFIRMED_KEY, Boolean.FALSE));
		Map<String, Object> notRun = ok(client.observe(conversation));
		Map<String, Object> approved = ok(client.call(AgentToolNames.ACTION, args(conversation, AgentToolNames.NAME_KEY, APPROVE, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE)));
		Map<String, Object> detail = assertRefused(unconfirmed, AgentRefusal.CONFIRMATION_REQUIRED);
		assertAll(() -> assertEquals(Map.of(AgentRefusal.ACTION_KEY, APPROVE, AgentRefusal.CONFIRM_KEY, "Approve this claim?"), detail),
					() -> assertTrue(Objects.requireNonNull(unconfirmed.message()).contains("Approve this claim?"), unconfirmed.message()),
					() -> assertNull(unconfirmed.confirmation(), "the agent confirms it, not the person"),
					() -> assertRefused(refused, AgentRefusal.CONFIRMATION_REQUIRED),
					() -> assertEquals(Boolean.FALSE, value(notRun, AgentFixture.approvedPropertyName)),
					() -> assertEquals(Boolean.TRUE, value(approved, AgentFixture.approvedPropertyName)));
	}

	/**
	 * A delete is refused until the agent confirms Delete's text; confirmed, it is held for the person, with the
	 * text, a title naming the record and an id, and nothing is deleted; with the person's confirmation it deletes.
	 */
	@Test
	void aDeleteIsConfirmedByTheAgentThenThePerson() {
		AgentFixture saved = claim(fares);
		String bizId = saved.getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
		AgentAnswer unconfirmed = client.call(AgentToolNames.DELETE, args(conversation));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.DELETE, arguments);
		AgentFixture notDeleted = AgentFixtures.retrieve(u, bizId);
		Map<String, Object> carriesOn = ok(client.observe(conversation));
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), "the person is asked");
		Map<String, Object> deleted = ok(client.confirm(confirmation.id(), arguments));
		AgentFixture gone = AgentFixtures.retrieve(u, bizId);
		assertAll(() -> assertEquals(Map.of(AgentRefusal.ACTION_KEY, ConversationEngine.DELETE_ACTION,
											AgentRefusal.CONFIRM_KEY, "Do you want to delete this Agent Fixture?"),
										assertRefused(unconfirmed, AgentRefusal.CONFIRMATION_REQUIRED)),
					() -> assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED),
					() -> assertEquals("Do you want to delete this Agent Fixture?", confirmation.message()),
					() -> assertEquals("Agent Fixture: " + saved.getBizKey(), confirmation.title()),
					() -> assertFalse(confirmation.id().isBlank()),
					() -> assertNotNull(notDeleted, "held, not deleted"),
					() -> assertEquals(conversation, c(carriesOn), "the conversation carries on"),
					() -> assertEquals(Boolean.TRUE, deleted.get(AgentToolNames.DELETED_KEY)),
					() -> assertNull(gone, "deleted once the person confirmed"));
	}

	/**
	 * The person is asked to delete the record as it is stored, not as the agent changed it without saving: the title
	 * names the saved record, and the stored record is deleted.
	 */
	@Test
	void aHeldDeleteIsTitledByTheStoredRecord() {
		String conversation = c(ok(client.open(open(MODEL_LOOKUP_FIXTURE))));
		conversation = client.setOk(conversation, ModelLookupFixture.namePropertyName, "Invoice 1001");
		conversation = c(ok(client.call(AgentToolNames.SAVE, args(conversation))));
		conversation = client.setOk(conversation, ModelLookupFixture.namePropertyName, "scratch draft");
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentConfirmation confirmation = held(arguments);
		Map<String, Object> deleted = ok(client.confirm(confirmation.id(), arguments));
		assertAll(() -> assertEquals("Model Lookup Fixture: Invoice 1001", confirmation.title()),
					() -> assertEquals(Boolean.TRUE, deleted.get(AgentToolNames.DELETED_KEY)));
	}

	/**
	 * A held delete's title leaves out a bizKey that reads what an agent may not see: with the fixture's name, which
	 * its bizKey reads, secret, the person is asked about the document's singular alias alone.
	 */
	@Test
	void aHeldDeleteIsNotTitledByASecretBizKey() {
		String bizId = modelLookupFixture("Invoice 3003").getBizId();
		Document document = c.getModule(KITCHEN_SINK).getDocument(c, MODEL_LOOKUP_FIXTURE);
		AbstractAttribute name = (AbstractAttribute) Objects.requireNonNull(document.getAttribute(ModelLookupFixture.namePropertyName));
		Sensitivity sensitivity = name.getSensitivity();
		name.setSensitivity(Sensitivity.secret);
		AgentConfirmation confirmation;
		try {
			String conversation = c(ok(client.open(open(KITCHEN_SINK, MODEL_LOOKUP_FIXTURE, bizId))));
			confirmation = held(args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		}
		finally {
			name.setSensitivity(sensitivity);
		}
		assertEquals("Model Lookup Fixture", confirmation.title());
	}

	/**
	 * A held delete keeps the conversation as it was before the delete was asked for, though asking read the stored
	 * record afresh: the record's rows, never loaded in the conversation, still load when the agent carries on, changes
	 * the record and saves it.
	 */
	@Test
	void aHeldDeleteLeavesTheConversationUsable() {
		String bizId = modelLookupFixture("Invoice 2002").getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, MODEL_LOOKUP_FIXTURE, bizId))));
		held(args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		String renamed = client.setOk(conversation, ModelLookupFixture.namePropertyName, "Invoice 2003");
		AgentAnswer saved = client.call(AgentToolNames.SAVE, args(renamed));
		assertEquals("Invoice 2003", value(ok(saved), ModelLookupFixture.namePropertyName));
	}

	/**
	 * A Save whose view gives it a confirmation text is listed with the text, and is refused until the agent confirms
	 * it, as the browser asks before it saves; confirmed, it goes on to save, and the fixture, which is not persistent,
	 * answers that it cannot be saved.
	 */
	@Test
	void aSaveWithAConfirmationIsRefusedUntilConfirmed() {
		Map<String, Object> opened = ok(client.open(open(ESCAPING_FIXTURE)));
		String conversation = c(opened);
		AgentAnswer unconfirmed = client.call(AgentToolNames.SAVE, args(conversation));
		AgentAnswer confirmed = client.call(AgentToolNames.SAVE, args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		Map<String, Object> detail = assertRefused(unconfirmed, AgentRefusal.CONFIRMATION_REQUIRED);
		assertAll(() -> assertEquals(Map.of(AgentRefusal.ACTION_KEY, ConversationEngine.SAVE_ACTION, AgentRefusal.CONFIRM_KEY, SAVE_CONFIRM), detail),
					() -> assertEquals(SAVE_CONFIRM, Objects.requireNonNull(AgentConversationClient.action(opened, ConversationEngine.SAVE_ACTION)).get(AgentRefusal.CONFIRM_KEY)),
					() -> assertRefused(confirmed, AgentRefusal.UNSUPPORTED));
	}

	/**
	 * A view whose Delete has no confirmation text of its own asks the question the browser asks, naming the document.
	 */
	@Test
	void aDeleteWithNoTextOfItsOwnAsksTheBrowsersQuestion() {
		String conversation = c(ok(client.open(open("ActionsFixture"))));
		conversation = c(ok(client.call(AgentToolNames.SAVE, args(conversation))));
		AgentAnswer unconfirmed = client.call(AgentToolNames.DELETE, args(conversation));
		assertEquals(Map.of(AgentRefusal.ACTION_KEY, ConversationEngine.DELETE_ACTION,
							AgentRefusal.CONFIRM_KEY, "Do you want to delete this Actions Fixture?"),
						assertRefused(unconfirmed, AgentRefusal.CONFIRMATION_REQUIRED));
	}

	/**
	 * A confirmation is used up by the delete it confirms, whatever the delete answers: once the delete failed, as
	 * someone else changed the record, the same confirmation is refused, and the record is kept.
	 */
	@Test
	void aConfirmationIsUsedOnce() {
		String bizId = claim(fares).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		String confirmationId = held(arguments).id();
		AgentFixtures.elsewhere(u, bizId, false);
		AgentAnswer failed = client.confirm(confirmationId, arguments);
		AgentAnswer again = client.confirm(confirmationId, arguments);
		assertAll(() -> assertRefused(failed, AgentRefusal.INVALID),
					() -> assertRefused(again, EXPIRED),
					() -> assertNotNull(AgentFixtures.retrieve(u, bizId), "kept"));
	}

	/**
	 * A confirmation is the agent's that asked for it: another agent, even of the same user, cannot use it, and the
	 * agent that asked still can.
	 */
	@Test
	void aConfirmationIsBoundToItsAgent() {
		AgentConversationClient sameUser = new AgentConversationClient(u, agentUser);
		String bizId = claim(fares).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		String confirmationId = held(arguments).id();
		AgentAnswer other = sameUser.confirm(confirmationId, arguments);
		AgentFixture kept = AgentFixtures.retrieve(u, bizId);
		AgentAnswer own = client.confirm(confirmationId, arguments);
		assertAll(() -> assertRefused(other, EXPIRED),
					() -> assertNotNull(kept, "not deleted by the other agent"),
					() -> assertEquals(Boolean.TRUE, ok(own).get(AgentToolNames.DELETED_KEY)));
	}

	/**
	 * A confirmation is for the record it was asked for: kept for another bizId, it is refused, and nothing is deleted.
	 */
	@Test
	void aConfirmationIsBoundToItsRecord() {
		String bizId = claim(fares).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		String confirmationId = held(arguments).id();
		String otherBizId = UUID.randomUUID().toString();
		rewrite(conversation, pending -> new PendingConfirmation(pending.id(),
																	pending.tool(),
																	pending.digest(),
																	pending.operations(),
																	otherBizId,
																	pending.bizLock(),
																	pending.expires(),
																	pending.message(),
																	pending.title(),
																	pending.replay()));
		AgentAnswer other = client.confirm(confirmationId, arguments);
		assertAll(() -> assertRefused(other, EXPIRED),
					() -> assertNotNull(AgentFixtures.retrieve(u, bizId), "kept"));
	}

	/**
	 * A confirmation expires {@value PolicyGate.CONFIRMATION_MILLIS} milliseconds after it was asked for.
	 */
	@Test
	void aConfirmationExpires() {
		String bizId = claim(fares).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentConfirmation confirmation = held(arguments);
		PendingConfirmation pending = expire(conversation);
		AgentAnswer expired = client.confirm(confirmation.id(), arguments);
		assertAll(() -> assertTrue(Math.abs(pending.expires() - PolicyGate.CONFIRMATION_MILLIS - System.currentTimeMillis()) < 60_000L,
									"asked for a few moments ago"),
					() -> assertRefused(expired, EXPIRED),
					() -> assertNotNull(AgentFixtures.retrieve(u, bizId), "kept"));
	}

	/**
	 * A confirmation names its delete: another id is refused and leaves the held delete to be confirmed; a
	 * confirmation is for a delete only; and once the record changed in the conversation, as by a save, the
	 * confirmation no longer holds.
	 */
	@Test
	void aConfirmationMustMatchItsDelete() {
		String bizId = claim(fares).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		String confirmationId = held(arguments).id();
		AgentAnswer wrong = client.confirm(confirmationId.replace('-', '0'), arguments);
		AgentAnswer save = confirm(confirmationId, AgentToolNames.SAVE, args(conversation));
		String changed = client.setOk(conversation, AgentFixture.referencePropertyName, "R-2");
		String saved = c(ok(client.call(AgentToolNames.SAVE, args(changed))));
		AgentAnswer stale = client.confirm(confirmationId, args(saved, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		assertAll(() -> assertRefused(wrong, EXPIRED),
					() -> assertRefused(save, EXPIRED),
					() -> assertRefused(stale, EXPIRED),
					() -> assertNotNull(AgentFixtures.retrieve(u, bizId), "kept"));
	}

	/**
	 * A confirmation for a conversation that has ended has expired with it.
	 */
	@Test
	void aConfirmationOfAnEndedConversationHasExpired() {
		String bizId = claim(fares).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		String confirmationId = held(arguments).id();
		Map<String, Object> cancelled = ok(client.call(AgentToolNames.CANCEL, args(conversation)));
		AgentAnswer ended = client.confirm(confirmationId, arguments);
		assertAll(() -> assertEquals(Boolean.TRUE, cancelled.get(AgentToolNames.CANCELLED_KEY)),
					() -> assertRefused(ended, EXPIRED),
					() -> assertNotNull(AgentFixtures.retrieve(u, bizId), "kept"));
	}

	// harness

	/** Saves and commits a model lookup fixture with a name and a row, for a conversation's own persistence to read. */
	private static ModelLookupFixture modelLookupFixture(String name) {
		ModelLookupFixture result = ModelLookupFixture.newInstance();
		result.setName(name);
		result.addRowsElement(ModelLookupRow.newInstance());
		return AgentFixtures.commit(result);
	}

	/** Asks for a confirmed delete, which is held for the person, and returns the confirmation. */
	private AgentConfirmation held(Map<String, Object> arguments) {
		AgentAnswer held = client.call(AgentToolNames.DELETE, arguments);
		assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED);
		return Objects.requireNonNull(held.confirmation(), "the person is asked");
	}

	/** Confirms a tool other than delete. */
	private AgentAnswer confirm(String confirmationId, String tool, Map<String, Object> arguments) {
		AgentPrincipal principal = client.principal();
		AbstractPersistence thread = AbstractPersistence.get();
		thread.setUser(principal.user());
		try {
			return EXT.getAgentService().confirm(principal, confirmationId, tool, arguments);
		}
		finally {
			thread.setUser(u);
		}
	}

	/**
	 * Makes a conversation's pending confirmation expired, in the agent conversation cache, as if its time had passed.
	 *
	 * @return the pending confirmation as it was
	 */
	private static PendingConfirmation expire(String conversation) {
		return rewrite(conversation, pending -> new PendingConfirmation(pending.id(),
																		pending.tool(),
																		pending.digest(),
																		pending.operations(),
																		pending.bizId(),
																		pending.bizLock(),
																		System.currentTimeMillis() - 1L,
																		pending.message(),
																		pending.title(),
																		pending.replay()));
	}

	/**
	 * Changes a conversation's pending confirmation in the agent conversation cache.
	 *
	 * @return the pending confirmation as it was
	 */
	private static PendingConfirmation rewrite(String conversation, UnaryOperator<PendingConfirmation> change) {
		Cache<String, byte[]> cache = EXT.getCaching().getEHCache(Objects.requireNonNull(UtilImpl.AGENT_CONVERSATION_CACHE).getName(),
																	String.class,
																	byte[].class);
		String key = AgentConversationClient.key(conversation);
		AgentWebContext context = (AgentWebContext) SerializationHelper.deserialize(cache.get(key));
		PendingConfirmation result = Objects.requireNonNull(context.getPendingConfirmation());
		context.setPendingConfirmation(change.apply(result));
		cache.put(key, SerializationHelper.serialize(context));
		return result;
	}
}
