package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTimeout;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.action;
import static org.skyve.impl.web.service.agent.AgentConversationClient.actions;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.field;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.claim;

import java.lang.reflect.Field;
import java.math.BigDecimal;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.customer.InterceptorMetaDataImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.persistence.SQL;

import modules.admin.RDBMSAuditInterceptor;
import modules.admin.User.UserExtension;
import modules.admin.domain.DataGroup;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent fixture's edit view end to end through the agent service's conversation tools, as an agent would
 * with a {@code write} token: the tax rerender, the lookup filtered by kind, the server change handler and the
 * Approve action, save, reopen and a confirmed delete; what an observation tells (labels, help, groups, actions with
 * their confirmation text); each refusal the view calls for; the permissions of a user who may only read or no
 * longer may access the fixture, or whose data group the record is not in; deleting a record someone else changed or
 * deleted; and the audit of an agent's writes, with the task run of the call's principal.
 */
class AgentConversationAgentFixtureH2Test extends AbstractSkyveTest {
	private static final String AGENT_FIXTURE = AgentFixture.DOCUMENT_NAME;
	private static final String TRAVEL = "Travel";
	private static final String APPROVE = "Approve";
	private static final String SECURITY = AgentRefusal.SECURITY;
	private static final String TYPE_MISMATCH = AgentRefusal.TYPE_MISMATCH;
	private static final String MARK_REVIEWED = "MarkReviewed";
	/** An agent task run: the run's id, then its outermost task's key. */
	private static final String TASK_RUN = "0193a3c5-0000-7000-8000-000000000002 kitchensink.FileClaim";
	/** The reference a call of no task run saves. */
	private static final String PLAIN = "R-PLAIN";
	/** The agent grid fixture's categories list grid that continues the conversation. */
	private static final String LISTED = "qAgentFixtureCategories#3";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixture's view, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores access control and the customer's agent roles, and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A claim is filled in, its tax worked out by rerenders, approved once confirmed, saved, reopened by bizId and deleted
	 * with the person's confirmation, as a user would in the browser; once deleted, it is not found.
	 */
	@Test
	@SuppressWarnings("java:S5961") // one claim's whole life, each step checked
	void aClaimIsFilledInApprovedSavedReopenedAndDeleted() {
		String fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = client.conversation(AGENT_FIXTURE);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares);
		Map<String, Object> taxed = ok(client.set(conversation, AgentFixture.amountPropertyName, new BigDecimal("22.00")));
		conversation = client.setOk(c(taxed), AgentFixture.referencePropertyName, "R-1");
		conversation = client.setOk(conversation, AgentFixture.showNotesPropertyName, Boolean.TRUE);
		conversation = client.setOk(conversation, AgentFixture.notesPropertyName, "Taxi to the airport");
		conversation = client.setOk(conversation, AgentFixture.lockedPropertyName, Boolean.TRUE);
		Map<String, Object> observed = ok(client.observe(conversation));
		Map<String, Object> approved = ok(approve(conversation));
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(c(approved))));
		String bizId = bizId(saved);
		Map<String, Object> reopened = ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId)));
		String reopenedC = c(reopened);
		Map<String, Object> deleted = ok(confirmedDelete(reopenedC));
		AgentAnswer ended = client.observe(reopenedC);
		AgentAnswer gone = client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId));
		Map<String, Object> category = field(taxed, AgentFixture.categoryPropertyName);
		assertAll(() -> assertEquals(new Decimal2("20.00"), value(taxed, AgentFixture.amountExTaxPropertyName)),
					() -> assertEquals(new Decimal2("2.00"), value(taxed, AgentFixture.amountTaxPropertyName)),
					() -> assertEquals("qAgentFixtureCategories", category.get("lookup")),
					() -> assertEquals("Fares", category.get(AgentToolNames.DESCRIPTION_KEY)),
					() -> assertEquals("Agent Fixture", observed.get(AgentToolNames.TITLE_KEY)),
					() -> assertTrue(actions(observed).contains(APPROVE), observed.toString()),
					() -> assertEquals(Boolean.TRUE, value(approved, AgentFixture.approvedPropertyName)),
					() -> assertEquals(Boolean.FALSE, observed.get("persisted")),
					() -> assertEquals(Boolean.TRUE, saved.get("persisted")),
					() -> assertEquals(TRAVEL, value(reopened, AgentFixture.kindPropertyName)),
					() -> assertEquals(fares, value(reopened, AgentFixture.categoryPropertyName)),
					() -> assertEquals(new Decimal2("22.00"), value(reopened, AgentFixture.amountPropertyName)),
					() -> assertEquals(new Decimal2("20.00"), value(reopened, AgentFixture.amountExTaxPropertyName)),
					() -> assertEquals(new Decimal2("2.00"), value(reopened, AgentFixture.amountTaxPropertyName)),
					() -> assertEquals("R-1", value(reopened, AgentFixture.referencePropertyName)),
					() -> assertEquals("Taxi to the airport", value(reopened, AgentFixture.notesPropertyName)),
					() -> assertEquals(Boolean.TRUE, value(reopened, AgentFixture.lockedPropertyName)),
					() -> assertEquals(Boolean.TRUE, value(reopened, AgentFixture.approvedPropertyName)),
					() -> assertEquals(Boolean.TRUE, deleted.get(AgentToolNames.DELETED_KEY)),
					() -> assertRefused(ended, AgentRefusal.CONVERSATION_ENDED),
					() -> assertRefused(gone, AgentRefusal.NOT_FOUND),
					() -> assertEquals("There is no " + AGENT_FIXTURE + ' ' + bizId + " in module " + KITCHEN_SINK, gone.message()));
	}

	/**
	 * An observation gives each field the label and help the browser shows, falling back to the attribute's display
	 * name and description, and the titles of the bordered forms it is in; and each action its label and, for one that
	 * asks to be confirmed, the confirmation's text, Delete's being Skyve's default.
	 */
	@Test
	void anObservationTellsLabelsHelpGroupsAndConfirmations() {
		AgentFixtureCategory fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		String conversation = client.conversation(AGENT_FIXTURE);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares.getBizId());
		conversation = client.setOk(conversation, AgentFixture.amountPropertyName, Long.valueOf(10));
		Map<String, Object> approvable = ok(client.observe(conversation));
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(conversation)));
		Map<String, Object> amount = field(approvable, AgentFixture.amountPropertyName);
		Map<String, Object> reference = field(approvable, AgentFixture.referencePropertyName);
		Map<String, Object> priority = field(approvable, AgentFixture.priorityPropertyName);
		Map<String, Object> approve = action(approvable, APPROVE);
		Map<String, Object> delete = action(saved, ConversationEngine.DELETE_ACTION);
		assertAll(() -> assertEquals("Amount", amount.get("label")),
					() -> assertEquals("Enter the amount including tax: the tax is worked out when you leave the field.", amount.get("help")),
					() -> assertEquals(List.of("Agent Fixture"), amount.get("group")),
					() -> assertEquals("Claim Reference", reference.get("label"), "the item's own label"),
					() -> assertEquals(List.of("Notes and Priority"), priority.get("group")),
					() -> assertEquals(APPROVE, approve.get("label")),
					() -> assertEquals("Approve this claim?", approve.get(AgentRefusal.CONFIRM_KEY)),
					() -> assertFalse(action(approvable, ConversationEngine.SAVE_ACTION).containsKey(AgentRefusal.CONFIRM_KEY), "save asks nothing"),
					() -> assertNotNull(delete, saved.toString()),
					() -> assertEquals("Do you want to delete this Agent Fixture?", delete.get(AgentRefusal.CONFIRM_KEY)));
	}

	/**
	 * A category that is not taxable leaves the whole amount ex tax.
	 */
	@Test
	void aCategoryThatIsNotTaxableHasNoTax() {
		AgentFixtureCategory gifts = category("Gifts", AgentFixtureCategory.Kind.office, false, true);
		String conversation = client.conversation(AGENT_FIXTURE);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, "Office");
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, gifts.getBizId());
		Map<String, Object> taxed = ok(client.set(conversation, AgentFixture.amountPropertyName, "22.00"));
		assertAll(() -> assertEquals(new Decimal2("22.00"), value(taxed, AgentFixture.amountExTaxPropertyName)),
					() -> assertEquals(new Decimal2("0.00"), value(taxed, AgentFixture.amountTaxPropertyName)));
	}

	/**
	 * The reference is refused {@code disabled} once the claim is locked, though it can still be read.
	 */
	@Test
	void theReferenceIsRefusedOnceLocked() {
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> unlocked = ok(client.set(conversation, AgentFixture.referencePropertyName, "R-1"));
		conversation = client.setOk(c(unlocked), AgentFixture.lockedPropertyName, Boolean.TRUE);
		AgentAnswer refused = client.set(conversation, AgentFixture.referencePropertyName, "R-2");
		Map<String, Object> got = ok(client.get(conversation, AgentFixture.referencePropertyName));
		assertAll(() -> assertRefused(refused, "disabled"),
					() -> assertEquals("R-1", got.get(AgentToolNames.VALUE_KEY), "a disabled field can be read, and was not set"),
					() -> assertEquals(Boolean.TRUE, field(got, AgentFixture.referencePropertyName).get("disabled")),
					() -> assertEquals(Boolean.FALSE, field(unlocked, AgentFixture.referencePropertyName).get("disabled")));
	}

	/**
	 * The notes are refused {@code invisible} and left out of the observation while hidden, and can be set once shown.
	 */
	@Test
	void theNotesAreRefusedWhileHidden() {
		String conversation = client.conversation(AGENT_FIXTURE);
		AgentAnswer set = client.set(conversation, AgentFixture.notesPropertyName, "typed");
		AgentAnswer get = client.get(conversation, AgentFixture.notesPropertyName);
		Map<String, Object> hidden = ok(client.observe(conversation));
		conversation = client.setOk(conversation, AgentFixture.showNotesPropertyName, Boolean.TRUE);
		Map<String, Object> shown = ok(client.set(conversation, AgentFixture.notesPropertyName, "typed"));
		assertAll(() -> assertRefused(set, "invisible"),
					() -> assertRefused(get, "invisible"),
					() -> assertNull(field(hidden, AgentFixture.notesPropertyName), "a hidden field is not observed"),
					() -> assertEquals("typed", value(shown, AgentFixture.notesPropertyName)));
	}

	/**
	 * The internal code, on no view, is refused {@code notOnView} and never observed.
	 */
	@Test
	void theInternalCodeIsNotOnTheView() {
		String conversation = client.conversation(AGENT_FIXTURE);
		AgentAnswer set = client.set(conversation, AgentFixture.internalCodePropertyName, "X");
		AgentAnswer get = client.get(conversation, AgentFixture.internalCodePropertyName);
		Map<String, Object> observed = ok(client.observe(conversation));
		assertAll(() -> assertRefused(set, "notOnView"),
					() -> assertRefused(get, "notOnView"),
					() -> assertNull(field(observed, AgentFixture.internalCodePropertyName)));
	}

	/**
	 * Approve is not offered, and is refused, until the claim has an amount and a category.
	 */
	@Test
	void approveIsRefusedUntilThereIsAnAmountAndACategory() {
		AgentFixtureCategory fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> empty = ok(client.observe(conversation));
		AgentAnswer refused = approve(conversation);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares.getBizId());
		Map<String, Object> approvable = ok(client.set(conversation, AgentFixture.amountPropertyName, Long.valueOf(10)));
		Map<String, Object> approved = ok(approve(c(approvable)));
		assertAll(() -> assertFalse(actions(empty).contains(APPROVE), empty.toString()),
					() -> assertRefused(refused, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertTrue(actions(approvable).contains(APPROVE), approvable.toString()),
					() -> assertEquals(Boolean.TRUE, value(approved, AgentFixture.approvedPropertyName)));
	}

	/**
	 * The category lookup refuses an inactive category and one of the other kind, as its query and filter parameter do,
	 * before assigning, and takes one it offers.
	 */
	@Test
	void theCategoryLookupRefusesInactiveCategoriesAndCategoriesOfTheOtherKind() {
		String fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true).getBizId();
		AgentFixtureCategory retired = category("Retired", AgentFixtureCategory.Kind.travel, true, false);
		AgentFixtureCategory pens = category("Pens", AgentFixtureCategory.Kind.office, true, true);
		String conversation = client.conversation(AGENT_FIXTURE);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		AgentAnswer inactive = client.set(conversation, AgentFixture.categoryPropertyName, retired.getBizId());
		AgentAnswer otherKind = client.set(conversation, AgentFixture.categoryPropertyName, pens.getBizId());
		Map<String, Object> refused = ok(client.observe(conversation));
		Map<String, Object> picked = ok(client.set(conversation, AgentFixture.categoryPropertyName, fares));
		assertAll(() -> assertRefused(inactive, AgentRefusal.NOT_OFFERED),
					() -> assertRefused(otherKind, AgentRefusal.NOT_OFFERED),
					() -> assertNull(value(refused, AgentFixture.categoryPropertyName), "refused before assigning"),
					() -> assertEquals(fares, value(picked, AgentFixture.categoryPropertyName)));
	}

	/**
	 * Priority's change handler, SmartClient's client-only {@code setDisabled} of Priority Target by referenceLocked,
	 * runs as SmartClient runs it: by the condition as the view's last server answer had it. Locked's rerender is a
	 * server answer, which forgets what the handler did and takes the condition again.
	 */
	@Test
	void prioritySetsItsTargetByTheLastAnswer() {
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> enabled = ok(client.set(conversation, AgentFixture.priorityPropertyName, Boolean.TRUE));
		Map<String, Object> locked = ok(client.set(c(enabled), AgentFixture.lockedPropertyName, Boolean.TRUE));
		Map<String, Object> disabled = ok(client.set(c(locked), AgentFixture.priorityPropertyName, Boolean.FALSE));
		String target = AgentFixture.priorityTargetPropertyName;
		assertAll(() -> assertEquals(Boolean.TRUE, value(enabled, AgentFixture.priorityPropertyName)),
					() -> assertEquals(List.of(Map.of(AgentToolNames.BINDING_KEY, target, AgentToolNames.DISABLED_KEY, Boolean.FALSE)),
										enabled.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
					() -> assertEquals(Boolean.FALSE, field(enabled, target).get(AgentToolNames.DISABLED_KEY)),
					() -> assertFalse(locked.containsKey(AgentToolNames.CLIENT_OVERRIDES_KEY), "the rerender forgot it"),
					() -> assertEquals(List.of(Map.of(AgentToolNames.BINDING_KEY, target, AgentToolNames.DISABLED_KEY, Boolean.TRUE)),
										disabled.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
					() -> assertEquals(Boolean.TRUE, field(disabled, target).get(AgentToolNames.DISABLED_KEY)));
	}

	/**
	 * Each change of Flagged runs its server-side handler, Mark Reviewed.
	 */
	@Test
	void flaggingRunsMarkReviewed() {
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> flagged = ok(client.set(conversation, AgentFixture.flaggedPropertyName, Boolean.TRUE));
		Map<String, Object> unflagged = ok(client.set(c(flagged), AgentFixture.flaggedPropertyName, Boolean.FALSE));
		assertAll(() -> assertEquals(Integer.valueOf(1), value(flagged, AgentFixture.reviewedCountPropertyName)),
					() -> assertEquals(Integer.valueOf(2), value(unflagged, AgentFixture.reviewedCountPropertyName)));
	}

	/**
	 * Values of the wrong type, or at a decimal's wrong scale, are refused and change nothing.
	 */
	@Test
	void valuesOfTheWrongTypeAreRefused() {
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> before = ok(client.observe(conversation));
		AgentAnswer amount = client.set(conversation, AgentFixture.amountPropertyName, "22,00");
		AgentAnswer rounded = client.set(conversation, AgentFixture.amountPropertyName, new BigDecimal("1.005"));
		AgentAnswer kind = client.set(conversation, AgentFixture.kindPropertyName, "travel");
		AgentAnswer locked = client.set(conversation, AgentFixture.lockedPropertyName, "true");
		AgentAnswer reference = client.set(conversation, AgentFixture.referencePropertyName, Long.valueOf(5));
		Map<String, Object> after = ok(client.observe(conversation));
		assertAll(() -> assertRefused(amount, TYPE_MISMATCH),
					() -> assertRefused(rounded, TYPE_MISMATCH),
					() -> assertRefused(kind, TYPE_MISMATCH),
					() -> assertRefused(locked, TYPE_MISMATCH),
					() -> assertRefused(reference, TYPE_MISMATCH),
					() -> assertEquals(before.get(AgentConversationClient.FIELDS), after.get(AgentConversationClient.FIELDS), "the refusals changed nothing"));
	}

	/**
	 * A number with a huge exponent is refused before it is expanded, so the call returns promptly.
	 */
	@Test
	void aHugeAmountIsRefusedPromptly() {
		String conversation = client.conversation(AGENT_FIXTURE);
		AgentAnswer refused = assertTimeout(Duration.ofSeconds(1),
											() -> client.set(conversation, AgentFixture.amountPropertyName, new BigDecimal("1e10000000")));
		assertRefused(refused, TYPE_MISMATCH);
	}

	/**
	 * Mark Reviewed is not on the toolbar or a button: only flagging fires it, so it cannot be run, or offered, as an
	 * action.
	 */
	@Test
	void markReviewedRunsOnlyWhenFlaggingFiresIt() {
		String conversation = client.conversation(AGENT_FIXTURE);
		AgentAnswer direct = client.action(conversation, MARK_REVIEWED);
		Map<String, Object> observed = ok(client.observe(conversation));
		assertAll(() -> assertRefused(direct, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertEquals(Integer.valueOf(0), value(observed, AgentFixture.reviewedCountPropertyName), "not run"),
					() -> assertFalse(actions(observed).contains(MARK_REVIEWED), observed.toString()));
	}

	/**
	 * Access is checked on every call, not only when the conversation is opened: the same agent, once its user may no
	 * longer access the fixture, cannot carry on.
	 */
	@Test
	void aUserWhoNoLongerHasAccessCannotCarryOn() {
		AgentConversationClient withoutAccess = new AgentConversationClient(u, agentUser(AGENT_USER));
		String conversation = client.conversation(AGENT_FIXTURE);
		client.actAs(withoutAccess.principal().user());
		assertAll(() -> assertRefused(client.observe(conversation), SECURITY),
					() -> assertRefused(client.set(conversation, AgentFixture.referencePropertyName, "R-1"), SECURITY));
	}

	/**
	 * With access control on, as in production, a user whose role's menu reaches the fixture's edit view can open it,
	 * in any UX/UI, and a user with every permission on the fixture but no menu item for it cannot.
	 */
	@Test
	void accessControlLetsOnlyAUserWhoseMenuReachesTheViewOpenIt() {
		AgentConversationClient withoutMenu = permitted(DocumentPermission.CRUDD);
		UtilImpl.ACCESS_CONTROL = true;
		AgentAnswer allowed = client.open(open(AGENT_FIXTURE));
		AgentAnswer refused = withoutMenu.open(open(AGENT_FIXTURE));
		assertAll(() -> assertEquals("Agent Fixture", ok(allowed).get(AgentToolNames.TITLE_KEY)),
					() -> assertRefused(refused, SECURITY));
	}

	/**
	 * A user whose roles do not reach the document cannot open it.
	 */
	@Test
	void aUserWhoCannotAccessTheDocumentCannotOpenIt() {
		AgentConversationClient withoutAccess = new AgentConversationClient(u, agentUser(AGENT_USER));
		assertRefused(withoutAccess.open(open(AGENT_FIXTURE)), SECURITY);
	}

	/**
	 * A user who may only read cannot create, update, delete or approve, even confirmed.
	 */
	@Test
	void aUserWhoMayOnlyReadCannotCreateUpdateDeleteOrApprove() {
		AgentFixtureCategory fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		AgentFixture saved = claim(fares);
		AgentConversationClient reader = permitted(DocumentPermission._R__C);
		String conversation = c(ok(reader.open(open(AGENT_FIXTURE))));
		AgentAnswer create = reader.call(AgentToolNames.SAVE, args(conversation));
		String existing = c(ok(reader.open(open(KITCHEN_SINK, AGENT_FIXTURE, saved.getBizId()))));
		AgentAnswer update = reader.call(AgentToolNames.SAVE, args(existing));
		AgentAnswer delete = reader.call(AgentToolNames.DELETE, args(existing, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		AgentAnswer approve = reader.call(AgentToolNames.ACTION, args(existing, AgentToolNames.NAME_KEY, APPROVE, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		assertAll(() -> assertRefused(create, SECURITY),
					() -> assertRefused(update, SECURITY),
					() -> assertRefused(delete, SECURITY),
					() -> assertRefused(approve, SECURITY));
	}

	/**
	 * A delete is refused once someone else deleted or changed the record since it was opened, before the person is
	 * asked, as the stored record is read for the question.
	 */
	@Test
	void aDeleteIsRefusedOnceSomeoneElseDeletedOrChangedTheRecord() {
		AgentFixtureCategory fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		String deletedElsewhere = claim(fares).getBizId();
		String changedElsewhere = claim(fares).getBizId();
		String deletedC = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, deletedElsewhere))));
		String changedC = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, changedElsewhere))));
		AgentFixtures.elsewhere(u, deletedElsewhere, true);
		AgentFixtures.elsewhere(u, changedElsewhere, false);
		AgentAnswer deletedAnswer = client.call(AgentToolNames.DELETE, args(deletedC, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		AgentAnswer changedAnswer = client.call(AgentToolNames.DELETE, args(changedC, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		Map<String, Object> deleted = assertRefused(deletedAnswer, AgentRefusal.INVALID);
		Map<String, Object> changed = assertRefused(changedAnswer, AgentRefusal.INVALID);
		List<?> changedMessages = (List<?>) changed.get(AgentRefusal.MESSAGES_KEY);
		String changedBy = u.getName();
		AgentFixture kept = AgentFixtures.retrieve(u, changedElsewhere);
		assertAll(() -> assertEquals(List.of("Failed to delete this information as it was already deleted by someone else after you looked at it."),
										deleted.get(AgentRefusal.MESSAGES_KEY)),
					() -> assertEquals(1, changedMessages.size(), changed.toString()),
					() -> assertTrue(String.valueOf(changedMessages.get(0)).contains(changedBy), "names who changed it: " + changed),
					() -> assertNotNull(kept, "the record changed elsewhere is still there"),
					() -> assertEquals("Changed elsewhere", (kept == null) ? null : kept.getReference()));
	}

	/**
	 * Each write of an agent is audited as its user's, naming the agent's token as who acted and the conversation's
	 * key: a save as Save, an action that saves as its class, and a delete as Delete. The customer audits through
	 * {@link RDBMSAuditInterceptor}, as an application's customer does.
	 */
	@Test
	void anAgentsWritesAreAuditedWithItsTokenAndConversation() throws Exception {
		AgentFixtureCategory fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		String bizId = claim(fares).getBizId();
		CustomerImpl customer = (CustomerImpl) c;
		InterceptorMetaDataImpl interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RDBMSAuditInterceptor.class.getName());
		customer.putInterceptor(interceptor);
		String conversation;
		String dialogs;
		String dialogsBizId;
		try {
			conversation = c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId))));
			conversation = client.setOk(conversation, AgentFixture.referencePropertyName, "R-9");
			conversation = c(ok(client.call(AgentToolNames.SAVE, args(conversation))));
			ok(confirmedDelete(conversation));
			dialogs = client.conversation("DialogsFixture");
			dialogsBizId = bizId(ok(client.action(dialogs, "SaveThenAsk")));
		}
		finally {
			removeInterceptor(customer, interceptor);
		}
		AgentPrincipal principal = client.principal();
		String userName = principal.user().getName();
		String actedBy = principal.actedBy();
		String key = AgentConversationClient.key(conversation);
		String dialogsKey = AgentConversationClient.key(dialogs);
		assertAll(() -> assertEquals(List.of(List.of("U", userName, actedBy, ConversationEngine.SAVE_ACTION, key),
												List.of("D", userName, actedBy, ConversationEngine.DELETE_ACTION, key)),
										agentAudits(bizId)),
					() -> assertEquals(List.of(List.of("I", userName, actedBy, "SaveThenAsk", dialogsKey)), agentAudits(dialogsBizId)));
	}

	/**
	 * Every write of a call made with a principal of a task run records the run, whatever conversation of the agent
	 * made it: a save, an action that saves in another conversation, a new record and a save of a list grid's record
	 * opened in its conversation, and a delete held for the person and then confirmed. A call made with a principal of
	 * none records none, the next save on a conversation whose last call had one included: the run is taken from each
	 * call's own principal, never from an earlier call's.
	 */
	@Test
	void everyWriteOfACallOfATaskRunRecordsTheRunAndACallOfNoneRecordsNone() throws Exception {
		String bizId = claim(category("Fares", AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		String listedId = category("Listed " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		CustomerImpl customer = (CustomerImpl) c;
		InterceptorMetaDataImpl interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RDBMSAuditInterceptor.class.getName());
		customer.putInterceptor(interceptor);
		AgentPrincipal plain = client.principal();
		AgentPrincipal running = plain.withTaskRun(TASK_RUN);
		String dialogsBizId;
		String gridBizId;
		try {
			client.actAs(running);
			String conversation = client.setOk(c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId)))), AgentFixture.referencePropertyName, "R-RUN");
			conversation = c(ok(client.call(AgentToolNames.SAVE, args(conversation))));
			dialogsBizId = bizId(ok(client.action(client.conversation("DialogsFixture"), "SaveThenAsk")));
			Map<String, Object> grid = ok(client.call(AgentToolNames.SAVE,
														args(client.setOk(client.conversation(AgentGridFixture.DOCUMENT_NAME), AgentGridFixture.namePropertyName, "Run"))));
			gridBizId = bizId(grid);
			String listed = c(ok(client.call(AgentToolNames.ZOOM_IN,
												args(c(grid), AgentToolNames.BINDING_KEY, LISTED, AgentToolNames.ROW_KEY, listedId))));
			ok(client.call(AgentToolNames.SAVE, args(client.setOk(listed, AgentFixtureCategory.taxRatePropertyName, new BigDecimal("0.25")))));
			client.actAs(plain);
			conversation = c(ok(client.call(AgentToolNames.SAVE, args(client.setOk(conversation, AgentFixture.referencePropertyName, PLAIN)))));
			client.actAs(running);
			ok(confirmedDelete(conversation));
		}
		finally {
			client.actAs(plain);
			removeInterceptor(customer, interceptor);
		}
		// the delete's detail holds the record as the call of no task run saved it
		assertAll(() -> assertEquals(List.of("D Delete " + TASK_RUN + " true",
												"U Save " + TASK_RUN + " false",
												"U Save null true"),
										taskRuns(bizId)),
					() -> assertEquals(List.of("I SaveThenAsk " + TASK_RUN + " false"), taskRuns(dialogsBizId)),
					() -> assertEquals(List.of("I Save " + TASK_RUN + " false"), taskRuns(gridBizId)),
					() -> assertEquals(List.of("U Save " + TASK_RUN + " false"), taskRuns(listedId)));
	}

	/**
	 * A task run as long as the audit's column is recorded whole; one character longer is refused before the call
	 * runs, naming both lengths, and the call writes nothing.
	 */
	@Test
	void aTaskRunAsLongAsTheColumnIsRecordedWholeAndALongerOneIsRefused() throws Exception {
		String bizId = claim(category("Long", AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		String longest = TASK_RUN + " " + "x".repeat(254 - TASK_RUN.length() - 1);
		CustomerImpl customer = (CustomerImpl) c;
		InterceptorMetaDataImpl interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RDBMSAuditInterceptor.class.getName());
		customer.putInterceptor(interceptor);
		AgentPrincipal plain = client.principal();
		IllegalArgumentException refused;
		try {
			String conversation = client.setOk(c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId)))), AgentFixture.referencePropertyName, "R-LONG");
			client.actAs(plain.withTaskRun(longest));
			conversation = c(ok(client.call(AgentToolNames.SAVE, args(conversation))));
			String changed = client.setOk(conversation, AgentFixture.referencePropertyName, "R-TOO-LONG");
			client.actAs(plain.withTaskRun(longest + "x"));
			Map<String, Object> save = args(changed);
			refused = assertThrows(IllegalArgumentException.class, () -> client.call(AgentToolNames.SAVE, save));
		}
		finally {
			client.actAs(plain);
			removeInterceptor(customer, interceptor);
		}
		String message = refused.getMessage();
		assertAll(() -> assertEquals(254, longest.length()),
					() -> assertEquals(List.of("U Save " + longest + " false"), taskRuns(bizId)),
					() -> assertEquals("The task run is 255 characters; admin.Audit.taskRun holds 254", message));
	}

	/**
	 * OK is audited as a save, as the agent's audit names the operation: a claim changed and saved with OK has one
	 * update audited by the agent, named Save.
	 */
	@Test
	void anOkIsAuditedAsASave() throws Exception {
		String bizId = claim(category("Okayed", AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		CustomerImpl customer = (CustomerImpl) c;
		InterceptorMetaDataImpl interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RDBMSAuditInterceptor.class.getName());
		customer.putInterceptor(interceptor);
		String conversation;
		try {
			conversation = client.setOk(c(ok(client.open(open(KITCHEN_SINK, AGENT_FIXTURE, bizId)))), AgentFixture.referencePropertyName, "R-OK");
			ok(client.call(AgentToolNames.OK, args(conversation)));
		}
		finally {
			removeInterceptor(customer, interceptor);
		}
		AgentPrincipal principal = client.principal();
		assertEquals(List.of(List.of("U", principal.user().getName(), principal.actedBy(), ConversationEngine.SAVE_ACTION, AgentConversationClient.key(conversation))),
						agentAudits(bizId));
	}

	/**
	 * An agent sees only its user's data group, as its user does: a claim outside the group cannot be opened, and a
	 * claim in it can.
	 */
	@Test
	void anAgentCannotOpenARecordOutsideItsUsersDataGroup() {
		AgentFixtureCategory fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		DataGroup group = AgentFixtures.dataGroup("Agents " + System.nanoTime());
		UserExtension grouped = AgentFixtures.user("agent" + System.nanoTime(), AGENT_USER, DEV);
		grouped.setDataGroup(group);
		AgentConversationClient inGroup = new AgentConversationClient(u, AgentFixtures.commit(grouped));
		String outside = claim(fares).getBizId();
		AgentFixture inside = AgentFixture.newInstance();
		inside.setKind(AgentFixture.Kind.travel);
		inside.setCategory(fares);
		inside.setAmount(new Decimal2("22.00"));
		inside.setBizDataGroupId(group.getBizId());
		String insideBizId = AgentFixtures.commit(inside).getBizId();
		AgentAnswer refused = inGroup.open(open(KITCHEN_SINK, AGENT_FIXTURE, outside));
		AgentAnswer opened = inGroup.open(open(KITCHEN_SINK, AGENT_FIXTURE, insideBizId));
		assertAll(() -> assertRefused(refused, SECURITY),
					() -> assertEquals(insideBizId, bizId(ok(opened))));
	}

	// harness

	/**
	 * Takes an interceptor out of a customer again, which has no method to do so.
	 */
	@SuppressWarnings("java:S3011") // the customer's interceptors have no remover; tests must leave the customer as it was
	private static void removeInterceptor(CustomerImpl customer, InterceptorMetaDataImpl interceptor) throws Exception {
		Field interceptors = CustomerImpl.class.getDeclaredField("interceptors");
		interceptors.setAccessible(true);
		((Map<?, ?>) interceptors.get(customer)).remove(interceptor.getClassName());
		Field reversed = CustomerImpl.class.getDeclaredField("reversedInterceptors");
		reversed.setAccessible(true);
		((List<?>) reversed.get(customer)).remove(interceptor);
	}

	/**
	 * Returns the audits of a record written by an agent (with who acted), oldest first: each one's operation, user,
	 * who acted, action and conversation.
	 */
	private static List<List<String>> agentAudits(String bizId) {
		List<List<String>> result = new ArrayList<>();
		SQL sql = CORE.getPersistence().newSQL("select operation, userName, actedBy, actionName, conversationId from ADM_Audit " +
												"where auditBizId = :bizId and actedBy is not null order by millis");
		sql.putParameter("bizId", bizId, false);
		for (Object[] row : sql.tupleResults()) {
			List<String> values = new ArrayList<>(row.length);
			for (Object value : row) {
				values.add(String.valueOf(value));
			}
			result.add(values);
		}
		return result;
	}

	/**
	 * Returns the audits of a record written by an agent (with who acted), sorted, as the millis of fast saves can
	 * tie: each one's operation, action and task run, and whether its detail holds {@link #PLAIN}.
	 */
	private static List<String> taskRuns(String bizId) {
		List<String> result = new ArrayList<>();
		SQL sql = CORE.getPersistence().newSQL("select operation, actionName, taskRun, auditDetail from ADM_Audit " +
												"where auditBizId = :bizId and actedBy is not null");
		sql.putParameter("bizId", bizId, false);
		for (Object[] row : sql.tupleResults()) {
			result.add(row[0] + " " + row[1] + ' ' + row[2] + ' ' + String.valueOf(row[3]).contains(PLAIN));
		}
		Collections.sort(result);
		return result;
	}

	/** Runs Approve, confirmed, as an agent that read its confirmation text. */
	private AgentAnswer approve(String conversation) {
		return client.call(AgentToolNames.ACTION, args(conversation, AgentToolNames.NAME_KEY, APPROVE, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
	}

	/**
	 * Deletes a conversation's bean as an agent does: confirmed, which asks the person, then with the person's
	 * confirmation.
	 */
	private AgentAnswer confirmedDelete(String conversation) {
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer asked = client.call(AgentToolNames.DELETE, arguments);
		assertRefused(asked, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED);
		AgentConfirmation confirmation = Objects.requireNonNull(asked.confirmation(), "the person is asked");
		return client.confirm(confirmation.id(), arguments);
	}

	/**
	 * A client for an agent of a user who may use agents and has a permission on the agent fixture, with no action
	 * privileges or menu item for it.
	 */
	private AgentConversationClient permitted(DocumentPermission permission) {
		AgentConversationClient result = new AgentConversationClient(u, agentUser(AGENT_USER));
		AgentFixtures.permit(result.principal().user(), AGENT_FIXTURE, permission);
		return result;
	}
}
