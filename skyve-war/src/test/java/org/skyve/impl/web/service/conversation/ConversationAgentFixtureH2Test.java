package org.skyve.impl.web.service.conversation;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTimeout;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.conversation.ConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.conversation.ConversationClient.actions;
import static org.skyve.impl.web.service.conversation.ConversationClient.assertRefused;
import static org.skyve.impl.web.service.conversation.ConversationClient.bizId;
import static org.skyve.impl.web.service.conversation.ConversationClient.body;
import static org.skyve.impl.web.service.conversation.ConversationClient.c;
import static org.skyve.impl.web.service.conversation.ConversationClient.field;
import static org.skyve.impl.web.service.conversation.ConversationClient.ok;
import static org.skyve.impl.web.service.conversation.ConversationClient.op;
import static org.skyve.impl.web.service.conversation.ConversationClient.open;
import static org.skyve.impl.web.service.conversation.ConversationClient.value;

import java.math.BigDecimal;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.DocumentPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.servlet.http.HttpServletResponse;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.UserRole;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent fixture's edit view end to end through the real {@link ConversationServlet}, as an agent would
 * with no browser: the tax rerender, the lookup filtered by kind, the server change handler and the Approve action,
 * save, reopen and delete; and each refusal the view calls for, the permissions of a user who may only read or no
 * longer may access the fixture, and deleting a record someone else changed or deleted.
 */
class ConversationAgentFixtureH2Test extends AbstractSkyveTest {
	private static final String AGENT_FIXTURE = AgentFixture.DOCUMENT_NAME;
	private static final String TRAVEL = "Travel";
	private static final String OBSERVE = "observe";
	private static final String ACTION = "action";
	private static final String NAME = "name";
	private static final String SECURITY = "security";
	private static final String TYPE_MISMATCH = "typeMismatch";
	private static final String MARK_REVIEWED = "MarkReviewed";
	private static final String GONE_MESSAGE = "No results were retrieved. Please contact your system administrator.";

	private boolean originalEngine;
	private boolean originalAccessControl;
	private ConversationClient client;

	/**
	 * Switches the engine on, and access control off as the test user has no menus to grant access to the fixture's
	 * view, and signs the test user in.
	 */
	@BeforeEach
	void engineSession() {
		originalEngine = UtilImpl.CONVERSATION_ENGINE;
		UtilImpl.CONVERSATION_ENGINE = true;
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		client = new ConversationClient(u);
	}

	@AfterEach
	void restore() {
		UtilImpl.CONVERSATION_ENGINE = originalEngine;
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void aClaimIsFilledInApprovedSavedReopenedAndDeleted() throws Exception {
		String fares = saveCategory("Fares", AgentFixtureCategory.Kind.travel, "0.10000", true, true).getBizId();
		String conversation = client.conversation(AGENT_FIXTURE);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares);
		Map<String, Object> taxed = ok(client.set(conversation, AgentFixture.amountPropertyName, new BigDecimal("22.00")));
		conversation = client.setOk(c(taxed), AgentFixture.referencePropertyName, "R-1");
		conversation = client.setOk(conversation, AgentFixture.showNotesPropertyName, Boolean.TRUE);
		conversation = client.setOk(conversation, AgentFixture.notesPropertyName, "Taxi to the airport");
		conversation = client.setOk(conversation, AgentFixture.lockedPropertyName, Boolean.TRUE);
		Map<String, Object> observed = ok(client.post(op(conversation, OBSERVE)));
		Map<String, Object> approved = ok(client.post(op(conversation, ACTION, NAME, "Approve")));
		Map<String, Object> saved = ok(client.post(op(c(approved), "save")));
		String bizId = bizId(saved);
		Map<String, Object> reopened = ok(client.post(open(KITCHEN_SINK, AGENT_FIXTURE, bizId)));
		String reopenedC = c(reopened);
		Map<String, Object> deleted = ok(client.post(op(reopenedC, "delete")));
		MockHttpServletResponse ended = client.post(op(reopenedC, OBSERVE));
		MockHttpServletResponse gone = client.post(open(KITCHEN_SINK, AGENT_FIXTURE, bizId));
		assertAll(() -> assertEquals(new BigDecimal("20.00"), value(taxed, AgentFixture.amountExTaxPropertyName)),
					() -> assertEquals(new BigDecimal("2.00"), value(taxed, AgentFixture.amountTaxPropertyName)),
					() -> assertEquals("qAgentFixtureCategories", field(taxed, AgentFixture.categoryPropertyName).get("lookup")),
					() -> assertEquals("Agent Fixture", observed.get("title")),
					() -> assertTrue(actions(observed).contains("Approve"), observed.toString()),
					() -> assertEquals(Boolean.TRUE, value(approved, AgentFixture.approvedPropertyName)),
					() -> assertEquals(Boolean.FALSE, observed.get("persisted")),
					() -> assertEquals(Boolean.TRUE, saved.get("persisted")),
					() -> assertEquals(TRAVEL, value(reopened, AgentFixture.kindPropertyName)),
					() -> assertEquals(fares, value(reopened, AgentFixture.categoryPropertyName)),
					() -> assertEquals(new BigDecimal("22.00"), value(reopened, AgentFixture.amountPropertyName)),
					() -> assertEquals(new BigDecimal("20.00"), value(reopened, AgentFixture.amountExTaxPropertyName)),
					() -> assertEquals(new BigDecimal("2.00"), value(reopened, AgentFixture.amountTaxPropertyName)),
					() -> assertEquals("R-1", value(reopened, AgentFixture.referencePropertyName)),
					() -> assertEquals("Taxi to the airport", value(reopened, AgentFixture.notesPropertyName)),
					() -> assertEquals(Boolean.TRUE, value(reopened, AgentFixture.lockedPropertyName)),
					() -> assertEquals(Boolean.TRUE, value(reopened, AgentFixture.approvedPropertyName)),
					() -> assertEquals(Boolean.TRUE, deleted.get("deleted")),
					() -> assertRefused(ended, HttpServletResponse.SC_CONFLICT, "conversationEnded"),
					() -> assertEquals(List.of(GONE_MESSAGE), assertRefused(gone, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, "invalid").get("messages")));
	}

	@Test
	void aCategoryThatIsNotTaxableHasNoTax() throws Exception {
		AgentFixtureCategory gifts = saveCategory("Gifts", AgentFixtureCategory.Kind.office, "0.10000", false, true);
		String conversation = client.conversation(AGENT_FIXTURE);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, "Office");
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, gifts.getBizId());
		Map<String, Object> taxed = ok(client.set(conversation, AgentFixture.amountPropertyName, "22.00"));
		assertAll(() -> assertEquals(new BigDecimal("22.00"), value(taxed, AgentFixture.amountExTaxPropertyName)),
					() -> assertEquals(new BigDecimal("0.00"), value(taxed, AgentFixture.amountTaxPropertyName)));
	}

	@Test
	void theReferenceIsRefusedOnceLocked() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> unlocked = ok(client.set(conversation, AgentFixture.referencePropertyName, "R-1"));
		conversation = client.setOk(c(unlocked), AgentFixture.lockedPropertyName, Boolean.TRUE);
		MockHttpServletResponse refused = client.set(conversation, AgentFixture.referencePropertyName, "R-2");
		Map<String, Object> got = ok(client.get(conversation, AgentFixture.referencePropertyName));
		assertAll(() -> assertRefused(refused, HttpServletResponse.SC_FORBIDDEN, "disabled"),
					() -> assertEquals("R-1", got.get("value"), "a disabled field can be read, and was not set"),
					() -> assertEquals(Boolean.TRUE, field(got, AgentFixture.referencePropertyName).get("disabled")),
					() -> assertEquals(Boolean.FALSE, field(unlocked, AgentFixture.referencePropertyName).get("disabled")));
	}

	@Test
	void theNotesAreRefusedWhileHidden() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		MockHttpServletResponse set = client.set(conversation, AgentFixture.notesPropertyName, "typed");
		MockHttpServletResponse get = client.get(conversation, AgentFixture.notesPropertyName);
		Map<String, Object> hidden = ok(client.post(op(conversation, OBSERVE)));
		conversation = client.setOk(conversation, AgentFixture.showNotesPropertyName, Boolean.TRUE);
		Map<String, Object> shown = ok(client.set(conversation, AgentFixture.notesPropertyName, "typed"));
		assertAll(() -> assertRefused(set, HttpServletResponse.SC_FORBIDDEN, "invisible"),
					() -> assertRefused(get, HttpServletResponse.SC_FORBIDDEN, "invisible"),
					() -> assertNull(field(hidden, AgentFixture.notesPropertyName), "a hidden field is not observed"),
					() -> assertEquals("typed", value(shown, AgentFixture.notesPropertyName)));
	}

	@Test
	void theInternalCodeIsNotOnTheView() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		MockHttpServletResponse set = client.set(conversation, AgentFixture.internalCodePropertyName, "X");
		MockHttpServletResponse get = client.get(conversation, AgentFixture.internalCodePropertyName);
		Map<String, Object> observed = ok(client.post(op(conversation, OBSERVE)));
		assertAll(() -> assertRefused(set, HttpServletResponse.SC_FORBIDDEN, "notOnView"),
					() -> assertRefused(get, HttpServletResponse.SC_FORBIDDEN, "notOnView"),
					() -> assertNull(field(observed, AgentFixture.internalCodePropertyName)));
	}

	@Test
	void approveIsRefusedUntilThereIsAnAmountAndACategory() throws Exception {
		AgentFixtureCategory fares = saveCategory("Fares", AgentFixtureCategory.Kind.travel, "0.10000", true, true);
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> empty = ok(client.post(op(conversation, OBSERVE)));
		MockHttpServletResponse refused = client.post(op(conversation, ACTION, NAME, "Approve"));
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares.getBizId());
		Map<String, Object> approvable = ok(client.set(conversation, AgentFixture.amountPropertyName, Long.valueOf(10)));
		Map<String, Object> approved = ok(client.post(op(c(approvable), ACTION, NAME, "Approve")));
		assertAll(() -> assertFalse(actions(empty).contains("Approve"), empty.toString()),
					() -> assertRefused(refused, HttpServletResponse.SC_FORBIDDEN, "actionNotOffered"),
					() -> assertTrue(actions(approvable).contains("Approve"), approvable.toString()),
					() -> assertEquals(Boolean.TRUE, value(approved, AgentFixture.approvedPropertyName)));
	}

	@Test
	void theCategoryLookupRefusesInactiveCategoriesAndCategoriesOfTheOtherKind() throws Exception {
		String fares = saveCategory("Fares", AgentFixtureCategory.Kind.travel, "0.10000", true, true).getBizId();
		AgentFixtureCategory retired = saveCategory("Retired", AgentFixtureCategory.Kind.travel, "0.10000", true, false);
		AgentFixtureCategory pens = saveCategory("Pens", AgentFixtureCategory.Kind.office, "0.10000", true, true);
		String conversation = client.conversation(AGENT_FIXTURE);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		MockHttpServletResponse inactive = client.set(conversation, AgentFixture.categoryPropertyName, retired.getBizId());
		MockHttpServletResponse otherKind = client.set(conversation, AgentFixture.categoryPropertyName, pens.getBizId());
		Map<String, Object> refused = ok(client.post(op(conversation, OBSERVE)));
		Map<String, Object> picked = ok(client.set(conversation, AgentFixture.categoryPropertyName, fares));
		assertAll(() -> assertRefused(inactive, HttpServletResponse.SC_FORBIDDEN, "notOffered"),
					() -> assertRefused(otherKind, HttpServletResponse.SC_FORBIDDEN, "notOffered"),
					() -> assertNull(value(refused, AgentFixture.categoryPropertyName), "refused before assigning"),
					() -> assertEquals(fares, value(picked, AgentFixture.categoryPropertyName)));
	}

	@Test
	void priorityIsRefusedForItsClientOnlyHandler() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		MockHttpServletResponse refused = client.set(conversation, AgentFixture.priorityPropertyName, Boolean.TRUE);
		Map<String, Object> got = ok(client.get(conversation, AgentFixture.priorityPropertyName));
		assertAll(() -> assertRefused(refused, HttpServletResponse.SC_FORBIDDEN, "clientOnlyHandler"),
					() -> assertTrue(body(refused).contains("SetDisabledEventAction"), body(refused)),
					() -> assertNull(got.get("value"), "refused before assigning"));
	}

	@Test
	void flaggingRunsMarkReviewed() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> flagged = ok(client.set(conversation, AgentFixture.flaggedPropertyName, Boolean.TRUE));
		Map<String, Object> unflagged = ok(client.set(c(flagged), AgentFixture.flaggedPropertyName, Boolean.FALSE));
		assertAll(() -> assertEquals(Long.valueOf(1), value(flagged, AgentFixture.reviewedCountPropertyName)),
					() -> assertEquals(Long.valueOf(2), value(unflagged, AgentFixture.reviewedCountPropertyName)));
	}

	@Test
	void valuesOfTheWrongTypeAreRefused() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		Map<String, Object> before = ok(client.post(op(conversation, OBSERVE)));
		MockHttpServletResponse amount = client.set(conversation, AgentFixture.amountPropertyName, "22,00");
		MockHttpServletResponse rounded = client.set(conversation, AgentFixture.amountPropertyName, new BigDecimal("1.005"));
		MockHttpServletResponse kind = client.set(conversation, AgentFixture.kindPropertyName, "travel");
		MockHttpServletResponse locked = client.set(conversation, AgentFixture.lockedPropertyName, "true");
		MockHttpServletResponse reference = client.set(conversation, AgentFixture.referencePropertyName, Long.valueOf(5));
		Map<String, Object> after = ok(client.post(op(conversation, OBSERVE)));
		assertAll(() -> assertRefused(amount, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, TYPE_MISMATCH),
					() -> assertRefused(rounded, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, TYPE_MISMATCH),
					() -> assertRefused(kind, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, TYPE_MISMATCH),
					() -> assertRefused(locked, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, TYPE_MISMATCH),
					() -> assertRefused(reference, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, TYPE_MISMATCH),
					() -> assertEquals(before.get("fields"), after.get("fields"), "the refusals changed nothing"));
	}

	/**
	 * A number with a huge exponent is refused before it is expanded, so the request returns promptly.
	 */
	@Test
	void aHugeAmountIsRefusedPromptly() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		String body = client.json(op(conversation, "set", "binding", AgentFixture.amountPropertyName, "value", "VALUE"))
							.replace("\"VALUE\"", "1e10000000");
		MockHttpServletResponse refused = assertTimeout(Duration.ofSeconds(1), () -> client.postText(body));
		assertRefused(refused, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, TYPE_MISMATCH);
	}

	/**
	 * Mark Reviewed is not on the toolbar or a button: only flagging fires it, so it cannot be run, or offered, as an
	 * action.
	 */
	@Test
	void markReviewedRunsOnlyWhenFlaggingFiresIt() throws Exception {
		String conversation = client.conversation(AGENT_FIXTURE);
		MockHttpServletResponse direct = client.post(op(conversation, ACTION, NAME, MARK_REVIEWED));
		Map<String, Object> observed = ok(client.post(op(conversation, OBSERVE)));
		assertAll(() -> assertRefused(direct, HttpServletResponse.SC_FORBIDDEN, "actionNotOffered"),
					() -> assertEquals(Long.valueOf(0), value(observed, AgentFixture.reviewedCountPropertyName), "not run"),
					() -> assertFalse(actions(observed).contains(MARK_REVIEWED), observed.toString()));
	}

	/**
	 * Access is checked on every operation, not only when the conversation is opened.
	 */
	@Test
	void aUserWhoNoLongerHasAccessCannotCarryOn() throws Exception {
		// made first: saving a user on the thread's persistence once the engine has used it fails its unique check
		User withoutAccess = engineUser(null);
		String conversation = client.conversation(AGENT_FIXTURE);
		client.signIn(withoutAccess);
		assertAll(() -> assertRefused(client.post(op(conversation, OBSERVE)), HttpServletResponse.SC_FORBIDDEN, SECURITY),
					() -> assertRefused(client.set(conversation, AgentFixture.referencePropertyName, "R-1"), HttpServletResponse.SC_FORBIDDEN, SECURITY));
	}

	/**
	 * With access control on, as in production, a user whose role's menu reaches the fixture's edit view can open it,
	 * and a user with every permission on the fixture but no menu item for it cannot.
	 */
	@Test
	void accessControlLetsOnlyAUserWhoseMenuReachesTheViewOpenIt() {
		// made first: saving a user on the thread's persistence once the engine has used it fails its unique check
		User throughMenu = engineUserWithRole("dev");
		User withoutMenu = engineUser(DocumentPermission.CRUDD);
		UtilImpl.ACCESS_CONTROL = true;
		client.signIn(throughMenu);
		MockHttpServletResponse allowed = client.post(open(AGENT_FIXTURE));
		client.signIn(withoutMenu);
		MockHttpServletResponse refused = client.post(open(AGENT_FIXTURE));
		assertAll(() -> assertEquals("Agent Fixture", ok(allowed).get("title")),
					() -> assertRefused(refused, HttpServletResponse.SC_FORBIDDEN, SECURITY));
	}

	@Test
	void aUserWhoCannotAccessTheDocumentCannotOpenIt() throws Exception {
		client.signIn(engineUser(null));
		assertRefused(client.post(open(AGENT_FIXTURE)), HttpServletResponse.SC_FORBIDDEN, SECURITY);
	}

	@Test
	void aUserWhoMayOnlyReadCannotCreateUpdateDeleteOrApprove() throws Exception {
		AgentFixtureCategory fares = saveCategory("Fares", AgentFixtureCategory.Kind.travel, "0.10000", true, true);
		AgentFixture claim = saveClaim(fares);
		client.signIn(engineUser(DocumentPermission._R__C));
		String conversation = client.conversation(AGENT_FIXTURE);
		MockHttpServletResponse create = client.post(op(conversation, "save"));
		String existing = c(ok(client.post(open(KITCHEN_SINK, AGENT_FIXTURE, claim.getBizId()))));
		MockHttpServletResponse update = client.post(op(existing, "save"));
		MockHttpServletResponse delete = client.post(op(existing, "delete"));
		MockHttpServletResponse approve = client.post(op(existing, ACTION, NAME, "Approve"));
		assertAll(() -> assertRefused(create, HttpServletResponse.SC_FORBIDDEN, SECURITY),
					() -> assertRefused(update, HttpServletResponse.SC_FORBIDDEN, SECURITY),
					() -> assertRefused(delete, HttpServletResponse.SC_FORBIDDEN, SECURITY),
					() -> assertRefused(approve, HttpServletResponse.SC_FORBIDDEN, SECURITY));
	}

	@Test
	void aDeleteIsRefusedOnceSomeoneElseDeletedOrChangedTheRecord() throws Exception {
		AgentFixtureCategory fares = saveCategory("Fares", AgentFixtureCategory.Kind.travel, "0.10000", true, true);
		String deletedElsewhere = saveClaim(fares).getBizId();
		String changedElsewhere = saveClaim(fares).getBizId();
		String deletedC = c(ok(client.post(open(KITCHEN_SINK, AGENT_FIXTURE, deletedElsewhere))));
		String changedC = c(ok(client.post(open(KITCHEN_SINK, AGENT_FIXTURE, changedElsewhere))));
		elsewhere(deletedElsewhere, true);
		elsewhere(changedElsewhere, false);
		Map<String, Object> deleted = assertRefused(client.post(op(deletedC, "delete")), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, "invalid");
		Map<String, Object> changed = assertRefused(client.post(op(changedC, "delete")), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, "invalid");
		List<?> changedMessages = (List<?>) changed.get("messages");
		String changedBy = u.getName();
		AgentFixture kept = retrieve(changedElsewhere);
		assertAll(() -> assertEquals(List.of("Failed to delete this information as it was already deleted by someone else after you looked at it."),
										deleted.get("messages")),
					() -> assertEquals(1, changedMessages.size(), changed.toString()),
					() -> assertTrue(String.valueOf(changedMessages.get(0)).contains(changedBy), "names who changed it: " + changed),
					() -> assertNotNull(kept, "the record changed elsewhere is still there"),
					() -> assertEquals("Changed elsewhere", (kept == null) ? null : kept.getReference()));
	}

	// harness

	private AgentFixtureCategory saveCategory(String name,
												AgentFixtureCategory.Kind kind,
												String taxRate,
												boolean taxable,
												boolean active) {
		AgentFixtureCategory result = AgentFixtureCategory.newInstance();
		result.setName(name);
		result.setKind(kind);
		result.setTaxRate(new Decimal5(taxRate));
		result.setTaxable(Boolean.valueOf(taxable));
		result.setActive(Boolean.valueOf(active));
		return p.save(result);
	}

	/** Saves an approvable claim as the test user. */
	private AgentFixture saveClaim(AgentFixtureCategory category) {
		AgentFixture result = AgentFixture.newInstance();
		result.setKind(AgentFixture.Kind.travel);
		result.setCategory(category);
		result.setAmount(new Decimal2("22.00"));
		return p.save(result);
	}

	/** Deletes, or changes, a claim in a transaction of its own, as another user's request would. */
	private void elsewhere(String bizId, boolean delete) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(u);
		persistence.begin();
		AgentFixture claim = Objects.requireNonNull(persistence.retrieve(KITCHEN_SINK, AGENT_FIXTURE, bizId));
		if (delete) {
			persistence.delete(claim);
		}
		else {
			claim.setReference("Changed elsewhere");
			persistence.save(claim);
		}
		persistence.commit(true);
		AbstractPersistence.get().setUser(u);
	}

	/** Retrieves a claim in a transaction of its own, as another user's request would. */
	private AgentFixture retrieve(String bizId) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(u);
		persistence.begin();
		persistence.evictAllCached();
		AgentFixture result = persistence.retrieve(KITCHEN_SINK, AGENT_FIXTURE, bizId);
		persistence.commit(true);
		AbstractPersistence.get().setUser(u);
		return result;
	}

	/**
	 * A user with the conversation engine role and a kitchen sink role, whose menu gives the user's accesses.
	 */
	private static User engineUserWithRole(String kitchenSinkRoleName) {
		UserImpl result = savedEngineUser();
		Module kitchenSink = result.getCustomer().getModule(KITCHEN_SINK);
		result.addRole((RoleImpl) Objects.requireNonNull(kitchenSink.getRole(kitchenSinkRoleName)));
		Objects.requireNonNull(ProvidedRepositoryFactory.get()).resetMenus(result);
		return result;
	}

	/**
	 * A user with the conversation engine role and, if a permission is given, that permission on the agent fixture
	 * and no action privileges or menu.
	 */
	private static User engineUser(DocumentPermission permission) {
		UserImpl result = savedEngineUser();
		if (permission != null) {
			DocumentPrivilege privilege = new DocumentPrivilege();
			privilege.setName(AGENT_FIXTURE);
			privilege.setPermission(permission);
			RoleImpl readOnly = new RoleImpl();
			readOnly.setName("AgentFixtureReader");
			readOnly.setOwningModule(result.getCustomer().getModule(KITCHEN_SINK));
			readOnly.getPrivileges().add(privilege);
			result.addRole(readOnly);
		}
		return result;
	}

	/** Saves a user with the conversation engine role only. */
	private static UserImpl savedEngineUser() {
		AbstractPersistence persistence = AbstractPersistence.get();
		modules.admin.User.UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName("agent." + System.nanoTime());
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(ConversationServlet.ROLE_MODULE_NAME + '.' + ConversationServlet.ROLE_NAME);
		user.addRolesElement(role);
		user = persistence.save(user);
		return (UserImpl) Objects.requireNonNull(user.toMetaDataUser());
	}
}
