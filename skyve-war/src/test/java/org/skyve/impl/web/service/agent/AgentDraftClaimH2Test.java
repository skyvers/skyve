package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskInputType;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;

import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.User.UserExtension;
import modules.admin.domain.StoredDefinition;
import modules.admin.domain.StoredDefinition.Sharing;
import modules.admin.domain.Task;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;

/**
 * Checklist item 1 of 3c and saving a draft: an agent makes a claim by hand on {@code kitchensink.AgentFixture}
 * (opens it, sets its kind, finds its category by name and sets it, sets its amount, saves it) and asks
 * {@code draftTask} for a draft. The draft takes the fields as inputs and the category as an input found through
 * {@code find}, offers the tax as an output, holds no bizId and is confirmed {@code preview}; it parses, validates as a
 * saved task, and its preview replay saves what the session did. Saved by that agent through the conversation tools it
 * is the agent's own (sharing it is held for a person), and run by another user it makes the same claim. A draft that
 * still holds an {@code <unresolved>} is refused at its save. Each claim is its own test, so that each fails on its
 * own.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDraftClaimH2Test extends AbstractSkyveTest {
	private static final String FARES = "Fares";
	/** Any UUID, as a bizId is written. */
	private static final Pattern UUID = Pattern.compile("[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}");

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private UserExtension aliceUser;
	private AgentConversationClient alice;
	private AgentFixtureCategory fares;

	/**
	 * Lets the customer's users use agents, switches access control off, makes alice's agent and the Fares category.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		aliceUser = agentUser(AGENT_USER, DEV);
		alice = new AgentConversationClient(u, aliceUser);
		fares = AgentFixtures.category(FARES, AgentFixtureCategory.Kind.travel, true, true);
	}

	/**
	 * Forgets every session log and task run a test left, then restores access control, the customer's agent roles and
	 * the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		AgentSessionLog.forget(Long.MAX_VALUE);
		TaskRuns.forget(Long.MAX_VALUE);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/** The claim's fields the session typed are the draft's inputs, bound to their attributes. */
	@Test
	void theDraftTakesTheFieldsTypedAsInputs() {
		DraftSessions.claimByHand(alice, FARES);
		Map<String, Object> draft = DraftSessions.draft(alice, null);
		TaskMetaData task = DraftSessions.task(draft);

		TaskInput kind = input(task, "kind");
		TaskInput amount = input(task, "amount");
		assertAll(() -> assertEquals(List.of("kind", "category", "amount"), names(task), DraftSessions.xml(draft)),
					() -> assertEquals(List.of(AgentFixture.DOCUMENT_NAME, AgentFixture.kindPropertyName), List.of(kind.getDocument(), kind.getAttribute())),
					() -> assertEquals(List.of(AgentFixture.DOCUMENT_NAME, AgentFixture.amountPropertyName), List.of(amount.getDocument(), amount.getAttribute())));
	}

	/** The category is an input of text, found through {@code find} on the lookup, and set from what it found. */
	@Test
	void theCategoryIsAnInputFoundThroughFind() {
		DraftSessions.claimByHand(alice, FARES);
		Map<String, Object> draft = DraftSessions.draft(alice, null);
		String xml = DraftSessions.xml(draft);
		TaskInput category = input(DraftSessions.task(draft), "category");

		assertAll(() -> assertEquals(TaskInputType.text, category.getType()),
					() -> assertTrue(xml.contains("<find binding=\"category\" search=\"{el:category}\" variable=\"categoryId\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"category\" expression=\"{el:categoryId}\"/>"), xml),
					() -> assertEquals(1, DraftSessions.decisions(draft, "lookup").size(), draft::toString));
	}

	/** The tax the view worked out from the amount is offered as an output, by a decision: never typed, never an input. */
	@Test
	void theTaxIsACandidateOutput() {
		DraftSessions.claimByHand(alice, FARES);
		Map<String, Object> draft = DraftSessions.draft(alice, null);
		List<String> outputs = DraftSessions.decisions(draft, "output");
		String tax = outputs.stream().filter(line -> line.startsWith("amountTax ")).findFirst().orElse("");

		assertAll(() -> assertTrue(tax.contains("<output name=\"amountTax\" document=\"AgentFixture\" attribute=\"amountTax\"/>"), outputs::toString),
					() -> assertNull(inputOrNull(DraftSessions.task(draft), "amountTax"), "the tax is not an input"));
	}

	/** No bizId is written into the draft: not the claim's, not the category's, and no UUID at all. */
	@Test
	void theDraftHoldsNoBizId() {
		String claimId = bizId(DraftSessions.claimByHand(alice, FARES));
		String xml = DraftSessions.xml(DraftSessions.draft(alice, null));

		assertAll(() -> assertFalse(xml.contains(claimId), xml),
					() -> assertFalse(xml.contains(fares.getBizId()), xml),
					() -> assertFalse(UUID.matcher(xml).find(), xml));
	}

	/** The draft creates and is confirmed {@code preview}, as its one save is its last step. */
	@Test
	void theDraftIsConfirmedPreview() {
		DraftSessions.claimByHand(alice, FARES);
		TaskMetaData task = DraftSessions.task(DraftSessions.draft(alice, null));

		assertAll(() -> assertEquals(TaskConfirm.preview, task.getConfirm()),
					() -> assertEquals(TaskEffect.creates, task.getEffect()));
	}

	/** The draft parses, has nothing unresolved, and validates as a saved task as it stands. */
	@Test
	void theDraftParsesAndValidatesAsASavedTask() {
		DraftSessions.claimByHand(alice, FARES);
		Map<String, Object> draft = DraftSessions.draft(alice, null);
		TaskMetaData task = DraftSessions.task(draft);

		assertAll(() -> assertEquals(List.of(), DraftSessions.unresolved(draft)),
					() -> assertEquals(List.of(), TaskValidator.validate(c, c.getModule(AgentConversationClient.KITCHEN_SINK), task, TaskStore.saved)),
					() -> assertEquals(List.of(), DraftSessions.decisions(draft, "problem")));
	}

	/** The preview replay with the session's values would save what the session showed. */
	@Test
	void thePreviewReplaySavesWhatTheSessionDid() {
		DraftSessions.claimByHand(alice, FARES);
		List<String> replay = DraftSessions.decisions(DraftSessions.draft(alice, null), AgentDrafts.REPLAY_DECISION);

		assertAll(() -> assertEquals(1, replay.size(), replay::toString),
					() -> assertTrue(replay.get(0).startsWith("A preview replay with the session's values would save the same "), replay::toString),
					() -> assertEquals(1, claims().size(), "the replay saved nothing"));
	}

	/**
	 * draftTask and its preview replays leave the session whole, however often it is asked: after 70 drafts, each
	 * replayed, the draft is the same with nothing unresolved, and the agent's next set is kept as only what it
	 * changed, as the log still holds what the agent saw.
	 */
	@Test
	void draftsAndTheirReplaysLeaveTheSessionWhole() {
		String conversation = c(DraftSessions.claimByHand(alice, FARES));
		String first = DraftSessions.xml(DraftSessions.draft(alice, null));
		for (int i = 2; i < 70; i++) {
			DraftSessions.draft(alice, null);
		}
		Map<String, Object> last = DraftSessions.draft(alice, null);
		alice.setOk(conversation, AgentFixture.referencePropertyName, "After");
		List<DraftStep> steps = AgentSessionLog.kept(alice.principal().key(), System.currentTimeMillis()).steps();
		DraftStep set = steps.get(steps.size() - 1);
		List<String> replay = DraftSessions.decisions(last, AgentDrafts.REPLAY_DECISION);

		assertAll(() -> assertEquals(first, DraftSessions.xml(last)),
					() -> assertEquals(List.of(), DraftSessions.unresolved(last)),
					() -> assertTrue(replay.get(0).startsWith("A preview replay with the session's values would save the same "), replay::toString),
					() -> assertEquals(Set.of(AgentFixture.referencePropertyName), (set instanceof DraftCall call) ? call.changes().keySet() : null,
										set::toString),
					() -> assertEquals(1, claims().size(), "the replays saved nothing"));
	}

	/**
	 * The draft saved by alice's agent through the conversation tools is alice's own private task, and run by bob,
	 * whom a person shared it with, makes the same claim: the same kind, category, amount and tax.
	 */
	@Test
	void theDraftSavedByTheAgentAndRunByAnotherUserMakesTheSameClaim() {
		AgentFixture byHand = AgentFixtures.retrieve(u, bizId(DraftSessions.claimByHand(alice, FARES)));
		String xml = DraftSessions.xml(DraftSessions.draft(alice, null));
		Map<String, Object> saved = AgentConversationClient.ok(DraftSessions.saveTask(alice, xml));
		String taskId = bizId(saved);
		Task row = retrieveTask(taskId);
		String owner = row.getBizUserId();
		UserExtension bobUser = agentUser(AGENT_USER, DEV);
		shareAsAPerson(taskId, bobUser);
		AgentConversationClient bob = new AgentConversationClient(u, bobUser);
		String key = StoredTaskCatalogue.SAVED_PREFIX + AgentConversationClient.KITCHEN_SINK + ".CreateAgentFixture@" + owner;
		Map<String, Object> inputs = new LinkedHashMap<>();
		inputs.put("kind", DraftSessions.TRAVEL);
		inputs.put("category", FARES);
		inputs.put("amount", DraftSessions.AMOUNT);
		Map<String, Object> previewed = result(bob.call(AgentToolNames.RUN_TASK, Map.of(AgentToolNames.TASK_KEY, key, AgentToolNames.INPUTS_KEY, inputs)));
		Map<String, Object> done = result(bob.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, previewed.get(AgentToolNames.RUN_KEY),
																											AgentToolNames.COMMIT_KEY, Boolean.TRUE)));
		List<AgentFixture> claims = claims();
		AgentFixture byBob = claims.stream().filter(claim -> ! claim.getBizId().equals(byHand.getBizId())).findFirst().orElse(null);

		assertAll(() -> assertEquals(Sharing.none, row.getSharing(), "the agent's save is private"),
					() -> assertEquals(alice.principal().user().getId(), owner, "the agent's user owns it"),
					() -> assertEquals(AgentToolNames.PREVIEWED_STATUS, previewed.get(AgentToolNames.STATUS_KEY), previewed::toString),
					() -> assertEquals(AgentToolNames.DONE_STATUS, done.get(AgentToolNames.STATUS_KEY), done::toString),
					() -> assertEquals(2, claims.size()),
					() -> assertNotNull(byBob),
					() -> assertEquals(row(byHand), row(Objects.requireNonNull(byBob)), "the same claim"),
					() -> assertEquals(bob.principal().user().getId(), byBob.getBizUserId(), "made by bob"));
	}

	/**
	 * Sharing a drafted task is held for a person: alice's agent asks Share, nothing is shared until the person
	 * confirms.
	 */
	@Test
	void sharingADraftedTaskIsHeldForAPerson() {
		DraftSessions.claimByHand(alice, FARES);
		String xml = DraftSessions.xml(DraftSessions.draft(alice, null));
		String taskId = bizId(AgentConversationClient.ok(DraftSessions.saveTask(alice, xml)));
		UserExtension bob = agentUser(AGENT_USER, DEV);

		String conversation = c(AgentConversationClient.ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, taskId))));
		conversation = alice.setOk(conversation, StoredDefinition.sharingPropertyName, "user");
		conversation = alice.setOk(conversation, StoredDefinition.sharedWithPropertyName, bob.getBizId());
		AgentAnswer asked = alice.call(AgentToolNames.ACTION, args(conversation, AgentToolNames.NAME_KEY, "Share", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		AgentConfirmation confirmation = asked.confirmation();

		assertAll(() -> assertEquals(AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, asked.code(), asked::message),
					() -> assertNotNull(confirmation),
					() -> assertEquals(Sharing.none, retrieveTask(taskId).getSharing(), "nothing is shared before the person confirms"));
	}

	/**
	 * A plain save of a drafted task that shares it is refused naming {@code Share}, as 3b refuses any plain save that
	 * changes the sharing: nothing is shared.
	 */
	@Test
	void aPlainSaveThatSharesADraftedTaskIsRefusedNamingShare() {
		DraftSessions.claimByHand(alice, FARES);
		String xml = DraftSessions.xml(DraftSessions.draft(alice, null));
		String taskId = bizId(AgentConversationClient.ok(DraftSessions.saveTask(alice, xml)));
		UserExtension bob = agentUser(AGENT_USER, DEV);

		String conversation = c(AgentConversationClient.ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, taskId))));
		conversation = alice.setOk(conversation, StoredDefinition.sharingPropertyName, "user");
		conversation = alice.setOk(conversation, StoredDefinition.sharedWithPropertyName, bob.getBizId());
		AgentAnswer save = alice.call(AgentToolNames.SAVE, args(conversation));
		String message = String.valueOf(save.message());

		assertAll(() -> assertNotNull(save.code(), "refused"),
					() -> assertTrue(message.contains("Share"), message),
					() -> assertEquals(Sharing.none, retrieveTask(taskId).getSharing(), "nothing is shared"));
	}

	/**
	 * Once a person shared a drafted task, its agent's change of the task's XML is refused naming {@code Share}, and the
	 * stored definition is unchanged.
	 */
	@Test
	void anAgentsChangeOfASharedDraftedTasksXmlIsRefusedNamingShare() {
		DraftSessions.claimByHand(alice, FARES);
		String xml = DraftSessions.xml(DraftSessions.draft(alice, null));
		String taskId = bizId(AgentConversationClient.ok(DraftSessions.saveTask(alice, xml)));
		shareAsAPerson(taskId, agentUser(AGENT_USER, DEV));
		String stored = retrieveTask(taskId).getXml();
		String changed = xml.replace("</description>", " Changed by the agent.</description>");

		String conversation = c(AgentConversationClient.ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, taskId))));
		conversation = alice.setOk(conversation, StoredDefinition.xmlPropertyName, changed);
		AgentAnswer save = alice.call(AgentToolNames.SAVE, args(conversation));
		String message = String.valueOf(save.message());

		assertAll(() -> assertTrue(xml.contains("</description>"), xml),
					() -> assertNotNull(save.code(), "refused"),
					() -> assertTrue(message.contains("Share"), message),
					() -> assertEquals(stored, retrieveTask(taskId).getXml(), "the stored definition is unchanged"));
	}

	/**
	 * A draft that still holds an {@code <unresolved>} step (here, a field the session cleared) is refused at its
	 * save, and no row is written.
	 */
	@Test
	void aDraftHoldingUnresolvedIsRefusedAtSave() {
		String conversation = alice.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = alice.setOk(conversation, AgentFixture.referencePropertyName, "Unresolved");
		conversation = c(AgentConversationClient.ok(alice.call(AgentToolNames.SAVE, args(conversation))));
		conversation = alice.setOk(conversation, AgentFixture.referencePropertyName, null);
		AgentConversationClient.ok(alice.call(AgentToolNames.SAVE, args(conversation)));
		Map<String, Object> draft = DraftSessions.draft(alice, null);
		String xml = DraftSessions.xml(draft);

		AgentAnswer save = DraftSessions.saveTask(alice, xml);

		assertAll(() -> assertEquals(1, DraftSessions.unresolved(draft).size(), draft::toString),
					() -> assertTrue(xml.contains("<unresolved step=\"set\""), xml),
					() -> assertNotNull(save.code(), "refused"),
					() -> assertTrue(String.valueOf(save.message()).contains("unresolved"), save::message),
					() -> assertEquals(0, taskRows(), "no row is written"));
	}

	// helpers

	/** Asserts a call answered a result, and returns it. */
	private static Map<String, Object> result(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Returns a task's input names, in order. */
	private static List<String> names(TaskMetaData task) {
		List<String> result = new ArrayList<>();
		for (TaskInput input : task.getInputs()) {
			result.add(input.getName());
		}
		return result;
	}

	/** Returns a task's input of a name, which it must have. */
	private static TaskInput input(TaskMetaData task, String name) {
		return Objects.requireNonNull(inputOrNull(task, name), name);
	}

	/** Returns a task's input of a name, or null. */
	private static TaskInput inputOrNull(TaskMetaData task, String name) {
		for (TaskInput input : task.getInputs()) {
			if (name.equals(input.getName())) {
				return input;
			}
		}
		return null;
	}

	/** Returns what makes a claim the same claim: its kind, category, amount and tax. */
	private static List<Object> row(AgentFixture claim) {
		AgentFixtureCategory category = claim.getCategory();
		return List.of(String.valueOf(claim.getKind()), String.valueOf((category == null) ? null : category.getBizId()),
						String.valueOf(claim.getAmount()), String.valueOf(claim.getAmountExTax()), String.valueOf(claim.getAmountTax()));
	}

	/** Shares a task with a user as the test's super user would through Share (a person), and commits. */
	private void shareAsAPerson(String taskId, UserExtension with) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		Task task = Objects.requireNonNull(persistence.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, taskId));
		task.setSharing(Sharing.user);
		task.setSharedWith(with.getBizId());
		StoredDefinitions.saveByAction(task);
		persistence.commit(false);
		persistence.begin();
		AbstractPersistence.get().setUser(u);
	}

	/** Returns a task row as committed. */
	private static Task retrieveTask(String bizId) {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		return Objects.requireNonNull(p.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId), bizId);
	}

	/** Returns the number of task rows committed. */
	private static int taskRows() {
		Number result = CORE.getPersistence().newSQL("select count(*) from ADM_Task").scalarResult(Number.class);
		return Objects.requireNonNull(result).intValue();
	}

	/** Returns the committed claims. */
	private static List<AgentFixture> claims() {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME);
		return query.beanResults();
	}
}
