package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * {@code draftTask} over sessions other than the claim (checklist item 2 of 3c, and the tool's own rules): a session
 * that adds three lines of the same shape to an inline grid drafts a {@code forEach} over a collection input; a draft
 * is of the conversation {@code c} names, or of the latest, with the conversations opened from it; a log with nothing
 * to draft is refused, saying so, never answered an empty task; and a task run in the session is a {@code call}, its
 * own calls dropped.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDraftTaskH2Test extends AbstractSkyveTest {
	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off and makes an agent.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Forgets every log and run a test left, then restores access control, the customer's agent roles and the test
	 * user on the persistence.
	 */
	@AfterEach
	void restore() {
		AgentSessionLog.forget(Long.MAX_VALUE);
		TaskRuns.forget(Long.MAX_VALUE);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Checklist item 2: three lines of the same shape added to an inline grid and filled draft a {@code forEach} over a
	 * collection input bound to the grid's collection, its items' fields the cells set, and the draft validates.
	 */
	@Test
	void threeLinesOfTheSameShapeDraftAForEachOverACollectionInput() {
		String conversation = client.conversation(AgentGridFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentGridFixture.namePropertyName, "Week");
		List<String> names = List.of("Mon", "Tue", "Wed");
		for (int i = 0; i < names.size(); i++) {
			String name = names.get(i);
			Map<String, Object> added = ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, AgentGridFixture.linesPropertyName)));
			conversation = c(added);
			String row = newLine(added, name);
			conversation = c(ok(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.GRID_KEY, AgentGridFixture.linesPropertyName, AgentToolNames.ROW_KEY, row,
																		AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, name))));
			conversation = c(ok(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.GRID_KEY, AgentGridFixture.linesPropertyName, AgentToolNames.ROW_KEY, row,
																		AgentToolNames.BINDING_KEY, "amount", AgentToolNames.VALUE_KEY, new BigDecimal(i + ".50")))));
		}
		ok(client.call(AgentToolNames.SAVE, args(conversation)));
		Map<String, Object> draft = DraftSessions.draft(client, null);
		TaskMetaData task = DraftSessions.task(draft);
		String xml = DraftSessions.xml(draft);
		TaskInput lines = input(task, AgentGridFixture.linesPropertyName, xml);
		TaskForEachStatement loop = forEach(task, xml);

		assertAll(() -> assertEquals(List.of(AgentGridFixture.DOCUMENT_NAME, AgentGridFixture.linesPropertyName), List.of(lines.getDocument(), lines.getAttribute()), xml),
					() -> assertEquals(List.of("name", "amount"), lines.getInputs().stream().map(TaskInput::getName).toList(), xml),
					() -> assertEquals(lines.getName(), loop.getInput(), xml),
					() -> assertEquals(3, loop.getStatements().size(), "an add and two cells: " + xml),
					() -> assertTrue(xml.contains("<set grid=\"lines\" row=\"{el:linesRow}\" binding=\"name\" expression=\"{el:line.name}\"/>"), xml),
					() -> assertEquals(1, DraftSessions.decisions(draft, "forEach").size(), draft::toString),
					() -> assertEquals(List.of(), TaskValidator.validate(c, c.getModule(AgentConversationClient.KITCHEN_SINK), task, TaskStore.saved)));
	}

	/** A log with nothing in it is refused {@code notFound}, saying there is no session, never answered an empty task. */
	@Test
	void anEmptyLogIsRefusedSayingSo() {
		Map<String, Object> detail = assertRefused(DraftSessions.draftAnswer(client, null), AgentRefusal.NOT_FOUND);
		String message = DraftSessions.draftAnswer(client, null).message();

		assertAll(() -> assertEquals(Map.of(), detail),
					() -> assertTrue(message.startsWith("There is no session to draft from"), message));
	}

	/**
	 * A log forgotten once idle is refused as an empty one: what an agent did before then cannot be drafted.
	 */
	@Test
	void aForgottenLogIsRefusedSayingSo() {
		client.conversation(AgentFixture.DOCUMENT_NAME);
		AgentSessionLog.forget(System.currentTimeMillis() + AgentSessionLog.idleMillis());

		assertRefused(DraftSessions.draftAnswer(client, null), AgentRefusal.NOT_FOUND);
	}

	/**
	 * A {@code c} whose calls the log dropped past its bounds, while it keeps later calls, is refused {@code notFound}
	 * saying the oldest calls are dropped, never blaming idle expiry: the log was busy, not idle.
	 */
	@Test
	void aConversationTheLogDroppedIsRefusedNamingTheBounds() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		String other = "o".repeat(36) + "-b1";
		AgentPrincipal principal = client.principal();
		long now = System.currentTimeMillis();
		for (int i = 0; i < AgentSessionLog.MAX_ENTRIES; i++) {
			AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, args(other), null, new AgentAnswer(Map.of(), null, null), now);
		}
		AgentAnswer answer = DraftSessions.draftAnswer(client, conversation);
		String message = String.valueOf(answer.message());

		assertAll(() -> assertRefused(answer, AgentRefusal.NOT_FOUND),
					() -> assertTrue(message.contains("keeps none of its calls (it keeps your last " + AgentSessionLog.MAX_ENTRIES + " calls"), message),
					() -> assertFalse(message.contains("idle"), message));
	}

	/**
	 * Another key's session is never drafted: alice's agent made a claim, and bob's agent (another token) asking for a
	 * draft, of the latest or of alice's {@code c}, is refused {@code notFound}, while alice's own draft answers.
	 */
	@Test
	void anotherKeysSessionIsNeverDrafted() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.referencePropertyName, "Alice's");
		AgentConversationClient bob = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		String ofAlice = conversation;

		assertAll(() -> assertRefused(DraftSessions.draftAnswer(bob, null), AgentRefusal.NOT_FOUND),
					() -> assertRefused(DraftSessions.draftAnswer(bob, ofAlice), AgentRefusal.NOT_FOUND),
					() -> assertTrue(DraftSessions.xml(DraftSessions.draft(client, null)).contains("binding=\"reference\"")));
	}

	/** A {@code c} that is not one is refused {@code badRequest}; one the log has no call of, {@code notFound}. */
	@Test
	void aConversationTheLogHasNoneOfIsRefused() {
		client.conversation(AgentFixture.DOCUMENT_NAME);

		assertAll(() -> assertRefused(DraftSessions.draftAnswer(client, "short"), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(DraftSessions.draftAnswer(client, "00000000-0000-0000-0000-000000000000x"), AgentRefusal.NOT_FOUND),
					() -> assertRefused(client.call(AgentToolNames.DRAFT_TASK, Map.of("other", "x")), AgentRefusal.BAD_REQUEST));
	}

	/**
	 * {@code c} drafts its own conversation, not the latest: two claims, the first drafted by its {@code c}, sets its
	 * own reference.
	 */
	@Test
	void cDraftsItsOwnConversation() {
		String first = client.conversation(AgentFixture.DOCUMENT_NAME);
		first = client.setOk(first, AgentFixture.referencePropertyName, "First");
		String second = client.conversation(AgentFixture.DOCUMENT_NAME);
		client.setOk(second, AgentFixture.amountPropertyName, new BigDecimal("1.00"));

		String ofFirst = DraftSessions.xml(DraftSessions.draft(client, first));
		String latest = DraftSessions.xml(DraftSessions.draft(client, null));

		assertAll(() -> assertTrue(ofFirst.contains("binding=\"reference\""), ofFirst),
					() -> assertTrue(! ofFirst.contains("binding=\"amount\""), ofFirst),
					() -> assertTrue(latest.contains("binding=\"amount\""), latest),
					() -> assertTrue(! latest.contains("binding=\"reference\""), latest));
	}

	/**
	 * A task run in the session is drafted as a {@code call} with its inputs as inputs, and its own calls are left out.
	 */
	@Test
	void aTaskRunIsACallAndItsOwnCallsAreLeftOut() {
		Map<String, Object> inputs = Map.of("kind", "Travel", "amount", new BigDecimal("12.50"), "reference", "T-1");
		result(client.call(AgentToolNames.RUN_TASK, Map.of(AgentToolNames.TASK_KEY, "kitchensink.NewAgentFixture", AgentToolNames.INPUTS_KEY, inputs)));
		Map<String, Object> draft = DraftSessions.draft(client, null);
		String xml = DraftSessions.xml(draft);
		TaskMetaData task = DraftSessions.task(draft);

		assertAll(() -> assertTrue(xml.contains("<call task=\"kitchensink.NewAgentFixture\">"), xml),
					() -> assertTrue(! xml.contains("<new "), "the run's own calls are left out: " + xml),
					() -> assertEquals(List.of("kind", "amount", "reference"), task.getInputs().stream().map(TaskInput::getName).sorted(this::byInputs).toList(), xml),
					() -> assertEquals(1, DraftSessions.decisions(draft, "call").size(), draft::toString));
	}

	/**
	 * A task run made before the conversation, naming none, is taken in as the draft's first step, and a decision names
	 * it, as it may be earlier work on the same key; a read before it drafts nothing and is not named, but a call the log
	 * kept as unresolved is. A draft whose conversation came first names nothing taken in, nor does the step standing for
	 * calls the log dropped.
	 */
	@Test
	void aCallNamingNoConversationTakenInBeforeIsNamed() {
		client.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of());
		Map<String, Object> inputs = Map.of("kind", "Travel", "amount", new BigDecimal("12.50"), "reference", "T-1");
		result(client.call(AgentToolNames.RUN_TASK, Map.of(AgentToolNames.TASK_KEY, "kitchensink.NewAgentFixture", AgentToolNames.INPUTS_KEY, inputs)));
		String conversation = client.conversation(AgentGridFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentGridFixture.namePropertyName, "Week");
		ok(client.call(AgentToolNames.SAVE, args(conversation)));
		Map<String, Object> draft = DraftSessions.draft(client, null);
		List<String> before = DraftSessions.decisions(draft, AgentDrafts.TAKEN_BEFORE_DECISION);
		String xml = DraftSessions.xml(draft);
		List<DraftStep> conversationFirst = List.of(step(1, "A", null, AgentToolNames.OPEN), step(2, null, null, AgentToolNames.RUN_TASK));
		List<DraftStep> noConversation = List.of(step(1, null, null, AgentToolNames.RUN_TASK));
		DraftUnresolved unkept = new DraftUnresolved(1, AgentToolNames.RUN_TASK, "too large to keep");
		DraftUnresolved dropped = new DraftUnresolved(1, AgentToolNames.RUN_TASK, "dropped");
		DraftCall open = step(2, "A", null, AgentToolNames.OPEN);
		DraftDecision unkeptBefore = AgentDrafts.takenBefore(List.of(unkept, open), kept(List.of(unkept, open)));

		assertAll(() -> assertEquals(1, before.size(), draft::toString),
					() -> assertTrue(before.get(0).contains("first call (2 " + AgentToolNames.RUN_TASK + "):"), before::toString),
					() -> assertTrue(xml.contains("<call task=\"kitchensink.NewAgentFixture\">"), xml),
					() -> assertNull(AgentDrafts.takenBefore(conversationFirst, kept(conversationFirst)), "the conversation came first"),
					() -> assertNull(AgentDrafts.takenBefore(noConversation, kept(noConversation)), "no conversation: the span is those calls alone"),
					() -> assertTrue((unkeptBefore != null) && unkeptBefore.message().contains("first call (1 " + AgentToolNames.RUN_TASK + "):"),
										"a call kept as unresolved: " + unkeptBefore),
					() -> assertNull(AgentDrafts.takenBefore(List.of(dropped, open), kept(List.of(open))), "the step standing for dropped calls names itself"));
	}

	/**
	 * The span: the latest root and the conversations opened from it, with the calls naming no conversation just before
	 * it; a given root; and a refused call never chooses it.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs test methods on an instance
	void theSpanIsARootAndWhatItOpened() {
		List<DraftStep> steps = List.of(step(1, null, null, AgentToolNames.QUERY),
										step(2, "A", null, AgentToolNames.OPEN),
										step(3, null, null, AgentToolNames.QUERY),
										step(4, "B", null, AgentToolNames.OPEN),
										step(5, "C", "B", AgentToolNames.SET),
										refused(6, "Z"));

		assertAll(() -> assertArrayEquals(new int[] {3, 4, 5}, sequences(span(steps, null)),
											"B, what it opened, and the query before it: never a refused call's conversation"),
					() -> assertArrayEquals(new int[] {1, 2}, sequences(span(steps, "A"))),
					() -> assertArrayEquals(new int[] {5}, sequences(span(steps, "C"))),
					() -> assertArrayEquals(new int[0], sequences(span(steps, "E"))),
					() -> assertArrayEquals(new int[] {1, 3}, sequences(span(List.of(steps.get(0), steps.get(2), steps.get(5)), null)), "no conversation: the queries"));
	}

	/**
	 * A span the log dropped calls of starts with the step standing for the latest of them: a call of its root or its
	 * conversations, or, for a span that starts with the first call kept, the last call dropped if it named no
	 * conversation; calls dropped of other conversations are no gap of the span.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs test methods on an instance
	void aSpanStartsWithWhatStandsForTheCallsTheLogDroppedOfIt() {
		DraftUnresolved droppedA = new DraftUnresolved(2, AgentToolNames.OPEN, "dropped A");
		DraftUnresolved droppedLoose = new DraftUnresolved(1, AgentToolNames.QUERY, "dropped, no conversation");
		List<DraftStep> steps = List.of(step(3, "B", null, AgentToolNames.OPEN),
										step(4, "A", null, AgentToolNames.SET),
										step(5, null, null, AgentToolNames.QUERY));
		AgentSessionLog.Kept ofA = new AgentSessionLog.Kept(steps, Map.of(), Map.of("A", droppedA), droppedLoose, null);
		AgentSessionLog.Kept atHead = new AgentSessionLog.Kept(steps, Map.of(), Map.of(), droppedLoose, droppedLoose);
		AgentSessionLog.Kept loose = new AgentSessionLog.Kept(List.of(steps.get(2)), Map.of(), Map.of(), droppedLoose, droppedLoose);

		assertAll(() -> assertArrayEquals(new int[] {2, 4}, sequences(AgentDrafts.span(ofA, "A")), "A's dropped calls"),
					() -> assertArrayEquals(new int[] {3}, sequences(AgentDrafts.span(ofA, "B")), "none of B's were dropped"),
					() -> assertArrayEquals(new int[] {1, 3}, sequences(AgentDrafts.span(atHead, "B")), "B starts the log"),
					() -> assertArrayEquals(new int[] {4}, sequences(AgentDrafts.span(atHead, "A")), "A does not"),
					() -> assertArrayEquals(new int[] {1, 5}, sequences(AgentDrafts.span(loose, null)), "no conversation"));
	}

	/**
	 * A session whose first calls the log dropped to keep within its character budget drafts with an unresolved step
	 * that says so in their place, never with a silent gap: here the open and the set, dropped for large calls after
	 * them in the same conversation.
	 */
	@Test
	void callsTheLogDroppedAreUnresolvedInTheDraft() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.referencePropertyName, "Before");
		AgentPrincipal principal = client.principal();
		String large = "x".repeat(AgentSessionLog.MAX_ENTRY_CHARACTERS - 1024);
		long now = System.currentTimeMillis();
		for (int i = AgentSessionLog.MAX_KEY_CHARACTERS / large.length(); i >= 0; i--) {
			AgentSessionLog.keep(principal, AgentToolNames.OBSERVE, args(conversation, "large", large), null,
									new AgentAnswer(Map.of(), null, null), now);
		}
		List<DraftStep> steps = AgentSessionLog.kept(principal.key(), now).steps();
		Map<String, Object> draft = DraftSessions.draft(client, null);
		List<Map<String, Object>> unresolved = DraftSessions.unresolved(draft);
		String reason = unresolved.isEmpty() ? "" : String.valueOf(unresolved.get(0).get(AgentToolNames.REASON_KEY));

		assertAll(() -> assertTrue(steps.stream().noneMatch(step -> (step instanceof DraftCall call) && AgentToolNames.SET.equals(call.tool())),
									"the set was dropped"),
					() -> assertEquals(1, unresolved.size(), draft::toString),
					() -> assertTrue(reason.contains("dropped"), reason));
	}

	/**
	 * A call too large to keep, the session's last act, is in the span and is unresolved in the draft, never dropped:
	 * the log keeps its conversation beside it, as the step itself names none.
	 */
	@Test
	void aCallTooLargeToKeepAfterTheLastIsUnresolvedInTheDraft() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.referencePropertyName, "Before");
		// as the gate keeps a set of a memo past the log's bound, which the view then accepted
		AgentPrincipal principal = client.principal();
		AgentSessionLog.keep(principal, AgentToolNames.SET,
								args(conversation, AgentToolNames.BINDING_KEY, AgentFixture.notesPropertyName,
										AgentToolNames.VALUE_KEY, "x".repeat(AgentSessionLog.MAX_ENTRY_CHARACTERS + 1)),
								null, new AgentAnswer(Map.of(), null, null), System.currentTimeMillis());
		AgentSessionLog.Kept kept = AgentSessionLog.kept(principal.key(), System.currentTimeMillis());
		List<DraftStep> steps = kept.steps();
		DraftStep last = steps.get(steps.size() - 1);
		List<DraftStep> span = AgentDrafts.span(kept, null);
		Map<String, Object> draft = DraftSessions.draft(client, null);
		List<Map<String, Object>> unresolved = DraftSessions.unresolved(draft);

		assertAll(() -> assertTrue(last instanceof DraftUnresolved, "the log kept it as too large"),
					() -> assertEquals(last, span.get(span.size() - 1), "the span ends with it"),
					() -> assertEquals(1, unresolved.size(), draft::toString),
					() -> assertEquals(AgentToolNames.SET, unresolved.get(0).get("step"), draft::toString));
	}

	// helpers

	/** Asserts a call answered a result, and returns it. */
	private static Map<String, Object> result(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Orders input names as NewAgentFixture's inputs are. */
	private int byInputs(String one, String other) {
		List<String> order = List.of("kind", "amount", "reference");
		return Integer.compare(order.indexOf(one), order.indexOf(other));
	}

	/** Returns the bizId of the line an add made, which has no name yet. */
	private static String newLine(Map<String, Object> observation, String name) {
		for (Map<String, Object> grid : AgentFixtures.list(observation, "grids")) {
			if (AgentGridFixture.linesPropertyName.equals(grid.get(AgentToolNames.BINDING_KEY))) {
				for (Map<String, Object> row : AgentFixtures.list(grid, AgentToolNames.ROWS_KEY)) {
					if (! (row.get(AgentToolNames.VALUES_KEY) instanceof Map<?, ?> values) || (values.get("name") == null)) {
						return (String) row.get("bizId");
					}
				}
			}
		}
		throw new AssertionError("no new line for " + name + " in " + observation);
	}

	/** Returns a task's input of a name, which it must have, failing with its XML. */
	private static TaskInput input(TaskMetaData task, String name, String xml) {
		return task.getInputs().stream().filter(i -> name.equals(i.getName())).findFirst().orElseThrow(() -> new AssertionError(name + " in " + xml));
	}

	/** Returns a task's one top-level forEach, failing with its XML. */
	private static TaskForEachStatement forEach(TaskMetaData task, String xml) {
		for (TaskStatement statement : Objects.requireNonNull(task.getSteps(), xml).getStatements()) {
			if (statement instanceof TaskForEachStatement loop) {
				return loop;
			}
		}
		throw new AssertionError("no forEach in " + xml);
	}

	/** Makes an answered call of a conversation, opened from another or none. */
	private static DraftCall step(int sequence, String conversation, String openedFrom, String tool) {
		return new DraftCall(sequence, true, conversation, openedFrom, null, null, tool, Map.of(), null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Returns what a log kept of steps, whole: nothing unresolved in a conversation, nothing dropped. */
	private static AgentSessionLog.Kept kept(List<DraftStep> steps) {
		return new AgentSessionLog.Kept(steps, Map.of(), Map.of(), null, null);
	}

	/** Returns the span of steps the log kept whole, of a root or of the latest. */
	private static List<DraftStep> span(List<DraftStep> steps, String root) {
		return AgentDrafts.span(new AgentSessionLog.Kept(steps, Map.of(), Map.of(), null, null), root);
	}

	/** Makes a refused call of a conversation the agent never worked in. */
	private static DraftCall refused(int sequence, String conversation) {
		return new DraftCall(sequence, true, conversation, null, null, null, AgentToolNames.SET, Map.of(), AgentRefusal.NOT_FOUND, false, null,
								Map.of(), Map.of(), List.of());
	}

	/** Returns the steps' sequences. */
	private static int[] sequences(List<DraftStep> steps) {
		return steps.stream().mapToInt(DraftStep::sequence).toArray();
	}
}
