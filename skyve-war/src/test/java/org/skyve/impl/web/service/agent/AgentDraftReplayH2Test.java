package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.TaskEntry;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.TaskFailures.StepFailedException;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;
import org.skyve.metadata.user.User;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * The preview replay check of {@code draftTask} ({@link AgentDrafts#replay}) and the refusal of a session the builder
 * cannot draft, each outcome on its own: a draft with a file input, one the validator refuses, values that do not fit
 * its inputs, steps that run a server action, a replay that asks, one that fails, one that runs to its end without a
 * commit, and one that changed nothing the session showed, are each said so; a session with no module to draft in is
 * refused {@code invalid}; and a run that meets an {@code <unresolved>} step fails there.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDraftReplayH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = AgentConversationClient.KITCHEN_SINK;
	private static final String CLAIM = "c-claim";
	private static final String GRID = "c-grid";
	private static final String ROW = AgentGridFixtureRow.DOCUMENT_NAME;
	/** A list grid's record's document, as a frame names it. */
	private static final String LISTED = AgentFixture.DOCUMENT_NAME;

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentPrincipal principal;

	/**
	 * Lets the customer's users use agents, switches access control off and makes an agent that may write.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		principal = new AgentConversationClient(u, agentUser(AGENT_USER, DEV)).principal();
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

	/** A draft with a file input is not replayed: the session log keeps a file's hash, not its bytes. */
	@Test
	void aDraftWithAFileIsNotReplayed() {
		String message = replay(claim(call(AgentToolNames.ATTACH, map(AgentToolNames.BINDING_KEY, "receipt", AgentContent.FILE_NAME_KEY, "r.pdf"))));

		assertTrue(message.endsWith("a file is among its inputs, and the session log keeps a file's hash, not its bytes"), message);
	}

	/** A draft the validator refuses as a saved task is not replayed. */
	@Test
	void aDraftThatWouldNotSaveIsNotReplayed() {
		String message = replay(claim(set("internalCode", "IC-1")));

		assertTrue(message.endsWith("it would not save as it is (see its problem decisions)"), message);
	}

	/** Session values that do not fit the draft's inputs are said so. */
	@Test
	void valuesThatDoNotFitTheInputsAreSaidSo() {
		String message = replay(claim(set("amount", "not a number")));

		assertTrue(message.startsWith("The draft was not replayed: the session's values do not fit its inputs ("), message);
	}

	/**
	 * A draft whose steps run a server action is not replayed: setting the claim's flag runs its handler's MarkReviewed,
	 * which a replay would run again, and which may save.
	 */
	@Test
	void aDraftThatRunsAServerActionIsNotReplayed() {
		String message = replay(claim(set(AgentFixture.flaggedPropertyName, Boolean.TRUE)));

		assertTrue(message.startsWith("The draft was not replayed: its steps make a view's handlers run a server action"), message);
	}

	/**
	 * A replay that runs to its end without reaching a commit is said so, never thrown: here a draft whose save was
	 * taken out after it was built.
	 */
	@Test
	void aReplayThatRunsToItsEndIsSaidSo() {
		List<DraftStep> steps = claim();
		TaskDraftBuilder.Built built = TaskDraftBuilder.draft(c, principal.user(), null, steps);
		List<TaskStatement> statements = Objects.requireNonNull(built.draft().task().getSteps()).getStatements();
		statements.remove(statements.size() - 1);

		String message = replay(built, steps);

		assertTrue(message.startsWith("The replay ran to its end without reaching a commit"), message);
	}

	/**
	 * A run that meets an {@code <unresolved>} step fails there, with the code {@value TaskProblem#UNRESOLVED}: the
	 * validator refuses one in every task, so this is the interpreter's own check, run on a task it never saw.
	 */
	@Test
	void aRunFailsAtAnUnresolvedStep() {
		TaskMetaData task = XMLMetaData.unmarshalTaskString("<task name=\"Unresolved\" effect=\"updates\" xmlns=\"http://www.skyve.org/xml/task\">" +
																"<description>An unresolved step</description><steps><unresolved step=\"navigateLink\" reason=\"browser only: a link\"/></steps></task>");
		TaskEntry entry = new TaskEntry("draft:kitchensink.Unresolved", KITCHEN_SINK, "Unresolved", "Unresolved", "An unresolved step",
										TaskStore.saved, TaskEffect.updates, TaskConfirm.preview, task, null);
		TaskCaller caller = new TaskCaller(principal.withTaskRun("unresolved kitchensink.Unresolved"), TaskCaller.Budget.current(),
											System.currentTimeMillis());
		TaskInterpreter interpreter = new TaskInterpreter(caller);
		TaskInterpreter.Frame frame = new TaskInterpreter.Frame(entry, 0, "", Map.of(), Set.of());

		StepFailedException failed = assertThrows(StepFailedException.class, () -> interpreter.run(frame));
		assertEquals(TaskProblem.UNRESOLVED, failed.getCode());
	}

	/** A replay that asks a question before its first commit (a find several records match) is said so. */
	@Test
	void aReplayThatAsksIsSaidSo() {
		AgentFixtures.category("Twin", AgentFixtureCategory.Kind.travel, true, true);
		AgentFixtures.category("Twin", AgentFixtureCategory.Kind.travel, true, true);

		String message = replay(claim(call(AgentToolNames.FIND, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.TEXT_KEY, "Twin")),
										set("category", DraftCall.answerOf(3))));

		assertTrue(message.startsWith("The replay waited (ASK) before its first commit"), message);
	}

	/** A replay whose step fails before its first commit (a find no record matches) is said so. */
	@Test
	void aReplayThatFailsIsSaidSo() {
		String message = replay(claim(call(AgentToolNames.FIND, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.TEXT_KEY, "Nothing Like It")),
										set("category", DraftCall.answerOf(3))));

		assertTrue(message.startsWith("The replay with the session's values failed before its first commit (Nothing matched)"), message);
	}

	/** A replay of steps the session never saw answered has nothing to compare, and says so. */
	@Test
	void aReplayOfUnansweredStepsHasNothingToCompare() {
		String message = replay(claim(set("reference", "R-1")));

		assertTrue(message.startsWith("The replay with the session's values stopped before its first commit, but changed no value"), message);
	}

	/**
	 * Rows added to a data grid, each zoomed into, filled and zoomed out of, fold into a {@code forEach} whose replay
	 * saves each row as the session showed it: each replayed row is compared with its own row, not with the last row
	 * the session showed.
	 */
	@Test
	void foldedRowsAreComparedEachWithItsOwn() {
		AgentConversationClient client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		String conversation = client.conversation(AgentGridFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentGridFixture.namePropertyName, "Week");
		Map<String, BigDecimal> rows = new LinkedHashMap<>();
		rows.put("Alpha", new BigDecimal("1"));
		rows.put("Beta", new BigDecimal("2.5"));
		rows.put("Gamma", new BigDecimal("4"));
		for (Map.Entry<String, BigDecimal> row : rows.entrySet()) {
			conversation = c(ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName))));
			conversation = client.setOk(conversation, "name", row.getKey());
			conversation = client.setOk(conversation, "amount", row.getValue());
			conversation = c(ok(client.call(AgentToolNames.ZOOM_OUT, args(conversation))));
		}
		ok(client.call(AgentToolNames.SAVE, args(conversation)));
		Map<String, Object> draft = DraftSessions.draft(client, null);
		List<String> replay = DraftSessions.decisions(draft, AgentDrafts.REPLAY_DECISION);

		assertAll(() -> assertEquals(1, DraftSessions.decisions(draft, "forEach").size(), draft::toString),
					() -> assertEquals(1, replay.size(), replay::toString),
					() -> assertTrue(replay.get(0).startsWith("A preview replay with the session's values would save the same "), replay::toString));
	}

	/**
	 * Each replayed row is taken for the row the session showed with the same values, in whatever order the replay
	 * lists them, exact matches first, so that a row saved differently is reported once for each value that differs and
	 * no other; a row more or fewer than the session wrote is reported too.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs test methods on an instance
	void aRowSavedDifferentlyIsReportedAndOrderDoesNotMatter() {
		List<AgentDrafts.ShownRecord> two = shownRows("Alpha", "1", "Beta", "2");
		List<AgentDrafts.ShownRecord> three = shownRows("Alpha", "1", "Beta", "2", "Gamma", "4");

		String reordered = AgentDrafts.compare(two, pending(pendingRow("Beta", 2), pendingRow("Alpha", 1))).message();
		String different = AgentDrafts.compare(two, pending(pendingRow("Alpha", 1), pendingRow("Beta", 3))).message();
		String differentFirst = AgentDrafts.compare(two, pending(pendingRow("Beta", 3), pendingRow("Alpha", 1))).message();
		String tied = AgentDrafts.compare(two, pending(pendingRow("Beta", 1), pendingRow("Alpha", 1))).message();
		String bothDifferent = AgentDrafts.compare(two, pending(pendingRow("Beta", 3), pendingRow("Alpha", 5))).message();
		String more = AgentDrafts.compare(three, pending(pendingRow("Alpha", 1), pendingRow("Beta", 2), pendingRow("Gamma", 4), pendingRow("Delta", 9)))
									.message();
		String fewer = AgentDrafts.compare(three, pending(pendingRow("Alpha", 1), pendingRow("Gamma", 4))).message();

		assertAll(() -> assertEquals(3, two.size(), two::toString),
					() -> assertEquals("A preview replay with the session's values would save the same 4 values as the session showed", reordered),
					() -> assertEquals(notSaved(ROW + ".amount differently"), different),
					() -> assertEquals(notSaved(ROW + ".amount differently"), differentFirst),
					() -> assertEquals(notSaved(ROW + ".amount differently"), tied, "exact matches are taken first"),
					() -> assertEquals(notSaved(ROW + ".amount differently, " + ROW + ".amount differently"), bothDifferent, "the row that differs least"),
					() -> assertEquals(notSaved("1 " + ROW + " more than the session showed"), more),
					() -> assertEquals(notSaved("1 " + ROW + " fewer than the session wrote"), fewer));
	}

	/**
	 * A record the session wrote and then discarded, or wrote with no net change, is no record fewer: a row added,
	 * filled and removed; a row zoomed into, written and cancelled; a row written and set back, or set to the value it
	 * showed.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs test methods on an instance
	void aRecordDiscardedOrLeftUnchangedIsNoneFewer() {
		Map<String, Object> rowsBinding = map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName);
		Map<String, Object> entered = map("name", "Old", "amount", new BigDecimal("5"));
		List<DraftStep> removed = alphaThen(gridCall(7, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ADD, rowsBinding, map("name", null, "amount", null), "r2"),
											gridCall(8, ROW, AgentToolNames.SET, map(), map("name", "Beta"), null),
											gridCall(9, ROW, AgentToolNames.ZOOM_OUT, map(), map(), null),
											gridCall(10, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.REMOVE,
														map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName, AgentToolNames.ROW_KEY, "r2"), map(), null));
		List<DraftStep> cancelled = alphaThen(gridCall(7, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ZOOM_IN,
															map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName, AgentToolNames.ROW_KEY, "r9"), entered, null),
												gridCall(8, ROW, AgentToolNames.SET, map(), map("name", "New"), null),
												gridCall(9, ROW, AgentToolNames.CANCEL, map(), map(), null));
		List<DraftStep> unchanged = alphaThen(gridCall(7, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ZOOM_IN,
															map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName, AgentToolNames.ROW_KEY, "r9"), entered, null),
												gridCall(8, ROW, AgentToolNames.SET, map(), map("name", "New"), null),
												gridCall(9, ROW, AgentToolNames.SET, map(), map("name", "Old"), null),
												gridCall(10, ROW, AgentToolNames.SET, map(), map(), null),
												gridCall(11, ROW, AgentToolNames.ZOOM_OUT, map(), map(), null));
		String same = "A preview replay with the session's values would save the same 2 values as the session showed";
		List<Map<String, Object>> alpha = pending(pendingRow("Alpha", 1));

		assertAll(() -> assertEquals(same, AgentDrafts.compare(AgentDrafts.saved(removed), alpha).message(), "removed"),
					() -> assertEquals(same, AgentDrafts.compare(AgentDrafts.saved(cancelled), alpha).message(), "cancelled"),
					() -> assertEquals(same, AgentDrafts.compare(AgentDrafts.saved(unchanged), alpha).message(), "set back, and set to the value shown"));
	}

	/**
	 * A cancel discards what the engine discards, so none of it is a record fewer: a list grid's record cancelled after
	 * a row was filled under it discards the row too, but not a row filled before it was entered; a cancel in a zoomed
	 * row, the conversation's last call, discards the whole conversation, its own record and earlier rows as well.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs test methods on an instance
	void aCancelDiscardsWhatTheEngineDiscards() {
		Map<String, Object> blank = map("name", null, "amount", null);
		List<DraftStep> listed = alphaThen(gridCall(7, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ZOOM_IN,
														map(AgentToolNames.BINDING_KEY, "listed", AgentToolNames.ROW_KEY, "L1"), map("name", "L"), null),
											gridCall(8, LISTED, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName), blank, "r5"),
											gridCall(9, ROW, AgentToolNames.SET, map(), map("name", "X"), null),
											gridCall(10, ROW, AgentToolNames.ZOOM_OUT, map(), map(), null),
											gridCall(11, LISTED, AgentToolNames.CANCEL, map(), map(), null),
											gridCall(12, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.OBSERVE, map(), map(), null));
		List<DraftStep> zoomed = new ArrayList<>(alphaThen(gridCall(7, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.SET, map(),
																	map(AgentGridFixture.namePropertyName, "Week 2"), null),
															gridCall(8, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ADD,
																	map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName), blank, "r2"),
															gridCall(9, ROW, AgentToolNames.SET, map(), map("name", "Beta"), null),
															gridCall(10, ROW, AgentToolNames.CANCEL, map(), map(), null)));
		zoomed.remove(zoomed.size() - 1); // the conversation ended at the cancel: no save

		String listedMessage = AgentDrafts.compare(AgentDrafts.saved(listed), pending(pendingRow("Alpha", 1))).message();
		String zoomedMessage = AgentDrafts.compare(AgentDrafts.saved(zoomed), List.of()).message();
		String earlierMessage = AgentDrafts.compare(AgentDrafts.saved(listed), List.of()).message();

		assertAll(() -> assertEquals("A preview replay with the session's values would save the same 2 values as the session showed", listedMessage,
										"a list grid's record cancelled"),
					() -> assertTrue(zoomedMessage.startsWith("The replay with the session's values stopped before its first commit, but changed no value"),
										"a zoomed row cancelled: " + zoomedMessage),
					() -> assertEquals(notSaved("1 " + ROW + " fewer than the session wrote"), earlierMessage,
										"a row filled before the cancelled record was entered"));
	}

	/**
	 * A row entered twice is one record, whose first values are its first visit's: filled in two visits it is the
	 * same as the replay's one row, and removed after two visits it is no record fewer.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs test methods on an instance
	void aRowVisitedTwiceIsOneRecord() {
		DraftCall[] again = {gridCall(7, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ZOOM_IN,
										map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName, AgentToolNames.ROW_KEY, "r1"),
										map("name", "Alpha", "amount", new BigDecimal("1")), null),
								gridCall(8, ROW, AgentToolNames.SET, map(), map("amount", new BigDecimal("3")), null),
								gridCall(9, ROW, AgentToolNames.ZOOM_OUT, map(), map(), null)};
		List<DraftStep> twice = alphaThen(again);
		List<DraftCall> thenRemoved = new ArrayList<>(List.of(again));
		thenRemoved.add(gridCall(10, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.REMOVE,
									map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName, AgentToolNames.ROW_KEY, "r1"), map(), null));
		List<DraftStep> removed = alphaThen(thenRemoved.toArray(new DraftCall[0]));
		List<AgentDrafts.ShownRecord> shown = AgentDrafts.saved(twice);

		String twiceMessage = AgentDrafts.compare(shown, pending(pendingRow("Alpha", 3))).message();
		String removedMessage = AgentDrafts.compare(AgentDrafts.saved(removed), List.of()).message();

		assertAll(() -> assertEquals(2, shown.size(), shown::toString),
					() -> assertEquals("A preview replay with the session's values would save the same 2 values as the session showed", twiceMessage),
					() -> assertFalse(removedMessage.contains("fewer"), removedMessage));
	}

	/** A session with no step that names a module cannot be drafted: it is refused {@code invalid}, saying why. */
	@Test
	void aSessionWithNoModuleIsRefusedInvalid() {
		AgentConversationClient client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		client.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of());

		AgentAnswer answer = DraftSessions.draftAnswer(client, null);

		assertAll(() -> assertEquals(AgentRefusal.INVALID, answer.code(), answer::toString),
					() -> assertEquals("The session cannot be drafted: No step names a module to draft a task in", answer.message()));
	}

	// helpers

	/**
	 * Replays the draft of steps as the principal, its user on the persistence as the gate puts it, and returns the
	 * replay decision's message.
	 */
	private String replay(List<DraftStep> steps) {
		return replay(TaskDraftBuilder.draft(c, principal.user(), null, steps), steps);
	}

	/**
	 * Replays a draft of steps as the principal, its user on the persistence as the gate puts it, and returns the
	 * replay decision's message.
	 */
	private String replay(TaskDraftBuilder.Built built, List<DraftStep> steps) {
		User agent = principal.user();
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(agent);
		DraftDecision decision;
		try {
			decision = AgentDrafts.replay(principal, built, steps, System.currentTimeMillis());
		}
		finally {
			persistence.setUser(u);
			persistence.begin();
		}
		assertEquals(AgentDrafts.REPLAY_DECISION, decision.code());
		return decision.message();
	}

	/** Makes an unanswered claim: opened new, of a kind, then the steps given, then saved. */
	private static List<DraftStep> claim(DraftCall... middle) {
		List<DraftStep> result = new ArrayList<>();
		result.add(new DraftCall(1, false, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN,
									map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME), null, false, null,
									Map.of(), Map.of(), List.of()));
		result.add(renumber(set("kind", DraftSessions.TRAVEL), 2));
		int sequence = 3;
		for (DraftCall call : middle) {
			result.add(renumber(call, sequence++));
		}
		result.add(renumber(call(AgentToolNames.SAVE, map()), sequence));
		return result;
	}

	/** Makes an unanswered {@code set} of a claim's field, numbered when the claim is made. */
	private static DraftCall set(String binding, Object value) {
		return call(AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value));
	}

	/** Makes an unanswered call of the claim's conversation, numbered when the claim is made. */
	private static DraftCall call(String tool, Map<String, Object> arguments) {
		Map<String, Object> withC = new LinkedHashMap<>(arguments);
		withC.put(AgentToolNames.CONVERSATION_KEY, CLAIM);
		return new DraftCall(0, false, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, tool, withC, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Returns a call with a sequence. */
	private static DraftCall renumber(DraftCall call, int sequence) {
		return new DraftCall(sequence, call.answered(), call.conversation(), call.openedFrom(), call.module(), call.document(), call.tool(), call.arguments(),
								call.refusal(), call.personConfirmed(), call.answerCode(), call.changes(), call.shown(), call.rows());
	}

	/**
	 * Returns what a session showed that named a grid fixture and added rows, each zoomed into, given a name and an
	 * amount and zoomed out of, then saved: the rows' names and amounts in pairs.
	 */
	private static List<AgentDrafts.ShownRecord> shownRows(String... namesAndAmounts) {
		List<DraftStep> span = new ArrayList<>();
		span.add(grid(1, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.OPEN, Map.of(AgentGridFixture.namePropertyName, "Week")));
		int sequence = 2;
		for (int i = 0; i < namesAndAmounts.length; i += 2) {
			span.add(grid(sequence++, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ADD, Map.of()));
			span.add(grid(sequence++, ROW, AgentToolNames.SET, Map.of("name", namesAndAmounts[i])));
			span.add(grid(sequence++, ROW, AgentToolNames.SET, Map.of("amount", new BigDecimal(namesAndAmounts[i + 1]))));
			span.add(grid(sequence++, ROW, AgentToolNames.ZOOM_OUT, Map.of()));
		}
		span.add(grid(sequence, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.SAVE, Map.of()));
		return AgentDrafts.saved(span);
	}

	/**
	 * Returns a grid fixture opened and given a row Alpha 1 (added, zoomed into, filled, zoomed out of), then the
	 * steps given from sequence 7, then saved. Each call shows what its answer changed, which is kept for the frame the
	 * next call acts on: an {@code add} or {@code zoomIn} shows the row's values as it is entered.
	 */
	private static List<DraftStep> alphaThen(DraftCall... middle) {
		List<DraftStep> result = new ArrayList<>();
		result.add(gridCall(1, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.OPEN, map(), map(AgentGridFixture.namePropertyName, "Week"), null));
		result.add(gridCall(2, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName),
								map("name", null, "amount", null), "r1"));
		result.add(gridCall(3, ROW, AgentToolNames.SET, map(), map("name", "Alpha"), null));
		result.add(gridCall(4, ROW, AgentToolNames.SET, map(), map("amount", new BigDecimal("1")), null));
		result.add(gridCall(5, ROW, AgentToolNames.ZOOM_OUT, map(), map(), null));
		result.add(gridCall(6, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.OBSERVE, map(), map(), null));
		result.addAll(List.of(middle));
		result.add(gridCall(7 + middle.length, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.SAVE, map(), map(), null));
		return result;
	}

	/** Makes an answered call of the grid fixture's conversation on a frame of a document, showing changes and any row it made. */
	private static DraftCall gridCall(int sequence, String document, String tool, Map<String, Object> arguments, Map<String, Object> changes, String made) {
		Map<String, Object> withC = new LinkedHashMap<>(arguments);
		withC.put(AgentToolNames.CONVERSATION_KEY, GRID);
		List<Map<String, Object>> rows = (made == null) ? List.of() : List.of(map("bizId", made));
		return new DraftCall(sequence, true, GRID, null, KITCHEN_SINK, document, tool, withC, null, false, null, changes, Map.of(), rows);
	}

	/** Returns the replay decision's message for a replay that would not save what the session showed. */
	private static String notSaved(String what) {
		return "A preview replay with the session's values would not save what the session showed: " + what +
				": check the steps that set them, as a value may come from what the session saw rather than what it typed";
	}

	/** Makes an answered call of the grid fixture's conversation on a frame of a document, showing changes. */
	private static DraftCall grid(int sequence, String document, String tool, Map<String, Object> changes) {
		return new DraftCall(sequence, true, GRID, null, KITCHEN_SINK, document, tool, map(AgentToolNames.CONVERSATION_KEY, GRID), null, false, null,
								changes, Map.of(), List.of());
	}

	/** Makes a replay's pending changes: one conversation's changed records. */
	@SafeVarargs
	private static List<Map<String, Object>> pending(Map<String, Object>... records) {
		return List.of(map(AgentToolNames.CHANGES_KEY, List.of(records)));
	}

	/** Makes a replayed row's changes: its name and amount. */
	private static Map<String, Object> pendingRow(String name, int amount) {
		return map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, ROW,
					AgentToolNames.VALUES_KEY, List.of(map(AgentToolNames.BINDING_KEY, "name", AgentToolNames.TO_KEY, name),
														map(AgentToolNames.BINDING_KEY, "amount", AgentToolNames.TO_KEY, Integer.valueOf(amount))));
	}

	/** Makes a map of names and values, in order. */
	private static Map<String, Object> map(Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}
}
