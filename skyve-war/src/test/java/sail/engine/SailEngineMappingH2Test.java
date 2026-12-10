package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.InputStream;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.AgentService;
import org.skyve.agent.AgentTool;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import util.AbstractEngineSail;

/**
 * Tests that each grid, zoom and lookup step becomes the right tool call with the right arguments (plan_agent_mcp_2.md
 * P4), against a fake agent service that records the calls and answers with observations the test writes, so the
 * mapping is tested without the engine's grid tools. The documents are the Kitchen Sink's Ordered Grid Fixture (a
 * grid of rows, each with a name) and Agent Fixture (a category lookup), so the executor's metadata lookups are real.
 */
class SailEngineMappingH2Test extends AbstractEngineSail {
	// the fake's conversations (the second opened from a list grid), the fixture, its grid's row document and binding,
	// and the grid's rows
	private static final String C1 = "c1";
	private static final String C2 = "c2";
	private static final String FIXTURE = "OrderedGridFixture";
	private static final String ROW = "OrderedGridFixtureRow";
	private static final String ROWS = "rows";
	private static final String R1 = "r1";
	private static final String R2 = "r2";
	/** The steps that sign in and open the fixture. */
	private static final String OPEN = "<login user=\"admin\" password=\"admin\" /><navigateEdit module=\"kitchensink\" document=\"OrderedGridFixture\" />";
	/** The open call those steps make. */
	private static final String OPEN_CALL = "open {document=OrderedGridFixture, module=kitchensink}";

	/** The fake. */
	private final FakeAgentService fake = new FakeAgentService();
	/** The agent service from before the test. */
	private AgentService real;

	/**
	 * Records each call and answers with the next answer the test queued.
	 */
	private static final class FakeAgentService implements AgentService {
		/** Each call, as its tool and its sorted arguments. */
		private final List<String> calls = new ArrayList<>();
		/** The answers, in the order the calls take them. */
		private final Deque<AgentAnswer> answers = new ArrayDeque<>();

		@Override
		public AgentPrincipal authenticate(String token) {
			throw new UnsupportedOperationException("The executor builds its principal in-process");
		}

		@Override
		public List<AgentTool> tools(AgentPrincipal principal) {
			return List.of();
		}

		@Override
		public String instructions() {
			return "";
		}

		@Override
		public AgentAnswer call(AgentPrincipal principal, String tool, Map<String, Object> arguments) {
			calls.add(tool + ' ' + new TreeMap<>(arguments));
			return next(tool);
		}

		@Override
		public AgentAnswer confirm(AgentPrincipal principal, String id, String tool, Map<String, Object> arguments) {
			calls.add("confirm " + id + ' ' + tool + ' ' + new TreeMap<>(arguments));
			return next(tool);
		}

		@Override
		public AgentAnswer answer(AgentPrincipal principal, String id, String code, String tool, Map<String, Object> arguments) {
			calls.add("answer " + id + ' ' + code + ' ' + tool + ' ' + new TreeMap<>(arguments));
			return next(tool);
		}

		/**
		 * Takes the next answer.
		 *
		 * @param tool the tool called, for the failure
		 * @return the answer
		 */
		private AgentAnswer next(String tool) {
			AgentAnswer result = answers.poll();
			if (result == null) {
				throw new IllegalStateException("The test queued no answer for " + tool);
			}
			return result;
		}

		/**
		 * Queues results.
		 *
		 * @param results the results, in order
		 */
		@SafeVarargs
		final void answer(Map<String, Object>... results) {
			for (Map<String, Object> result : results) {
				answers.add(new AgentAnswer(result, null, null));
			}
		}

		/**
		 * Queues a refusal of invalid input.
		 *
		 * @param message the refusal's message
		 */
		void refuse(String message) {
			answers.add(new AgentAnswer(null, AgentRefusal.INVALID, message));
		}
	}

	@BeforeEach
	void fake() {
		user("admin", "admin");
		real = AgentServiceStaticSingleton.get();
		AgentServiceStaticSingleton.set(fake);
	}

	@AfterEach
	void real() {
		AgentServiceStaticSingleton.set(real);
	}

	/**
	 * Makes an observation.
	 *
	 * @param c the conversation
	 * @param document the document shown
	 * @param zoom the zoom path, empty at the root
	 * @param grids the grids shown
	 * @return the observation
	 */
	@SafeVarargs
	private static Map<String, Object> observation(String c, String document, List<String> zoom, Map<String, Object>... grids) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("c", c);
		result.put("module", "kitchensink");
		result.put("document", document);
		result.put("fields", List.of(Map.of("binding", "name")));
		result.put("actions", List.of(Map.of("name", "Delete", "confirm", "Delete this?")));
		result.put("grids", List.of(grids));
		if (! zoom.isEmpty()) {
			result.put("zoom", zoom);
		}
		result.put("messages", List.of());
		return result;
	}

	/**
	 * Makes the fixture's root observation, with its grid of two rows.
	 *
	 * @param inline whether the grid is edited in place
	 * @param bizIds the rows' bizIds
	 * @return the observation
	 */
	private static Map<String, Object> root(boolean inline, String... bizIds) {
		List<Map<String, Object>> rows = new ArrayList<>();
		for (String bizId : bizIds) {
			String name = R1.equals(bizId) ? "First" : (R2.equals(bizId) ? "Second" : "");
			rows.add(Map.of("bizId", bizId, "description", name, "values", Map.of("name", name)));
		}
		Map<String, Object> grid = new LinkedHashMap<>();
		grid.put("binding", ROWS);
		grid.put("kind", "dataGrid");
		grid.put("inline", Boolean.valueOf(inline));
		grid.put("columns", List.of(Map.of("binding", "name")));
		grid.put("rows", rows);
		return observation(C1, FIXTURE, List.of(), grid);
	}

	/**
	 * Makes the observation of a zoomed-in row.
	 *
	 * @return the observation
	 */
	private static Map<String, Object> frame() {
		return observation(C1, ROW, List.of(ROWS));
	}

	/**
	 * Adds a field's value to an observation, as get answers it.
	 *
	 * @param observation the observation
	 * @param value the value
	 * @return the observation with the value
	 */
	private static Map<String, Object> withValue(Map<String, Object> observation, Object value) {
		Map<String, Object> result = new LinkedHashMap<>(observation);
		result.put("value", value);
		return result;
	}

	/**
	 * Wraps steps in an automation run under Assert.
	 *
	 * @param steps the steps
	 * @return the SAIL
	 */
	private static String automation(String... steps) {
		return automationUnder("Assert", steps);
	}

	/**
	 * Wraps steps in an automation run under a test strategy.
	 *
	 * @param strategy the strategy
	 * @param steps the steps
	 * @return the SAIL
	 */
	private static String automationUnder(String strategy, String... steps) {
		return "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"" + strategy + "\" xmlns=\"http://www.skyve.org/xml/sail\">" +
				"<interaction name=\"Test\"><method>" + OPEN + String.join("", steps) + "</method></interaction></automation>";
	}

	/**
	 * Runs steps that must all pass.
	 *
	 * @param steps the steps after the sign in and open
	 * @return the run
	 */
	private EngineRun run(String... steps) {
		EngineRun result = engineString("mapping", automation(steps));
		assertNull(result.failure(), result.table() + "\n" + fake.calls);
		return result;
	}

	/**
	 * Lists the confirmations the steps of a run met, each as the table describes it.
	 *
	 * @param run the run
	 * @return each hold, described
	 */
	private static List<String> holds(EngineRun run) {
		return run.steps().stream().flatMap(step -> step.holds().stream()).map(EngineStepResult.Hold::describe).toList();
	}

	/**
	 * Returns the answer of a call that asked a question.
	 *
	 * @param question the question
	 * @return the answer
	 */
	private static AgentAnswer asking(AgentQuestion question) {
		return new AgentAnswer(null, AgentAnswer.QUESTION_PENDING, "Answer", null, null, question);
	}

	@Test
	void aDataGridsNewRowAndZoomsAreFramesOfTheConversation() {
		fake.answer(root(false, R1, R2),
					frame(),
					frame(),
					withValue(frame(), "Row one"),
					root(false, R1, R2, "r3"),
					frame(),
					root(false, R1, R2, "r3"),
					frame(),
					root(false, R1, "r3"),
					Map.of("saved", Boolean.TRUE, "bizId", "f1"));
		EngineRun run = run("<dataGridNew binding=\"rows\" />",
							"<dataEnter binding=\"name\" value=\"Row one\" />",
							"<testValue binding=\"name\" value=\"Row one\" />",
							"<zoomOut />",
							"<dataGridZoom binding=\"rows\" row=\"1\" />",
							"<zoomOut />",
							"<dataGridZoom binding=\"rows\" rowContaining=\"Second\" />",
							"<remove />",
							"<ok />");
		assertEquals(List.of(OPEN_CALL,
								"add {binding=rows, c=c1}",
								"set {binding=name, c=c1, value=Row one}",
								"get {binding=name, c=c1}",
								"zoomOut {c=c1}",
								"zoomIn {binding=rows, c=c1, row=r2}",
								"zoomOut {c=c1}",
								"zoomIn {binding=rows, c=c1, row=r2}",
								"remove {c=c1}",
								"ok {c=c1, confirmed=true}"),
						fake.calls, run.table());
	}

	@Test
	void okEndsTheConversationAndPopsItsContexts() {
		fake.answer(root(false, R1), frame(), Map.of("saved", Boolean.TRUE, "bizId", "f1"));
		EngineRun run = engineString("mapping", automation("<dataGridZoom binding=\"rows\" row=\"0\" />", "<ok />", "<save />"));
		assertAll(() -> assertEquals(List.of(OPEN_CALL, "zoomIn {binding=rows, c=c1, row=r1}", "ok {c=c1, confirmed=true}"), fake.calls),
					() -> assertEquals("IllegalStateException: <save/> has no context: navigate to a view first", run.steps().get(4).reason()));
	}

	@Test
	void selectAndRemoveNameTheRowByItsBizId() {
		fake.answer(root(false, R1, R2), root(false, R1, R2), root(false, R2));
		run("<dataGridSelect binding=\"rows\" rowContaining=\"Second\" />", "<dataGridRemove binding=\"rows\" row=\"0\" />");
		assertEquals(List.of(OPEN_CALL, "select {binding=rows, c=c1, row=r2}", "remove {binding=rows, c=c1, row=r1}"), fake.calls);
	}

	@Test
	void anInlineGridsCellsAreSetAndReadInTheRow() {
		Map<String, Object> added = root(true, R1, "new1");
		fake.answer(root(true, R1), added, added, added, added);
		EngineRun run = run("<dataGridNew binding=\"rows\" />",
							"<dataEnter binding=\"name\" value=\"Inline\" />",
							"<testValue binding=\"name\" value=\"\" />",
							"<dataGridEdit binding=\"rows\" row=\"0\" />",
							"<testValue binding=\"name\" value=\"First\" />",
							"<dataEnter binding=\"name\" value=\"Changed\" />");
		assertEquals(List.of(OPEN_CALL,
								"add {binding=rows, c=c1}",
								"set {c=c1, values=[{binding=name, value=Inline, grid=rows, row=new1}]}",
								"set {c=c1, values=[{binding=name, value=Changed, grid=rows, row=r1}]}"),
						fake.calls, run.table());
	}

	@Test
	void aRowBeyondTheObservedRowsIsReadWithTheRowsTool() {
		Map<String, Object> truncated = root(false, R1);
		@SuppressWarnings("unchecked")
		Map<String, Object> grid = new LinkedHashMap<>(((List<Map<String, Object>>) truncated.get("grids")).get(0));
		grid.put("truncated", Boolean.TRUE);
		truncated.put("grids", List.of(grid));
		// rows answers the observation, with the page in its grid
		Map<String, Object> pageGrid = Map.of("binding", ROWS, "total", Long.valueOf(2),
												"rows", List.of(Map.of("bizId", "r9", "description", "Far", "values", Map.of("name", "Far"))));
		Map<String, Object> page = observation(C1, FIXTURE, List.of(), pageGrid);
		fake.answer(truncated, page, frame());
		run("<dataGridZoom binding=\"rows\" rowContaining=\"Far\" />");
		assertEquals(List.of(OPEN_CALL, "rows {binding=rows, c=c1, limit=200, offset=0}", "zoomIn {binding=rows, c=c1, row=r9}"), fake.calls);
	}

	@Test
	void aListGridThatOpensAnotherConversationPushesItsRoot() {
		Map<String, Object> listGrid = Map.of("name", "fixtures", "query", "qModelLookupValues", "kind", "listGrid",
												"rows", List.of(Map.of("bizId", "f2", "description", "Other", "values", Map.of())));
		Map<String, Object> other = observation(C2, FIXTURE, List.of());
		other.put("openedFrom", C1);
		fake.answer(observation(C1, FIXTURE, List.of(), listGrid),
					other,
					Map.of("cancelled", Boolean.TRUE),
					observation(C1, FIXTURE, List.of(), listGrid));
		EngineRun run = run("<listGridZoom module=\"kitchensink\" query=\"qModelLookupValues\" row=\"0\" />",
							"<cancel />",
							"<save testSuccess=\"false\" />");
		assertEquals(List.of(OPEN_CALL,
								"zoomIn {binding=fixtures, c=c1, row=f2}",
								"cancel {c=c2}",
								"save {c=c1, confirmed=true}"),
						fake.calls, run.table());
	}

	@Test
	void aListGridThatContinuesTheConversationPushesAFrame() {
		Map<String, Object> listGrid = Map.of("name", "fixtures", "query", "qModelLookupValues", "kind", "listGrid", "rows", List.of());
		fake.answer(observation(C1, FIXTURE, List.of(), listGrid), observation(C1, FIXTURE, List.of("fixtures")), observation(C1, FIXTURE, List.of(), listGrid));
		run("<listGridNew module=\"kitchensink\" query=\"qModelLookupValues\" />", "<zoomOut />");
		assertEquals(List.of(OPEN_CALL, "add {binding=fixtures, c=c1}", "zoomOut {c=c1}"), fake.calls);
	}

	@Test
	void okInAContinuingListGridsRecordGoesBackToTheRecordBelow() {
		Map<String, Object> listGrid = Map.of("name", "fixtures", "query", "qModelLookupValues", "kind", "listGrid", "rows", List.of());
		fake.answer(observation(C1, FIXTURE, List.of(), listGrid),
					observation(C1, FIXTURE, List.of("fixtures")),
					Map.of("saved", Boolean.TRUE, "bizId", "n1", "c", C1),
					observation(C1, FIXTURE, List.of(), listGrid),
					root(false));
		EngineRun run = run("<listGridNew module=\"kitchensink\" query=\"qModelLookupValues\" />",
							"<ok />",
							"<testSuccess />",
							"<save testSuccess=\"false\" />");
		assertEquals(List.of(OPEN_CALL,
								"add {binding=fixtures, c=c1}",
								"ok {c=c1, confirmed=true}",
								"observe {c=c1}",
								"save {c=c1, confirmed=true}"),
						fake.calls, run.table());
	}

	@Test
	void aLookupsNewAndEditAreFrames() {
		fake.answer(root(false), observation(C1, "LookupDescription", List.of("category")), root(false),
					observation(C1, "LookupDescription", List.of("category")), root(false));
		run("<lookupDescriptionNew binding=\"category\" />", "<zoomOut />", "<lookupDescriptionEdit binding=\"category\" />", "<zoomOut />");
		assertEquals(List.of(OPEN_CALL, "add {binding=category, c=c1}", "zoomOut {c=c1}", "zoomIn {binding=category, c=c1}", "zoomOut {c=c1}"),
						fake.calls);
	}

	@Test
	void aDeleteIsConfirmedWithTheSameArguments() {
		fake.answer(root(false));
		fake.answers.add(new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Confirm", null,
											new AgentConfirmation("k1", "Delete this?", "Delete"), null));
		fake.answer(Map.of("deleted", Boolean.TRUE));
		EngineRun run = run("<delete />");
		assertAll(() -> assertEquals(List.of(OPEN_CALL, "delete {c=c1, confirmed=true}", "confirm k1 delete {c=c1, confirmed=true}"), fake.calls),
					() -> assertEquals(List.of("view confirmation held by delete on Delete (Delete this?): confirmed",
												"delete held by delete on Delete (Delete this?): confirmed"),
										holds(run), run.table()));
	}

	@Test
	void anyHeldOperationIsConfirmedWithTheSameToolAndArguments() {
		fake.answer(root(false));
		fake.answers.add(new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Confirm", null,
											new AgentConfirmation("k2", "Run this?", "Hold"), null));
		fake.answer(root(false));
		EngineRun run = run("<action name=\"Hold\" />");
		assertAll(() -> assertEquals(List.of(OPEN_CALL, "action {c=c1, confirmed=true, name=Hold}", "confirm k2 action {c=c1, confirmed=true, name=Hold}"),
										fake.calls),
					() -> assertEquals(List.of("human action held by action on Hold (Run this?): confirmed"), holds(run), run.table()));
	}

	@Test
	void aReplayHeldAgainIsConfirmedAgain() {
		fake.answer(root(false));
		fake.answers.add(new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Confirm", null,
											new AgentConfirmation("k1", "Run Hold?", "Hold"), null));
		// the replay reached a second run, so the engine holds it again with the count raised
		fake.answers.add(new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Confirm", null,
											new AgentConfirmation("k2", "Run Hold (2 times)?", "Hold"), null));
		fake.answer(root(false));
		EngineRun run = run("<action name=\"Hold\" />");
		assertAll(() -> assertEquals(List.of(OPEN_CALL,
												"action {c=c1, confirmed=true, name=Hold}",
												"confirm k1 action {c=c1, confirmed=true, name=Hold}",
												"confirm k2 action {c=c1, confirmed=true, name=Hold}"),
										fake.calls),
					() -> assertEquals(List.of("human action held by action on Hold (Run Hold?): confirmed",
												"human action held by action on Hold (Run Hold (2 times)?): confirmed"),
										holds(run), run.table()));
	}

	@Test
	void aCallStillHeldAfterTheMostConfirmationsFailsTheStep() {
		fake.answer(root(false));
		for (int i = 0; i < 6; i++) {
			fake.answers.add(new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Confirm", null,
												new AgentConfirmation("k" + i, "Run Hold?", "Hold"), null));
		}
		EngineRun held = engineString("mapping", automation("<action name=\"Hold\" />"));
		String reason = held.steps().get(2).reason();
		assertTrue(Objects.requireNonNull(reason).endsWith("The engine held action again after 5 confirmations: Run Hold?"), held.table());
	}

	@Test
	void aCallStillAskingAfterTheMostQuestionsFailsTheStep() {
		fake.answer(root(false));
		for (int i = 0; i < 21; i++) {
			fake.answers.add(asking(new AgentQuestion("q" + i, "Hold", "Go on?", List.of("OK", "CANCEL"), List.of("CANCEL"))));
		}
		EngineRun asked = engineString("mapping", automation("<action name=\"Hold\" />"));
		String reason = asked.steps().get(2).reason();
		List<String> calls = fake.calls;
		assertAll(() -> assertTrue(Objects.requireNonNull(reason).endsWith("The engine asked action again after 20 answers: Go on?"), asked.table()),
					() -> assertEquals("answer q19 OK action {c=c1, confirmed=true, name=Hold}", calls.get(calls.size() - 1)));
	}

	@Test
	void aQuestionWithoutTheButtonTheStepChoosesFailsTheStep() {
		fake.answer(root(false));
		fake.answers.add(asking(new AgentQuestion("q1", "Hold", "Go on?", List.of("NO"), List.of())));
		EngineRun asked = engineString("mapping", automation("<action name=\"Hold\" />"));
		String reason = asked.steps().get(2).reason();
		assertTrue(Objects.requireNonNull(reason).endsWith("The question has no Yes or OK button: [NO]"), asked.table());
	}

	@Test
	void anOkThatGoesOnWithNoRecordBelowFails() {
		fake.answer(root(false), Map.of("saved", Boolean.TRUE, "bizId", "f1", "c", C1));
		EngineRun run = engineString("mapping", automation("<ok />"));
		String reason = run.steps().get(2).reason();
		assertTrue(Objects.requireNonNull(reason).endsWith("The engine went back to the record below, but no context shows it"), run.table());
	}

	@Test
	void anActionNotForAgentsFailsTheStep() {
		fake.answer(root(false));
		fake.answers.add(new AgentAnswer(null, AgentRefusal.NOT_FOR_AGENTS, "Never is not for agents"));
		EngineRun never = engineString("mapping", automation("<action name=\"Never\" />"));
		String reason = never.steps().get(2).reason();
		assertAll(() -> assertEquals(Outcome.FAILED, never.steps().get(2).outcome(), never.table()),
					() -> assertTrue(Objects.requireNonNull(reason).contains("notForAgents: Never is not for agents"), reason));
	}

	@Test
	void aDeclinedDeleteCallsNothing() {
		fake.answer(root(false));
		EngineRun run = run("<delete confirm=\"false\" />");
		assertAll(() -> assertEquals(List.of(OPEN_CALL), fake.calls),
					() -> assertEquals(List.of("view confirmation held by delete on Delete (Delete this?): declined"), holds(run), run.table()));
	}

	@Test
	void aHeldActionTheStepDeclinesIsNeverConfirmedAndTheConversationIsChecked() {
		// the open, the observation before the call, the hold, the observation after it
		fake.answer(root(false), root(false));
		fake.answers.add(new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Confirm", null,
											new AgentConfirmation("k1", "Run Hold?", "Hold"), null));
		fake.answer(root(false));
		EngineRun run = run("<action name=\"Hold\" confirm=\"false\" />", "<testSuccess />");
		assertAll(() -> assertEquals(List.of(OPEN_CALL,
												"observe {c=c1}",
												"action {c=c1, confirmed=true, name=Hold}",
												"observe {c=c1}"),
										fake.calls),
					() -> assertEquals(List.of("human action held by action on Hold (Run Hold?): declined"), holds(run), run.table()));
	}

	@Test
	void aStepThatDeclinesAndMeetsNoConfirmationFails() {
		fake.answer(root(false), root(false), root(false));
		EngineRun run = engineString("mapping", automation("<action name=\"Hold\" confirm=\"false\" />"));
		String reason = run.steps().get(2).reason();
		assertAll(() -> assertEquals(Outcome.FAILED, run.steps().get(2).outcome(), run.table()),
					() -> assertTrue(Objects.requireNonNull(reason).startsWith("IllegalStateException: Nothing was held or asked for <action/> to decline: "), reason),
					() -> assertEquals(List.of(), holds(run), run.table()));
	}

	@Test
	void everyStepWithConfirmButRemoveFailsWhenItDeclinesAndNothingIsHeld() {
		// each step's tool, its steps, and the answers it takes after the open: a zoom's frame and the observation before;
		// both browsers always ask before a Remove, so declining it calls nothing and passes
		Map<String, List<String>> steps = new LinkedHashMap<>();
		steps.put("action", List.of("<action name=\"Hold\" confirm=\"false\" />"));
		steps.put("save", List.of("<save confirm=\"false\" />"));
		steps.put("ok", List.of("<ok confirm=\"false\" />"));
		steps.put("zoomOut", List.of("<dataGridZoom binding=\"rows\" row=\"0\" />", "<zoomOut confirm=\"false\" />"));
		steps.put("remove", List.of("<dataGridZoom binding=\"rows\" row=\"0\" />", "<remove confirm=\"false\" />"));
		Map<String, String> reasons = new LinkedHashMap<>();
		for (Map.Entry<String, List<String>> step : steps.entrySet()) {
			fake.calls.clear();
			fake.answers.clear();
			boolean zooms = step.getValue().size() > 1;
			fake.answer(root(false, R1));
			if (zooms) {
				fake.answer(frame());
			}
			// the observation before the call, and the call's answer, which is no hold
			fake.answer(zooms ? frame() : root(false, R1), zooms ? frame() : root(false, R1));
			EngineRun run = engineString("mapping", automation(step.getValue().toArray(String[]::new)));
			EngineStepResult last = run.steps().get(run.steps().size() - 1);
			reasons.put(step.getKey(), last.outcome() + " " + last.reason() + " " + last.holds());
		}
		String nothing = "FAILED IllegalStateException: Nothing was held or asked for <";
		assertEquals(List.of(nothing + "action/> to decline: it answered with the messages [] []",
								nothing + "save/> to decline: it answered with the messages [] []",
								nothing + "ok/> to decline: it answered with the messages [] []",
								nothing + "zoomOut/> to decline: it answered with the messages [] []",
								"PASSED null [Hold[kind=VIEW_CONFIRMATION, tool=remove, subject=Remove, message=the browsers ask before every Remove, answer=DECLINED]]"),
						List.copyOf(reasons.values()), reasons.toString());
	}

	@Test
	void aDeclineThatCannotObserveTheConversationFails() {
		fake.answer(root(false));
		fake.refuse("No view");
		EngineRun run = engineString("mapping", automation("<action name=\"Hold\" confirm=\"false\" />"));
		assertEquals("IllegalStateException: The view cannot be observed: invalid: No view", run.steps().get(2).reason(), run.table());
	}

	@Test
	void aDeclinedHoldThatLeftTheConversationChangedFails() {
		Map<String, Object> changed = root(false);
		changed.put("messages", List.of(Map.of("severity", "info", "text", "It ran")));
		fake.answer(root(false), root(false));
		fake.answers.add(new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Confirm", null,
											new AgentConfirmation("k1", "Run Hold?", "Hold"), null));
		fake.answer(changed);
		EngineRun run = engineString("mapping", automation("<action name=\"Hold\" confirm=\"false\" />"));
		String reason = run.steps().get(2).reason();
		assertAll(() -> assertEquals(Outcome.FAILED, run.steps().get(2).outcome(), run.table()),
					() -> assertEquals("IllegalStateException: <action/> declined its hold but the conversation changed", reason, run.table()),
					() -> assertEquals(List.of("human action held by action on Hold (Run Hold?): declined"), holds(run), run.table()));
	}

	@Test
	void aZoomInWidgetIsAFrame() {
		fake.answer(root(false), frame(), root(false));
		EngineRun run = run("<zoomIn binding=\"rows\" />", "<zoomOut />");
		assertAll(() -> assertEquals(List.of(OPEN_CALL, "zoomIn {binding=rows, c=c1}", "zoomOut {c=c1}"), fake.calls),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED),
										run.steps().stream().map(EngineStepResult::outcome).toList()));
	}

	@Test
	void aDeclinedSaveOkOrRemoveCallsNothing() {
		List<Map<String, Object>> confirming = List.of(Map.of("name", "Save", "confirm", "Save this?"),
														Map.of("name", "OK", "confirm", "Save and close?"),
														Map.of("name", "Remove", "confirm", "Remove this row?"));
		Map<String, Object> root = root(false, R1);
		root.put("actions", confirming);
		Map<String, Object> zoomed = frame();
		zoomed.put("actions", confirming);
		fake.answer(root, zoomed);
		EngineRun run = run("<save confirm=\"false\" />", "<dataGridZoom binding=\"rows\" row=\"0\" />", "<remove confirm=\"false\" />", "<ok confirm=\"false\" />");
		assertAll(() -> assertEquals(List.of(OPEN_CALL, "zoomIn {binding=rows, c=c1, row=r1}"), fake.calls),
					() -> assertEquals(List.of("view confirmation held by save on Save (Save this?): declined",
															"view confirmation held by remove on Remove (Remove this row?): declined",
															"view confirmation held by ok on OK (Save and close?): declined"), holds(run), run.table()));
	}

	@Test
	void dataGridEditZoomsIntoARowOfAGridNotEditedInPlace() {
		fake.answer(root(false, R1, R2), frame());
		run("<dataGridEdit binding=\"rows\" row=\"1\" />");
		assertEquals(List.of(OPEN_CALL, "zoomIn {binding=rows, c=c1, row=r2}"), fake.calls);
	}

	@Test
	void aNewRowThatNeitherZoomsNorShowsFails() {
		fake.answer(root(true, R1), root(true, R1));
		EngineRun run = engineString("mapping", automation("<dataGridNew binding=\"rows\" />"));
		assertEquals("IllegalStateException: <dataGridNew/> on [rows] neither zoomed in nor showed a new row", run.steps().get(2).reason(), run.table());
	}

	@Test
	void aListGridRowIsSelectedOnAnEditView() {
		// a document's default list is named by the document; a collection value is matched as the tools answer it
		Map<String, Object> listGrid = Map.of("name", "fixtures", "query", FIXTURE, "kind", "listGrid",
												"rows", List.of(Map.of("bizId", "f2", "description", "Other", "values", Map.of(ROWS, List.of()))));
		fake.answer(observation(C1, FIXTURE, List.of(), listGrid), observation(C1, FIXTURE, List.of(), listGrid));
		run("<listGridSelect module=\"kitchensink\" document=\"OrderedGridFixture\" row=\"0\" />");
		assertEquals(List.of(OPEN_CALL, "select {binding=fixtures, c=c1, row=f2}"), fake.calls);
	}

	@Test
	void aViewsGridRowsAreCountedFromAFreshObservation() {
		Map<String, Object> modelGrid = Map.of("name", "modelled", "model", "M", "kind", "listGrid", "rows", List.of());
		Map<String, Object> withModel = root(false, R1, R2);
		withModel.put("grids", List.of(((List<?>) withModel.get("grids")).get(0), modelGrid));
		fake.answer(root(false, R1, R2), root(false, R1, R2), root(false, R1, R2), withModel, truncated());
		EngineRun run = engineString("mapping", automation("<testGridRows binding=\"rows\" minRows=\"2\" maxRows=\"2\" />",
															"<testGridRows binding=\"rows\" rowContaining=\"Second\" minRows=\"1\" maxRows=\"1\" />",
															"<testGridRows module=\"kitchensink\" document=\"OrderedGridFixture\" model=\"M\" maxRows=\"0\" />",
															"<testGridRows binding=\"rows\" minRows=\"1\" />"));
		assertAll(() -> assertEquals(List.of(OPEN_CALL, "observe {c=c1}", "observe {c=c1}", "observe {c=c1}", "observe {c=c1}"), fake.calls),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED),
										outcomes(run), run.table()));
	}

	@Test
	void aRowOnALaterPageOfTheRowsToolIsFound() {
		Map<String, Object> first = observation(C1, FIXTURE, List.of(), Map.of("binding", ROWS, "total", Long.valueOf(2),
																				"rows", List.of(Map.of("bizId", "r8", "description", "Near", "values", Map.of("name", "Near")))));
		Map<String, Object> second = observation(C1, FIXTURE, List.of(), Map.of("binding", ROWS, "total", Long.valueOf(2),
																				"rows", List.of(Map.of("bizId", "r9", "description", "Far", "values", Map.of("name", "Far")))));
		fake.answer(truncated(), first, second, frame());
		run("<dataGridZoom binding=\"rows\" rowContaining=\"Far\" />");
		assertEquals(List.of(OPEN_CALL,
								"rows {binding=rows, c=c1, limit=200, offset=0}",
								"rows {binding=rows, c=c1, limit=200, offset=1}",
								"zoomIn {binding=rows, c=c1, row=r9}"),
						fake.calls);
	}

	@Test
	void aRowNoGridShowsFails() {
		fake.answer(root(false, R1, R2));
		EngineRun run = engineString("mapping", automation("<dataGridSelect binding=\"rows\" rowContaining=\"Nowhere\" />"));
		assertEquals("IllegalStateException: [rows] has no row containing 'Nowhere'", run.steps().get(2).reason(), run.table());
	}

	@Test
	void testFailureLooksForAnErrorMessageInTheAnswer() {
		Map<String, Object> saved = root(false, R1);
		saved.put("messages", List.of(Map.of("severity", "error", "summary", "Boom"), Map.of("severity", "info", "summary", "Fine"), Map.of("summary", "Plain")));
		fake.answer(root(false, R1), saved);
		EngineRun run = engineString("mapping", automation("<save testSuccess=\"false\" />", "<testFailure message=\"Boom\" />", "<testFailure message=\"Fine\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					() -> assertEquals(List.of(OPEN_CALL, "save {c=c1, confirmed=true}"), fake.calls));
	}

	@Test
	void aRefusalBeforeTestFailureFailsOnlyAStepThatMustRead() {
		Map<String, Object> listGrid = Map.of("name", "fixtures", "query", "qModelLookupValues", "kind", "listGrid", "rows", List.of());
		fake.answer(root(false, R1));
		fake.refuse("No room");
		EngineRun added = engineString("mapping", automation("<dataGridNew binding=\"rows\" />", "<testFailure message=\"No room\" />"));
		fake.answer(observation(C1, FIXTURE, List.of(), listGrid));
		fake.refuse("No list");
		EngineRun listed = engineString("mapping", automation("<listGridNew module=\"kitchensink\" query=\"qModelLookupValues\" />", "<testFailure />"));
		fake.answer(truncated());
		fake.refuse("No rows");
		EngineRun paged = engineString("mapping", automation("<dataGridSelect binding=\"rows\" rowContaining=\"Far\" />", "<testFailure />"));
		fake.answer(root(false, R1));
		fake.refuse("No view");
		EngineRun counted = engineString("mapping", automation("<testGridRows binding=\"rows\" minRows=\"1\" />", "<testFailure />"));
		fake.answer(root(false, R1));
		fake.refuse("No value");
		EngineRun read = engineString("mapping", automation("<testValue binding=\"name\" value=\"x\" />", "<testFailure />"));
		fake.answer(root(false, R1));
		fake.refuse("No query");
		EngineRun queried = engineString("mapping", automation("<navigateList module=\"kitchensink\" document=\"OrderedGridFixture\" />",
																"<testGridRows minRows=\"1\" />",
																"<testFailure />"));
		fake.answer(root(false, R1));
		fake.refuse("No search");
		EngineRun searched = engineString("mapping", automation("<lookupDescriptionAutoComplete binding=\"category\" search=\"Ta\" />", "<testFailure />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(added), added.table()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(listed), listed.table()),
					() -> assertEquals("IllegalStateException: The rows cannot be read: invalid: No rows", paged.steps().get(2).reason(), paged.table()),
					() -> assertEquals("IllegalStateException: The view cannot be observed: invalid: No view", counted.steps().get(2).reason(), counted.table()),
					() -> assertEquals("IllegalStateException: [name] cannot be read: invalid: No value", read.steps().get(2).reason(), read.table()),
					() -> assertEquals("IllegalStateException: The list cannot be read: invalid: No query", queried.steps().get(3).reason(), queried.table()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(searched), searched.table()));
	}

	@Test
	void anInlineCellsComboIsMatchedByCodeOrLabelFromItsColumnsOptions() {
		Map<String, Object> cells = root(true, R1, "new1");
		@SuppressWarnings("unchecked")
		Map<String, Object> grid = new LinkedHashMap<>(((List<Map<String, Object>>) cells.get("grids")).get(0));
		grid.put("columns", List.of(Map.of("binding", "name", "options", List.of(Map.of("code", "first", "description", "The first"),
																					Map.of("code", "second", "description", "The second"))),
									Map.of("binding", "kind")));
		cells.put("grids", List.of(grid));
		fake.answer(root(true, R1), cells, cells, cells);
		EngineRun run = engineString("mapping", automationUnder("Verify",
																"<dataGridNew binding=\"rows\" />",
																"<dataEnter binding=\"name\" value=\"second\" match=\"code\" />",
																"<dataEnter binding=\"name\" value=\"The first\" match=\"label\" />",
																"<dataEnter binding=\"kind\" value=\"x\" match=\"code\" />"));
		assertAll(() -> assertEquals(List.of(OPEN_CALL,
												"add {binding=rows, c=c1}",
												"set {c=c1, values=[{binding=name, value=second, grid=rows, row=new1}]}",
												"set {c=c1, values=[{binding=name, value=first, grid=rows, row=new1}]}"),
										fake.calls, run.table()),
					// a column with no options (a dynamic domain's) has nothing to match
					() -> assertEquals(List.of("dataEnter"), opCodes(run, Outcome.NOT_SUPPORTED), run.table()),
					() -> assertEquals(List.of(), opCodes(run, Outcome.FAILED), run.table()));
	}

	@Test
	void anInlineCellsOptionsAndLookupsAreNotYetSupported() {
		Map<String, Object> cells = root(true, R1, "new1");
		@SuppressWarnings("unchecked")
		Map<String, Object> grid = new LinkedHashMap<>(((List<Map<String, Object>>) cells.get("grids")).get(0));
		grid.put("columns", List.of(Map.of("binding", "name", "options", List.of(Map.of("code", "First", "description", "The first"))),
									Map.of("binding", "category", "lookup", Boolean.TRUE)));
		cells.put("grids", List.of(grid));
		fake.answer(root(true, R1), cells, cells, withValue(cells, "Top"));
		EngineRun run = engineString("mapping", automationUnder("Verify",
																"<dataGridNew binding=\"rows\" />",
																"<dataEnter binding=\"name\" value=\"0\" />",
																"<dataEnter binding=\"category\" value=\"Taxi\" />",
																"<lookupDescriptionPick binding=\"category\" row=\"0\" />",
																"<testValue binding=\"name\" value=\"\" />",
																"<testSuccess />",
																"<testGridRows binding=\"rows\" minRows=\"2\" />",
																"<testValue binding=\"name\" value=\"Top\" />"));
		assertAll(() -> assertEquals(List.of("dataEnter", "dataEnter", "lookupDescriptionPick"), opCodes(run, Outcome.NOT_SUPPORTED), run.table()),
					() -> assertEquals(List.of(OPEN_CALL, "add {binding=rows, c=c1}", "observe {c=c1}", "get {binding=name, c=c1}"), fake.calls),
					() -> assertEquals(List.of(), opCodes(run, Outcome.FAILED), run.table()));
	}

	@Test
	void anImplicitAttributeShowsItsValueAsText() {
		fake.answer(root(false, R1), withValue(root(false, R1), "Key 1"));
		run("<testValue binding=\"bizKey\" value=\"Key 1\" />");
		assertEquals(List.of(OPEN_CALL, "get {binding=bizKey, c=c1}"), fake.calls);
	}

	@Test
	void aListIsCountedThroughEveryPageOfTheQueryTool() {
		Map<String, Object> first = Map.of("rows", List.of(Map.of("bizId", R1, "bizKey", "First", "values", Map.of("name", "First"))), "more", Boolean.TRUE);
		Map<String, Object> second = Map.of("rows", List.of(Map.of("bizId", R2, "bizKey", "Second", "values", Map.of("name", "Second"))));
		fake.answer(root(false, R1), first, second);
		run("<navigateList module=\"kitchensink\" document=\"OrderedGridFixture\" />", "<testGridRows minRows=\"2\" maxRows=\"2\" />");
		assertEquals(List.of(OPEN_CALL,
								"query {document=OrderedGridFixture, limit=100, module=kitchensink, start=0}",
								"query {document=OrderedGridFixture, limit=100, module=kitchensink, start=1}"),
						fake.calls);
	}

	@Test
	void anInlineRowTheViewNoLongerShowsFails() {
		fake.answer(root(true, R1), root(true, R1, "new1"), root(true, R1));
		EngineRun run = engineString("mapping", automation("<dataGridNew binding=\"rows\" />",
															"<dataEnter binding=\"name\" value=\"Inline\" />",
															"<testValue binding=\"name\" value=\"Inline\" />"));
		assertEquals("IllegalStateException: [rows] no longer shows the row new1", run.steps().get(4).reason(), run.table());
	}

	/**
	 * An upload to a binding attaches the file the step names, with its name and the type its name gives, and an attach
	 * that answers with the field still empty fails the step, though nothing was refused.
	 */
	@Test
	void anUploadIsAttachAndFailsWhenTheFieldIsLeftEmpty() {
		fake.answer(root(false, R1), root(false, R1));
		EngineRun run = engineString("mapping", automation("<upload binding=\"name\" file=\"sail/files/sail-upload.txt\" />"));
		String attach = (fake.calls.size() > 1) ? fake.calls.get(1) : "";
		assertAll(() -> assertTrue(attach.startsWith("attach {base64="), fake.calls::toString),
					() -> assertTrue(attach.endsWith(", binding=name, c=c1, contentType=text/plain, fileName=sail-upload.txt}"), attach),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					() -> assertTrue(run.steps().get(2).reason().endsWith("<upload/> to [name] finished but the field holds no file"),
										run.steps().get(2).reason()));
	}

	/**
	 * An upload whose file is on the classpath but cannot be read fails its step with why, and attaches nothing.
	 */
	@Test
	void anUploadOfAFileThatCannotBeReadFails() {
		fake.answer(root(false, R1));
		String unreadable = "sail/files/unreadable.txt";
		Thread thread = Thread.currentThread();
		ClassLoader loader = thread.getContextClassLoader();
		thread.setContextClassLoader(new ClassLoader(loader) {
			@Override
			@SuppressWarnings("resource") // the caller, the executor, closes the stream
			public InputStream getResourceAsStream(String name) {
				if (! unreadable.equals(name)) {
					return super.getResourceAsStream(name);
				}
				return new InputStream() {
					@Override
					public int read() throws IOException {
						throw new IOException("unreadable");
					}
				};
			}
		});
		EngineRun run;
		try {
			run = engineString("mapping", automation("<upload binding=\"name\" file=\"" + unreadable + "\" />"));
		}
		finally {
			thread.setContextClassLoader(loader);
		}
		assertAll(() -> assertEquals(List.of(OPEN_CALL), fake.calls),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					() -> assertEquals("MetaDataException: <upload /> file sail/files/unreadable.txt cannot be read", run.steps().get(2).reason()));
	}

	/**
	 * Makes the fixture's root observation with a grid that shows only some of its rows.
	 *
	 * @return the observation
	 */
	private static Map<String, Object> truncated() {
		Map<String, Object> result = root(false, R1);
		@SuppressWarnings("unchecked")
		Map<String, Object> grid = new LinkedHashMap<>(((List<Map<String, Object>>) result.get("grids")).get(0));
		grid.put("truncated", Boolean.TRUE);
		result.put("grids", List.of(grid));
		return result;
	}

	/**
	 * Returns each step's outcome, in order.
	 *
	 * @param run the run
	 * @return the outcomes
	 */
	private static List<Outcome> outcomes(EngineRun run) {
		return run.steps().stream().map(EngineStepResult::outcome).toList();
	}

	/**
	 * A filtered list grid on an edit view is read with the rows tool, its filter and page by page, to find the row a
	 * later step names; an implicit column (the business key) is filtered as text.
	 */
	@Test
	void aFilteredListGridIsReadPageByPageWithItsFilter() {
		Map<String, Object> listGrid = Map.of("name", "fixtures", "query", FIXTURE, "kind", "listGrid", "rows", List.of());
		Map<String, Object> near = Map.of("name", "fixtures", "query", FIXTURE, "kind", "listGrid", "total", Long.valueOf(2),
											"rows", List.of(Map.of("bizId", "f8", "description", "Near", "values", Map.of("name", "Near"))));
		Map<String, Object> far = Map.of("name", "fixtures", "query", FIXTURE, "kind", "listGrid", "total", Long.valueOf(2),
											"rows", List.of(Map.of("bizId", "f9", "description", "Far", "values", Map.of("name", "Far"))));
		fake.answer(observation(C1, FIXTURE, List.of(), listGrid),
					observation(C1, FIXTURE, List.of(), near),
					observation(C1, FIXTURE, List.of(), near),
					observation(C1, FIXTURE, List.of(), far),
					observation(C1, FIXTURE, List.of(), listGrid));
		run("<listGridFilter module=\"kitchensink\" document=\"OrderedGridFixture\" column=\"bizKey\" value=\"a\" />",
			"<listGridSelect module=\"kitchensink\" document=\"OrderedGridFixture\" rowContaining=\"Far\" />");
		String filter = "filter=[{binding=bizKey, op=contains, value=a}]";
		assertEquals(List.of(OPEN_CALL,
								"rows {binding=fixtures, c=c1, " + filter + ", limit=200, offset=0}",
								"rows {binding=fixtures, c=c1, " + filter + ", limit=200, offset=0}",
								"rows {binding=fixtures, c=c1, " + filter + ", limit=200, offset=1}",
								"select {binding=fixtures, c=c1, row=f9}"),
						fake.calls);
	}

	/**
	 * A list grid of a model cannot be filtered: its columns' attributes are not known, so a filter's text cannot be
	 * read as their values. The engine is not called.
	 */
	@Test
	void aFilterOnAListGridOfAModelIsNotSupported() {
		Map<String, Object> modelGrid = Map.of("name", "modelled", "model", "M", "kind", "listGrid", "rows", List.of());
		fake.answer(observation(C1, FIXTURE, List.of(), modelGrid));
		EngineRun run = engineString("mapping", automationUnder("Verify", "<listGridFilter module=\"kitchensink\" document=\"OrderedGridFixture\" model=\"M\" column=\"name\" value=\"x\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED), outcomes(run), run.table()),
					() -> assertEquals("not yet supported: listGridFilter on a list grid of a model, whose columns are not known", run.steps().get(2).reason()),
					() -> assertEquals(List.of(OPEN_CALL), fake.calls));
	}
}
