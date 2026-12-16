package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskInputType;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskZoomInStatement;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.kitchensink.domain.KitchenSink;
import modules.test.AbstractSkyveTest;

/**
 * How the draft builder ({@link TaskDraftBuilder}) folds rows of the same steps into a {@code forEach} over a
 * collection input, fed steps directly: rows filled in a conversation of their own, rows with zooms and rows inside
 * them, rows found from a query; and when it does not fold: rows of different steps, a row never left, a row a later
 * step names, a binding that is no collection. A value the same in every row stays outside the loop unless it is
 * {@code personal}; a collection's item is named after it.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class DraftFolderH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = AgentConversationClient.KITCHEN_SINK;
	private static final String GRID = "c-grid";
	private static final String ROWS = AgentGridFixture.rowsPropertyName;
	private static final String LINES = AgentGridFixture.linesPropertyName;

	/** Rows each filled in a conversation the {@code add} opened fold, each conversation's steps the loop's body. */
	@Test
	void rowsFilledInTheirOwnConversationsFold() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(open(1));
		int sequence = 2;
		for (String day : List.of("Mon", "Tue")) {
			String row = "c-" + day;
			steps.add(grid(sequence++, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, ROWS)));
			steps.add(rowSet(sequence++, row, "name", day));
			steps.add(rowSet(sequence++, row, "amount", new BigDecimal(sequence)));
		}
		steps.add(grid(sequence, AgentToolNames.OK, map()));

		TaskDraft draft = draft(steps);
		String xml = draft.xml();
		TaskForEachStatement loop = loop(draft);

		assertAll(() -> assertEquals(3, loop.getStatements().size(), xml),
					() -> assertEquals(List.of("name", "amount"), column(draft, ROWS), xml));
	}

	/**
	 * Rows with a zoom into another field and back, an inline row added and filled, and a row added deeper, fold: the
	 * zooms and adds inside a row are the loop's.
	 */
	@Test
	void rowsWithZoomsAndRowsInsideThemFold() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(open(1));
		int sequence = 2;
		for (String day : List.of("Mon", "Tue")) {
			steps.add(grid(sequence++, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, ROWS)));
			steps.add(grid(sequence++, AgentToolNames.ZOOM_IN, map(AgentToolNames.BINDING_KEY, "category")));
			steps.add(grid(sequence++, AgentToolNames.ZOOM_OUT, map()));
			int line = sequence++;
			steps.add(grid(line, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, LINES)));
			steps.add(grid(sequence++, AgentToolNames.SET, map(AgentToolNames.GRID_KEY, LINES, AgentToolNames.ROW_KEY, DraftCall.answerOf(line),
																AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, day)));
			steps.add(grid(sequence++, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, "deeper")));
			steps.add(grid(sequence++, AgentToolNames.ZOOM_OUT, map()));
			steps.add(grid(sequence++, AgentToolNames.ZOOM_OUT, map()));
		}

		TaskDraft draft = draft(steps);
		String xml = draft.xml();
		List<TaskStatement> body = loop(draft).getStatements();

		assertAll(() -> assertEquals(8, body.size(), xml),
					() -> assertTrue(body.get(1) instanceof TaskZoomInStatement, xml),
					() -> assertEquals(List.of("name"), column(draft, ROWS), xml));
	}

	/** A record each row finds from a query's rows is found in the loop, its term a column of the collection. */
	@Test
	void aRecordEachRowFindsIsFoundInTheLoop() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(new DraftCall(1, true, null, null, null, null, AgentToolNames.QUERY,
								map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixtureCategory.DOCUMENT_NAME), null, null, false, null,
								Map.of(), Map.of(), List.of(row("a", "A1"), row("b", "B1"))));
		steps.add(open(2));
		int sequence = 3;
		for (String bizId : List.of("a", "b")) {
			steps.add(grid(sequence++, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, ROWS)));
			steps.add(grid(sequence++, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, bizId)));
			steps.add(new DraftCall(sequence++, false, "c-" + bizId, null, KITCHEN_SINK, AgentFixtureCategory.DOCUMENT_NAME, AgentToolNames.OPEN,
									map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixtureCategory.DOCUMENT_NAME, "bizId", bizId),
									null, null, false, null, Map.of(), Map.of(), List.of()));
			steps.add(grid(sequence++, AgentToolNames.ZOOM_OUT, map()));
		}

		TaskDraft draft = draft(steps);
		String xml = draft.xml();

		assertAll(() -> assertEquals(List.of("name", "label"), column(draft, ROWS), xml),
					() -> assertEquals(TaskInputType.text, nested(draft, ROWS, "label").getType(), xml),
					() -> assertTrue(xml.contains("<where column=\"label\" op=\"equals\" expression=\"{el:row.label}\"/>"), xml));
	}

	/** A value the same in every row stays outside the loop, an input of its own, and the loop's decision says so. */
	@Test
	void aValueTheSameInEveryRowStaysOutside() {
		TaskDraft draft = draft(lines(new String[] {"Mon", "Tue"}, "amount", new BigDecimal("2.00"), new BigDecimal("2.00")));
		String xml = draft.xml();

		assertAll(() -> assertEquals(List.of("name"), column(draft, LINES), xml),
					() -> assertTrue(xml.contains("expression=\"{el:amount}\""), xml),
					() -> assertTrue(message(draft, "forEach").contains("amount had the same value in every row"), draft.decisions()::toString));
	}

	/** The saver's own identity, set in every row, stays an expression in the loop's body. */
	@Test
	void theSaversIdentityInEveryRowStaysAnExpression() {
		UserImpl saver = new UserImpl();
		saver.setId("user-1");
		saver.setName("jane");

		TaskDraft draft = TaskDraftBuilder.build(c, saver, null, lines(new String[] {"Mon", "Tue"}, "code", "user-1", "user-1"));
		String xml = draft.xml();

		assertAll(() -> assertEquals(List.of("name"), column(draft, LINES), xml),
					() -> assertTrue(xml.contains("binding=\"code\" expression=\"{USERID}\""), xml));
	}

	/** A {@code personal} value is a column even when it is the same in every row, and the collection is named personal. */
	@Test
	void aPersonalValueIsAColumnAndTheCollectionPersonal() {
		TaskDraft draft = draft(lines(new String[] {"Mon", "Tue"}, "pin", "1234", "1234"));
		String inputs = draft.decisions().stream().filter(d -> "inputs".equals(d.code())).map(DraftDecision::message).findFirst().orElse("");

		assertAll(() -> assertEquals(List.of("name", "pin"), column(draft, LINES), draft::xml),
					() -> assertTrue(inputs.contains("never lines"), inputs));
	}

	/** Rows of different steps are repeated one by one, and one decision says so, however many rows there are. */
	@Test
	void rowsOfDifferentStepsDoNotFold() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(open(1));
		steps.addAll(zoomedRow(2, "name", "Mon"));
		steps.addAll(zoomedRow(5, "amount", BigDecimal.ONE));
		steps.addAll(zoomedRow(8, "name", "Tue"));
		steps.addAll(zoomedRow(11, "amount", BigDecimal.TEN));

		TaskDraft draft = draft(steps);
		String xml = draft.xml();
		String made = draft.decisions().toString();

		assertAll(() -> assertFalse(xml.contains("<forEach"), xml),
					() -> assertTrue(message(draft, "notFolded").contains("are not all the same steps"), made),
					() -> assertEquals(1, decisions(draft, "notFolded"), made));
	}

	/**
	 * Rows are not folded when a row is never left, when the next row is in another conversation, or when a later step
	 * names a row's variable.
	 */
	@Test
	void rowsAreNotFoldedWhenTheLoopWouldNotBeTheirs() {
		List<DraftStep> neverLeft = List.of(open(1),
											grid(2, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, ROWS)), grid(3, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, "A")),
											grid(4, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, ROWS)), grid(5, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, "B")));
		List<DraftStep> elsewhere = new ArrayList<>(List.of(open(1)));
		elsewhere.addAll(zoomedRow(2, "name", "A"));
		elsewhere.add(new DraftCall(5, false, "c-other", null, KITCHEN_SINK, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ADD,
									map(AgentToolNames.CONVERSATION_KEY, "c-other", AgentToolNames.BINDING_KEY, ROWS), null, null, false, null,
									Map.of(), Map.of(), List.of()));
		List<DraftStep> usedLater = new ArrayList<>(List.of(open(1)));
		usedLater.addAll(zoomedRow(2, "name", "A"));
		usedLater.addAll(zoomedRow(5, "name", "B"));
		usedLater.add(grid(8, AgentToolNames.SELECT, map(AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, DraftCall.answerOf(5))));

		String once = draft(neverLeft).xml();
		String other = draft(elsewhere).xml();
		TaskDraft later = draft(usedLater);

		assertAll(() -> assertFalse(once.contains("<forEach"), once),
					() -> assertFalse(other.contains("<forEach"), other),
					() -> assertFalse(later.xml().contains("<forEach"), later::xml),
					() -> assertEquals(0, decisions(later, "notFolded"), later.decisions()::toString));
	}

	/**
	 * Rows on a binding that is no collection (an association, a document with no module, a document the module does
	 * not have) are repeated one by one, and a decision says why.
	 */
	@Test
	void rowsOnABindingThatIsNoCollectionDoNotFold() {
		List<DraftStep> association = new ArrayList<>(List.of(claim(1, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN)));
		List<DraftStep> noModule = new ArrayList<>(List.of(claim(1, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN)));
		List<DraftStep> noDocument = new ArrayList<>(List.of(claim(1, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN)));
		for (int sequence = 2; sequence < 6; sequence += 2) {
			association.add(claim(sequence, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.ADD));
			association.add(claim(sequence + 1, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.ZOOM_OUT));
			noModule.add(claim(sequence, null, AgentFixture.DOCUMENT_NAME, AgentToolNames.ADD));
			noModule.add(claim(sequence + 1, null, AgentFixture.DOCUMENT_NAME, AgentToolNames.ZOOM_OUT));
			noDocument.add(claim(sequence, KITCHEN_SINK, "NoSuchDocument", AgentToolNames.ADD));
			noDocument.add(claim(sequence + 1, KITCHEN_SINK, "NoSuchDocument", AgentToolNames.ZOOM_OUT));
		}

		assertAll(() -> assertTrue(message(draft(association), "notFolded").contains("category is not a collection of AgentFixture"), "association"),
					() -> assertTrue(message(draft(noModule), "notFolded").contains("is not a collection"), "no module"),
					() -> assertTrue(message(draft(noDocument), "notFolded").contains("is not a collection of NoSuchDocument"), "no document"));
	}

	/** A collection whose name does not end in s has items named after it with Item. */
	@Test
	void anItemOfACollectionNotEndingInSIsAnItem() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(new DraftCall(1, false, "c-sink", null, KITCHEN_SINK, KitchenSink.DOCUMENT_NAME, AgentToolNames.OPEN,
								map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, KitchenSink.DOCUMENT_NAME), null, null, false, null,
								Map.of(), Map.of(), List.of()));
		int sequence = 2;
		for (String text : List.of("one", "two")) {
			steps.add(sink(sequence++, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, KitchenSink.inlineGridPropertyName)));
			steps.add(new DraftCall(sequence++, false, "c-sink", null, KITCHEN_SINK, "InlineGrid", AgentToolNames.SET,
									map(AgentToolNames.CONVERSATION_KEY, "c-sink", AgentToolNames.BINDING_KEY, "constantDomain", AgentToolNames.VALUE_KEY, text),
									null, null, false, null, Map.of(), Map.of(), List.of()));
			steps.add(sink(sequence++, AgentToolNames.ZOOM_OUT, map()));
		}

		TaskDraft draft = draft(steps);

		assertEquals("inlineGridItem", loop(draft).getVar(), draft::xml);
	}

	/**
	 * A loop whose rows each run a task commits inside it, before the steps after it, so the draft is not confirmed
	 * preview.
	 */
	@Test
	void aLoopThatCommitsIsNotConfirmedPreview() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(open(1));
		int sequence = 2;
		for (String day : List.of("Mon", "Tue")) {
			steps.add(grid(sequence++, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, ROWS)));
			steps.add(grid(sequence++, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, day)));
			steps.add(new DraftCall(sequence++, false, null, null, null, null, AgentToolNames.RUN_TASK,
									map(AgentToolNames.TASK_KEY, "kitchensink.NewAgentFixture",
										AgentToolNames.INPUTS_KEY, map("kind", "Travel", "amount", new BigDecimal("1.00"), "reference", day)),
									null, null, false, null, Map.of(), Map.of(), List.of()));
			steps.add(grid(sequence++, AgentToolNames.ZOOM_OUT, map()));
		}

		TaskDraft draft = draft(steps);
		String xml = draft.xml();
		TaskMetaData task = draft.task();

		assertAll(() -> assertTrue(xml.contains("<forEach"), xml),
					() -> assertEquals(TaskEffect.creates, task.getEffect(), xml),
					() -> assertEquals(TaskConfirm.none, task.getConfirm(), xml));
	}

	// helpers

	/** Drafts steps for no saver. */
	private TaskDraft draft(List<DraftStep> steps) {
		return TaskDraftBuilder.build(c, null, null, steps);
	}

	/** Returns a draft's one top-level forEach. */
	private static TaskForEachStatement loop(TaskDraft draft) {
		for (TaskStatement statement : Objects.requireNonNull(draft.task().getSteps()).getStatements()) {
			if (statement instanceof TaskForEachStatement result) {
				return result;
			}
		}
		throw new AssertionError("no forEach in " + draft.xml());
	}

	/** Returns the names of a collection input's columns. */
	private static List<String> column(TaskDraft draft, String collection) {
		return collection(draft, collection).getInputs().stream().map(TaskInput::getName).toList();
	}

	/** Returns a collection input's column of a name. */
	private static TaskInput nested(TaskDraft draft, String collection, String name) {
		return collection(draft, collection).getInputs().stream().filter(i -> name.equals(i.getName())).findFirst()
				.orElseThrow(() -> new AssertionError(name + " in " + draft.xml()));
	}

	/** Returns the collection input of a name. */
	private static TaskInput collection(TaskDraft draft, String name) {
		TaskMetaData task = draft.task();
		return task.getInputs().stream().filter(i -> name.equals(i.getName())).findFirst().orElseThrow(() -> new AssertionError(name + " in " + draft.xml()));
	}

	/** Counts a draft's decisions of a code. */
	private static long decisions(TaskDraft draft, String code) {
		return draft.decisions().stream().filter(d -> code.equals(d.code())).count();
	}

	/** Returns the message of a draft's first decision of a code. */
	private static String message(TaskDraft draft, String code) {
		List<DraftDecision> decisions = draft.decisions();
		return decisions.stream().filter(d -> code.equals(d.code())).map(DraftDecision::message).findFirst().orElse("none: " + decisions);
	}

	/** Makes a grid fixture with inline lines, each named and given a value of a second binding. */
	private static List<DraftStep> lines(String[] names, String binding, Object... values) {
		List<DraftStep> result = new ArrayList<>();
		result.add(open(1));
		int sequence = 2;
		for (int i = 0; i < names.length; i++) {
			int add = sequence++;
			result.add(grid(add, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, LINES)));
			result.add(grid(sequence++, AgentToolNames.SET, map(AgentToolNames.GRID_KEY, LINES, AgentToolNames.ROW_KEY, DraftCall.answerOf(add),
																AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, names[i])));
			result.add(grid(sequence++, AgentToolNames.SET, map(AgentToolNames.GRID_KEY, LINES, AgentToolNames.ROW_KEY, DraftCall.answerOf(add),
																AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, values[i])));
		}
		result.add(grid(sequence, AgentToolNames.OK, map()));
		return result;
	}

	/** Makes a row added, zoomed into, given one value and zoomed out of: three steps from a sequence. */
	private static List<DraftStep> zoomedRow(int sequence, String binding, Object value) {
		return List.of(grid(sequence, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, ROWS)),
						grid(sequence + 1, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value)),
						grid(sequence + 2, AgentToolNames.ZOOM_OUT, map()));
	}

	/** Makes a query row: its bizId and its label. */
	private static Map<String, Object> row(String bizId, String label) {
		return map("bizId", bizId, AgentToolNames.VALUES_KEY, map("label", label));
	}

	/** Makes the unanswered {@code open} of a new grid fixture. */
	private static DraftCall open(int sequence) {
		return new DraftCall(sequence, false, GRID, null, KITCHEN_SINK, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.OPEN,
								map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentGridFixture.DOCUMENT_NAME), null, null, false, null,
								Map.of(), Map.of(), List.of());
	}

	/** Makes an unanswered call of the grid fixture's conversation. */
	private static DraftCall grid(int sequence, String tool, Map<String, Object> arguments) {
		Map<String, Object> withC = new LinkedHashMap<>(arguments);
		withC.put(AgentToolNames.CONVERSATION_KEY, GRID);
		return new DraftCall(sequence, false, GRID, null, KITCHEN_SINK, AgentGridFixture.DOCUMENT_NAME, tool, withC, null, null, false, null,
								Map.of(), Map.of(), List.of());
	}

	/** Makes an unanswered {@code set} of a row in a conversation of its own. */
	private static DraftCall rowSet(int sequence, String conversation, String binding, Object value) {
		return new DraftCall(sequence, false, conversation, GRID, KITCHEN_SINK, AgentGridFixtureRow.DOCUMENT_NAME, AgentToolNames.SET,
								map(AgentToolNames.CONVERSATION_KEY, conversation, AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value),
								null, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Makes an unanswered call of a claim's conversation, of a module and document; an add adds to its category. */
	private static DraftCall claim(int sequence, String module, String document, String tool) {
		Map<String, Object> arguments = AgentToolNames.OPEN.equals(tool) ?
											map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, document) :
											map(AgentToolNames.CONVERSATION_KEY, "c-claim", AgentToolNames.BINDING_KEY, "category");
		return new DraftCall(sequence, false, "c-claim", null, module, document, tool, arguments, null, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Makes an unanswered call of the kitchen sink's conversation. */
	private static DraftCall sink(int sequence, String tool, Map<String, Object> arguments) {
		Map<String, Object> withC = new LinkedHashMap<>(arguments);
		withC.put(AgentToolNames.CONVERSATION_KEY, "c-sink");
		return new DraftCall(sequence, false, "c-sink", null, KITCHEN_SINK, KitchenSink.DOCUMENT_NAME, tool, withC, null, null, false, null,
								Map.of(), Map.of(), List.of());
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
