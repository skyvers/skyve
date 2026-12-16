package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;

import modules.admin.domain.Contact;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * The draft builder ({@link TaskDraftBuilder}) fed steps directly: the unanswered calls the SAIL converter (S8) derives
 * from a script (no evidence, a lookup's record and an added row as {@link DraftCall#answerOf(int)} with the text that
 * chose a record in {@code shown}), a {@code personal} value, the saver's own identity, a step a source could not
 * carry, and steps it refuses.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class TaskDraftBuilderH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = AgentConversationClient.KITCHEN_SINK;
	private static final String CLAIM = "c-claim";
	private static final String GRID = "c-grid";

	/**
	 * An unanswered script (S8's shape): a claim whose category is the record a lookup's find picked by its text, then a
	 * grid fixture with three lines added and filled. Every value is an input; the category is found by the text that
	 * chose it; the three lines are a {@code forEach} over a collection input; no {@code {answer:n}} is left in it, and
	 * it parses and validates as a saved task.
	 */
	@Test
	void anUnansweredScriptDraftsInputsFindsAndALoop() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(call(1, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME)));
		steps.add(call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "kind", AgentToolNames.VALUE_KEY, "Travel")));
		steps.add(call(3, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.FIND, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.TEXT_KEY, "Fares")));
		steps.add(new DraftCall(4, false, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET,
								map(AgentToolNames.CONVERSATION_KEY, CLAIM, AgentToolNames.BINDING_KEY, "category", AgentToolNames.VALUE_KEY, DraftCall.answerOf(3)),
								null, false, null, Map.of(), Map.of("category", "Fares"), List.of()));
		steps.add(call(5, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "amount", AgentToolNames.VALUE_KEY, new BigDecimal("22.00"))));
		steps.add(call(6, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));
		steps.add(call(7, GRID, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.OPEN, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentGridFixture.DOCUMENT_NAME)));
		int sequence = 8;
		for (String line : List.of("A", "B", "C")) {
			int add = sequence++;
			steps.add(call(add, GRID, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, "lines")));
			steps.add(call(sequence++, GRID, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.SET,
							map(AgentToolNames.GRID_KEY, "lines", AgentToolNames.ROW_KEY, DraftCall.answerOf(add), AgentToolNames.BINDING_KEY, "name", AgentToolNames.VALUE_KEY, line)));
			steps.add(call(sequence++, GRID, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.SET,
							map(AgentToolNames.GRID_KEY, "lines", AgentToolNames.ROW_KEY, DraftCall.answerOf(add), AgentToolNames.BINDING_KEY, "amount",
								AgentToolNames.VALUE_KEY, new BigDecimal(add))));
		}
		steps.add(call(sequence, GRID, AgentGridFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));

		TaskDraft draft = TaskDraftBuilder.build(c, null, "ScriptedClaim", steps);
		String xml = draft.xml();
		TaskMetaData task = XMLMetaData.unmarshalTaskString(xml);
		List<String> inputs = task.getInputs().stream().map(TaskInput::getName).toList();
		TaskForEachStatement loop = forEach(task);

		assertAll(() -> assertEquals("ScriptedClaim", task.getName()),
					() -> assertEquals(List.of("kind", "category", "amount", "lines"), inputs, xml),
					() -> assertTrue(xml.contains("<find binding=\"category\" search=\"{el:category}\" variable=\"categoryId\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"category\" expression=\"{el:categoryId}\"/>"), xml),
					() -> assertEquals("lines", loop.getInput(), xml),
					() -> assertEquals(3, loop.getStatements().size(), xml),
					() -> assertTrue(xml.contains("expression=\"{el:line.name}\""), xml),
					() -> assertFalse(xml.contains("{answer:"), xml),
					() -> assertEquals(List.of(), draft.unresolved()),
					() -> assertEquals(List.of(), TaskValidator.validate(c, c.getModule(KITCHEN_SINK), task, TaskStore.saved)),
					() -> assertTrue(codes(draft).contains("forEach"), draft.decisions()::toString));
	}

	/**
	 * A {@code personal} value (a contact's name and email) is an input, named in the inputs decision as never to be a
	 * constant, and its value is nowhere in the draft.
	 */
	@Test
	void aPersonalValueIsAnInputAndNeverWritten() {
		List<DraftStep> steps = List.of(call(1, CLAIM, Contact.DOCUMENT_NAME, AgentToolNames.OPEN, map(AgentToolNames.MODULE_KEY, Contact.MODULE_NAME,
																										AgentToolNames.DOCUMENT_KEY, Contact.DOCUMENT_NAME)),
										call(2, CLAIM, Contact.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, Contact.namePropertyName,
																										AgentToolNames.VALUE_KEY, "Jane Citizen")),
										call(3, CLAIM, Contact.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, Contact.email1PropertyName,
																										AgentToolNames.VALUE_KEY, "jane@example.com")),
										call(4, CLAIM, Contact.DOCUMENT_NAME, AgentToolNames.OK, map()));

		TaskDraft draft = TaskDraftBuilder.build(c, u, null, steps);
		String xml = draft.xml();
		String inputs = message(draft, "inputs");

		assertAll(() -> assertFalse(xml.contains("Jane"), xml),
					() -> assertFalse(xml.contains("jane@"), xml),
					() -> assertTrue(inputs.contains("never name, email1, which hold personal data"), inputs));
	}

	/** The saver's own identity set as a value is written as an expression of whoever runs the task. */
	@Test
	void theSaversOwnIdentityIsAnExpression() {
		String userId = u.getId();
		List<DraftStep> steps = List.of(call(1, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK,
																											AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME)),
										call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, AgentFixture.referencePropertyName,
																											AgentToolNames.VALUE_KEY, userId)),
										call(3, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, AgentFixture.notesPropertyName,
																											AgentToolNames.VALUE_KEY, u.getContactId())),
										call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));

		TaskDraft draft = TaskDraftBuilder.build(c, u, null, steps);
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<set binding=\"reference\" expression=\"{USERID}\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"notes\" expression=\"{CONTACTID}\"/>"), xml),
					() -> assertFalse(xml.contains(userId), xml),
					() -> assertEquals(2, codes(draft).stream().filter("identity"::equals).count(), draft.decisions()::toString));
	}

	/**
	 * A step a source could not carry is an {@code <unresolved>} at its place and in the list, and the validator
	 * refuses the draft for it, and for nothing else.
	 */
	@Test
	void aStepASourceCouldNotCarryIsUnresolved() {
		List<DraftStep> steps = List.of(call(1, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK,
																											AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME)),
										new DraftUnresolved(2, "navigateMenu", "a menu has no statement"),
										call(3, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));

		TaskDraft draft = TaskDraftBuilder.build(c, null, null, steps);
		String xml = draft.xml();
		List<String> problems = TaskValidator.validate(c, c.getModule(KITCHEN_SINK), draft.task(), TaskStore.saved).stream().map(TaskProblem::code).toList();

		assertAll(() -> assertEquals(List.of(new DraftUnresolved(2, "navigateMenu", "a menu has no statement")), draft.unresolved()),
					() -> assertTrue(xml.contains("<unresolved step=\"navigateMenu\" reason=\"a menu has no statement\"/>"), xml),
					() -> assertEquals(List.of(TaskProblem.UNRESOLVED), problems));
	}

	/**
	 * The documentation names draftTask only for a draft it made, for a saver: a script's conversion, for none, says
	 * only how many steps it was drafted from.
	 */
	@Test
	void theDocumentationNamesDraftTaskOnlyForASaver() {
		List<DraftStep> steps = List.of(call(1, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK,
																											AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME)),
										call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));

		String bySaver = TaskDraftBuilder.build(c, u, null, steps).task().getDocumentation();
		String byScript = TaskDraftBuilder.build(c, null, null, steps).task().getDocumentation();

		assertAll(() -> assertEquals("Drafted by draftTask from 2 steps: review its decisions before it is saved.", bySaver),
					() -> assertEquals("Drafted from 2 steps: review its decisions before it is saved.", byScript));
	}

	/** The builder refuses no steps, steps out of order, and steps that name no module. */
	@Test
	void theBuilderRefusesStepsItCannotDraftFrom() {
		DraftCall first = call(1, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map());
		DraftCall second = call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map());
		DraftCall moduleless = new DraftCall(1, false, null, null, null, null, AgentToolNames.QUERY, map(), null, false, null, Map.of(), Map.of(), List.of());

		List<DraftStep> empty = List.of();
		List<DraftStep> backwards = List.of(second, first);
		List<DraftStep> withoutModule = List.of(moduleless);

		IllegalArgumentException none = assertThrows(IllegalArgumentException.class, () -> TaskDraftBuilder.build(c, null, null, empty));
		IllegalArgumentException outOfOrder = assertThrows(IllegalArgumentException.class, () -> TaskDraftBuilder.build(c, null, null, backwards));
		IllegalArgumentException noModule = assertThrows(IllegalArgumentException.class, () -> TaskDraftBuilder.build(c, null, null, withoutModule));

		assertAll(() -> assertEquals("There are no steps to draft a task from", none.getMessage()),
					() -> assertEquals("Step 1 comes after step 2: steps are in increasing sequence order", outOfOrder.getMessage()),
					() -> assertEquals("No step names a module to draft a task in", noModule.getMessage()));
	}

	// helpers

	/** Makes an unanswered call of a conversation on a kitchen sink or admin document. */
	private static DraftCall call(int sequence, String conversation, String document, String tool, Map<String, Object> arguments) {
		Map<String, Object> withC = new LinkedHashMap<>(arguments);
		String module = Contact.DOCUMENT_NAME.equals(document) ? Contact.MODULE_NAME : KITCHEN_SINK;
		if (! AgentToolNames.OPEN.equals(tool)) {
			withC.put(AgentToolNames.CONVERSATION_KEY, conversation);
		}
		return new DraftCall(sequence, false, conversation, null, module, document, tool, withC, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Makes a map of names and values, in order. */
	private static Map<String, Object> map(Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}

	/** Returns a draft's decision codes. */
	private static List<String> codes(TaskDraft draft) {
		return draft.decisions().stream().map(DraftDecision::code).toList();
	}

	/** Returns the message of a draft's one decision of a code. */
	private static String message(TaskDraft draft, String code) {
		return draft.decisions().stream().filter(d -> code.equals(d.code())).map(DraftDecision::message).findFirst().orElse("");
	}

	/** Returns a task's one top-level forEach. */
	private static TaskForEachStatement forEach(TaskMetaData task) {
		for (TaskStatement statement : Objects.requireNonNull(task.getSteps()).getStatements()) {
			if (statement instanceof TaskForEachStatement loop) {
				return loop;
			}
		}
		throw new AssertionError("no forEach");
	}
}
