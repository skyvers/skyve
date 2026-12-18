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
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.model.AbstractAttribute;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskInputType;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Document;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentFrameFixtureNote;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * How the draft builder ({@link TaskDraftBuilder}) reads each kind of call, fed steps directly: refused calls, questions
 * and confirmations, a file, a {@code get}, a record chosen from a {@code query}'s rows, an existing record, rows the
 * task added, task runs, the shapes of a {@code set}, a value the view already showed or showed elsewhere, the saver's
 * identity, and the validator's problems. Each test states one rule and fails on its own.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class DraftReaderH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = AgentConversationClient.KITCHEN_SINK;
	private static final String CLAIM = "c-claim";
	private static final String GRID = "c-grid";
	private static final String NOTE = "c-note";
	private static final String CATEGORY = AgentFixtureCategory.DOCUMENT_NAME;

	/** The session's values of the last draft's inputs, by name. */
	private Map<String, Object> values = Map.of();

	/** A refused call changed nothing: it is left out, and a decision names it. */
	@Test
	void aRefusedCallIsLeftOutAndSaysSo() {
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								refused(2, CLAIM, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "reference", AgentToolNames.VALUE_KEY, "A"), AgentRefusal.INVALID),
								set(3, CLAIM, "reference", "B"),
								call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));
		String xml = draft.xml();

		assertAll(() -> assertEquals(1, count(xml, "<set binding=\"reference\""), xml),
					() -> assertEquals(List.of(Integer.valueOf(2)), decision(draft, "refused").calls()));
	}

	/**
	 * A call refused for a question the agent then answered is drafted as the call, asked again of whoever runs the
	 * task; an answer with no question pending drafts nothing.
	 */
	@Test
	void aQuestionTheAgentAnsweredIsTheCallAskedAgain() {
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								refused(2, CLAIM, AgentToolNames.ACTION, map(AgentToolNames.NAME_KEY, "Approve"), AgentAnswer.QUESTION_PENDING),
								call(3, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.ANSWER, map(AgentToolNames.CODE_KEY, "yes")),
								call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.ANSWER, map(AgentToolNames.CODE_KEY, "again")));
		String xml = draft.xml();

		assertAll(() -> assertEquals(1, count(xml, "<action name=\"Approve\"/>"), xml),
					() -> assertEquals(List.of(Integer.valueOf(2), Integer.valueOf(3)), decision(draft, "question").calls()),
					() -> assertTrue(decision(draft, "question").message().contains("answered yes"), draft.decisions()::toString));
	}

	/**
	 * A task run that asked a question the agent answered is drafted as the call, and, as the log kept none of the
	 * inputs a call that asked a question sent, a decision says the call has none of them, never silently.
	 */
	@Test
	void aTaskRunThatAskedAQuestionSaysItsInputsWereNotKept() {
		DraftCall asked = new DraftCall(2, true, null, null, null, null, AgentToolNames.RUN_TASK, map(AgentToolNames.TASK_KEY, "kitchensink.NewAgentFixture"),
										AgentAnswer.QUESTION_PENDING, false, null, Map.of(), Map.of(), List.of());
		DraftCall answer = new DraftCall(3, true, null, null, null, null, AgentToolNames.ANSWER, map(AgentToolNames.ID_KEY, "q-1", AgentToolNames.CODE_KEY, "yes"),
											null, false, null, Map.of(), Map.of(), List.of());
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME), asked, answer);
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<call task=\"kitchensink.NewAgentFixture\""), xml),
					() -> assertEquals(List.of(Integer.valueOf(2), Integer.valueOf(3)), decision(draft, "callInputs").calls()),
					() -> assertTrue(decision(draft, "callInputs").message().contains("kept none of the inputs"), draft.decisions()::toString));
	}

	/**
	 * A person's answer a call carried, and a person's confirmation, are decisions; the confirmation makes the task
	 * confirmed {@code human}.
	 */
	@Test
	void aPersonsAnswerAndConfirmationAreDecisions() {
		DraftCall answered = new DraftCall(2, true, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.ACTION,
											withC(CLAIM, map(AgentToolNames.NAME_KEY, "Approve")), null, false, "approve", Map.of(), Map.of(), List.of());
		DraftCall confirmed = new DraftCall(3, true, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.SAVE,
											withC(CLAIM, map()), null, true, null, Map.of(), Map.of(), List.of());
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME), answered, confirmed);

		assertAll(() -> assertEquals(List.of(Integer.valueOf(2)), decision(draft, "question").calls()),
					() -> assertEquals(List.of(Integer.valueOf(3)), decision(draft, "confirmed").calls()),
					() -> assertEquals(TaskConfirm.human, draft.task().getConfirm()));
	}

	/** A file attached is a content input the caller sends; an attach naming no field drafts nothing. */
	@Test
	void aFileAttachedIsAContentInput() {
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.ATTACH,
										map(AgentToolNames.BINDING_KEY, "receipt", AgentContent.FILE_NAME_KEY, "receipt.pdf", AgentContent.SIZE_KEY, Long.valueOf(3))),
								call(3, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.ATTACH, map(AgentContent.FILE_NAME_KEY, "nowhere.pdf")));
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<set binding=\"receipt\" expression=\"{el:receipt}\"/>"), xml),
					() -> assertEquals(TaskInputType.content, input(draft, "receipt").getType()),
					() -> assertFalse(xml.contains("nowhere"), xml),
					() -> assertEquals(List.of(Integer.valueOf(2)), decision(draft, "input").calls()));
	}

	/**
	 * A {@code get} a later call uses is a variable the later call reads; a {@code get} nothing uses is offered as an
	 * output; a value that stands for a call with no variable cannot be drafted.
	 */
	@Test
	void aGetALaterCallUsesIsAVariable() {
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.GET, map(AgentToolNames.BINDING_KEY, "reference")),
								set(3, CLAIM, "notes", DraftCall.answerOf(2)),
								call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.GET, map(AgentToolNames.BINDING_KEY, "amountTax")),
								call(5, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.GET, map()),
								set(6, CLAIM, "internalCode", DraftCall.answerOf(1)));
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<get binding=\"reference\" variable=\"reference\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"notes\" expression=\"{el:reference}\"/>"), xml),
					() -> assertTrue(decision(draft, "output").message().startsWith("amountTax was worked out"), draft.decisions()::toString),
					() -> assertEquals(1, count(xml, "<get "), xml),
					() -> assertEquals(List.of(new DraftUnresolved(6, AgentToolNames.SET, "internalCode is set to what an earlier step answered, which the draft does not keep")),
										draft.unresolved()));
	}

	/**
	 * A record opened from a {@code query}'s rows is found again by the one column only it had among them, a list
	 * {@code find} whose term is an input, never by its bizId.
	 */
	@Test
	void aRecordFromAQueryIsFoundByTheColumnOnlyItHad() {
		TaskDraft draft = build(query(1, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY),
										row("a", "name", "Fares", "kind", "travel"), row("b", "name", "Meals", "kind", "travel")),
								openRecord(2, CLAIM, CATEGORY, "a"),
								call(3, CLAIM, CATEGORY, AgentToolNames.OK, map()));
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<where column=\"name\" op=\"equals\" expression=\"{el:name}\"/>"), xml),
					() -> assertTrue(xml.contains("bizId=\"{el:agentFixtureCategoryId}\""), xml),
					() -> assertFalse(xml.contains("\"a\""), xml),
					() -> assertEquals("Fares", values.get("name")),
					() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(2)), decision(draft, "rowFinder").calls()));
	}

	/** When no one column singles the row out, two do. */
	@Test
	void twoColumnsFindARowNoOneColumnFinds() {
		TaskDraft draft = build(query(1, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY),
										row("a", "name", "Fares", "kind", "travel"), row("b", "name", "Fares", "kind", "office"),
										row("c", "name", "Meals", "kind", "travel")),
								openRecord(2, CLAIM, CATEGORY, "a"));
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<where column=\"name\" op=\"equals\""), xml),
					() -> assertTrue(xml.contains("<where column=\"kind\" op=\"equals\""), xml),
					() -> assertTrue(decision(draft, "rowFinder").message().contains("by name and kind"), draft.decisions()::toString));
	}

	/**
	 * A record chosen from rows nothing singles out whose business key a find cannot search (a claim's is made by code),
	 * or chosen by a call's answer with no text shown, or from a query with no module, or with neither a query nor a
	 * document, cannot be found again: it is unresolved. (Decision 185 finds a record whose key can be searched by it:
	 * see {@code DraftKeyFinderH2Test}.)
	 */
	@Test
	void aRecordNoColumnSinglesOutIsUnresolved() {
		Map<String, Object> list = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY);
		Map<String, Object> claims = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME);
		TaskDraft draft = build(query(1, claims, row("a", "kind", "Travel"), row("b", "kind", "Travel")),
								openRecord(2, CLAIM, AgentFixture.DOCUMENT_NAME, "a"),
								query(3, list),
								openRecord(4, "c-two", CATEGORY, DraftCall.answerOf(3)),
								query(5, map(AgentToolNames.DOCUMENT_KEY, CATEGORY), row("d", "name", "Fares")),
								openRecord(6, "c-three", CATEGORY, "d"),
								query(7, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK), row("e", "name", "Fares")),
								openRecord(8, "c-four", CATEGORY, "e"));

		List<DraftUnresolved> unresolved = draft.unresolved();

		assertEquals(List.of(Integer.valueOf(2), Integer.valueOf(4), Integer.valueOf(6), Integer.valueOf(8)), sequences(unresolved), unresolved::toString);
	}

	/**
	 * A query's filter is the {@code find}'s terms (an {@code isNull} term with no value), the list named by its query;
	 * a filter a task cannot write ({@code in}, an unknown operator, a term that is not one) is unresolved, as is a
	 * query the module does not have.
	 */
	@Test
	void aQuerysFilterIsTheFindsTerms() {
		List<Object> filter = List.of(map(AgentToolNames.BINDING_KEY, "kind", AgentToolNames.OP_KEY, "equals", AgentToolNames.VALUE_KEY, "travel"),
										map(AgentToolNames.BINDING_KEY, "taxRate", AgentToolNames.OP_KEY, "null"));
		TaskDraft draft = build(query(1, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.QUERY_KEY, "qAgentFixtureCategories", AgentToolNames.FILTER_KEY, filter),
										row("a", "name", "Fares")),
								openRecord(2, CLAIM, CATEGORY, "a"),
								query(3, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY, AgentToolNames.FILTER_KEY,
												List.of(map(AgentToolNames.BINDING_KEY, "kind", AgentToolNames.OP_KEY, "in", AgentToolNames.VALUE_KEY, List.of("travel")))),
										row("b", "name", "Meals")),
								openRecord(4, "c-in", CATEGORY, "b"),
								query(5, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY, AgentToolNames.FILTER_KEY,
												List.of(map(AgentToolNames.BINDING_KEY, "kind", AgentToolNames.OP_KEY, "near"))),
										row("c", "name", "Taxis")),
								openRecord(6, "c-op", CATEGORY, "c"),
								query(7, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY, AgentToolNames.FILTER_KEY, List.of("kind")),
										row("d", "name", "Hotels")),
								openRecord(8, "c-term", CATEGORY, "d"),
								query(9, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.QUERY_KEY, "qNoSuchQuery"), row("e", "name", "Parking")),
								openRecord(10, "c-query", CATEGORY, "e"));
		String xml = draft.xml();
		List<DraftUnresolved> unresolved = draft.unresolved();

		assertAll(() -> assertTrue(xml.contains("query=\"qAgentFixtureCategories\""), xml),
					() -> assertTrue(xml.contains("<where column=\"kind\" op=\"equals\" expression=\"{el:kind}\"/>"), xml),
					() -> assertTrue(xml.contains("<where column=\"taxRate\" op=\"null\"/>"), xml),
					() -> assertTrue(decision(draft, "rowFinder").message().contains("by the query's filter"), draft.decisions()::toString),
					() -> assertEquals(List.of(Integer.valueOf(4), Integer.valueOf(6), Integer.valueOf(8), Integer.valueOf(10)), sequences(unresolved),
										unresolved::toString));
	}

	/**
	 * A row's column that is not a plain attribute of the list's document (an association, a column the document does
	 * not have, a document the module does not have) is a text input; one that does not resolve at all is a decision,
	 * as its input cannot be marked personal from metadata.
	 */
	@Test
	void aColumnThatIsNoPlainAttributeIsAText() {
		List<Integer> unresolvable = List.of(Integer.valueOf(3), Integer.valueOf(5));
		TaskDraft draft = build(query(1, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME),
										row("a", "category", "Fares"), row("b", "category", "Meals")),
								openRecord(2, CLAIM, AgentFixture.DOCUMENT_NAME, "a"),
								query(3, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY), row("c", "label", "x"), row("d", "label", "y")),
								openRecord(4, "c-label", CATEGORY, "c"),
								query(5, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, "NoSuchDocument"), row("e", "name", "x"), row("f", "name", "y")),
								openRecord(6, "c-none", CATEGORY, "e"));

		assertAll(() -> assertEquals(TaskInputType.text, input(draft, "category").getType()),
					() -> assertEquals(TaskInputType.text, input(draft, "label").getType()),
					() -> assertEquals(TaskInputType.text, input(draft, "name").getType()),
					() -> assertEquals(unresolvable, draft.decisions().stream().filter(d -> "column".equals(d.code())).flatMap(d -> d.calls().stream()).toList(),
										draft.decisions()::toString));
	}

	/**
	 * A value is marked personal from metadata wherever it reaches one: a list column whose dotted binding ends at a
	 * {@code personal} attribute, a lookup's text when the record's business key is {@code personal}, and a task run's
	 * input bound to a {@code personal} attribute. Here the kitchen sink's metadata is made so for the test only.
	 */
	@Test
	void personalValuesAreMarkedFromMetadata() {
		Document claim = c.getModule(KITCHEN_SINK).getDocument(c, AgentFixture.DOCUMENT_NAME);
		DocumentImpl category = (DocumentImpl) c.getModule(KITCHEN_SINK).getDocument(c, CATEGORY);
		AbstractAttribute kind = (AbstractAttribute) Objects.requireNonNull(claim.getAttribute(AgentFixture.kindPropertyName));
		AbstractAttribute name = (AbstractAttribute) Objects.requireNonNull(category.getAttribute(AgentFixtureCategory.namePropertyName));
		Sensitivity kindWas = kind.getSensitivity();
		Sensitivity nameWas = name.getSensitivity();
		Sensitivity keyWas = category.getBizKeySensitity();
		TaskDraft draft;
		try {
			kind.setSensitivity(Sensitivity.personal);
			name.setSensitivity(Sensitivity.personal);
			category.setBizKeySensitity(Sensitivity.personal);
			draft = build(query(1, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME),
									row("a", "category.name", "Fares"), row("b", "category.name", "Meals")),
							openRecord(2, CLAIM, AgentFixture.DOCUMENT_NAME, "a"),
							new DraftCall(3, true, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET,
											withC(CLAIM, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.VALUE_KEY, "cat-2")), null, false, null,
											Map.of(), Map.of("category", "Meals"), List.of()),
							runTask(4, map(AgentToolNames.TASK_KEY, "kitchensink.NewAgentFixture", AgentToolNames.INPUTS_KEY,
											map("kind", "travel", "amount", new BigDecimal("2.00")))));
		}
		finally {
			kind.setSensitivity(kindWas);
			name.setSensitivity(nameWas);
			category.setBizKeySensitity(keyWas);
		}
		String inputs = decision(draft, "inputs").message();
		int never = inputs.indexOf("; never ");
		int which = inputs.indexOf(", which hold personal data");
		Set<String> personal = (never < 0) || (which < never) ? Set.of() : Set.of(inputs.substring(never + 8, which).split(", "));

		assertEquals(Set.of("name", "category", "kind"), personal, inputs);
	}

	/**
	 * A list column shows a record by its business key's text when it is an association or a dotted binding ending at
	 * {@code bizKey}, so its input is marked personal when that document's business key is, as a lookup's text is (a
	 * column named {@code biz...} itself never finds a row). Here the kitchen sink's category's business key is made so
	 * for the test only.
	 */
	@Test
	void aColumnShowingAPersonalBusinessKeyIsMarked() {
		DocumentImpl category = (DocumentImpl) c.getModule(KITCHEN_SINK).getDocument(c, CATEGORY);
		Sensitivity keyWas = category.getBizKeySensitity();
		TaskDraft draft;
		try {
			category.setBizKeySensitity(Sensitivity.personal);
			draft = build(query(1, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME),
									row("a", "category", "Fares"), row("b", "category", "Meals")),
							openRecord(2, CLAIM, AgentFixture.DOCUMENT_NAME, "a"),
							query(3, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME),
									row("c", "category." + Bean.BIZ_KEY, "Taxis"), row("d", "category." + Bean.BIZ_KEY, "Hotels")),
							openRecord(4, "c-claim", AgentFixture.DOCUMENT_NAME, "c"));
		}
		finally {
			category.setBizKeySensitity(keyWas);
		}
		String inputs = decision(draft, "inputs").message();
		int never = inputs.indexOf("; never ");
		int which = inputs.indexOf(", which hold personal data");
		Set<String> personal = (never < 0) || (which < never) ? Set.of() : Set.of(inputs.substring(never + 8, which).split(", "));

		assertEquals(Set.of("category", Bean.BIZ_KEY), personal, inputs);
	}

	/** An existing record opened by hand, from no list, is opened by its bizId as an input, and a decision says so. */
	@Test
	void anExistingRecordOpenedByHandIsOpenedByAnInput() {
		TaskDraft draft = build(openRecord(1, CLAIM, AgentFixture.DOCUMENT_NAME, "claim-1"),
								call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.CANCEL, map()));
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<open document=\"AgentFixture\" bizId=\"{el:agentFixtureId}\"/>"), xml),
					() -> assertTrue(xml.contains("<cancel/>"), xml),
					() -> assertEquals("claim-1", values.get("agentFixtureId")),
					() -> assertEquals(List.of(Integer.valueOf(1)), decision(draft, "openedRecord").calls()));
	}

	/**
	 * A row the task added is zoomed into, selected and removed by the {@code add}'s variable; a row it did not add is
	 * unresolved; a delete makes the task a {@code Delete} confirmed {@code human}.
	 */
	@Test
	void aRowTheTaskAddedIsNamedByItsVariable() {
		String rows = AgentGridFixture.rowsPropertyName;
		TaskDraft draft = build(open(1, GRID, AgentGridFixture.DOCUMENT_NAME),
								gridCall(2, AgentToolNames.ADD, map(AgentToolNames.BINDING_KEY, rows)),
								gridCall(3, AgentToolNames.ZOOM_OUT, map()),
								gridCall(4, AgentToolNames.ZOOM_IN, map(AgentToolNames.BINDING_KEY, rows, AgentToolNames.ROW_KEY, DraftCall.answerOf(2))),
								gridCall(5, AgentToolNames.ZOOM_OUT, map()),
								gridCall(6, AgentToolNames.SELECT, map(AgentToolNames.BINDING_KEY, rows, AgentToolNames.ROW_KEY, DraftCall.answerOf(2))),
								gridCall(7, AgentToolNames.SELECT, map(AgentToolNames.BINDING_KEY, rows)),
								gridCall(8, AgentToolNames.REMOVE, map(AgentToolNames.BINDING_KEY, rows, AgentToolNames.ROW_KEY, DraftCall.answerOf(2))),
								gridCall(9, AgentToolNames.ZOOM_IN, map(AgentToolNames.BINDING_KEY, rows, AgentToolNames.ROW_KEY, "row-1")),
								gridCall(10, AgentToolNames.DELETE, map()));
		String xml = draft.xml();
		TaskMetaData task = draft.task();

		assertAll(() -> assertTrue(xml.contains("<add binding=\"rows\" variable=\"rowsRow\"/>"), xml),
					() -> assertTrue(xml.contains("<zoomIn binding=\"rows\" row=\"{el:rowsRow}\"/>"), xml),
					() -> assertTrue(xml.contains("<select binding=\"rows\" row=\"{el:rowsRow}\"/>"), xml),
					() -> assertTrue(xml.contains("<select binding=\"rows\"/>"), xml),
					() -> assertTrue(xml.contains("<remove binding=\"rows\" row=\"{el:rowsRow}\"/>"), xml),
					() -> assertTrue(xml.contains("<delete/>"), xml),
					() -> assertEquals(List.of(Integer.valueOf(9)), sequences(draft.unresolved())),
					() -> assertEquals("DeleteAgentGridFixture", task.getName()),
					() -> assertEquals(TaskConfirm.human, task.getConfirm()));
	}

	/**
	 * A task run is a {@code call}, each input typed from the value sent; a run the session discarded is a decision; a
	 * run of a saved task is unresolved; a run of a task whose inputs cannot be read says none is marked personal; a
	 * task that reaches outside makes a {@code Run} task.
	 */
	@Test
	void aTaskRunIsACallWithTypedInputs() {
		Map<String, Object> inputs = map("flag", Boolean.TRUE, "count", Integer.valueOf(3), "total", Long.valueOf(4), "rate", new BigDecimal("1.5"),
											"file", map(AgentContent.FILE_NAME_KEY, "a.pdf"), "word", "text");
		TaskDraft draft = build(runTask(1, map(AgentToolNames.TASK_KEY, "kitchensink.HumanGridActions", AgentToolNames.INPUTS_KEY, inputs)),
								runTask(2, map(AgentToolNames.RUN_KEY, "run-1", AgentToolNames.COMMIT_KEY, Boolean.FALSE), AgentToolNames.END_TASK),
								runTask(3, map(AgentToolNames.RUN_KEY, "run-2", AgentToolNames.COMMIT_KEY, Boolean.TRUE), AgentToolNames.END_TASK),
								runTask(4, map(AgentToolNames.TASK_KEY, "saved:kitchensink.Mine@u")),
								runTask(5, map(AgentToolNames.TASK_KEY, "kitchensink.NoSuchTask")));
		String xml = draft.xml();
		TaskMetaData task = draft.task();

		assertAll(() -> assertEquals(List.of(TaskInputType.bool, TaskInputType.longInteger, TaskInputType.longInteger, TaskInputType.decimal10,
												TaskInputType.content, TaskInputType.text),
										task.getInputs().stream().map(TaskInput::getType).toList(), xml),
					() -> assertEquals(List.of(Integer.valueOf(2)), decision(draft, "discardedRun").calls()),
					() -> assertEquals(List.of(Integer.valueOf(4)), sequences(draft.unresolved())),
					() -> assertTrue(task.getName().startsWith("Run"), task::getName),
					() -> assertFalse(decision(draft, "call").message().contains("personal"), draft.decisions()::toString),
					() -> assertTrue(draft.decisions().stream().anyMatch(d -> "call".equals(d.code()) && d.calls().equals(List.of(Integer.valueOf(5))) &&
																				d.message().endsWith("none is marked personal: mark those that are")),
										draft.decisions()::toString));
	}

	/**
	 * A run of a task one of whose bound inputs no longer resolves (here the kitchen sink's NewAgentFixture's kind input,
	 * bound to no attribute for the test only) marks none of its inputs personal, and its call decision says so.
	 */
	@Test
	void aCalledTaskWhoseBoundInputDoesNotResolveMarksNone() {
		TaskMetaData task = Objects.requireNonNull(ProvidedRepositoryFactory.getNullSafe().getTask(c, c.getModule(KITCHEN_SINK), "NewAgentFixture"));
		TaskInput kind = task.getInputs().stream().filter(input -> "kind".equals(input.getName())).findFirst().orElseThrow();
		String bound = kind.getAttribute();
		TaskDraft draft;
		try {
			kind.setAttribute("noSuchAttribute");
			draft = build(runTask(1, map(AgentToolNames.TASK_KEY, "kitchensink.NewAgentFixture", AgentToolNames.INPUTS_KEY, map("kind", "travel"))));
		}
		finally {
			kind.setAttribute(bound);
		}
		DraftDecision call = decision(draft, "call");

		assertAll(() -> assertEquals(List.of(Integer.valueOf(1)), call.calls()),
					() -> assertTrue(call.message().endsWith("none is marked personal: mark those that are"), call::message));
	}

	/**
	 * A {@code set} of several values sets each; one that cannot be drafted (members, no binding, no such attribute, a
	 * cell of a row the task did not add, a field or a record cleared, a binding that is no attribute, a call naming no
	 * module) is unresolved, each for its reason.
	 */
	@Test
	void eachShapeOfASetIsDraftedOrUnresolved() {
		List<Object> pairs = List.of(map(AgentToolNames.BINDING_KEY, "reference", AgentToolNames.VALUE_KEY, "R"),
										map(AgentToolNames.BINDING_KEY, "notes", AgentToolNames.VALUE_KEY, "N"),
										"not a pair");
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.VALUES_KEY, pairs)),
								call(3, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.MEMBERS_KEY, List.of())),
								call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.VALUE_KEY, "X")),
								set(5, CLAIM, "noSuchField", "X"),
								set(6, CLAIM, "amount", null),
								set(7, CLAIM, "category", null),
								open(8, GRID, AgentGridFixture.DOCUMENT_NAME),
								gridCall(9, AgentToolNames.SET, map(AgentToolNames.GRID_KEY, "lines", AgentToolNames.ROW_KEY, "line-1", AgentToolNames.BINDING_KEY, "name",
																	AgentToolNames.VALUE_KEY, "L")),
								set(10, CLAIM, "bizKey", "K"),
								new DraftCall(11, false, CLAIM, null, null, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET,
												withC(CLAIM, map(AgentToolNames.BINDING_KEY, "reference", AgentToolNames.VALUE_KEY, "M")), null, false, null,
												Map.of(), Map.of(), List.of()));
		String xml = draft.xml();
		List<String> reasons = draft.unresolved().stream().map(DraftUnresolved::reason).toList();

		assertAll(() -> assertTrue(xml.contains("<set binding=\"reference\" expression=\"{el:reference}\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"notes\" expression=\"{el:notes}\"/>"), xml),
					() -> assertEquals(List.of("A membership's members, or a set without a binding, cannot be drafted: write the statements",
												"A membership's members, or a set without a binding, cannot be drafted: write the statements",
												"noSuchField is not an attribute of AgentFixture",
												"amount is cleared: write a set of it to {el:null}, or leave it out",
												"category is cleared: write a set of it to {el:null}, or leave it out",
												"A cell of a row of lines that the task did not add: loop over the grid's rows with <forEach binding>, or add the row in the task",
												"bizKey is not an attribute of AgentFixture",
												"reference is not an attribute of AgentFixture"),
										reasons));
	}

	/** A field set again before anything else happens there is drafted once, with the last value. */
	@Test
	void aFieldSetAgainIsDraftedOnceWithTheLastValue() {
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								set(2, CLAIM, "reference", "first"),
								set(3, CLAIM, "reference", "last"),
								call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));
		String xml = draft.xml();

		assertAll(() -> assertEquals(1, count(xml, "<set binding=\"reference\""), xml),
					() -> assertEquals("last", values.get("reference")));
	}

	/**
	 * A value the field already showed is not set again; a value copied from what another field showed is read from
	 * that field.
	 */
	@Test
	void aValueTheViewShowedIsNotTypedAgain() {
		DraftCall opened = new DraftCall(1, true, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN,
											map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME), null, false, null,
											map("reference", "REF-000123", "internalCode", "IC-1"), Map.of(), List.of());
		TaskDraft draft = build(opened,
								answeredSet(2, "internalCode", "IC-1"),
								answeredSet(3, "notes", "REF-000123"),
								call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.OK, map()));
		String xml = draft.xml();

		assertAll(() -> assertFalse(xml.contains("internalCode"), xml),
					() -> assertTrue(xml.contains("<get binding=\"reference\" variable=\"reference\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"notes\" expression=\"{el:reference}\"/>"), xml),
					() -> assertEquals(List.of(Integer.valueOf(3)), decision(draft, "echoed").calls()));
	}

	/**
	 * A record set from a {@code get}'s answer is that variable; one set with no {@code find} is found by the text the
	 * lookup showed; one with neither cannot be found again.
	 */
	@Test
	void aRecordSetIsFoundByWhatChoseIt() {
		DraftCall shownOnly = new DraftCall(5, true, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET,
											withC(CLAIM, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.VALUE_KEY, "cat-2")), null, false, null,
											Map.of(), Map.of("category", "Meals"), List.of());
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								call(2, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.GET, map(AgentToolNames.BINDING_KEY, "category")),
								set(3, CLAIM, "category", DraftCall.answerOf(2)),
								call(4, CLAIM, AgentFixture.DOCUMENT_NAME, AgentToolNames.SAVE, map()),
								shownOnly,
								set(6, "c-other", "category", "cat-3"));
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<set binding=\"category\" expression=\"{el:category}\"/>"), xml),
					() -> assertTrue(xml.contains("<find binding=\"category\" search=\"{el:category2}\" variable=\"categoryId\"/>"), xml),
					() -> assertEquals("Meals", values.get("category2")),
					() -> assertEquals(List.of(Integer.valueOf(5)), decision(draft, "lookupText").calls()),
					() -> assertEquals(List.of(Integer.valueOf(6)), sequences(draft.unresolved())));
	}

	/** The saver's data group and user name, set as values, are expressions of whoever runs the task. */
	@Test
	void theSaversDataGroupAndNameAreExpressions() {
		UserImpl saver = new UserImpl();
		saver.setId("user-1");
		saver.setName("jane");
		saver.setDataGroupId("group-1");
		List<DraftStep> steps = List.of(open(1, CLAIM, AgentFixture.DOCUMENT_NAME), set(2, CLAIM, "reference", "group-1"), set(3, CLAIM, "notes", "jane"));

		String xml = TaskDraftBuilder.build(c, saver, null, steps).xml();

		assertAll(() -> assertTrue(xml.contains("<set binding=\"reference\" expression=\"{DATAGROUPID}\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"notes\" expression=\"{USERNAME}\"/>"), xml));
	}

	/**
	 * What the validator would refuse at save, other than an unresolved step, is a {@code problem} decision; inputs of
	 * the same name in two conversations are numbered.
	 */
	@Test
	void aProblemTheValidatorFindsIsADecision() {
		TaskDraft draft = build(open(1, CLAIM, AgentFixture.DOCUMENT_NAME),
								set(2, CLAIM, "internalCode", "IC-1"),
								open(3, "c-second", AgentFixture.DOCUMENT_NAME),
								set(4, "c-second", "internalCode", "IC-2"));

		assertAll(() -> assertTrue(decision(draft, "problem").message().startsWith("As drafted, it would not save: "), draft.decisions()::toString),
					() -> assertEquals(List.of("internalCode", "internalCode2"), draft.task().getInputs().stream().map(TaskInput::getName).toList()));
	}

	/**
	 * A call of a surfaced task's tool is a {@code call} of the task with its arguments as inputs, as a {@code runTask}
	 * is; a read is nothing to repeat; a tool the draft has no statement for is unresolved, never left out silently.
	 */
	@Test
	void aSurfacedTasksCallIsACallAndAToolWithNoStatementIsUnresolved() {
		List<DraftStep> steps = new ArrayList<>();
		steps.add(runTask(1, map("kind", "Travel", "category", "Fares", "amount", new BigDecimal("12.50")), "kitchensink_SurfacedClaim"));
		int sequence = 2;
		for (String read : List.of(AgentToolNames.DESCRIBE_SYSTEM, AgentToolNames.DESCRIBE_DOCUMENT, AgentToolNames.SEARCH_METADATA,
									AgentToolNames.OBSERVE, AgentToolNames.ROWS, AgentToolNames.DOWNLOAD, AgentToolNames.SEARCH_TASKS,
									AgentToolNames.DESCRIBE_TASK, AgentToolNames.DRAFT_TASK)) {
			steps.add(runTask(sequence++, map(), read));
		}
		steps.add(runTask(sequence, map(), "frobnicate"));
		int unknown = sequence;
		TaskDraft draft = build(steps.toArray(DraftStep[]::new));
		String xml = draft.xml();
		List<DraftUnresolved> unresolved = draft.unresolved();

		assertAll(() -> assertTrue(xml.contains("<call task=\"kitchensink.SurfacedClaim\">"), xml),
					() -> assertEquals(List.of("kind", "category", "amount"), draft.task().getInputs().stream().map(TaskInput::getName).toList(), xml),
					() -> assertEquals(List.of(Integer.valueOf(1)), decision(draft, "call").calls()),
					() -> assertEquals(List.of(Integer.valueOf(unknown)), sequences(unresolved), "only the tool with no statement"),
					() -> assertTrue(unresolved.get(0).reason().startsWith("The frobnicate has no task statement"), unresolved::toString));
	}

	/**
	 * A dotted binding's input and variable are named by its last part, as a property path is no name, made unique when
	 * two meet: a note's fixture's category and the note's own category.
	 */
	@Test
	void aDottedBindingNamesItsInputAndVariableByItsLastPart() {
		String note = AgentFrameFixtureNote.DOCUMENT_NAME;
		TaskDraft draft = build(open(1, NOTE, note),
								call(2, NOTE, note, AgentToolNames.FIND, map(AgentToolNames.BINDING_KEY, "fixture.category", AgentToolNames.TEXT_KEY, "Fares")),
								call(3, NOTE, note, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "fixture.category", AgentToolNames.VALUE_KEY, "cat-1")),
								call(4, NOTE, note, AgentToolNames.FIND, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.TEXT_KEY, "Meals")),
								call(5, NOTE, note, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.VALUE_KEY, "cat-2")));
		String xml = draft.xml();

		assertAll(() -> assertTrue(xml.contains("<find binding=\"fixture.category\" search=\"{el:category}\" variable=\"categoryId\"/>"), xml),
					() -> assertTrue(xml.contains("<set binding=\"fixture.category\" expression=\"{el:categoryId}\"/>"), xml),
					() -> assertTrue(xml.contains("<find binding=\"category\" search=\"{el:category2}\" variable=\"categoryId2\"/>"), xml),
					() -> assertFalse(xml.contains("{el:fixture."), xml),
					() -> assertEquals(List.of("Fares", "Meals"), List.of(values.get("category"), values.get("category2"))));
	}

	// helpers

	/** Builds a draft for no saver, keeping the session's values of its inputs. */
	private TaskDraft build(DraftStep... steps) {
		TaskDraftBuilder.Built built = TaskDraftBuilder.draft(c, null, null, List.of(steps));
		values = built.values();
		return built.draft();
	}

	/** Returns a draft's one decision of a code. */
	private static DraftDecision decision(TaskDraft draft, String code) {
		List<DraftDecision> decisions = draft.decisions();
		return decisions.stream().filter(d -> code.equals(d.code())).findFirst().orElseThrow(() -> new AssertionError(code + " in " + decisions));
	}

	/** Returns a task's input of a name. */
	private static TaskInput input(TaskDraft draft, String name) {
		String xml = draft.xml();
		return XMLMetaData.unmarshalTaskString(xml).getInputs().stream().filter(i -> name.equals(i.getName())).findFirst()
				.orElseThrow(() -> new AssertionError(name + " in " + xml));
	}

	/** Returns the sequences of unresolved steps. */
	private static List<Integer> sequences(List<DraftUnresolved> unresolved) {
		return unresolved.stream().map(step -> Integer.valueOf(step.sequence())).toList();
	}

	/** Counts a text's occurrences. */
	private static int count(String text, String part) {
		int result = 0;
		for (int at = text.indexOf(part); at >= 0; at = text.indexOf(part, at + 1)) {
			result++;
		}
		return result;
	}

	/** Makes an unanswered {@code open} of a new record. */
	private static DraftCall open(int sequence, String conversation, String document) {
		return call(sequence, conversation, document, AgentToolNames.OPEN, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, document));
	}

	/** Makes an unanswered {@code open} of an existing record, by its bizId or a call's answer. */
	private static DraftCall openRecord(int sequence, String conversation, String document, Object bizId) {
		return call(sequence, conversation, document, AgentToolNames.OPEN,
					map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, document, "bizId", bizId));
	}

	/** Makes an unanswered {@code set} of a claim's field. */
	private static DraftCall set(int sequence, String conversation, String binding, Object value) {
		return call(sequence, conversation, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value));
	}

	/** Makes an answered {@code set} of a claim's field that changed nothing else. */
	private static DraftCall answeredSet(int sequence, String binding, Object value) {
		return new DraftCall(sequence, true, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.SET,
								withC(CLAIM, map(AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value)), null, false, null,
								Map.of(), Map.of(), List.of());
	}

	/** Makes an unanswered call of the grid fixture's conversation. */
	private static DraftCall gridCall(int sequence, String tool, Map<String, Object> arguments) {
		return call(sequence, GRID, AgentGridFixture.DOCUMENT_NAME, tool, arguments);
	}

	/** Makes a refused call of a claim. */
	private static DraftCall refused(int sequence, String conversation, String tool, Map<String, Object> arguments, String code) {
		return new DraftCall(sequence, true, conversation, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, tool, withC(conversation, arguments), code, false, null,
								Map.of(), Map.of(), List.of());
	}

	/** Makes an answered {@code query} of no conversation with its rows. */
	@SafeVarargs
	private static DraftCall query(int sequence, Map<String, Object> arguments, Map<String, Object>... rows) {
		return new DraftCall(sequence, true, null, null, null, null, AgentToolNames.QUERY, arguments, null, false, null, Map.of(), Map.of(), List.of(rows));
	}

	/** Makes an unanswered {@code runTask}. */
	private static DraftCall runTask(int sequence, Map<String, Object> arguments) {
		return runTask(sequence, arguments, AgentToolNames.RUN_TASK);
	}

	/** Makes an unanswered call of no conversation. */
	private static DraftCall runTask(int sequence, Map<String, Object> arguments, String tool) {
		return new DraftCall(sequence, false, null, null, null, null, tool, arguments, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Makes a query row: its bizId and its values. */
	private static Map<String, Object> row(String bizId, Object... nameValues) {
		return map("bizId", bizId, AgentToolNames.VALUES_KEY, map(nameValues));
	}

	/** Makes an unanswered call of a conversation on a kitchen sink document. */
	private static DraftCall call(int sequence, String conversation, String document, String tool, Map<String, Object> arguments) {
		Map<String, Object> args = AgentToolNames.OPEN.equals(tool) ? arguments : withC(conversation, arguments);
		return new DraftCall(sequence, false, conversation, null, KITCHEN_SINK, document, tool, args, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Adds a conversation to arguments. */
	private static Map<String, Object> withC(String conversation, Map<String, Object> arguments) {
		Map<String, Object> result = new LinkedHashMap<>(arguments);
		result.put(AgentToolNames.CONVERSATION_KEY, conversation);
		return result;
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
