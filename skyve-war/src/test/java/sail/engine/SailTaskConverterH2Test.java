package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.sail.engine.SailConversion;
import org.skyve.sail.engine.SailStepReport;
import org.skyve.sail.engine.SailStepReport.Result;
import org.skyve.sail.engine.SailTaskConverter;

import jakarta.annotation.Nonnull;
import util.AbstractH2Test;

/**
 * The SAIL converter's rules, each on a short script over the Kitchen Sink's Agent Grid Fixture (which has a text
 * field, a combo of a constant domain, a lookup, a zooming data grid {@code rows} and an inline one {@code lines}) and
 * its lookup values' list: what converts to which calls, what carries nothing and what cannot cross, and why. The
 * oracle ({@link SailConversionOracleH2Test}) holds the calls to the executor's over the suites; this test pins each
 * rule on its own, the converter run without a run.
 */
class SailTaskConverterH2Test extends AbstractH2Test {
	/** The fixture's edit view, opened as a new record. */
	private static final String NEW_FIXTURE = "<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" />";

	/**
	 * Converts an automation with one interaction, "Test", of the steps given.
	 *
	 * @param steps the steps' XML
	 * @return the parts; never {@code null}
	 */
	private static @Nonnull List<SailConversion> convert(@Nonnull String... steps) {
		return convertInteractions(String.join("", steps));
	}

	/**
	 * Converts an automation with an interaction for each list of steps, named "Test 0", "Test 1" and on.
	 *
	 * @param interactions each interaction's steps' XML
	 * @return the parts; never {@code null}
	 */
	private static @Nonnull List<SailConversion> convertInteractions(@Nonnull String... interactions) {
		StringBuilder xml = new StringBuilder("<automation uxui=\"desktop\" userAgentType=\"desktop\" xmlns=\"http://www.skyve.org/xml/sail\">");
		for (int i = 0; i < interactions.length; i++) {
			xml.append("<interaction name=\"Test ").append(i).append("\"><method>").append(interactions[i]).append("</method></interaction>");
		}
		xml.append("</automation>");
		Automation automation = XMLMetaData.unmarshalSAILScenarioString(xml.toString()).getAutomations().get(0);
		return SailTaskConverter.convert(CORE.getUser().getCustomer(), automation);
	}

	/**
	 * Returns the line of a step.
	 *
	 * @param conversion the part
	 * @param number the step's number
	 * @return the line
	 */
	private static @Nonnull SailStepReport line(@Nonnull SailConversion conversion, int number) {
		return conversion.report().get(number - 1);
	}

	/**
	 * Returns the calls of a step.
	 *
	 * @param conversion the part
	 * @param number the step's number
	 * @return the calls, in order
	 */
	private static @Nonnull List<DraftCall> calls(@Nonnull SailConversion conversion, int number) {
		List<DraftCall> result = new ArrayList<>();
		List<DraftStep> steps = conversion.steps();
		for (Integer sequence : line(conversion, number).sequences()) {
			DraftStep step = steps.get(sequence.intValue() - 1);
			if (step instanceof DraftCall call) {
				result.add(call);
			}
		}
		return result;
	}

	/**
	 * Makes arguments from pairs of keys and values.
	 *
	 * @param pairs the keys and values, alternately
	 * @return the arguments
	 */
	private static @Nonnull Map<String, Object> arguments(Object... pairs) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < pairs.length; i += 2) {
			result.put((String) pairs[i], pairs[i + 1]);
		}
		return result;
	}

	/**
	 * Asserts that a step cannot cross for a reason, as an unresolved step of its op-code.
	 *
	 * @param conversion the part
	 * @param number the step's number
	 * @param reason a part of the reason
	 */
	private static void assertCannotCross(@Nonnull SailConversion conversion, int number, @Nonnull String reason) {
		SailStepReport line = line(conversion, number);
		String text = line.text();
		assertEquals(Result.CANNOT_CROSS, line.result(), text);
		String why = String.valueOf(line.reason());
		assertTrue(why.contains(reason), text);
		DraftStep step = conversion.steps().get(line.sequences().get(0).intValue() - 1);
		assertTrue((step instanceof DraftUnresolved unresolved) && unresolved.step().equals(line.step()) && unresolved.reason().equals(why), text);
	}

	/**
	 * A new record's inline row is the answer of the add that made it, in the cell's set and when found again by its
	 * text, with no call for the row edit; a step that does not keep the row's edit (a save) ends it, so the same
	 * binding is then the record's own field.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aNewRecordsInlineRowIsTheAddsAnswer() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataGridNew binding=\"lines\" />",
										"<dataEnter binding=\"name\" value=\"Line 1\" />",
										"<testValue binding=\"name\" value=\"Line 1\" />",
										"<dataGridEdit binding=\"lines\" rowContaining=\"Line 1\" />",
										"<dataEnter binding=\"name\" value=\"Line 2\" />",
										"<save />",
										"<dataEnter binding=\"name\" value=\"Record\" />").get(0);
		DraftCall open = calls(test, 1).get(0);
		String c = open.conversation();
		Map<String, Object> cell = arguments("binding", "name", "value", "Line 1", "grid", "lines", "row", DraftCall.answerOf(2));
		Map<String, Object> again = arguments("binding", "name", "value", "Line 2", "grid", "lines", "row", DraftCall.answerOf(2));
		assertAll(() -> assertEquals(arguments("module", "kitchensink", "document", "AgentGridFixture"), open.arguments()),
					() -> assertEquals(arguments("c", c, "binding", "lines"), calls(test, 2).get(0).arguments()),
					() -> assertEquals(arguments("c", c, "values", List.of(cell)), calls(test, 3).get(0).arguments()),
					() -> assertEquals(Result.CARRIED_NOTHING, line(test, 5).result(), line(test, 5).text()),
					() -> assertTrue(line(test, 5).notes().toString().contains("among the rows the task added"), line(test, 5).text()),
					() -> assertEquals(arguments("c", c, "values", List.of(again)), calls(test, 6).get(0).arguments()),
					() -> assertEquals(arguments("c", c, "binding", "name", "value", "Record"), calls(test, 8).get(0).arguments()));
	}

	/**
	 * A new record's row added through its zoom is found again by the text set in the zoom, as the add's answer.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aZoomedRowFoundByTextIsTheAddsAnswer() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataGridNew binding=\"rows\" />",
										"<dataEnter binding=\"name\" value=\"Row A\" />",
										"<zoomOut />",
										"<dataGridNew binding=\"rows\" />",
										"<dataEnter binding=\"name\" value=\"Row B\" />",
										"<zoomOut />",
										"<dataGridZoom binding=\"rows\" rowContaining=\"Row B\" />",
										"<zoomOut />",
										"<dataGridRemove binding=\"rows\" row=\"0\" />",
										"<dataGridSelect binding=\"rows\" row=\"0\" />").get(0);
		String c = calls(test, 1).get(0).conversation();
		DraftCall zoom = calls(test, 8).get(0);
		assertAll(() -> assertEquals(arguments("c", c, "binding", "rows", "row", DraftCall.answerOf(5)), zoom.arguments()),
					() -> assertEquals(Map.of("rows", "Row B"), zoom.shown()),
					() -> assertEquals(arguments("c", c, "binding", "rows", "row", DraftCall.answerOf(2)), calls(test, 10).get(0).arguments()),
					// the first row was removed, so row 0 is now the second row added
					() -> assertEquals(arguments("c", c, "binding", "rows", "row", DraftCall.answerOf(5)), calls(test, 11).get(0).arguments()));
	}

	/**
	 * A row of a record the task did not make is found by its text with a rows call, whose answer the zoom takes; a row
	 * of it by position cannot cross; the record's bizId from outside is said to become an input.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRowOfARecordTheTaskDidNotMakeIsReadWithRows() {
		SailConversion test = convert("<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" bizId=\"{var:fixture}\" />",
										"<dataGridZoom binding=\"rows\" rowContaining=\"Row {run}\" />",
										"<zoomOut />",
										"<dataGridZoom binding=\"rows\" row=\"1\" />").get(0);
		String c = calls(test, 1).get(0).conversation();
		List<DraftCall> zoom = calls(test, 2);
		assertAll(() -> assertEquals(arguments("module", "kitchensink", "document", "AgentGridFixture", "bizId", "{var:fixture}"), calls(test, 1).get(0).arguments()),
					() -> assertTrue(line(test, 1).notes().toString().contains("{var:fixture} becomes an input"), line(test, 1).text()),
					() -> assertEquals(arguments("c", c, "binding", "rows", "limit", Integer.valueOf(200), "offset", Integer.valueOf(0)), zoom.get(0).arguments()),
					() -> assertEquals(Map.of("rows", "Row {run}"), zoom.get(0).shown()),
					() -> assertEquals(arguments("c", c, "binding", "rows", "row", DraftCall.answerOf(2)), zoom.get(1).arguments()),
					() -> assertTrue(line(test, 2).notes().toString().contains("{run} becomes an input"), line(test, 2).text()),
					() -> assertCannotCross(test, 4, "a row by position is known only to a run"));
	}

	/**
	 * A literal bizId is kept as written in the call and said to be an input; the draft takes the record's bizId as an
	 * input (the builder's openedRecord decision), and its XML never holds the literal.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aLiteralBizIdIsAnInputOfTheDraft() {
		String bizId = "5e1f0c2a-literal-bizid";
		SailConversion test = convert("<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" bizId=\"" + bizId + "\" />",
										"<dataEnter binding=\"name\" value=\"Quokka\" />",
										"<save />").get(0);
		SailStepReport open = line(test, 1);
		String text = open.text();
		TaskDraft draft = Objects.requireNonNull(test.draft());
		String xml = draft.xml();
		List<String> decisions = draft.decisions().stream().map(DraftDecision::code).toList();
		assertAll(() -> assertEquals(Result.CONVERTED, open.result(), text),
					() -> assertEquals(bizId, calls(test, 1).get(0).arguments().get("bizId")),
					() -> assertTrue(open.notes().toString().contains("input: the literal bizId '" + bizId + "' becomes the draft's input of the record's bizId (its openedRecord decision)"), text),
					() -> assertTrue(decisions.contains("openedRecord"), decisions.toString()),
					() -> assertFalse(xml.contains(bizId), xml),
					() -> assertFalse(xml.contains("Quokka"), xml),
					() -> assertTrue(xml.contains("<open "), xml),
					() -> assertTrue(xml.contains("<input "), xml));
	}

	/**
	 * A part's draft is a task document: a part that converts whole validates as a saved task, and a part with a step
	 * that cannot cross holds it as an {@code <unresolved>} step, which the validator refuses; a part whose calls name
	 * no module has no draft; the task is named from the part.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aPartsDraftValidatesUnlessItHoldsAnUnresolvedStep() {
		Customer customer = CORE.getUser().getCustomer();
		List<SailConversion> parts = convertInteractions(NEW_FIXTURE + "<dataEnter binding=\"name\" value=\"Quokka\" /><save />",
															NEW_FIXTURE + "<dataEnter binding=\"name\" value=\"Quokka\" />" +
																"<navigateLink href=\"?a=e&amp;m=kitchensink&amp;d=AgentGridFixture\" /><save />",
															"<testSuccess />");
		TaskDraft whole = Objects.requireNonNull(parts.get(0).draft());
		TaskDraft refused = Objects.requireNonNull(parts.get(1).draft());
		List<String> problems = problems(customer, refused);
		List<DraftUnresolved> unresolved = refused.unresolved();
		String xml = refused.xml();
		assertAll(() -> assertEquals("Test0", whole.task().getName()),
					() -> assertEquals(List.of(), whole.unresolved()),
					() -> assertEquals(List.of(), problems(customer, whole), whole.xml()),
					() -> assertTrue(unresolved.stream().map(u -> u.step() + ": " + u.reason()).toList().contains("navigateLink: browser only: a link"),
										unresolved.toString()),
					() -> assertTrue(xml.contains("<unresolved step=\"navigateLink\""), xml),
					() -> assertTrue(problems.contains(TaskProblem.UNRESOLVED), problems.toString()),
					() -> assertNull(parts.get(2).draft()));
	}

	/**
	 * The remove of a zoomed row from inside its zoom converts to the executor's remove, which no task statement makes,
	 * so the draft leaves it unresolved, saying how to write it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aZoomedRowRemovedFromInsideItsZoomIsUnresolvedInTheDraft() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataGridNew binding=\"rows\" />",
										"<dataEnter binding=\"name\" value=\"Row A\" />",
										"<remove />").get(0);
		TaskDraft draft = Objects.requireNonNull(test.draft());
		SailStepReport remove = line(test, 4);
		assertAll(() -> assertEquals(Result.CONVERTED, remove.result(), remove.text()),
					() -> assertEquals(List.of("remove: The remove of the zoomed row from inside its zoom has no task statement: " +
												"zoom out, then <remove binding row/> the row"),
										draft.unresolved().stream().map(u -> u.step() + ": " + u.reason()).toList()));
	}

	/**
	 * A set before the unresolved remove of a zoomed row is not overwritten by a set of the same binding after it: the
	 * remove ends the run of sets, as any other boundary does, so the draft keeps both.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSetBeforeAZoomedRowsUnresolvedRemoveIsKept() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataGridNew binding=\"rows\" />",
										"<dataEnter binding=\"name\" value=\"Row A\" />",
										"<remove />",
										"<dataEnter binding=\"name\" value=\"Parent\" />").get(0);
		TaskDraft draft = Objects.requireNonNull(test.draft());
		String xml = draft.xml();
		assertEquals(2, xml.split("<set ", -1).length - 1, xml);
	}

	/**
	 * A record opened by a bizId a capture took is opened by the variable of the capture's get, so the draft has no
	 * unresolved step and validates.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRecordOpenedByACapturedBizIdOpensByTheGetsVariable() {
		Customer customer = CORE.getUser().getCustomer();
		SailConversion test = convert(NEW_FIXTURE,
										"<captureValue binding=\"name\" variable=\"n\" />",
										"<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" bizId=\"{var:n}\" />").get(0);
		TaskDraft draft = Objects.requireNonNull(test.draft());
		String xml = draft.xml();
		assertAll(() -> assertEquals(DraftCall.answerOf(2), calls(test, 3).get(0).arguments().get("bizId")),
					() -> assertEquals(List.of(), draft.unresolved(), xml),
					() -> assertTrue(xml.contains("<get binding=\"name\" variable=\"name\""), xml),
					() -> assertTrue(xml.contains("<open document=\"AgentGridFixture\" bizId=\"{el:name}\""), xml),
					() -> assertEquals(List.of(), problems(customer, draft), xml));
	}

	/**
	 * Returns the codes of the problems the validator finds in a draft's task, read back from its XML, as a saved task
	 * of the Kitchen Sink.
	 *
	 * @param customer the customer
	 * @param draft the draft
	 * @return the codes, in order
	 */
	private static @Nonnull List<String> problems(@Nonnull Customer customer, @Nonnull TaskDraft draft) {
		TaskMetaData task = XMLMetaData.unmarshalTaskString(draft.xml());
		return TaskValidator.validate(customer, customer.getModule("kitchensink"), task, TaskStore.saved).stream().map(TaskProblem::code).toList();
	}

	/**
	 * A captured value is the answer of its get, used whole; inside other text, or after a capture with a pattern, it
	 * cannot cross.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCapturedValueIsTheGetsAnswerWhenUsedWhole() {
		SailConversion test = convert(NEW_FIXTURE,
										"<captureValue binding=\"name\" variable=\"n\" />",
										"<dataEnter binding=\"name\" value=\"{var:n}\" />",
										"<dataEnter binding=\"name\" value=\"{var:n} more\" />",
										"<captureValue binding=\"name\" variable=\"p\" pattern=\"(\\w+)\" />",
										"<dataEnter binding=\"name\" value=\"{var:p}\" />",
										"<captureValue binding=\"kind\" variable=\"k\" />",
										"<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" bizId=\"{var:n}\" />").get(0);
		String c = calls(test, 1).get(0).conversation();
		assertAll(() -> assertEquals(arguments("c", c, "binding", "name"), calls(test, 2).get(0).arguments()),
					() -> assertEquals(arguments("c", c, "binding", "name", "value", DraftCall.answerOf(2)), calls(test, 3).get(0).arguments()),
					() -> assertCannotCross(test, 4, "inside other text"),
					() -> assertCannotCross(test, 5, "a capture with a pattern"),
					() -> assertCannotCross(test, 6, "is kept by Test 0 #5"),
					() -> assertCannotCross(test, 7, "a capture of what a combo shows"),
					() -> assertEquals(DraftCall.answerOf(2), calls(test, 8).get(0).arguments().get("bizId")));
	}

	/**
	 * A step whose next step is testFailure, a step that is not checked, and a declined confirmation cannot cross, nor
	 * can the testFailure; a testSuccess carries nothing.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aPathExpectedToFailCannotCross() {
		SailConversion test = convert(NEW_FIXTURE,
										"<save />",
										"<testFailure />",
										"<save testSuccess=\"false\" />",
										"<save confirm=\"false\" />",
										"<save />",
										"<testSuccess />").get(0);
		assertAll(() -> assertCannotCross(test, 2, "the next step is testFailure"),
					() -> assertCannotCross(test, 3, "a task of a failing path is not a task"),
					() -> assertCannotCross(test, 4, "testSuccess=\"false\""),
					() -> assertCannotCross(test, 5, "confirm=\"false\""),
					() -> assertEquals(Result.CONVERTED, line(test, 6).result(), line(test, 6).text()),
					() -> assertEquals(Result.CARRIED_NOTHING, line(test, 7).result(), line(test, 7).text()));
	}

	/**
	 * A browser-only step leaves a view the converter cannot follow, so the steps in it cannot cross either, until a
	 * converted call opens a record again.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aBrowserOnlyStepLeavesAViewTheConverterCannotFollow() {
		SailConversion test = convert(NEW_FIXTURE,
										"<navigateLink href=\"?a=e&amp;m=kitchensink&amp;d=AgentGridFixture\" />",
										"<dataEnter binding=\"name\" value=\"x\" />",
										"<pushEditContext module=\"kitchensink\" document=\"AgentGridFixture\" />",
										"<dataEnter binding=\"name\" value=\"x\" />",
										NEW_FIXTURE,
										"<dataEnter binding=\"name\" value=\"x\" />").get(0);
		assertAll(() -> assertCannotCross(test, 2, "browser only: a link"),
					() -> assertCannotCross(test, 3, "Test 0 #2 is browser only"),
					() -> assertCannotCross(test, 5, "was pushed without one"),
					() -> assertEquals(Result.CONVERTED, line(test, 7).result(), line(test, 7).text()));
	}

	/**
	 * A list's filter and sort are folded into the query of the zoom that finds its row by text, which the open takes;
	 * a filter no finder follows has no effect.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aListsFilterAndSortAreFoldedIntoItsFinder() {
		SailConversion test = convert("<navigateList module=\"kitchensink\" document=\"AgentFixtureCategory\" />",
										"<listGridFilter column=\"name\" value=\"Taxi\" />",
										"<listGridSort column=\"name\" descending=\"true\" />",
										"<listGridZoom rowContaining=\"Taxi\" />",
										"<navigateList module=\"kitchensink\" document=\"AgentFixtureCategory\" />",
										"<listGridFilter column=\"name\" value=\"Bus\" />",
										"<listGridZoom row=\"0\" />").get(0);
		List<DraftCall> zoom = calls(test, 4);
		Map<String, Object> query = arguments("module", "kitchensink",
												"document", "AgentFixtureCategory",
												"limit", Integer.valueOf(100),
												"filter", List.of(arguments("binding", "name", "op", "contains", "value", "Taxi")),
												"sort", List.of(arguments("binding", "name", "direction", "descending")),
												"start", Integer.valueOf(0));
		assertAll(() -> assertEquals(Result.CARRIED_NOTHING, line(test, 1).result(), line(test, 1).text()),
					() -> assertEquals("folded into the finder of Test 0 #4", line(test, 2).reason(), line(test, 2).text()),
					() -> assertEquals("folded into the finder of Test 0 #4", line(test, 3).reason(), line(test, 3).text()),
					() -> assertEquals(query, zoom.get(0).arguments()),
					() -> assertEquals(arguments("module", "kitchensink", "document", "AgentFixtureCategory", "bizId", DraftCall.answerOf(1)), zoom.get(1).arguments()),
					() -> assertEquals(Map.of("bizId", "Taxi"), zoom.get(1).shown()),
					() -> assertTrue(String.valueOf(line(test, 6).reason()).startsWith("view state with no effect"), line(test, 6).text()),
					() -> assertCannotCross(test, 7, "a row by position is known only to a run"));
	}

	/**
	 * A list's row found by its text with no filter (decision 185) drafts as a {@code find} of the list's document whose
	 * business key contains the text, an input, with a {@code keyFinder} decision naming the document and the text; the
	 * open opens what it found, nothing is unresolved, the XML holds neither the text nor a bizId, and the draft
	 * validates as a saved task.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aListsRowFoundByTextWithNoFilterIsFoundByItsBusinessKey() {
		SailConversion test = convert("<navigateList module=\"kitchensink\" document=\"AgentFixtureCategory\" />",
										"<listGridZoom rowContaining=\"Taxi\" />",
										"<dataEnter binding=\"taxRate\" value=\"0.2\" />",
										"<save />").get(0);
		TaskDraft draft = Objects.requireNonNull(test.draft());
		String xml = draft.xml();
		List<DraftDecision> keyFinders = draft.decisions().stream().filter(decision -> "keyFinder".equals(decision.code())).toList();
		String message = keyFinders.isEmpty() ? "" : keyFinders.get(0).message();
		assertAll(() -> assertEquals(List.of(), draft.unresolved(), xml),
					() -> assertTrue(xml.contains("<find document=\"AgentFixtureCategory\" variable=\"agentFixtureCategoryId\">"), xml),
					() -> assertTrue(xml.contains("<where column=\"name\" op=\"contains\" expression=\"{el:name}\"/>"), xml),
					() -> assertTrue(xml.contains("<input name=\"name\" document=\"AgentFixtureCategory\" attribute=\"name\""), xml),
					() -> assertFalse(xml.contains("Taxi"), xml),
					() -> assertEquals(1, keyFinders.size(), draft.decisions()::toString),
					() -> assertTrue(message.contains("'Taxi'") && message.contains("the draft finds the AgentFixtureCategory whose business key, name, " +
																					"contains that text"), message),
					() -> assertEquals(List.of(), problems(CORE.getUser().getCustomer(), draft), xml));
	}

	/**
	 * A combo's option is typed from its constant domain, by label or by position; a lookup's text is a find whose
	 * answer the set takes.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aComboIsTypedFromItsDomainAndALookupIsFound() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataEnter binding=\"kind\" value=\"Office\" match=\"label\" />",
										"<dataEnter binding=\"kind\" value=\"1\" />",
										"<dataEnter binding=\"kind\" value=\"Nowhere\" match=\"label\" />",
										"<dataEnter binding=\"category\" value=\"Taxi\" />",
										"<lookupDescriptionPick binding=\"category\" row=\"0\" />").get(0);
		String c = calls(test, 1).get(0).conversation();
		List<DraftCall> lookup = calls(test, 5);
		assertAll(() -> assertEquals(arguments("c", c, "binding", "kind", "value", "Office"), calls(test, 2).get(0).arguments()),
					() -> assertEquals(arguments("c", c, "binding", "kind", "value", "Travel"), calls(test, 3).get(0).arguments()),
					() -> assertCannotCross(test, 4, "has no option with the label 'Nowhere'"),
					() -> assertEquals(arguments("c", c, "binding", "category", "text", "Taxi", "limit", Integer.valueOf(50), "start", Integer.valueOf(0)),
										lookup.get(0).arguments()),
					() -> assertEquals(arguments("c", c, "binding", "category", "value", DraftCall.answerOf(lookup.get(0).sequence())), lookup.get(1).arguments()),
					() -> assertEquals(Map.of("category", "Taxi"), lookup.get(1).shown()),
					() -> assertCannotCross(test, 6, "a row by position is known only to a run"));
	}

	/**
	 * A step in a record another part opened cannot cross, and a testValue after a save with no change since is an
	 * output candidate.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aPartOpensItsOwnRecordsAndSaysItsOutputCandidates() {
		List<SailConversion> parts = convertInteractions(NEW_FIXTURE + "<dataEnter binding=\"name\" value=\"x\" /><save /><testValue binding=\"name\" value=\"x\" />",
															"<dataEnter binding=\"name\" value=\"y\" />");
		SailConversion first = parts.get(0);
		SailStepReport check = line(first, 4);
		String text = first.text();
		assertAll(() -> assertTrue(check.notes().toString().contains("output candidate: [name] after the save of Test 0 #3"), check.text()),
					() -> assertCannotCross(parts.get(1), 1, "opened in an earlier part"),
					() -> assertTrue(text.startsWith("Test 0\n  Test 0 #1 navigateEdit: converted [1]"), text));
	}

	/**
	 * The converter refuses a thread whose user is of another customer, since it types values with the customer's
	 * metadata as the thread's user sees it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aThreadOfAnotherCustomerIsRefused() {
		Customer other = mock(Customer.class);
		when(other.getName()).thenReturn("other");
		Automation automation = XMLMetaData.unmarshalSAILScenarioString("<automation uxui=\"desktop\" userAgentType=\"desktop\" xmlns=\"http://www.skyve.org/xml/sail\">" +
																			"<interaction name=\"Test\"><method><testSuccess/></method></interaction></automation>")
											.getAutomations().get(0);
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> SailTaskConverter.convert(other, automation));
		String message = String.valueOf(e.getMessage());
		assertTrue(message.contains("customer other"), message);
	}

	/**
	 * A menu's edit item is an open of a new record; its link, map, calendar and tree items and its groups are browser
	 * only, as are the browser's Back and Reload; an item the menu does not have fails as the script stands.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aMenuOpensItsEditItemAndCannotFollowItsBrowserOnlyItems() {
		SailConversion test = convert("<navigateMenu module=\"kitchensink\" item=\"Agent Grid Fixture\" />",
										"<navigateMenu module=\"kitchensink\" item=\"Calendar\" />",
										"<navigateMenu module=\"kitchensink\" item=\"List Attribute Map\" />",
										"<navigateMenu module=\"admin\" item=\"admin.adminMenu.agent.group.displayName\" />",
										"<navigateMenu module=\"kitchensink\" item=\"No Such\" />",
										"<navigateMenu module=\"kitchensink\" item=\"Agent Grid Fixture/No Such\" />",
										"<navigateBack />",
										"<refresh />").get(0);
		assertAll(() -> assertEquals(arguments("module", "kitchensink", "document", "AgentGridFixture"), calls(test, 1).get(0).arguments()),
					() -> assertCannotCross(test, 2, "browser only: a menu's LinkItem"),
					() -> assertCannotCross(test, 3, "browser only: a menu's MapItem"),
					() -> assertCannotCross(test, 4, "a menu group only opens in a browser's menu"),
					() -> assertCannotCross(test, 5, "the step fails as the script stands: <navigateMenu/> module kitchensink has no menu item No Such"),
					() -> assertCannotCross(test, 6, "has no menu item Agent Grid Fixture/No Such"),
					() -> assertCannotCross(test, 7, "browser only: the browser's Back"),
					() -> assertCannotCross(test, 8, "browser only: the browser's Reload"));
	}

	/**
	 * A step that needs a view the script has not navigated to cannot cross, and a pop with no context fails as the
	 * script stands.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aStepWithNoViewCannotCross() {
		SailConversion pop = convert("<popContext />").get(0);
		SailConversion zoom = convert("<listGridZoom rowContaining=\"x\" />").get(0);
		assertAll(() -> assertCannotCross(pop, 1, "the step fails as the script stands: <popContext/> has no context to pop"),
					() -> assertCannotCross(zoom, 1, "listGridZoom has no context: the script navigates to no view before it"));
	}

	/**
	 * A value the converter cannot type without running cannot cross: a match on a field with no options, an option
	 * chosen by a token or by a position that is not one, text a number field cannot take, a captured value typed
	 * through a type, a variable with no closing brace, and a binding that is not an attribute. A lookup set to
	 * nothing is a set of null, and a capture of an implicit attribute is a get.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aValueTheConverterCannotTypeCannotCross() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataEnter binding=\"name\" value=\"x\" match=\"label\" />",
										"<dataEnter binding=\"kind\" value=\"{run}\" match=\"label\" />",
										"<dataEnter binding=\"kind\" value=\"first\" />",
										"<dataEnter binding=\"kind\" value=\"9\" />",
										"<dataEnter binding=\"humanCount\" value=\"many\" />",
										"<captureValue binding=\"name\" variable=\"n\" />",
										"<dataEnter binding=\"humanCount\" value=\"{var:n}\" />",
										"<dataEnter binding=\"name\" value=\"{var:n\" />",
										"<captureValue binding=\"bizKey\" variable=\"k\" />",
										"<dataEnter binding=\"category\" value=\"\" />",
										"<dataEnter binding=\"bizKey\" value=\"x\" />").get(0);
		String c = calls(test, 1).get(0).conversation();
		assertAll(() -> assertCannotCross(test, 2, "match=\"label\" needs a combo or radio, and [name] is neither"),
					() -> assertCannotCross(test, 3, "an option chosen by a text with a token is known only to a run"),
					() -> assertCannotCross(test, 4, "needs a zero-based index for a combo or radio, not 'first'"),
					() -> assertCannotCross(test, 5, "[kind] has no option at 9"),
					() -> assertCannotCross(test, 6, "'many' cannot be typed into [humanCount]"),
					() -> assertCannotCross(test, 8, "a captured value typed through a converter is known only to a run"),
					() -> assertCannotCross(test, 9, "with no closing }"),
					() -> assertEquals(arguments("c", c, "binding", "bizKey"), calls(test, 10).get(0).arguments()),
					() -> assertEquals(arguments("c", c, "binding", "category", "value", null), calls(test, 11).get(0).arguments()),
					() -> assertCannotCross(test, 12, "[bizKey] is not an attribute that takes data entry"));
	}

	/**
	 * An OK in a zoomed row's frame goes back to the record; a row the task added is zoomed into again as its add's
	 * answer. A grid, a relation or a file the metadata or classpath does not have, a capture of a cell, a title or an
	 * inline row's cell, and a step in a view a browser-only step left cannot cross.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anOkInAZoomGoesBackToTheRecord() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataGridNew binding=\"rows\" />",
										"<dataEnter binding=\"name\" value=\"Row A\" />",
										"<ok />",
										"<dataEnter binding=\"name\" value=\"Record\" />",
										"<dataGridEdit binding=\"rows\" rowContaining=\"Row A\" />",
										"<zoomOut />",
										"<dataGridEdit binding=\"lines\" row=\"3\" />",
										"<dataGridNew binding=\"nope\" />",
										"<zoomIn binding=\"name\" />",
										"<lookupDescriptionNew binding=\"name\" />",
										"<dataGridRemove binding=\"nope\" row=\"0\" />",
										"<captureCell binding=\"rows\" row=\"0\" column=\"name\" variable=\"cell\" />",
										"<captureTitle variable=\"title\" />",
										"<dataGridNew binding=\"lines\" />",
										"<captureValue binding=\"name\" variable=\"line\" />",
										"<dataEnter binding=\"name\" value=\"\" />",
										"<upload binding=\"name\" file=\"no/such/file.txt\" />",
										"<navigateLink href=\"#\" />",
										"<zoomOut />").get(0);
		String c = calls(test, 1).get(0).conversation();
		assertAll(() -> assertEquals(arguments("c", c, "confirmed", Boolean.TRUE), calls(test, 4).get(0).arguments()),
					() -> assertEquals(arguments("c", c, "binding", "name", "value", "Record"), calls(test, 5).get(0).arguments()),
					() -> assertEquals(arguments("c", c, "binding", "rows", "row", DraftCall.answerOf(2)), calls(test, 6).get(0).arguments()),
					() -> assertCannotCross(test, 8, "[lines] has 0 rows the task added, and no row 3"),
					() -> assertCannotCross(test, 9, "the view has no data grid or repeater [nope]"),
					() -> assertCannotCross(test, 10, "[name] is not a collection, an association or an inverse"),
					() -> assertCannotCross(test, 11, "[name] is not a collection, an association or an inverse"),
					() -> assertCannotCross(test, 12, "the view has no data grid or repeater [nope]"),
					() -> assertCannotCross(test, 13, "no statement reads a grid's cell"),
					() -> assertCannotCross(test, 14, "no statement reads a view's title"),
					() -> assertCannotCross(test, 16, "a capture of an inline row's cell, which no statement reads"),
					() -> assertEquals(Result.CONVERTED, line(test, 17).result(), line(test, 17).text()),
					() -> assertCannotCross(test, 18, "the step fails as the script stands: <upload /> file no/such/file.txt is not on the test classpath"),
					() -> assertCannotCross(test, 19, "browser only: a link"),
					() -> assertCannotCross(test, 20, "the view is one the converter cannot follow: Test 0 #19 is browser only: a link"));
	}

	/**
	 * A captured value cannot be used when its capture's call was taken back, when its capture formats it and a bizId
	 * needs it whole, when its capture could not cross, or in a later part, which opens its own records; nor can the
	 * steps in the view such a navigateEdit opened.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCaptureThatCannotNameARecordCannotCross() {
		List<SailConversion> parts = convertInteractions(NEW_FIXTURE +
															"<captureValue binding=\"name\" variable=\"n\" />" +
															"<testFailure />" +
															"<dataEnter binding=\"name\" value=\"{var:n}\" />" +
															"<captureValue binding=\"humanCount\" variable=\"h\" />" +
															"<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" bizId=\"{var:h}\" />" +
															"<captureTitle variable=\"t\" />" +
															"<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" bizId=\"{var:t}\" />" +
															"<dataEnter binding=\"name\" value=\"x\" />" +
															NEW_FIXTURE +
															"<captureValue binding=\"name\" variable=\"m\" />",
															NEW_FIXTURE +
															"<dataEnter binding=\"name\" value=\"{var:m}\" />");
		SailConversion first = parts.get(0);
		SailStepReport capture = line(first, 11);
		assertAll(() -> assertCannotCross(first, 4, "{var:n} comes from a step that cannot cross"),
					() -> assertCannotCross(first, 6, "a captured value its converter formats cannot name a record"),
					() -> assertCannotCross(first, 8, "{var:t} is kept by Test 0 #7, which cannot cross"),
					() -> assertCannotCross(first, 9, "the record of Test 0 #8, which cannot cross"),
					() -> assertEquals(Result.CONVERTED, capture.result(), capture.text()),
					() -> assertCannotCross(parts.get(1), 2, "{var:m} comes from an earlier part of the script"));
	}

	/**
	 * A list grid on an edit view cannot cross; a list view's finder takes a filter of an implicit column and a model's
	 * list; a finder by a variable that could not be captured, and one after a filter of a model's list, cannot cross.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aListGridOnAnEditViewCannotCrossAndAListViewsFinderTakesItsList() {
		SailConversion test = convert(NEW_FIXTURE,
										"<listGridNew module=\"kitchensink\" query=\"qAgentFixtureCategories\" />",
										NEW_FIXTURE,
										"<listGridZoom module=\"kitchensink\" query=\"qAgentFixtureCategories\" rowContaining=\"Taxi\" />",
										"<captureTitle variable=\"gone\" />",
										"<navigateList module=\"kitchensink\" document=\"AgentFixtureCategory\" />",
										"<listGridZoom rowContaining=\"{var:gone}\" />",
										"<navigateList module=\"kitchensink\" document=\"AgentFixtureCategory\" />",
										"<listGridFilter column=\"bizKey\" value=\"Taxi\" />",
										"<listGridZoom rowContaining=\"Taxi\" />",
										"<navigateMenu module=\"kitchensink\" item=\"Converters Numbers Model\" />",
										"<listGridZoom rowContaining=\"1\" />",
										"<navigateMenu module=\"kitchensink\" item=\"Converters Numbers Model\" />",
										"<listGridFilter column=\"decimal2Integer\" value=\"1\" />",
										"<listGridZoom rowContaining=\"1\" />").get(0);
		assertAll(() -> assertCannotCross(test, 2, "a list grid's New on an edit view"),
					() -> assertCannotCross(test, 4, "a list grid's zoom on an edit view"),
					() -> assertCannotCross(test, 7, "{var:gone} is kept by Test 0 #5"),
					() -> assertEquals(arguments("module", "kitchensink",
													"document", "AgentFixtureCategory",
													"limit", Integer.valueOf(100),
													"filter", List.of(arguments("binding", "bizKey", "op", "contains", "value", "Taxi")),
													"start", Integer.valueOf(0)),
										calls(test, 10).get(0).arguments()),
					() -> assertEquals(arguments("module", "kitchensink",
													"document", "ConvertersFixture",
													"model", "ConvertersNumbersModel",
													"limit", Integer.valueOf(100),
													"start", Integer.valueOf(0)),
										calls(test, 12).get(0).arguments()),
					() -> assertCannotCross(test, 15, "the list's filter cannot be typed without running: a filter of a model's list, whose columns are not known"));
	}

	/**
	 * A list filter the converter cannot type says why, and so would a finder after it: a variant domain, a constant
	 * domain's label it does not have, text a number column cannot take, a column that shows only the day filtered by
	 * contains, and a filter past the terms the tools take.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aListFilterTheConverterCannotTypeSaysWhy() {
		SailConversion attributes = convert("<navigateList module=\"kitchensink\" document=\"ListAttributes\" />",
											"<listGridFilter column=\"variantDomain\" value=\"x\" />",
											"<listGridFilter column=\"constantEnum\" value=\"Four\" operator=\"equals\" />",
											"<listGridFilter column=\"normalInteger\" value=\"abc\" operator=\"equals\" />",
											"<listGridFilter column=\"dateTimeAsDate\" value=\"06/15/2021\" />").get(0);
		String numbers = TwentyTerms.NUMBERS;
		SailConversion terms = convert("<navigateList " + numbers + "/>" + TwentyTerms.filters(),
										"<listGridFilter " + numbers + "column=\"name\" value=\"SAIL\" />").get(0);
		String unknown = "view state with no effect, and a later finder of the list cannot cross: ";
		assertAll(() -> assertTrue(String.valueOf(line(attributes, 2).reason()).startsWith(unknown + "[variantDomain] is a variant domain"), line(attributes, 2).text()),
					() -> assertTrue(String.valueOf(line(attributes, 3).reason()).contains("Four"), line(attributes, 3).text()),
					() -> assertTrue(String.valueOf(line(attributes, 4).reason()).startsWith(unknown + "'abc' cannot be typed into the filter of [normalInteger]"),
										line(attributes, 4).text()),
					() -> assertEquals(unknown + "[dateTimeAsDate] is filtered by the day it shows, by equals, lessThan, greaterThan or notEquals, not contains",
										line(attributes, 5).reason(), line(attributes, 5).text()),
					() -> assertEquals(unknown + "the list would be filtered by 21 terms, more than the tools take",
										line(terms, 22).reason(), line(terms, 22).text()));
	}

	/**
	 * Each call names the module and document of the frame it is made in, as the executor's observation of that frame
	 * names them: a zoomed row's, an inline row's (its record's), a lookup's New and a list's zoom; the call that enters
	 * a frame, and the one that leaves it, are made in the frame they leave.
	 */
	@Test
	@SuppressWarnings("static-method")
	void eachCallNamesTheDocumentOfItsFrame() {
		SailConversion test = convert(NEW_FIXTURE,
										"<dataGridNew binding=\"rows\" />",
										"<dataEnter binding=\"name\" value=\"Row A\" />",
										"<zoomOut />",
										"<dataGridNew binding=\"lines\" />",
										"<dataEnter binding=\"name\" value=\"Line 1\" />",
										"<lookupDescriptionNew binding=\"category\" />",
										"<dataEnter binding=\"name\" value=\"Tram\" />",
										"<zoomOut />",
										"<dataEnter binding=\"name\" value=\"Record\" />",
										"<navigateList module=\"kitchensink\" document=\"AgentFixtureCategory\" />",
										"<listGridZoom rowContaining=\"Taxi\" />",
										"<dataEnter binding=\"name\" value=\"Bus\" />").get(0);
		List<DraftCall> zoom = calls(test, 12);
		assertAll(() -> assertFrame("AgentGridFixture", calls(test, 1).get(0)),
					() -> assertFrame("AgentGridFixture", calls(test, 2).get(0)),
					() -> assertFrame("AgentGridFixtureRow", calls(test, 3).get(0)),
					() -> assertFrame("AgentGridFixtureRow", calls(test, 4).get(0)),
					() -> assertFrame("AgentGridFixture", calls(test, 5).get(0)),
					() -> assertFrame("AgentGridFixture", calls(test, 6).get(0)),
					() -> assertFrame("AgentGridFixture", calls(test, 7).get(0)),
					() -> assertFrame("AgentFixtureCategory", calls(test, 8).get(0)),
					() -> assertFrame("AgentFixtureCategory", calls(test, 9).get(0)),
					() -> assertFrame("AgentGridFixture", calls(test, 10).get(0)),
					() -> assertFrame("AgentFixtureCategory", zoom.get(0)),
					() -> assertFrame("AgentFixtureCategory", zoom.get(1)),
					() -> assertFrame("AgentFixtureCategory", calls(test, 13).get(0)));
	}

	/**
	 * Asserts that a call names a Kitchen Sink document.
	 *
	 * @param document the document
	 * @param call the call
	 */
	private static void assertFrame(@Nonnull String document, @Nonnull DraftCall call) {
		assertEquals("kitchensink." + document, call.module() + "." + call.document(), call.tool() + " " + call.arguments());
	}

	/**
	 * An interaction's before steps are numbered with its steps, and its after steps are their own procedure, all in
	 * the interaction's part.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anInteractionsBeforeAndAfterStepsAreInItsPart() {
		String xml = "<automation uxui=\"desktop\" userAgentType=\"desktop\" xmlns=\"http://www.skyve.org/xml/sail\">" +
						"<interaction name=\"Test\"><before>" + NEW_FIXTURE + "</before>" +
						"<method><dataEnter binding=\"name\" value=\"x\" /></method>" +
						"<after><save /></after></interaction></automation>";
		Automation automation = XMLMetaData.unmarshalSAILScenarioString(xml).getAutomations().get(0);
		List<SailConversion> parts = SailTaskConverter.convert(CORE.getUser().getCustomer(), automation);
		List<String> places = new ArrayList<>();
		for (SailStepReport line : parts.get(0).report()) {
			places.add(line.procedure() + " #" + line.number() + ' ' + line.step() + ' ' + line.result());
		}
		assertAll(() -> assertEquals(1, parts.size()),
					() -> assertEquals(List.of("Test #1 navigateEdit CONVERTED", "Test #2 dataEnter CONVERTED", "Test (after) #1 save CONVERTED"), places));
	}

	/**
	 * An option chosen by position in an inline row's cell cannot cross, as the executor refuses it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anOptionByPositionInAGridCellCannotCross() {
		SailConversion test = convert("<navigateEdit module=\"kitchensink\" document=\"ConditionsFixture\" />",
										"<dataGridNew binding=\"inlineGrid1\" />",
										"<dataEnter binding=\"choice\" value=\"1\" />").get(0);
		assertCannotCross(test, 3, "dataEnter of an option by position in a grid cell, which the engine does not support");
	}
}
