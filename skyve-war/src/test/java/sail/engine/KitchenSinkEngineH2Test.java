package sail.engine;

import static java.util.Map.entry;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import util.AbstractEngineSail;

/**
 * Runs the kitchen-sink SAIL scripts (PrimeFaces and SmartClient) through the agent engine on H2, under Verify, and
 * asserts what happens to every step (plan_agent_mcp_2.md, the 2a acceptance item "The kitchen-sink scripts' grid,
 * zoom and lookup steps run through the skeleton executor"):
 * <ul>
 * <li>a NOT_SUPPORTED step of a kind the executor has no mapping for is named by its op-code in
 * {@link #NOT_YET_BY_OP_CODE}, its reason must be the executor's "not yet supported: " and its op-code, and the
 * script's own set ({@link #PF_OP_CODES}, {@link #SC_OP_CODES}) must be exactly the op-codes so named in its run;</li>
 * <li>every other step that is FAILED or NOT_SUPPORTED is named in the script's table, by its interaction and
 * number, with why, and its reason must match the pattern of that why (the cause it claims);</li>
 * <li>a NOT_RUN step is named by the step that ended its interaction: the script's endings table
 * ({@link #PF_ENDS}, {@link #SC_ENDS}) maps each step that threw to the number of steps after it that did not run,
 * which, since every step after the one that threw does not run, names each NOT_RUN step exactly;</li>
 * <li>a named step that passes or did not run, an op-code or ending no longer met, or a step not named, fails the
 * test, and so does a change in the count of each outcome.</li>
 * </ul>
 * The PASSED count includes checks that pass only because a NOT_SUPPORTED step before them in their interaction
 * (a list filter, sort or clear-filter, most often) did nothing; the test logs how many.
 */
class KitchenSinkEngineH2Test extends AbstractEngineSail {
	private static final Logger LOGGER = LoggerFactory.getLogger(KitchenSinkEngineH2Test.class);

	/** A step with no meaning without a browser. */
	private static final String BROWSER_ONLY = "browser only: no meaning without a browser";
	/** A step the engine has no operation for yet. */
	private static final String NO_OPERATION = "2b/2c: the engine has no operation for it yet";

	/** Why each kind of step is not yet supported, by op-code. */
	private static final Map<String, String> NOT_YET_BY_OP_CODE = Map.<String, String> ofEntries(
			entry("navigateLink", BROWSER_ONLY),
			entry("switchMode", BROWSER_ONLY),
			entry("execute", BROWSER_ONLY),
			entry("executeAsync", BROWSER_ONLY),
			entry("waitFor", BROWSER_ONLY),
			entry("testScript", BROWSER_ONLY),
			entry("pause", BROWSER_ONLY),
			entry("captureTitle", BROWSER_ONLY),
			entry("call", "2c: a SailCall is given the browser's page"),
			entry("tabSelect", "2c: the agent view shows every tab's fields; no tab to select"),
			entry("testWidget", "2c: the observation's visible and disabled state is not mapped yet"),
			entry("testMenu", "2c: an agent has no menu"),
			entry("upload", "2b: content (attach)"),
			entry("testDataEnter", NO_OPERATION),
			entry("listGridFilter", "2c: list filters through rows or query"),
			entry("listGridSort", "2c: list sorts through rows or query"),
			entry("listGridClearFilter", "2c: list filters through rows or query"),
			entry("listGridTool", NO_OPERATION),
			entry("navigateTree", NO_OPERATION),
			entry("navigateCalendar", NO_OPERATION),
			entry("dataGridMove", NO_OPERATION),
			entry("listMembershipMove", NO_OPERATION),
			entry("testMessage", "2c: messages are in the observation; not mapped yet"),
			entry("captureCell", NO_OPERATION));

	/** A check of a list that a filter or sort before it would have narrowed or ordered, in a browser only. */
	private static final Why AFTER_A_FILTER = new Why("checks a list the listGridFilter or listGridSort before it narrows or orders, which is browser only for now",
												"step \\d+ <test\\w+ .*: expected");
	/** A step that uses a variable a capture before it would have kept, when that capture is not yet supported. */
	private static final Why AFTER_A_CAPTURE = new Why("uses a variable the captureCell or captureTitle before it keeps, which is not yet supported",
												"is not defined: capture it first");
	/** A lookup in a cell of an inline grid row. */
	private static final Why IN_A_CELL = new Why("2a gap: find searches a field's lookup, not a lookup in a grid cell, so the cell's lookup steps cannot run",
												"in a grid cell|: expected|has no row containing");
	/** A list membership, which is a collection. */
	private static final Why MEMBERSHIP = new Why("the engine cannot set or read a list membership (a collection) yet (AgentValues.isSupported)",
												"members, a collection|members is a collection");
	/** A check after a list grid tool the engine has no operation for. */
	private static final Why AFTER_A_LIST_TOOL = new Why("checks what the listGridTool before it did, which is not yet supported",
												"<test\\w+ .*: expected");
	/** A step after a row move the engine has no operation for. */
	private static final Why AFTER_A_MOVE = new Why("names a row by the order the dataGridMove before it makes, which is not yet supported",
												"has no row containing");
	/** A check of what an upload did, when the upload is not yet supported. */
	private static final Why AFTER_UPLOAD = new Why("checks what the upload before it did, which is not yet supported (2b: content)",
												"<test\\w+ .*: expected");
	/** A server-side question answered No. */
	private static final Why QUESTIONS = new Why("2b: the engine cannot answer a server-side question No yet, so the Yes branch runs",
												"to show 'Yes or No answered No'");
	/** A document no menu reaches. */
	private static final Why NOT_IN_A_MENU = new Why("difference: the agent UX/UI gives no access to a document in no menu, which a browser opens by URL",
												"security: \\w+ does not have access to \\w+ in module|notFound: There is no document");
	/** A geometry. */
	private static final Why GEOMETRY = new Why("the engine cannot set or read a geometry yet (AgentValues.isSupported)",
												"geometry, a geometry|geometry is a geometry");
	/** A step in a context pushed after a link the engine cannot follow. */
	private static final Why AFTER_A_LINK = new Why("browser only: its context was pushed after a link, which the engine cannot follow",
												"was pushed without one");
	/** A combo in a cell of an inline grid row, entered by code or label. */
	private static final Why CELL_OPTIONS = new Why("engine gap (engine-findings.md 10): a grid column carries no options, so a cell's combo cannot be matched by code or label",
												"dataEnter by \\w+ in a grid cell");
	/** A check of a cell's combo that a data entry before it, not yet supported, would have set. */
	private static final Why AFTER_CELL_OPTIONS = new Why("checks the cell's combo that the dataEnter before it, not yet supported in a cell, would have set",
												"<test\\w+ .*: expected");
	/** A check of what a step did, when that step is not yet supported. */
	private static final Why AFTER_UNSUPPORTED = new Why("checks the step before it, which is not yet supported, so did nothing",
												"the step before did not run: not yet supported: ");

	/**
	 * Why a step does not pass, and the pattern its reason must contain, so a different failure at the same step is
	 * not taken for the named one.
	 *
	 * @param text why, in words
	 * @param reason the pattern found in the step's reason
	 */
	private record Why(String text, Pattern reason) {
		/**
		 * @param text why, in words
		 * @param regex the regular expression found in the step's reason
		 */
		Why(String text, String regex) {
			this(text, Pattern.compile(regex));
		}
	}

	/** The reason the executor gives a step of a kind it has no mapping for, before the op-code. */
	private static final String NOT_YET_SUPPORTED = "not yet supported: ";
	/** A step that threw and so ended its interaction, as the reason of each step after it that did not run. */
	private static final Pattern THREW = Pattern.compile("^step (\\d+) threw$");

	/** The op-codes of {@link #NOT_YET_BY_OP_CODE} the PrimeFaces script meets. */
	private static final Set<String> PF_OP_CODES = Set.of("captureCell", "dataGridMove", "listGridClearFilter", "listGridFilter", "listGridSort", "listMembershipMove",
			"navigateLink", "switchMode", "tabSelect", "testDataEnter", "testMenu", "testWidget",
			"upload");
	/** The op-codes of {@link #NOT_YET_BY_OP_CODE} the SmartClient script meets. */
	private static final Set<String> SC_OP_CODES = Set.of("call", "captureCell", "captureTitle", "dataGridMove", "execute", "executeAsync",
			"listGridTool", "navigateCalendar", "navigateLink", "navigateTree", "pause", "switchMode",
			"tabSelect", "testDataEnter", "testMenu", "testMessage", "testScript", "testWidget",
			"upload", "waitFor");

	/** The PrimeFaces script's steps that threw and ended their interaction, and how many steps after each did not run. */
	private static final Map<String, Integer> PF_ENDS = Map.<String, Integer> ofEntries(
			entry("Actions Fixture: actions, buttons and change events #60", Integer.valueOf(11)),
			entry("Contexts, links, maps and scripts #5", Integer.valueOf(33)),
			entry("Escaping Fixture: zoom in #1", Integer.valueOf(20)),
			entry("Links: a link in page markup, and tokens in href and bizId #7", Integer.valueOf(8)),
			entry("Lookup description columns in an inline data grid #12", Integer.valueOf(7)),
			entry("Lookup values: generated numbers, filters and sorts #29", Integer.valueOf(30)),
			entry("Windows, back and refresh #8", Integer.valueOf(32)));
	/** The SmartClient script's steps that threw and ended their interaction, and how many steps after each did not run. */
	private static final Map<String, Integer> SC_ENDS = Map.<String, Integer> ofEntries(
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #16", Integer.valueOf(9)),
			entry("List grids in a view #8", Integer.valueOf(15)),
			entry("Ordered inline grid and ordered list membership: keep their order once saved #29", Integer.valueOf(23)),
			entry("Windows, back, refresh and list grid tools #11", Integer.valueOf(31)));

	/** The PrimeFaces script. */
	private static final String PF = "sail/kitchenSink/pf/pf-kitchensink-sail.xml";
	/** The SmartClient script. */
	private static final String SC = "sail/kitchenSink/sc/sc-kitchensink-sail.xml";

	/** The PrimeFaces script's other FAILED and NOT_SUPPORTED steps, by interaction and step number, and why. */
	private static final Map<String, Why> PF_NOT_PASSING = Map.<String, Why> ofEntries(
			entry("Lookup description columns in an inline data grid #5", IN_A_CELL),
			entry("Lookup description columns in an inline data grid #6", IN_A_CELL),
			entry("Lookup description columns in an inline data grid #11", IN_A_CELL),
			entry("Lookup description columns in an inline data grid #12", IN_A_CELL),
			entry("Lookup values: generated numbers, filters and sorts #21", AFTER_A_FILTER),
			entry("Lookup values: generated numbers, filters and sorts #26", AFTER_A_FILTER),
			entry("Lookup values: generated numbers, filters and sorts #29", AFTER_A_CAPTURE),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #4", AFTER_A_FILTER),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #6", AFTER_A_FILTER),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #8", AFTER_A_FILTER),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #11", AFTER_A_FILTER),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #18", AFTER_A_FILTER),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #20", AFTER_A_FILTER),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #25", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #6", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #9", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #10", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #14", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #18", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #19", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #21", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #25", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #28", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #31", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #34", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #35", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #38", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #41", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #42", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #45", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #49", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #52", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #57", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #60", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #63", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #64", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #67", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #70", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #73", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #77", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #80", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #81", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #84", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #89", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #92", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #93", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #95", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #98", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #108", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #111", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #114", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #116", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #121", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #124", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #125", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #130", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #134", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #138", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #143", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #148", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on each column type #152", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on a variant domain #6", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on a variant domain #10", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on a variant domain #11", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on a variant domain #14", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on a variant domain #15", AFTER_A_FILTER),
			entry("List Grid Fixture: filters on a variant domain #17", AFTER_A_FILTER),
			entry("Links: a link in page markup, and tokens in href and bizId #7", AFTER_A_LINK),
			entry("Windows, back and refresh #8", AFTER_A_LINK),
			entry("Kitchen Sink: every widget #34", GEOMETRY),
			entry("Kitchen Sink: every widget #35", GEOMETRY),
			entry("Kitchen Sink: every widget #95", CELL_OPTIONS),
			entry("Kitchen Sink: every widget #97", AFTER_CELL_OPTIONS),
			entry("Kitchen Sink: every widget #98", CELL_OPTIONS),
			entry("Kitchen Sink: every widget #99", AFTER_CELL_OPTIONS),
			entry("Kitchen Sink: every widget #116", GEOMETRY),
			entry("Actions Fixture: actions, buttons and change events #15", AFTER_UNSUPPORTED),
			entry("Actions Fixture: actions, buttons and change events #18", AFTER_UNSUPPORTED),
			entry("Actions Fixture: actions, buttons and change events #21", AFTER_UNSUPPORTED),
			entry("Actions Fixture: actions, buttons and change events #24", AFTER_UPLOAD),
			entry("Actions Fixture: actions, buttons and change events #60", AFTER_A_CAPTURE),
			entry("Dialogs Fixture: confirmations and server-side questions #6", QUESTIONS),
			entry("Escaping Fixture: zoom in #1", NOT_IN_A_MENU),
			entry("Contexts, links, maps and scripts #5", AFTER_A_LINK),
			entry("Ordered list membership: keep its order once saved #19", MEMBERSHIP),
			entry("Ordered list membership: keep its order once saved #21", MEMBERSHIP),
			entry("Ordered list membership: keep its order once saved #23", MEMBERSHIP),
			entry("Ordered list membership: keep its order once saved #26", MEMBERSHIP),
			entry("Ordered list membership: keep its order once saved #30", MEMBERSHIP));

	/** The SmartClient script's other FAILED and NOT_SUPPORTED steps, by interaction and step number, and why. */
	private static final Map<String, Why> SC_NOT_PASSING = Map.<String, Why> ofEntries(
			entry("A tree and a calendar #4", AFTER_UNSUPPORTED),
			entry("A tree and a calendar #7", AFTER_UNSUPPORTED),
			entry("Widgets #29", GEOMETRY),
			entry("Widgets #30", GEOMETRY),
			entry("Windows, back, refresh and list grid tools #6", AFTER_A_LIST_TOOL),
			entry("Windows, back, refresh and list grid tools #11", AFTER_A_LINK),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #6", AFTER_UNSUPPORTED),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #9", AFTER_UNSUPPORTED),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #12", AFTER_UNSUPPORTED),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #16", AFTER_A_CAPTURE),
			entry("Server-side questions #5", QUESTIONS),
			entry("List grids in a view #8", NOT_IN_A_MENU),
			entry("Ordered inline grid and ordered list membership: keep their order once saved #29", AFTER_A_MOVE));

	@BeforeEach
	void admin() {
		// the scripts sign in as admin, with every role, as the bootstrap user the browser suites use has
		user("admin", "admin");
		testStrategy(TestStrategy.Verify);
	}

	/**
	 * Asserts that every step of a run that does not pass is named as the class says, and that every name is still met.
	 *
	 * @param run the run
	 * @param named the script's table of FAILED and NOT_SUPPORTED steps
	 * @param opCodes the op-codes of {@link #NOT_YET_BY_OP_CODE} the script meets
	 * @param ends the script's endings: each step that threw, and how many steps after it did not run
	 */
	private static void assertNamed(EngineRun run, Map<String, Why> named, Set<String> opCodes, Map<String, Integer> ends) {
		List<String> unnamed = new ArrayList<>();
		List<String> wrongCause = new ArrayList<>();
		Set<String> notPassing = new HashSet<>();
		Set<String> opCodesMet = new TreeSet<>();
		Map<String, Integer> endsMet = new TreeMap<>();
		StringBuilder table = new StringBuilder(8192).append("The steps that do not pass, and why:");
		for (EngineStepResult step : run.steps()) {
			Outcome outcome = step.outcome();
			if (outcome == Outcome.PASSED) {
				continue;
			}
			String procedure = step.procedure();
			String key = procedure + " #" + step.number();
			String reason = String.valueOf(step.reason());
			if (outcome == Outcome.NOT_RUN) {
				Matcher threw = THREW.matcher(reason);
				if (threw.matches()) {
					endsMet.merge(procedure + " #" + threw.group(1), Integer.valueOf(1), Integer::sum);
				}
				else {
					unnamed.add(outcome + " " + key + " -- " + reason);
				}
				continue;
			}
			notPassing.add(key);
			String opCode = step.opCode();
			Why why = named.get(key);
			String text = null;
			if (why != null) {
				text = why.text();
				if (! why.reason().matcher(reason).find()) {
					wrongCause.add(key + " is named \"" + text + "\" but its reason is: " + reason);
				}
			}
			else if (outcome == Outcome.NOT_SUPPORTED) {
				text = NOT_YET_BY_OP_CODE.get(opCode);
				if (text != null) {
					opCodesMet.add(opCode);
					if (! reason.equals(NOT_YET_SUPPORTED + opCode)) {
						wrongCause.add(key + " is named by its op-code " + opCode + " but its reason is: " + reason);
					}
				}
			}
			if (text == null) {
				unnamed.add(outcome + " " + key + ' ' + step.step() + " -- " + reason);
			}
			else {
				table.append(String.format("%n%-13s %s %s: %s", outcome, key, opCode, text));
			}
		}
		table.append("\nThe steps that ended their interaction, and how many steps after each did not run:");
		endsMet.forEach((key, count) -> table.append(String.format("%n%s: %s", key, count)));
		LOGGER.info("{}", table);
		LOGGER.info("PASSED after a step that did nothing in the same interaction: {} (after a list filter, sort or clear-filter: {})",
					Integer.valueOf(vacuous(run, null)), Integer.valueOf(vacuous(run, LIST_NO_OPS)));
		List<String> stale = new ArrayList<>();
		for (String key : named.keySet()) {
			if (! notPassing.contains(key)) {
				stale.add(key);
			}
		}
		assertAll(() -> assertTrue(unnamed.isEmpty(), "Steps that do not pass and are not named:\n" + String.join("\n", unnamed)),
					() -> assertTrue(wrongCause.isEmpty(), "Named steps that fail for another cause:\n" + String.join("\n", wrongCause)),
					() -> assertTrue(stale.isEmpty(), "Named steps that pass (or did not run):\n" + String.join("\n", stale)),
					() -> assertEquals(opCodes, opCodesMet, "The op-codes named in NOT_YET_BY_OP_CODE that the script meets"),
					() -> assertEquals(new TreeMap<>(ends), endsMet, () -> "The steps that ended their interaction, in the run:\n" + run.table()));
	}

	/** The list steps the executor does not support, which leave the list as it was. */
	private static final Set<String> LIST_NO_OPS = Set.of("listGridFilter", "listGridSort", "listGridClearFilter");

	/**
	 * Counts the PASSED steps after a NOT_SUPPORTED step in the same interaction, which may pass only because that step
	 * did nothing.
	 *
	 * @param run the run
	 * @param opCodes the op-codes of the NOT_SUPPORTED steps to count after; {@code null} for any
	 * @return the count
	 */
	private static int vacuous(EngineRun run, Set<String> opCodes) {
		int result = 0;
		String noOpIn = null;
		for (EngineStepResult step : run.steps()) {
			String procedure = step.procedure();
			Outcome outcome = step.outcome();
			if ((outcome == Outcome.NOT_SUPPORTED) && ((opCodes == null) || opCodes.contains(step.opCode()))) {
				noOpIn = procedure;
			}
			else if ((outcome == Outcome.PASSED) && procedure.equals(noOpIn)) {
				result++;
			}
		}
		return result;
	}

	/**
	 * The op-codes the scripts meet are exactly those {@link #NOT_YET_BY_OP_CODE} names, so no entry goes stale.
	 */
	@Test
	@SuppressWarnings("static-method") // a JUnit test method cannot be static
	void everyOpCodeNamedIsMetByAScript() {
		Set<String> met = new TreeSet<>(PF_OP_CODES);
		met.addAll(SC_OP_CODES);
		assertEquals(new TreeSet<>(NOT_YET_BY_OP_CODE.keySet()), met);
	}

	/**
	 * Counts a run's steps by outcome.
	 *
	 * @param run the run
	 * @return the counts, in {@link Outcome} order
	 */
	private static List<Integer> counts(EngineRun run) {
		List<Integer> result = new ArrayList<>();
		for (Outcome outcome : Outcome.values()) {
			result.add(Integer.valueOf(run.steps(outcome).size()));
		}
		return result;
	}

	@Test
	void thePrimeFacesScriptsStepsPassOrAreNamed() {
		EngineRun run = engineResource(PF);
		assertAll(() -> assertNamed(run, PF_NOT_PASSING, PF_OP_CODES, PF_ENDS),
					() -> assertEquals(List.of(Integer.valueOf(465), Integer.valueOf(78), Integer.valueOf(154), Integer.valueOf(141)), counts(run), run.table()));
	}

	@Test
	void theSmartClientScriptsStepsPassOrAreNamed() {
		EngineRun run = engineResource(SC);
		assertAll(() -> assertNamed(run, SC_NOT_PASSING, SC_OP_CODES, SC_ENDS),
					() -> assertEquals(List.of(Integer.valueOf(275), Integer.valueOf(11), Integer.valueOf(72), Integer.valueOf(78)), counts(run), run.table()));
	}
}
