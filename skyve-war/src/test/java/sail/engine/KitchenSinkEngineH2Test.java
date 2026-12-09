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
 * asserts which steps pass: every step that does not pass is named, with why, in {@link #NOT_YET_BY_OP_CODE} (a kind
 * of step the skeleton does not map yet) or in the script's own table (a step, by its interaction and number). A
 * step after a failure that ended its interaction does not run, and is not named. A named step that passes, or a step
 * that does not pass and is not named, fails the test, so the tables say exactly what remains (plan_agent_mcp_2.md,
 * the 2a acceptance item "The kitchen-sink scripts' grid, zoom and lookup steps run through the skeleton executor").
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
			entry("navigateBack", BROWSER_ONLY),
			entry("refresh", BROWSER_ONLY),
			entry("closeWindow", BROWSER_ONLY),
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
			entry("navigateMap", NO_OPERATION),
			entry("dataGridMove", NO_OPERATION),
			entry("listMembershipMove", NO_OPERATION),
			entry("dataGridLink", NO_OPERATION),
			entry("testMessage", "2c: messages are in the observation; not mapped yet"),
			entry("captureCell", NO_OPERATION));

	/** A step that needs S2's grid and zoom tools, or the observation's grids, which are not merged yet. */
	private static final String WAITS_FOR_S2 = "2a: waits for S2's grid and zoom tools (ok, the observation's grids), not merged yet";
	/** A step that needs rows an earlier interaction makes, which stopped at a step above. */
	private static final String EARLIER_ROWS = "needs rows an earlier interaction makes, which stopped at a step named above";
	/** A check of what an upload did, when the upload is not yet supported. */
	private static final String AFTER_UPLOAD = "checks what the upload before it did, which is not yet supported (2b: content)";
	/** A server-side question answered No. */
	private static final String QUESTIONS = "2b: the engine cannot answer a server-side question No yet, so the Yes branch runs";
	/** A document no menu reaches. */
	private static final String NOT_IN_A_MENU = "difference: the agent UX/UI gives no access to a document in no menu, which a browser opens by URL";
	/** A geometry. */
	private static final String GEOMETRY = "the engine cannot set or read a geometry yet (AgentValues.isSupported)";
	/** A step in a context pushed after a link the engine cannot follow. */
	private static final String AFTER_A_LINK = "browser only: its context was pushed after a link, which the engine cannot follow";

	/** The PrimeFaces script. */
	private static final String PF = "sail/kitchenSink/pf/pf-kitchensink-sail.xml";
	/** The SmartClient script. */
	private static final String SC = "sail/kitchenSink/sc/sc-kitchensink-sail.xml";

	/** The PrimeFaces script's other steps that do not pass, by interaction and step number, and why. */
	private static final Map<String, String> PF_NOT_PASSING = Map.<String, String> ofEntries(
			entry("Lookup values: create one to look up #8", WAITS_FOR_S2),
			entry("Lookup values: create one to look up #9", WAITS_FOR_S2),
			entry("Model Lookup Fixture: a model's list grid in an edit view #3", WAITS_FOR_S2),
			entry("Lookup description columns in an inline data grid #4", WAITS_FOR_S2),
			entry("Lookup values: generated numbers, filters and sorts #8", WAITS_FOR_S2),
			entry("Lookup values: generated numbers, filters and sorts #9", WAITS_FOR_S2),
			entry("List Grid Fixture: filters and sorts in a Vue list grid and a PrimeFaces data table #4", WAITS_FOR_S2),
			entry("List attributes: a value of each column type #16", WAITS_FOR_S2),
			entry("List attributes: a value of each column type #17", WAITS_FOR_S2),
			entry("List attributes: multi-line text #12", WAITS_FOR_S2),
			entry("List attributes: multi-line text #14", WAITS_FOR_S2),
			entry("List Grid Fixture: filters on each column type #4", WAITS_FOR_S2),
			entry("List Grid Fixture: filters on a variant domain #3", WAITS_FOR_S2),
			entry("List Grid Fixture: a Vue list grid and a PrimeFaces data table #4", WAITS_FOR_S2),
			entry("Links: a link in page markup, and tokens in href and bizId #3", WAITS_FOR_S2),
			entry("Windows, back and refresh #2", WAITS_FOR_S2),
			entry("Kitchen Sink: every widget #34", GEOMETRY),
			entry("Kitchen Sink: every widget #35", GEOMETRY),
			entry("Kitchen Sink: every widget #63", EARLIER_ROWS),
			entry("Actions Fixture: actions, buttons and change events #15", AFTER_UPLOAD),
			entry("Actions Fixture: actions, buttons and change events #18", AFTER_UPLOAD),
			entry("Actions Fixture: actions, buttons and change events #21", AFTER_UPLOAD),
			entry("Actions Fixture: actions, buttons and change events #24", AFTER_UPLOAD),
			entry("Actions Fixture: actions, buttons and change events #50", WAITS_FOR_S2),
			entry("Dialogs Fixture: confirmations and server-side questions #6", QUESTIONS),
			entry("Escaping Fixture: zoom in #1", NOT_IN_A_MENU),
			entry("Contexts, links, maps and scripts #5", AFTER_A_LINK),
			entry("Lookup values: zoom and delete #8", EARLIER_ROWS),
			entry("Ordered grid: drag rows into a new order, and keep it once saved #4", WAITS_FOR_S2),
			entry("Ordered list membership: keep its order once saved #6", WAITS_FOR_S2),
			entry("Ordered list membership: keep its order once saved #7", WAITS_FOR_S2));

	/** The SmartClient script's other steps that do not pass, by interaction and step number, and why. */
	private static final Map<String, String> SC_NOT_PASSING = Map.<String, String> ofEntries(
			entry("Lookup values to pick #12", WAITS_FOR_S2),
			entry("Lookup values to pick #13", WAITS_FOR_S2),
			entry("Widgets #29", GEOMETRY),
			entry("Widgets #30", GEOMETRY),
			entry("Lookup descriptions #7", EARLIER_ROWS),
			entry("Windows, back, refresh and list grid tools #3", WAITS_FOR_S2),
			entry("Remove the lookup values #8", EARLIER_ROWS),
			entry("Data grids #5", WAITS_FOR_S2),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #6", AFTER_UPLOAD),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #9", AFTER_UPLOAD),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #12", AFTER_UPLOAD),
			entry("Actions Fixture: a refused upload, a link in a row, a cell and the title #15", WAITS_FOR_S2),
			entry("Server-side questions #5", QUESTIONS),
			entry("List grids in a view #5", WAITS_FOR_S2),
			entry("Ordered grid: drag rows into a new order, and keep it once saved #4", WAITS_FOR_S2),
			entry("Ordered inline grid and ordered list membership: keep their order once saved #6", WAITS_FOR_S2),
			entry("Ordered inline grid and ordered list membership: keep their order once saved #7", WAITS_FOR_S2));

	@BeforeEach
	void admin() {
		// the scripts sign in as admin, with every role, as the bootstrap user the browser suites use has
		user("admin", "admin");
		testStrategy(TestStrategy.Verify);
	}

	/**
	 * Asserts that every step of a run that does not pass is named, and every step named does not pass.
	 *
	 * @param run the run
	 * @param named the script's table
	 */
	private static void assertNamed(EngineRun run, Map<String, String> named) {
		List<String> unnamed = new ArrayList<>();
		Set<String> notPassing = new HashSet<>();
		StringBuilder table = new StringBuilder(8192).append("The steps that do not pass, and why:");
		for (EngineStepResult step : run.steps()) {
			Outcome outcome = step.outcome();
			if ((outcome == Outcome.PASSED) || (outcome == Outcome.NOT_RUN)) {
				continue;
			}
			String key = step.procedure() + " #" + step.number();
			notPassing.add(key);
			String why = named.get(key);
			if ((why == null) && (outcome == Outcome.NOT_SUPPORTED)) {
				why = NOT_YET_BY_OP_CODE.get(step.opCode());
			}
			if (why == null) {
				unnamed.add(outcome + " " + key + ' ' + step.step() + " -- " + step.reason());
			}
			else {
				table.append(String.format("%n%-13s %s %s: %s", outcome, key, step.opCode(), why));
			}
		}
		LOGGER.info("{}", table);
		List<String> stale = new ArrayList<>();
		for (String key : named.keySet()) {
			if (! notPassing.contains(key)) {
				stale.add(key);
			}
		}
		assertAll(() -> assertTrue(unnamed.isEmpty(), "Steps that do not pass and are not named:\n" + String.join("\n", unnamed)),
					() -> assertTrue(stale.isEmpty(), "Named steps that pass (or did not run):\n" + String.join("\n", stale)));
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
		assertAll(() -> assertNamed(run, PF_NOT_PASSING),
					() -> assertEquals(List.of(Integer.valueOf(191), Integer.valueOf(29), Integer.valueOf(34), Integer.valueOf(584)), counts(run), run.table()));
	}

	@Test
	void theSmartClientScriptsStepsPassOrAreNamed() {
		EngineRun run = engineResource(SC);
		assertAll(() -> assertNamed(run, SC_NOT_PASSING),
					() -> assertEquals(List.of(Integer.valueOf(154), Integer.valueOf(15), Integer.valueOf(53), Integer.valueOf(214)), counts(run), run.table()));
	}
}
