package sail.engine;

import static sail.engine.KnownDifferences.assertKnown;
import static sail.engine.KnownDifferences.AFTER_A_LINK;
import static sail.engine.KnownDifferences.AFTER_A_MEMBERSHIP_MOVE;
import static sail.engine.KnownDifferences.AFTER_A_MOVE;
import static sail.engine.KnownDifferences.AFTER_A_ROW_LINK;
import static sail.engine.KnownDifferences.AFTER_A_SCRIPT;
import static sail.engine.KnownDifferences.AFTER_IN_A_CELL;
import static sail.engine.KnownDifferences.AFTER_NOT_ON_THE_DAY;
import static sail.engine.KnownDifferences.AFTER_NO_DESELECT;
import static sail.engine.KnownDifferences.AFTER_OUT_OF_SCOPE;
import static sail.engine.KnownDifferences.AFTER_UNSUPPORTED;
import static sail.engine.KnownDifferences.AFTER_UPLOAD;
import static sail.engine.KnownDifferences.AGENT_MENU;
import static sail.engine.KnownDifferences.EDIT_ITEM_NOT_DESCRIBED;
import static sail.engine.KnownDifferences.IN_A_CELL;
import static sail.engine.KnownDifferences.MENU_TREE_CALENDAR;
import static sail.engine.KnownDifferences.NOT_IN_A_MENU;
import static sail.engine.KnownDifferences.NOT_ON_THE_DAY;
import static sail.engine.KnownDifferences.NO_DESELECT;
import static sail.engine.KnownDifferences.NO_SIGN_IN_HISTORY;
import static sail.engine.KnownDifferences.OUT_LINK;
import static sail.engine.KnownDifferences.OUT_MOVE;
import static sail.engine.KnownDifferences.OUT_ROW_LINK;
import static sail.engine.KnownDifferences.OUT_SCRIPT;
import static sail.engine.KnownDifferences.OUT_TREE_MAP_CALENDAR;
import static sail.engine.KnownDifferences.OUT_UPLOAD_ACTION;
import static sail.engine.KnownDifferences.TAB_SELECT_STATE;
import static sail.engine.KnownDifferences.TAB_STATE;
import static sail.engine.KnownDifferences.VACUOUS_AFTER_NO_DESELECT;

import java.util.Map;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import jakarta.annotation.Nonnull;
import sail.engine.KnownDifferences.Table;
import util.AbstractEngineSail;

/**
 * Runs the five members of the kitchen-sink suite through the agent engine on H2, each under its suite strategy (the
 * suite's Verify, unless the member's automation states its own, and the scenario locked to its own), and asserts
 * what happens to every step against the member's table of known differences (plan_agent_mcp_2.md, layer 1, P14; see
 * {@link KnownDifferences} for the rules). The row-link and find members state Assert, so they stop at their first
 * difference, as a browser run under the suite would.
 */
class KitchenSinkEngineH2Test extends AbstractEngineSail {
	/** The suite. */
	private static final String SUITE = "sail/kitchenSink/kitchensink.suite.xml";
	/** The variables the suite's run gives its members. */
	private static final Map<String, String> VARIABLES = Map.of("password", "admin");

	/** The PrimeFaces conformance script's known differences. */
	private static final Table PF = new Table()
			.opCode("dataGridMove", OUT_MOVE)
			.opCode("listGridFilter", NOT_ON_THE_DAY)
			.opCode("listMembershipMove", OUT_MOVE)
			.opCode("lookupDescriptionAutoComplete", IN_A_CELL)
			.opCode("navigateLink", OUT_LINK)
			.opCode("testWidget", TAB_STATE)
			.opCode("upload", OUT_UPLOAD_ACTION)
			.after("lookupDescriptionAutoComplete", AFTER_IN_A_CELL)
			.after("upload", AFTER_OUT_OF_SCOPE)
			.step(IN_A_CELL,
					"Lookup description columns in an inline data grid #6",
					"Lookup description columns in an inline data grid #11",
					"Lookup description columns in an inline data grid #12")
			.step(AFTER_NOT_ON_THE_DAY,
					"List Grid Fixture: filters on each column type #92",
					"List Grid Fixture: filters on each column type #93")
			.step(AFTER_A_LINK,
					"Links: a link in page markup, and tokens in href and bizId #7",
					"Windows, back and refresh #8",
					"Contexts, links, maps and scripts #5")
			.step(AFTER_UNSUPPORTED,
					"Actions Fixture: actions, buttons and change events #15",
					"Actions Fixture: actions, buttons and change events #18",
					"Actions Fixture: actions, buttons and change events #21")
			.step(AFTER_UPLOAD,
					"Actions Fixture: actions, buttons and change events #24")
			.step(NOT_IN_A_MENU,
					"Escaping Fixture: zoom in #1")
			.step(AFTER_A_MOVE,
					"Ordered grid: drag rows into a new order, and keep it once saved #15")
			.step(AFTER_A_MEMBERSHIP_MOVE,
					"Ordered list membership: keep its order once saved #21",
					"Ordered list membership: keep its order once saved #23",
					"Ordered list membership: keep its order once saved #26",
					"Ordered list membership: keep its order once saved #30")
			.step(EDIT_ITEM_NOT_DESCRIBED,
					"Menus #3")
			.end("Contexts, links, maps and scripts #5", 33)
			.end("Escaping Fixture: zoom in #1", 20)
			.end("Links: a link in page markup, and tokens in href and bizId #7", 8)
			.end("Lookup description columns in an inline data grid #12", 7)
			.end("Ordered grid: drag rows into a new order, and keep it once saved #15", 18)
			.end("Windows, back and refresh #8", 32);

	/** The PrimeFaces row-link script's known differences. */
	private static final Table ROW_LINK = new Table()
			.opCode("dataGridLink", OUT_ROW_LINK)
			.end("Actions Fixture: a link in a data grid row #7", 12);

	/** The SmartClient conformance script's known differences. */
	private static final Table SC = new Table()
			.opCode("dataGridLink", OUT_ROW_LINK)
			.opCode("dataGridMove", OUT_MOVE)
			.opCode("execute", OUT_SCRIPT)
			.opCode("executeAsync", OUT_SCRIPT)
			.opCode("listGridTool", NO_DESELECT)
			.opCode("navigateCalendar", OUT_TREE_MAP_CALENDAR)
			.opCode("navigateLink", OUT_LINK)
			.opCode("navigateTree", OUT_TREE_MAP_CALENDAR)
			.opCode("tabSelect", TAB_SELECT_STATE)
			.opCode("testMenu", MENU_TREE_CALENDAR)
			.opCode("testScript", OUT_SCRIPT)
			.opCode("testWidget", TAB_STATE)
			.opCode("upload", OUT_UPLOAD_ACTION)
			.opCode("waitFor", OUT_SCRIPT)
			.after("dataGridLink", AFTER_OUT_OF_SCOPE)
			.after("listGridTool", VACUOUS_AFTER_NO_DESELECT)
			.after("upload", AFTER_OUT_OF_SCOPE)
			.step(EDIT_ITEM_NOT_DESCRIBED,
					"Menus #2")
			.step(AGENT_MENU,
					"Menus #5")
			.step(AFTER_UNSUPPORTED,
					"A tree and a calendar #4",
					"A tree and a calendar #7",
					"Actions Fixture: a refused upload, a link in a row, a cell and the title #6",
					"Actions Fixture: a refused upload, a link in a row, a cell and the title #9",
					"Actions Fixture: a refused upload, a link in a row, a cell and the title #12")
			.step(AFTER_NO_DESELECT,
					"Windows, back, refresh and list grid tools #6")
			.step(AFTER_A_LINK,
					"Windows, back, refresh and list grid tools #11")
			.step(AFTER_A_SCRIPT,
					"Actions #20")
			.step(AFTER_A_ROW_LINK,
					"Actions Fixture: a refused upload, a link in a row, a cell and the title #23",
					"Actions Fixture: a refused upload, a link in a row, a cell and the title #24")
			.step(NOT_IN_A_MENU,
					"List grids in a view #8")
			.step(AFTER_A_MOVE,
					"Ordered grid: drag rows into a new order, and keep it once saved #15",
					"Ordered inline grid and ordered list membership: keep their order once saved #29")
			.end("Actions #20", 3)
			.end("Actions Fixture: a refused upload, a link in a row, a cell and the title #24", 1)
			.end("List grids in a view #8", 15)
			.end("Ordered grid: drag rows into a new order, and keep it once saved #15", 18)
			.end("Ordered inline grid and ordered list membership: keep their order once saved #29", 23)
			.end("Windows, back, refresh and list grid tools #11", 31);

	/** The SmartClient find script's known differences. */
	private static final Table FIND = new Table()
			.step(NO_SIGN_IN_HISTORY,
					"List steps default to the list a menu item opened #3")
			.end("List steps default to the list a menu item opened #3", 9);

	/** The scenario's known differences. */
	private static final Table SCENARIO = new Table();

	@BeforeEach
	@SuppressWarnings("static-method") // JUnit runs it on the instance
	void admin() {
		// the members sign in as admin, with every role, as the bootstrap user the browser suites use has
		user("admin", "admin");
	}

	@Test
	void thePrimeFacesConformanceScriptMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "pf/pf-kitchensink-sail.xml", VARIABLES), PF, 668, 19, 16, 118, 17);
	}

	@Test
	void thePrimeFacesRowLinkScriptMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "pf/pf-kitchensink-row-link.xml", VARIABLES), ROW_LINK, 8, 0, 1, 12, 0);
	}

	@Test
	void theSmartClientConformanceScriptMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "sc/sc-kitchensink-sail.xml", VARIABLES), SC, 303, 15, 24, 91, 3);
	}

	@Test
	void theSmartClientFindScriptMeetsItsKnownDifferences() {
		assertKnown(engineMember(SUITE, "sc/sc-kitchensink-sail-find.xml", VARIABLES), FIND, 4, 1, 0, 9, 0);
	}

	/**
	 * Asserts that a run of the scenario meets its known differences and counts: here, and through a deployed server's
	 * {@code /mcp} in parity layer 2 ({@link LayerOne}).
	 *
	 * @param run the run
	 */
	static void assertScenario(@Nonnull EngineRun run) {
		assertKnown(run, SCENARIO, 21, 0, 0, 0, 0);
	}

	@Test
	void theScenarioMeetsItsKnownDifferences() {
		assertScenario(engineMember(SUITE, "scenario/kitchensink-scenario.xml", VARIABLES));
	}
}
