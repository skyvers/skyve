package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Set;
import java.util.TreeSet;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Decimal5;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.persistence.Persistence;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import modules.kitchensink.domain.AgentFixtureCategory;
import util.AbstractEngineSail;

/**
 * Runs the 2a grid, zoom and lookup operations through the SAIL engine executor against the real agent engine (no
 * fake service) on H2, over the Kitchen Sink's Agent Grid Fixture and Agent Frame Fixture, which the kitchen-sink role
 * can update: every step of the script {@code agent-grid-engine-sail.xml} must pass, a held action is confirmed for
 * the person and an action not for agents fails, and OK or Cancel in a record a list grid opened in the conversation
 * goes back to the record below (the record saved first: such a grid is refused while it has unsaved changes, as
 * SmartClient refuses it). The H2 base class lives in skyve-war, so these tests do too, not in the package of the
 * class under test.
 */
class AgentGridEngineH2Test extends AbstractEngineSail {
	/** The script. */
	private static final String SCRIPT = "sail/engine/agent-grid-engine-sail.xml";
	/** How many steps the script has. */
	private static final int STEPS = 56;
	/** The 2a operations the script must pass against the real engine. */
	private static final Set<String> OPERATIONS = Set.of("dataGridNew", "dataEnter", "zoomOut", "dataGridZoom", "dataGridEdit",
															"dataGridSelect", "dataGridRemove", "remove", "zoomIn",
															"lookupDescriptionNew", "lookupDescriptionEdit",
															"listGridSelect", "listGridZoom", "listGridNew", "action", "ok");
	/** The steps that sign in and open a new Agent Frame Fixture. */
	private static final String FRAME_FIXTURE = "<login user=\"admin\" password=\"admin\" />" +
													"<navigateEdit module=\"kitchensink\" document=\"AgentFrameFixture\" />" +
													"<dataEnter binding=\"name\" value=\"SAIL frame\" />";

	@BeforeEach
	@SuppressWarnings("static-method") // JUnit runs it on the instance
	void data() {
		user("admin", "admin");
		category("Taxi");
		category("Bus");
	}

	/**
	 * Commits an active Travel category.
	 *
	 * @param name its name
	 */
	private static void category(String name) {
		AgentFixtureCategory category = AgentFixtureCategory.newInstance();
		category.setName(name);
		category.setKind(AgentFixtureCategory.Kind.travel);
		category.setTaxRate(new Decimal5("0.10000"));
		category.setTaxable(Boolean.TRUE);
		category.setActive(Boolean.TRUE);
		Persistence p = CORE.getPersistence();
		p.save(category);
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * Wraps steps in an automation of one interaction, under Verify.
	 *
	 * @param steps the steps
	 * @return the SAIL
	 */
	private static String automation(String... steps) {
		return "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"" + TestStrategy.Verify +
				"\" xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Test\"><method>" +
				String.join("", steps) + "</method></interaction></automation>";
	}

	/**
	 * Returns a run's outcomes, in step order.
	 *
	 * @param run the run
	 * @return the outcomes
	 */
	private static List<Outcome> outcomes(EngineRun run) {
		return run.steps().stream().map(step -> step.outcome()).toList();
	}

	@Test
	void everyGridZoomAndLookupStepOfTheScriptPasses() {
		EngineRun run = sailResource(SCRIPT);
		List<String> passed = opCodes(run, Outcome.PASSED);
		assertAll(() -> assertEquals(STEPS, run.steps().size(), run.table()),
					() -> assertEquals(STEPS, passed.size(), run.table()),
					() -> assertTrue(passed.containsAll(OPERATIONS), "The operations that passed: " + new TreeSet<>(passed)));
	}

	@Test
	void anActionNotForAgentsFailsAndAHeldOneIsConfirmed() {
		EngineRun run = engineString("actions", automation("<login user=\"admin\" password=\"admin\" />",
															"<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" />",
															"<action name=\"NeverAction\" testSuccess=\"false\" />",
															"<testFailure message=\"not for agents\" />",
															"<testValue binding=\"neverCount\" value=\"0\" />",
															"<action name=\"HumanAction\" />",
															"<testValue binding=\"humanCount\" value=\"1\" />",
															"<comment>A value set whose change handler is the human action is held and confirmed too</comment>",
															"<dataEnter binding=\"runHuman\" value=\"true\" />",
															"<testValue binding=\"humanCount\" value=\"2\" />"));
		assertEquals(List.of(), run.steps().stream().filter(step -> step.outcome() != Outcome.PASSED).toList(), run.table());
	}

	@Test
	void aContinuingListGridIsRefusedWhileTheRecordHasUnsavedChanges() {
		EngineRun run = engineString("unsaved", automation(FRAME_FIXTURE,
															"<listGridNew module=\"kitchensink\" query=\"qAgentFrameFixtureNotes\" />",
															"<testFailure message=\"There are unsaved changes in the Agent Frame Fixture\" />",
															"<testValue binding=\"name\" value=\"SAIL frame\" />"));
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED),
						outcomes(run), run.table());
	}

	@Test
	void okOrCancelInAContinuingListGridsRecordGoesBackToTheRecordBelow() {
		EngineRun run = engineString("notes", automation(FRAME_FIXTURE,
															"<save />",
															"<listGridNew module=\"kitchensink\" query=\"qAgentFrameFixtureNotes\" />",
															"<dataEnter binding=\"text\" value=\"SAIL note\" />",
															"<ok />",
															"<testValue binding=\"name\" value=\"SAIL frame\" />",
															"<listGridNew module=\"kitchensink\" query=\"qAgentFrameFixtureNotes\" />",
															"<cancel />",
															"<testValue binding=\"name\" value=\"SAIL frame\" />",
															"<ok />"));
		assertAll(() -> assertEquals(List.of(), run.steps(Outcome.FAILED), run.table()),
					() -> assertEquals(List.of(), run.steps(Outcome.NOT_SUPPORTED), run.table()),
					() -> assertEquals(run.steps().size(), run.steps(Outcome.PASSED).size(), run.table()));
	}
}
