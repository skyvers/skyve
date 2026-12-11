package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.opentest4j.TestAbortedException;
import org.skyve.agent.AgentAnswer;
import org.skyve.metadata.sail.execution.Executor;
import org.skyve.metadata.sail.execution.SailCall;
import org.skyve.metadata.sail.language.step.TestValue;
import org.skyve.sail.InterpretedWebDriverExecutor;
import org.skyve.sail.engine.AgentEndpoint;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;
import org.skyve.sail.engine.InProcessAgentEndpoint;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import util.AbstractEngineSail;

/**
 * Tests the steps 2c maps that have a meaning without a browser (plan_agent_mcp_2.md item 15), each through the real
 * engine on H2: each mapping's pass, and its failure. Each test runs its cases as interactions of one automation under
 * Verify, so a case that throws ends only its own interaction.
 */
class SailEngineStepsH2Test extends AbstractEngineSail {
	/** The step that signs admin in. */
	private static final String LOGIN = "<login user=\"admin\" password=\"admin\" />";
	/** The step that opens a new Actions Fixture. */
	private static final String ACTIONS = "<navigateEdit module=\"kitchensink\" document=\"ActionsFixture\" />";
	/** The step that opens a new Conditions Fixture. */
	private static final String CONDITIONS = "<navigateEdit module=\"kitchensink\" document=\"ConditionsFixture\" />";
	/** The step that opens a new lookup value. */
	private static final String LOOKUP_VALUE = "<navigateEdit module=\"kitchensink\" document=\"LookupDescription\" />";

	@BeforeEach
	@SuppressWarnings("static-method") // JUnit runs it on the instance
	void admin() {
		user("admin", "admin");
	}

	/**
	 * Wraps interactions in an automation of a UX/UI under Verify, each signing admin in first: {@code desktop} runs as
	 * SmartClient's, any other as PrimeFaces'.
	 *
	 * @param uxui the UX/UI
	 * @param each each interaction's steps, after the login
	 * @return the SAIL
	 */
	private static String signedInteractions(String uxui, String... each) {
		return interactions(uxui, Arrays.stream(each).map(steps -> LOGIN + steps).toArray(String[]::new));
	}

	/**
	 * Checks that a step's reason contains a text.
	 *
	 * @param run the run
	 * @param index the step's position from 0, over every interaction
	 * @param text the text
	 * @return the check
	 */
	private static Executable reasonHas(EngineRun run, int index, String text) {
		return () -> {
			String reason = Objects.requireNonNull(run.steps().get(index).reason(), run.table());
			assertTrue(reason.contains(text), reason);
		};
	}

	@Test
	void switchModePassesAsTheEngineHasOneUxUi() {
		EngineRun run = engineString("switchMode", signedInteractions("desktop", "<switchMode />" + ACTIONS));
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), run.outcomes(), run.table());
	}

	/**
	 * SmartClient's {@code tabSelect} selects a shown, enabled tab, and fails a disabled one as its executor does (a
	 * DomainException that the tab was not selected); PrimeFaces selects a disabled tab, as its executor clicks the
	 * header that is still there, and fails when no tab of the title is shown; and either fails a tab it would not find
	 * on the view, PrimeFaces finding a tab by its title only, never by a path.
	 */
	@Test
	void tabSelectSelectsATabAsTheRendererWould() {
		String disableTab = "<dataEnter binding=\"disableTab\" value=\"true\" />";
		EngineRun desktop = engineString("tabSelect desktop", signedInteractions("desktop", ACTIONS + "<tabSelect path=\"Rows\" />",
																			ACTIONS + "<tabSelect path=\"Tab button\" /><action name=\"RunFromTabButton\" />" +
																				"<testValue binding=\"outcome\" value=\"Run From Tab Button ran\" />",
																			ACTIONS + disableTab + "<tabSelect path=\"Tab button\" /><testValue binding=\"outcome\" value=\"\" />",
																			ACTIONS + "<tabSelect path=\"No such tab\" />"));
		EngineRun tablet = engineString("tabSelect tablet", signedInteractions("tablet", ACTIONS + disableTab + "<tabSelect path=\"Tab button\" />",
																			CONDITIONS + "<tabSelect path=\"tab\" />",
																			CONDITIONS + "<dataEnter binding=\"show\" value=\"false\" /><tabSelect path=\"tab\" />",
																			CONDITIONS + "<tabSelect path=\"Positive attributes, condition names::tab\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										desktop.outcomes(), desktop.table()),
					reasonHas(desktop, 11, "DomainException: Tab [Tab button] not selected"),
					reasonHas(desktop, 15, "<tabSelect /> with path [No such tab] is not valid or is not on the agent view of kitchensink.ActionsFixture (no tab [No such tab])"),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										tablet.outcomes(), tablet.table()),
					reasonHas(tablet, 10, "DomainException: Tab not selected"),
					reasonHas(tablet, 13, "(no tab [Positive attributes, condition names::tab])"));
	}

	/**
	 * SmartClient's {@code tabSelect} clicks each tab of a path in turn: an enabled inner tab is selected; one disabled
	 * by its tab pane and itself fails as not selected, once its outer tab was selected; a hidden one is never found
	 * shown; and a path whose first tab is not on the view fails there.
	 */
	@Test
	void tabSelectFindsANestedTabByItsPath() {
		String path = "<tabSelect path=\"Positive attributes, condition names::tab\" />";
		EngineRun run = engineString("nested tab", signedInteractions("desktop", CONDITIONS + "<tabSelect path=\"Positive attributes, condition names\" />",
																CONDITIONS + path,
																CONDITIONS + "<dataEnter binding=\"allow\" value=\"false\" />" + path,
																CONDITIONS + "<dataEnter binding=\"show\" value=\"false\" />" + path,
																CONDITIONS + "<tabSelect path=\"No such tab::tab\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 9, "DomainException: Tab [Positive attributes, condition names::tab] not selected"),
					reasonHas(run, 13, "IllegalStateException: The tab [Positive attributes, condition names::tab] is on the view but not shown (hidden)"),
					reasonHas(run, 16, "(no tab [No such tab])"));
	}

	/**
	 * {@code testWidget} of a tab reads the observation's tabs as each browser executor reads a tab: shown when it is
	 * listed, enabled when it is not {@code disabled}; with {@code enabled} given it must be shown too. SmartClient
	 * reads a path's last tab, whatever the tabs before it; PrimeFaces finds the path as one title, so a nested path is
	 * not on its view.
	 */
	@Test
	void testWidgetOfATabChecksItIsShownAndEnabled() {
		String nested = "Positive attributes, condition names::tab";
		EngineRun desktop = engineString("testWidget tab desktop", signedInteractions("desktop", ACTIONS + "<testWidget tab=\"Tab button\" enabled=\"true\" />" +
																						"<dataEnter binding=\"disableTab\" value=\"true\" />" +
																						"<testWidget tab=\"Tab button\" enabled=\"false\" />" +
																						"<testWidget tab=\"Tab button\" />" +
																						"<testWidget tab=\"Tab button\" enabled=\"true\" />",
																					CONDITIONS + "<testWidget tab=\"" + nested + "\" />" +
																						"<testWidget tab=\"No such tab::tab\" />" +
																						"<dataEnter binding=\"show\" value=\"false\" />" +
																						"<testWidget tab=\"" + nested + "\" visible=\"false\" />" +
																						"<testWidget tab=\"" + nested + "\" enabled=\"false\" />" +
																						"<testWidget tab=\"" + nested + "\" />",
																					CONDITIONS + "<testWidget tab=\"No such tab\" />"));
		EngineRun tablet = engineString("testWidget tab tablet", signedInteractions("tablet", CONDITIONS + "<testWidget tab=\"tab\" enabled=\"true\" />" +
																						"<dataEnter binding=\"allow\" value=\"false\" />" +
																						"<testWidget tab=\"tab\" enabled=\"false\" />" +
																						"<testWidget tab=\"tab\" visible=\"false\" />",
																					CONDITIONS + "<testWidget tab=\"" + nested + "\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										desktop.outcomes(), desktop.table()),
					reasonHas(desktop, 6, "expected the tab [Tab button] to be shown and enabled but it is disabled"),
					reasonHas(desktop, 13, "expected the tab [" + nested + "] to be shown and disabled but it is not shown"),
					reasonHas(desktop, 14, "expected the tab [" + nested + "] to be shown but it is not shown"),
					reasonHas(desktop, 17, "(no tab [No such tab])"),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										tablet.outcomes(), tablet.table()),
					reasonHas(tablet, 5, "expected the tab [tab] to be hidden but it is shown"),
					reasonHas(tablet, 8, "(no tab [" + nested + "])"));
	}

	@Test
	void testWidgetOfABindingChecksItIsShownAndEnabled() {
		EngineRun run = engineString("testWidget binding", signedInteractions("desktop", ACTIONS + "<testWidget binding=\"eventText\" visible=\"true\" />" +
																				"<dataEnter binding=\"hideEventText\" value=\"true\" />" +
																				"<testWidget binding=\"eventText\" visible=\"false\" />" +
																				"<testWidget binding=\"outcome\" enabled=\"false\" />",
																			ACTIONS + "<testWidget binding=\"eventText\" visible=\"false\" />",
																			ACTIONS + "<testWidget binding=\"outcome\" enabled=\"true\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 8, "eventText"),
					reasonHas(run, 11, "outcome"));
	}

	/**
	 * {@code testWidget action} reads the observation's {@code actions}: a listed action is visible, and enabled unless
	 * its entry is {@code disabled}; a hidden one is not listed. So a disabled action passes {@code enabled="false"} and
	 * fails {@code enabled="true"} and {@code visible="false"}, a hidden one fails {@code enabled="false"} (which means
	 * shown and disabled, as in a browser), and an enabled one fails {@code enabled="false"}.
	 */
	@Test
	void testWidgetOfAnActionChecksTheEngineOffersIt() {
		String disable = "<dataEnter binding=\"disableToolbarAction\" value=\"true\" />";
		EngineRun run = engineString("testWidget action", signedInteractions("desktop", ACTIONS + "<testWidget action=\"RunFromToolbar\" enabled=\"true\" />" +
																				disable +
																				"<testWidget action=\"RunFromToolbar\" enabled=\"false\" />" +
																				"<testWidget action=\"RunWithoutTrigger\" visible=\"false\" />",
																			ACTIONS + "<testWidget action=\"RunWithoutTrigger\" visible=\"true\" />",
																			ACTIONS + "<testWidget action=\"NoSuchAction\" visible=\"false\" />",
																			ACTIONS + "<testWidget tab=\"Tab button\" enabled=\"true\" />",
																			ACTIONS + "<testWidget action=\"RunFromToolbar\" visible=\"false\" />",
																			ACTIONS + disable + "<testWidget action=\"RunFromToolbar\" enabled=\"true\" />",
																			ACTIONS + disable + "<testWidget action=\"RunFromToolbar\" visible=\"false\" />",
																			ACTIONS + "<testWidget action=\"RunWithoutTrigger\" enabled=\"false\" />",
																			ACTIONS + "<testWidget action=\"RunFromToolbar\" enabled=\"false\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 8, "expected the action RunWithoutTrigger to be visible but the view does not show it"),
					reasonHas(run, 11, "The agent view has no action NoSuchAction"),
					reasonHas(run, 17, "expected the action RunFromToolbar to be hidden but the view shows it"),
					reasonHas(run, 21, "expected the action RunFromToolbar to be enabled but it is disabled"),
					reasonHas(run, 25, "expected the action RunFromToolbar to be hidden but the view shows it, disabled"),
					reasonHas(run, 28, "expected the action RunWithoutTrigger to be visible but the view does not show it"),
					reasonHas(run, 31, "expected the action RunFromToolbar to be disabled but it is enabled"));
	}

	@Test
	void testWidgetOfANewRecordsActionReadsTheCreateView() {
		// the user wizard's Back is on the create view only, and invisible on its first step
		EngineRun run = engineString("create view", signedInteractions("desktop", "<navigateEdit module=\"admin\" document=\"User\" />" +
																	"<testWidget action=\"Back\" visible=\"false\" />"));
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), run.outcomes(), run.table());
	}

	/**
	 * A disabled action shows no confirmation, as a browser cannot press it: a step on the disabled Delete (which always
	 * has confirmation text) is called and refused {@code disabled}, whether it confirms or declines, and records no
	 * view confirmation.
	 */
	@Test
	void aDisabledActionsConfirmationIsNotShown() {
		String disabled = ACTIONS + "<dataEnter binding=\"disableDelete\" value=\"true\" />";
		EngineRun run = engineString("disabled confirmation", signedInteractions("desktop", disabled + "<delete confirm=\"false\" />",
																					disabled + "<delete />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 3, "Delete is disabled"),
					reasonHas(run, 7, "Delete is disabled"),
					() -> assertEquals(List.of(), run.steps().get(3).holds(), run.table()),
					() -> assertEquals(List.of(), run.steps().get(7).holds(), run.table()));
	}

	@Test
	void testMessageChecksTheMessagesOfTheStepBefore() {
		String refusedSave = LOOKUP_VALUE + "<save testSuccess=\"false\" />";
		EngineRun run = engineString("testMessage", signedInteractions("desktop", refusedSave + "<testMessage contains=\"required\" type=\"error\" />",
																	refusedSave + "<testMessage contains=\"no such words\" />",
																	refusedSave + "<testMessage contains=\"required\" type=\"info\" />",
																	LOOKUP_VALUE + "<testMessage contains=\"required\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 7, "no such words"),
					reasonHas(run, 11, "info"),
					reasonHas(run, 14, "required"));
	}

	@Test
	void testMenuChecksTheAgentsMenu() {
		EngineRun run = engineString("testMenu", signedInteractions("desktop", "<testMenu module=\"kitchensink\" />" +
																	"<testMenu module=\"kitchensink\" item=\"Lookup values\" />" +
																	"<testMenu module=\"admin\" item=\"Security Admin/Sign In History\" />" +
																	"<testMenu module=\"kitchensink\" item=\"Actions Fixture\" />" +
																	"<testMenu module=\"kitchensink\" item=\"Kitchen Sink\" />" +
																	"<testMenu module=\"kitchensink\" item=\"Converters Numbers Model\" />" +
																	"<testMenu module=\"admin\" item=\"Security Admin\" />" +
																	"<testMenu module=\"admin\" item=\"Tags\" present=\"false\" />",
																"<testMenu module=\"admin\" item=\"Tags\" />",
																"<testMenu module=\"kitchensink\" item=\"Lookup values\" present=\"false\" />",
																"<testMenu module=\"kitchensink\" item=\"Condition Node Tree\" />",
																"<testMenu module=\"kitchensink\" item=\"No such item\" present=\"false\" />",
																"<testMenu module=\"admin\" item=\"Security Admin\" present=\"false\" />"));
		// the Kitchen Sink edit item's document is one the user cannot read but can open; the model list is one query
		// reads; a group is shown when an item in it is; as in a browser, an item the menu does not have fails the step
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 10, "expected the menu to show the item Tags of module admin but it does not"),
					reasonHas(run, 12, "expected the menu not to show the item Lookup values of module kitchensink but it does"),
					reasonHas(run, 14, "not yet supported: testMenu of a TreeItem"),
					reasonHas(run, 16, "module kitchensink has no menu item No such item"),
					reasonHas(run, 18, "expected the menu not to show the item Security Admin of module admin but it does"));
	}

	@Test
	void navigateMenuFollowsAnItemTheAgentsMenuOffers() {
		EngineRun run = engineString("navigateMenu", signedInteractions("desktop", "<navigateMenu module=\"admin\" item=\"Security Admin/Sign In History\" />" +
																		"<testGridRows minRows=\"0\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"Actions Fixture\" />" +
																		"<testValue binding=\"outcome\" value=\"\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"Kitchen Sink\" />" +
																		"<testWidget binding=\"text\" visible=\"true\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"Converters Numbers Model\" />" +
																		"<listGridSort column=\"decimal5TimeDuration\" />" +
																		"<testGridRows minRows=\"0\" />",
																	"<navigateMenu module=\"admin\" item=\"Tags\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"Condition Node Tree\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"No such item\" />",
																	"<navigateMenu module=\"admin\" item=\"Security Admin\" />"));
		// the model's list sorts by a column of its own query, which the document's default list does not have
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED),
										run.outcomes(), run.table()),
					reasonHas(run, 14, "The menu of admin does not offer an agent the item Tags of module admin"),
					reasonHas(run, 16, "not yet supported: navigateMenu to a TreeItem"),
					reasonHas(run, 18, "module kitchensink has no menu item No such item"),
					reasonHas(run, 20, "not yet supported: navigateMenu to a menu group"));
	}

	@Test
	void captureTitleKeepsTheViewsTitle() {
		EngineRun run = engineString("captureTitle", signedInteractions("desktop", ACTIONS + "<captureTitle variable=\"fixture\" pattern=\"(\\w+) Fixture\" />" +
																		"<dataEnter binding=\"eventText\" value=\"{var:fixture}\" />" +
																		"<testValue binding=\"eventText\" value=\"Actions\" />",
																	ACTIONS + "<captureTitle variable=\"number\" pattern=\"(\\d+)\" />",
																	ACTIONS + "<captureTitle variable=\"digits\" pattern=\"(\\d*)\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 7, "which the pattern (\\d+) does not match"),
					// as in the browser: a blank variable would match anything
					reasonHas(run, 10, "The title shows 'Actions Fixture', in which the pattern (\\d*) finds no value to keep in {var:digits}"));
	}

	@Test
	void captureCellOfADataGridKeepsTheCell() {
		String rows = "<navigateEdit module=\"kitchensink\" document=\"OrderedGridFixture\" />" +
						"<dataEnter binding=\"name\" value=\"SAIL cells\" />" +
						"<dataGridNew binding=\"rows\" /><dataEnter binding=\"name\" value=\"First row\" /><zoomOut />";
		EngineRun run = engineString("captureCell", signedInteractions("desktop", rows + "<captureCell binding=\"rows\" row=\"0\" column=\"name\" variable=\"first\" pattern=\"^(\\w+) \" />" +
																		"<dataEnter binding=\"name\" value=\"{var:first}\" />" +
																		"<testValue binding=\"name\" value=\"First\" />",
																	rows + "<captureCell binding=\"rows\" row=\"0\" column=\"name\" variable=\"third\" pattern=\"^Third\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 15, "[rows] column [name] shows 'First row', which the pattern ^Third does not match"));
	}

	@Test
	void callRunsAPureJavaCallAndReportsOneThatNeedsTheBrowser() {
		String echo = "<call className=\"org.skyve.sail.EchoCall\" variable=\"echo\"><parameter name=\"text\" value=\"echoed\" />";
		EngineRun run = engineString("call", signedInteractions("desktop", ACTIONS + echo + "</call>" +
																"<dataEnter binding=\"eventText\" value=\"{var:echo}\" />" +
																"<testValue binding=\"eventText\" value=\"echoed\" />",
															echo + "<parameter name=\"fail\" value=\"assert\" /></call>",
															echo + "<parameter name=\"fail\" value=\"error\" /></call>",
															"<call className=\"java.lang.String\" />",
															"<call className=\"sail.engine.BrowserOnlyCall\" />",
															"<call className=\"sail.engine.BrowserOnlyCall\"><parameter name=\"unknown\" value=\"x\" /></call>",
															"<call className=\"org.skyve.sail.call.Online\" />",
															"<call className=\"sail.engine.SailEngineStepsH2Test$CastingCall\" />",
															"<call className=\"sail.engine.SailEngineStepsH2Test$LookAlikeCall\" />"));
		// an AbstractSailCall needs the browser, so it is not run, even with a parameter it does not take; any other call
		// runs, and its own bug fails, as it does in the browser, even with the message an AbstractSailCall refuses with
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 6, "EchoCall was asked to fail an assertion on echoed"),
					reasonHas(run, 8, "EchoCall was asked to throw on echoed"),
					reasonHas(run, 10, "java.lang.String"),
					reasonHas(run, 12, "not yet supported: call of sail.engine.BrowserOnlyCall, which needs the browser"),
					reasonHas(run, 14, "not yet supported: call of sail.engine.BrowserOnlyCall, which needs the browser"),
					reasonHas(run, 16, "not yet supported: call of org.skyve.sail.call.Online, which needs the browser"),
					reasonHas(run, 18, "<call className=\"sail.engine.SailEngineStepsH2Test$CastingCall\" /> threw ClassCastException"),
					reasonHas(run, 20, "<call className=\"sail.engine.SailEngineStepsH2Test$LookAlikeCall\" /> threw IllegalStateException"));
	}

	@Test
	void testDataEnterFillsTheViewWithGeneratedData() {
		EngineRun run = engineString("testDataEnter", signedInteractions("desktop", LOOKUP_VALUE + "<testDataEnter /><save /><testSuccess />"));
		EngineRun none = engineString("testDataEnter, no view", signedInteractions("desktop", "<testDataEnter />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), run.outcomes(), run.table()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED), none.outcomes(), none.table()),
					reasonHas(none, 1, "has no context"));
	}

	@Test
	void aCheckThatHoldsAfterAStepThatDidNothingIsVacuous() {
		// in a browser the upload action sets the outcome to "Actions Upload ran"; here it does nothing, so a check of the
		// outcome it would have changed holds only because of that: vacuous; a check of the step before it fails
		EngineRun run = engineString("vacuous", signedInteractions("desktop", ACTIONS + "<upload action=\"ActionsUpload\" file=\"sail/files/sail-upload.txt\" />" +
																	"<testValue binding=\"outcome\" value=\"\" />" +
																	"<action name=\"RunFromToolbar\" /><testSuccess />" +
																	"<testValue binding=\"outcome\" value=\"Run From Toolbar ran\" />",
																ACTIONS + "<testValue binding=\"outcome\" value=\"\" />",
																ACTIONS + "<upload action=\"ActionsUpload\" file=\"sail/files/sail-upload.txt\" /><testSuccess />",
																ACTIONS + "<testWidget action=\"ActionsUpload\" enabled=\"true\" /><pause millis=\"1\" />" +
																	"<testValue binding=\"outcome\" value=\"\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.VACUOUS, Outcome.PASSED, Outcome.PASSED, Outcome.VACUOUS,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.NOT_SUPPORTED, Outcome.PASSED),
										run.outcomes(), run.table()),
					() -> assertEquals("step 3 did nothing", run.steps().get(3).reason(), run.table()),
					reasonHas(run, 13, "the step before did not run: not yet supported: upload"));
	}

	/**
	 * A SAIL call that cannot be made: it has no public no-argument constructor.
	 */
	public static final class NoConstructorCall implements SailCall {
		/**
		 * Not callable by the executor.
		 *
		 * @param text not used
		 */
		public NoConstructorCall(String text) {
			Objects.requireNonNull(text);
		}

		@Override
		public @Nullable String call(@Nonnull Map<String, String> parameters, @Nonnull Executor executor) {
			return null;
		}
	}

	@Test
	void underNoneTheChecksDoNoWork() {
		EngineRun run = engineString("none", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"None\" xmlns=\"http://www.skyve.org/xml/sail\">" +
												"<interaction name=\"None\"><method>" + LOGIN + ACTIONS +
												"<testMessage contains=\"no such words\" />" +
												"<testWidget binding=\"noSuchBinding\" />" +
												"<testMenu module=\"kitchensink\" item=\"Lookup values\" present=\"false\" />" +
												"</method></interaction></automation>");
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), run.outcomes(), run.table());
	}

	@Test
	void whatTheEngineDoesNotAnswerIsNotSupported() {
		EngineRun run = engineString("not answered", signedInteractions("desktop", "<navigateList module=\"kitchensink\" document=\"LookupDescription\" />" +
																		"<captureTitle variable=\"title\" />",
																	ACTIONS + "<testWidget binding=\"rows\" enabled=\"true\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED),
										run.outcomes(), run.table()),
					reasonHas(run, 2, "not yet supported: captureTitle of a list view"),
					reasonHas(run, 5, "not yet supported: testWidget of a grid's or display widget's enabled state"));
	}

	@Test
	void aCallThatCannotBeMadeOrGivesNoValueFails() {
		EngineRun run = engineString("bad calls", signedInteractions("desktop", "<call className=\"org.skyve.sail.EchoCall\" variable=\"echo\" />",
																"<call className=\"no.such.Call\" />",
																"<call className=\"sail.engine.SailEngineStepsH2Test$NoConstructorCall\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 1, "gave no value to keep in {var:echo}"),
					reasonHas(run, 3, "names a class that cannot be loaded"),
					reasonHas(run, 5, "cannot be made with a public no-argument constructor"));
	}

	@Test
	void aMenuPathThroughAnItemThatIsNotAGroupHasNoItem() {
		EngineRun run = engineString("menu paths", signedInteractions("desktop", "<navigateMenu module=\"kitchensink\" item=\"Lookup values/More\" />",
																"<testMenu module=\"noSuchModule\" present=\"false\" />"));
		// as in a browser, a module the metadata does not have fails the step, even one expected not to be shown
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.FAILED), run.outcomes(), run.table()),
					reasonHas(run, 1, "module kitchensink has no menu item Lookup values/More"),
					reasonHas(run, 3, "noSuchModule"));
	}

	@Test
	void testMessageReadsTheViewAfterASignInAndFailsAfterAStepThatDidNothing() {
		EngineRun run = engineString("testMessage sources", signedInteractions("desktop", LOOKUP_VALUE + "<save testSuccess=\"false\" /><testMessage contains=\"required\" />",
																			ACTIONS + "<upload action=\"ActionsUpload\" file=\"sail/files/sail-upload.txt\" />" +
																				"<testMessage contains=\"ran\" />",
																			LOOKUP_VALUE + LOGIN + "<testMessage contains=\"required\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 7, "the step before did not run: not yet supported: upload"),
					reasonHas(run, 11, "but the messages are []"));
	}

	@Test
	void testWidgetOfABuiltInActionTheEngineDoesNotOfferIsHidden() {
		// a top-level record has no Remove, which the view does not name either: a built-in action is never unknown
		EngineRun run = engineString("built-in action", signedInteractions("desktop", ACTIONS + "<testWidget action=\"Remove\" visible=\"false\" />",
																		ACTIONS + "<testWidget action=\"Remove\" visible=\"true\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 5, "expected the action Remove to be visible"));
	}

	@Test
	void captureCellOfAColumnTheGridDoesNotShowFails() {
		String rows = "<navigateEdit module=\"kitchensink\" document=\"OrderedGridFixture\" />" +
						"<dataEnter binding=\"name\" value=\"SAIL cells\" />" +
						"<dataGridNew binding=\"rows\" /><dataEnter binding=\"name\" value=\"First row\" /><zoomOut />";
		EngineRun run = engineString("captureCell column", signedInteractions("desktop", rows + "<captureCell binding=\"rows\" row=\"0\" column=\"noSuchColumn\" variable=\"cell\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 6, "[rows] shows no column [noSuchColumn]"));
	}

	/**
	 * A SAIL call that runs a failing check through the executor, as a call that drives the steps itself does.
	 */
	public static final class FailingCheckCall implements SailCall {
		/**
		 * Checks that the Actions Fixture's outcome is a value it is not.
		 *
		 * @param parameters not used
		 * @param executor the executor that runs the check
		 * @return never returns under Assert
		 */
		@Override
		public @Nullable String call(@Nonnull Map<String, String> parameters, @Nonnull Executor executor) {
			TestValue test = new TestValue();
			test.setBinding("outcome");
			test.setValue("not the outcome");
			executor.executeTestValue(test);
			return null;
		}
	}

	@Test
	void underAssertACheckThatFailsInACallFailsTheCallWithItsReason() {
		EngineRun run = engineString("failing check in a call", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" xmlns=\"http://www.skyve.org/xml/sail\">" +
																	"<interaction name=\"Assert\"><method>" + LOGIN + ACTIONS +
																	"<call className=\"sail.engine.SailEngineStepsH2Test$FailingCheckCall\" />" +
																	"</method></interaction></automation>");
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), run.outcomes(), run.table()),
					reasonHas(run, 2, "not the outcome"));
	}

	@Test
	void navigateMenuToAModuleTheUserCannotSeeFails() {
		user("menuless", "menuless", "admin.BasicUser");
		EngineRun run = engineString("unseen module", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
															"<interaction name=\"Menuless\"><method><login user=\"menuless\" password=\"menuless\" />" +
															"<navigateMenu module=\"kitchensink\" item=\"Lookup values\" />" +
															"</method></interaction>" +
															"<interaction name=\"Edit item\"><method><login user=\"menuless\" password=\"menuless\" />" +
															"<navigateMenu module=\"kitchensink\" item=\"Kitchen Sink\" />" +
															"</method></interaction></automation>");
		// an edit item is refused as its menu does not offer it, before open would refuse the document
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.FAILED), run.outcomes(), run.table()),
					reasonHas(run, 1, "The menu of menuless does not offer an agent the item Lookup values of module kitchensink"),
					reasonHas(run, 3, "The menu of menuless does not offer an agent the item Kitchen Sink of module kitchensink"));
	}

	/**
	 * A group whose items are none of them for the user is not shown, though the module is.
	 */
	@Test
	void aGroupWithNothingForTheUserIsNotShown() {
		user("grouped", "grouped", "admin.BasicUser");
		EngineRun run = engineString("empty group", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
															"<interaction name=\"Grouped\"><method><login user=\"grouped\" password=\"grouped\" />" +
															"<testMenu module=\"admin\" />" +
															"<testMenu module=\"admin\" item=\"admin.adminMenu.devOps.group.displayName\" present=\"false\" />" +
															"<testMenu module=\"admin\" item=\"admin.adminMenu.devOps.group.displayName\" />" +
															"</method></interaction></automation>");
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), run.outcomes(), run.table()),
					reasonHas(run, 3, "expected the menu to show the item admin.adminMenu.devOps.group.displayName of module admin but it does not"));
	}

	@Test
	void testWidgetOfAViewTheEngineHasEndedFails() {
		// the next interaction signs in again, which ends the engine's conversations, but the context is still there;
		// before a testFailure the refusal is not thrown at once, but the check cannot be made, which ends the interaction
		EngineRun run = engineString("ended view", signedInteractions("desktop", ACTIONS, "<testWidget binding=\"eventText\" /><testFailure />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN), run.outcomes(), run.table()),
					reasonHas(run, 3, "The view cannot be observed: conversationEnded"));
	}

	@Test
	void aFilterThatDidNothingIsPutBackByALaterFilterOfItsColumnOrAClear() {
		// twenty number filters are the tools' 20 terms, so the name filter after them is not taken; a later filter of the
		// name column, or a clear, leaves the list as a browser's, but a filter of another column does not
		String numbers = "<navigateList " + TwentyTerms.NUMBERS + "/>" + TwentyTerms.filters();
		String list = numbers + "<listGridFilter column=\"name\" value=\"SAIL\" />";
		String none = "<testGridRows minRows=\"0\" maxRows=\"0\" />";
		EngineRun run = engineString("put back", signedInteractions("desktop", list + none + "<listGridFilter column=\"name\" />" + none,
																list + "<listGridClearFilter />" + none,
																list + "<listGridFilter column=\"" + TwentyTerms.FIRST_COLUMN + "\" operator=\"equals\" value=\"" + TwentyTerms.FIRST_VALUE + "\" />" + none));
		List<Outcome> expected = new ArrayList<>();
		for (List<Outcome> after : List.of(List.of(Outcome.VACUOUS, Outcome.PASSED, Outcome.PASSED),
											List.of(Outcome.PASSED, Outcome.PASSED),
											List.of(Outcome.PASSED, Outcome.VACUOUS))) {
			// the sign in, the list and its twenty number filters, then the name filter
			expected.addAll(Collections.nCopies(22, Outcome.PASSED));
			expected.add(Outcome.NOT_SUPPORTED);
			expected.addAll(after);
		}
		List<EngineStepResult> steps = run.steps();
		assertAll(() -> assertEquals(expected, run.outcomes(), run.table()),
					() -> assertEquals("step 23 did nothing", steps.get(steps.size() - 1).reason(), run.table()));
	}

	@Test
	void testWidgetOfABindingNotOnTheViewFailsAndOneTheObservationCannotShowIsNotSupported() {
		// as in the browsers, a binding no widget of the view binds is not in the view; a zoom in is not observed, and
		// a secret attribute, which the browser shows, never is (decision 73); a default widget is a field
		EngineRun run = engineString("testWidget unknown", signedInteractions("desktop", ACTIONS + "<testWidget binding=\"noSuchBinding\" visible=\"false\" />",
																			"<navigateEdit module=\"kitchensink\" document=\"OrderedGridFixture\" />" +
																				"<testWidget binding=\"name\" />",
																			"<navigateEdit module=\"kitchensink\" document=\"ConditionsFixture\" />" +
																				"<testWidget binding=\"zoomIn1\" />",
																			"<navigateEdit module=\"admin\" document=\"ChangePassword\" />" +
																				"<testWidget binding=\"newPassword\" visible=\"false\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED),
										run.outcomes(), run.table()),
					reasonHas(run, 2, "<testWidget /> [noSuchBinding] is not in the view"),
					reasonHas(run, 8, "testWidget of [zoomIn1], whose kind of widget the observation does not list"),
					reasonHas(run, 11, "testWidget of [newPassword], a secret attribute, which agents never observe (decision 73)"));
	}

	/**
	 * An endpoint that gives every action's answer one warning, as the engine names its severity.
	 */
	private static final class WarningEndpoint implements AgentEndpoint {
		/** The endpoint called. */
		private final AgentEndpoint delegate = new InProcessAgentEndpoint();

		@Override
		public @Nullable String signIn(@Nullable String customerName, @Nonnull String userName, @Nonnull String password, @Nullable List<String> roleNames) {
			return delegate.signIn(customerName, userName, password, roleNames);
		}

		@Override
		public void signOut() {
			delegate.signOut();
		}

		@Override
		public void endAutomation() {
			delegate.endAutomation();
		}

		/**
		 * Calls the tool, and puts one warning in an action's answer instead of its messages.
		 *
		 * @param tool the tool
		 * @param arguments the arguments
		 * @return the answer
		 */
		@Override
		public @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			AgentAnswer answer = delegate.call(tool, arguments);
			Map<String, Object> result = answer.result();
			if ((! "action".equals(tool)) || (result == null)) {
				return answer;
			}
			Map<String, Object> warned = new LinkedHashMap<>(result);
			warned.put("messages", List.of(Map.of("severity", "warn", "summary", "SAIL warning")));
			return new AgentAnswer(warned, null, null);
		}

		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			return delegate.confirm(id, tool, arguments);
		}

		@Override
		public @Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			return delegate.answer(id, code, tool, arguments);
		}
	}

	@Test
	void testMessageOfAWarningMatchesTheEnginesWarn() {
		String warned = ACTIONS + "<action name=\"RunFromToolbar\" />";
		EngineRun run = engineString("warning", signedInteractions("desktop", warned + "<testMessage contains=\"SAIL warning\" type=\"warning\" />",
																warned + "<testMessage contains=\"SAIL warning\" type=\"info\" />"),
										new WarningEndpoint());
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										run.outcomes(), run.table()),
					reasonHas(run, 7, "expected an info message containing 'SAIL warning'"));
	}

	/**
	 * A SAIL call with a bug: it takes the executor for a browser's, which no harness call does.
	 */
	public static final class CastingCall implements SailCall {
		/**
		 * Takes the executor for a browser's.
		 *
		 * @param parameters not used
		 * @param executor the executor
		 * @return the executor's class name, which it never reaches with the engine executor
		 */
		@Override
		public @Nullable String call(@Nonnull Map<String, String> parameters, @Nonnull Executor executor) {
			InterpretedWebDriverExecutor<?, ?> browser = (InterpretedWebDriverExecutor<?, ?>) executor;
			return browser.getClass().getName();
		}
	}

	/**
	 * A SAIL call that is not an AbstractSailCall, but throws what one throws without a browser.
	 */
	public static final class LookAlikeCall implements SailCall {
		/**
		 * Throws as an AbstractSailCall does without a browser.
		 *
		 * @param parameters not used
		 * @param executor the executor
		 * @return never returns
		 */
		@Override
		public @Nullable String call(@Nonnull Map<String, String> parameters, @Nonnull Executor executor) {
			throw new IllegalStateException("LookAlikeCall needs a browser, but runs under " + executor.getClass().getSimpleName());
		}
	}

	/**
	 * A SAIL call that skips the test, as a call does when the browser lacks what it needs.
	 */
	public static final class SkippingCall implements SailCall {
		/**
		 * Skips the test.
		 *
		 * @param parameters not used
		 * @param executor not used
		 * @return never returns
		 */
		@Override
		public @Nullable String call(@Nonnull Map<String, String> parameters, @Nonnull Executor executor) {
			throw new TestAbortedException("SkippingCall: this browser cannot do it");
		}
	}

	@Test
	void aCallThatSkipsTheTestSkipsItAsInTheBrowserUnlessAFailureCameFirst() {
		String skip = "<call className=\"sail.engine.SailEngineStepsH2Test$SkippingCall\" />";
		String skippedScript = signedInteractions("desktop", skip + "<comment>never</comment>", ACTIONS);
		TestAbortedException skipped = assertThrows(TestAbortedException.class, () -> engineString("skipped", skippedScript));
		EngineRun failed = engineString("failed, then skipped", signedInteractions("desktop", ACTIONS + "<testValue binding=\"outcome\" value=\"not the outcome\" />" +
																					skip + "<comment>never</comment>",
																				ACTIONS));
		AssertionError failure = failed.failure();
		assertAll(() -> assertEquals("SkippingCall: this browser cannot do it", skipped.getMessage()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN, Outcome.NOT_RUN),
										failed.outcomes(), failed.table()),
					reasonHas(failed, 3, "skipped the test: SkippingCall: this browser cannot do it"),
					() -> assertTrue((failure != null) &&
										Objects.requireNonNull(failure.getMessage()).contains("Then a step skipped the test, so no later step ran: SkippingCall"),
										String.valueOf(failure)));
	}

	@Test
	void aCheckStaysVacuousAfterAStepThatDidNothingUntilANavigation() {
		// the upload does nothing here, and the conversation carries on into the after procedure and the next
		// interaction, so the checks there may hold only because of it; a navigation starts afresh (as does a sign in,
		// with which each interaction of the other tests starts)
		String nothing = "<upload action=\"ActionsUpload\" file=\"sail/files/sail-upload.txt\" />";
		String check = "<testValue binding=\"outcome\" value=\"\" />";
		EngineRun run = engineString("vacuous across", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
															"<interaction name=\"A\"><method>" + LOGIN + ACTIONS + nothing + check + "</method>" +
																"<after>" + check + "</after></interaction>" +
															"<interaction name=\"B\"><method>" + check + ACTIONS + check + "</method></interaction>" +

														"</automation>");
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.VACUOUS,
												Outcome.VACUOUS,
												Outcome.VACUOUS, Outcome.PASSED, Outcome.PASSED),
										run.outcomes(), run.table()),
					() -> assertEquals("step 3 did nothing", run.steps().get(3).reason(), run.table()),
					() -> assertEquals("step 3 of A did nothing", run.steps().get(4).reason(), run.table()),
					() -> assertEquals("step 3 of A did nothing", run.steps().get(5).reason(), run.table()));
	}

	@Test
	void aRemoveDeclinedRemovesNothingAndPasses() {
		// both browsers ask before a Remove, so confirm="false" is the person declining: the row stays zoomed in
		String row = "<navigateEdit module=\"kitchensink\" document=\"OrderedGridFixture\" />" +
						"<dataEnter binding=\"name\" value=\"SAIL declined\" />" +
						"<dataGridNew binding=\"rows\" /><dataEnter binding=\"name\" value=\"Kept row\" />";
		EngineRun run = engineString("remove declined", signedInteractions("desktop", row + "<remove confirm=\"false\" />" +
																			"<testValue binding=\"name\" value=\"Kept row\" />" +
																			"<remove />" +
																			"<testValue binding=\"name\" value=\"SAIL declined\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED),
										run.outcomes(), run.table()),
					() -> assertEquals(List.of(new EngineStepResult.Hold(EngineStepResult.HoldKind.VIEW_CONFIRMATION, "remove", "Remove",
																			"the browsers ask before every Remove", EngineStepResult.HoldAnswer.DECLINED)),
										run.steps().get(5).holds(), run.table()));
	}
}
