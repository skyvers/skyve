package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.metadata.sail.execution.Executor;
import org.skyve.metadata.sail.execution.SailCall;
import org.skyve.metadata.sail.language.step.TestValue;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;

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
	/** The step that opens a new lookup value. */
	private static final String LOOKUP_VALUE = "<navigateEdit module=\"kitchensink\" document=\"LookupDescription\" />";

	@BeforeEach
	@SuppressWarnings("static-method") // JUnit runs it on the instance
	void admin() {
		user("admin", "admin");
	}

	/**
	 * Wraps interactions in an automation under Verify, each signing admin in first.
	 *
	 * @param each each interaction's steps, after the login
	 * @return the SAIL
	 */
	private static String interactions(String... each) {
		StringBuilder result = new StringBuilder("<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">");
		for (int i = 0; i < each.length; i++) {
			result.append("<interaction name=\"Case ").append(i).append("\"><method>").append(LOGIN).append(each[i]).append("</method></interaction>");
		}
		return result.append("</automation>").toString();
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
		EngineRun run = engineString("switchMode", interactions("<switchMode />" + ACTIONS));
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(run), run.table());
	}

	@Test
	void tabSelectPassesForATabOfTheAgentViewAndFailsForAnother() {
		EngineRun run = engineString("tabSelect", interactions(ACTIONS + "<tabSelect path=\"Tab button\" />",
																ACTIONS + "<tabSelect path=\"No such tab\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 5, "The agent view of kitchensink.ActionsFixture has no tab No such tab"));
	}

	@Test
	void testWidgetOfABindingChecksItIsShownAndEnabled() {
		EngineRun run = engineString("testWidget binding", interactions(ACTIONS + "<testWidget binding=\"eventText\" visible=\"true\" />" +
																				"<dataEnter binding=\"hideEventText\" value=\"true\" />" +
																				"<testWidget binding=\"eventText\" visible=\"false\" />" +
																				"<testWidget binding=\"outcome\" enabled=\"false\" />",
																			ACTIONS + "<testWidget binding=\"eventText\" visible=\"false\" />",
																			ACTIONS + "<testWidget binding=\"outcome\" enabled=\"true\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 8, "eventText"),
					reasonHas(run, 11, "outcome"));
	}

	@Test
	void testWidgetOfAnActionChecksTheEngineOffersIt() {
		EngineRun run = engineString("testWidget action", interactions(ACTIONS + "<testWidget action=\"RunFromToolbar\" enabled=\"true\" />" +
																				"<dataEnter binding=\"disableToolbarAction\" value=\"true\" />" +
																				"<testWidget action=\"RunFromToolbar\" enabled=\"false\" />" +
																				"<testWidget action=\"RunWithoutTrigger\" visible=\"false\" />",
																			ACTIONS + "<testWidget action=\"RunWithoutTrigger\" visible=\"true\" />",
																			ACTIONS + "<testWidget action=\"NoSuchAction\" visible=\"false\" />",
																			ACTIONS + "<testWidget tab=\"Tab button\" enabled=\"true\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED),
										outcomes(run), run.table()),
					reasonHas(run, 8, "RunWithoutTrigger"),
					reasonHas(run, 11, "The agent view has no action NoSuchAction"),
					reasonHas(run, 14, "not yet supported: testWidget of a tab's state"));
	}

	@Test
	void testWidgetOfANewRecordsActionReadsTheCreateView() {
		// the user wizard's Back is on the create view only, and invisible on its first step
		EngineRun run = engineString("create view", interactions("<navigateEdit module=\"admin\" document=\"User\" />" +
																	"<testWidget action=\"Back\" visible=\"false\" />"));
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(run), run.table());
	}

	@Test
	void testMessageChecksTheMessagesOfTheStepBefore() {
		String refusedSave = LOOKUP_VALUE + "<save testSuccess=\"false\" />";
		EngineRun run = engineString("testMessage", interactions(refusedSave + "<testMessage contains=\"required\" type=\"error\" />",
																	refusedSave + "<testMessage contains=\"no such words\" />",
																	refusedSave + "<testMessage contains=\"required\" type=\"info\" />",
																	LOOKUP_VALUE + "<testMessage contains=\"required\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 7, "no such words"),
					reasonHas(run, 11, "info"),
					reasonHas(run, 14, "required"));
	}

	@Test
	void testMenuChecksTheAgentsMenu() {
		EngineRun run = engineString("testMenu", interactions("<testMenu module=\"kitchensink\" />" +
																	"<testMenu module=\"kitchensink\" item=\"Lookup values\" />" +
																	"<testMenu module=\"admin\" item=\"Security Admin/Sign In History\" />" +
																	"<testMenu module=\"kitchensink\" item=\"Actions Fixture\" />" +
																	"<testMenu module=\"admin\" item=\"Tags\" present=\"false\" />" +
																	"<testMenu module=\"kitchensink\" item=\"No such item\" present=\"false\" />",
																"<testMenu module=\"admin\" item=\"Tags\" />",
																"<testMenu module=\"kitchensink\" item=\"Lookup values\" present=\"false\" />",
																"<testMenu module=\"kitchensink\" item=\"Condition Node Tree\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED),
										outcomes(run), run.table()),
					reasonHas(run, 8, "expected the menu to show the item Tags of module admin but it does not"),
					reasonHas(run, 10, "expected the menu not to show the item Lookup values of module kitchensink but it does"),
					reasonHas(run, 12, "not yet supported: testMenu of a TreeItem"));
	}

	@Test
	void navigateMenuFollowsAnItemTheAgentsMenuOffers() {
		EngineRun run = engineString("navigateMenu", interactions("<navigateMenu module=\"admin\" item=\"Security Admin/Sign In History\" />" +
																		"<testGridRows minRows=\"0\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"Actions Fixture\" />" +
																		"<testValue binding=\"outcome\" value=\"\" />",
																	"<navigateMenu module=\"admin\" item=\"Tags\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"Condition Node Tree\" />",
																	"<navigateMenu module=\"kitchensink\" item=\"No such item\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 7, "The menu of admin does not offer an agent the item Tags of module admin"),
					reasonHas(run, 9, "not yet supported: navigateMenu to a TreeItem"),
					reasonHas(run, 11, "module kitchensink has no menu item No such item"));
	}

	@Test
	void captureTitleKeepsTheViewsTitle() {
		EngineRun run = engineString("captureTitle", interactions(ACTIONS + "<captureTitle variable=\"fixture\" pattern=\"(\\w+) Fixture\" />" +
																		"<dataEnter binding=\"eventText\" value=\"{var:fixture}\" />" +
																		"<testValue binding=\"eventText\" value=\"Actions\" />",
																	ACTIONS + "<captureTitle variable=\"number\" pattern=\"(\\d+)\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 7, "which the pattern (\\d+) does not match"));
	}

	@Test
	void captureCellOfADataGridKeepsTheCell() {
		String rows = "<navigateEdit module=\"kitchensink\" document=\"OrderedGridFixture\" />" +
						"<dataEnter binding=\"name\" value=\"SAIL cells\" />" +
						"<dataGridNew binding=\"rows\" /><dataEnter binding=\"name\" value=\"First row\" /><zoomOut />";
		EngineRun run = engineString("captureCell", interactions(rows + "<captureCell binding=\"rows\" row=\"0\" column=\"name\" variable=\"first\" pattern=\"^(\\w+) \" />" +
																		"<dataEnter binding=\"name\" value=\"{var:first}\" />" +
																		"<testValue binding=\"name\" value=\"First\" />",
																	rows + "<captureCell binding=\"rows\" row=\"0\" column=\"name\" variable=\"third\" pattern=\"^Third\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 15, "[rows] column [name] shows 'First row', which the pattern ^Third does not match"));
	}

	@Test
	void callRunsAPureJavaCallAndReportsOneThatNeedsTheBrowser() {
		String echo = "<call className=\"org.skyve.sail.EchoCall\" variable=\"echo\"><parameter name=\"text\" value=\"echoed\" />";
		EngineRun run = engineString("call", interactions(ACTIONS + echo + "</call>" +
																"<dataEnter binding=\"eventText\" value=\"{var:echo}\" />" +
																"<testValue binding=\"eventText\" value=\"echoed\" />",
															echo + "<parameter name=\"fail\" value=\"assert\" /></call>",
															echo + "<parameter name=\"fail\" value=\"error\" /></call>",
															"<call className=\"java.lang.String\" />",
															"<call className=\"sail.engine.BrowserOnlyCall\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.NOT_SUPPORTED),
										outcomes(run), run.table()),
					reasonHas(run, 6, "EchoCall was asked to fail an assertion on echoed"),
					reasonHas(run, 8, "EchoCall was asked to throw on echoed"),
					reasonHas(run, 10, "java.lang.String"),
					reasonHas(run, 12, "not yet supported: call of sail.engine.BrowserOnlyCall"));
	}

	@Test
	void testDataEnterFillsTheViewWithGeneratedData() {
		EngineRun run = engineString("testDataEnter", interactions(LOOKUP_VALUE + "<testDataEnter /><save /><testSuccess />"));
		EngineRun none = engineString("testDataEnter, no view", interactions("<testDataEnter />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(run), run.table()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED), outcomes(none), none.table()),
					reasonHas(none, 1, "has no context"));
	}

	@Test
	void aCheckThatHoldsAfterAStepThatDidNothingIsVacuous() {
		// in a browser the upload action sets the outcome to "Actions Upload ran"; here it does nothing, so a check of the
		// outcome it would have changed holds only because of that: vacuous; a check of the step before it fails
		EngineRun run = engineString("vacuous", interactions(ACTIONS + "<upload action=\"ActionsUpload\" file=\"sail/files/sail-upload.txt\" />" +
																	"<testValue binding=\"outcome\" value=\"\" />" +
																	"<action name=\"RunFromToolbar\" /><testSuccess />" +
																	"<testValue binding=\"outcome\" value=\"Run From Toolbar ran\" />",
																ACTIONS + "<testValue binding=\"outcome\" value=\"\" />",
																ACTIONS + "<upload action=\"ActionsUpload\" file=\"sail/files/sail-upload.txt\" /><testSuccess />",
																ACTIONS + "<testWidget tab=\"Tab button\" enabled=\"true\" /><pause millis=\"1\" />" +
																	"<testValue binding=\"outcome\" value=\"\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.VACUOUS, Outcome.PASSED, Outcome.PASSED, Outcome.VACUOUS,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.NOT_SUPPORTED, Outcome.PASSED),
										outcomes(run), run.table()),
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
	void tabSelectFindsANestedTabByItsPath() {
		String conditions = "<navigateEdit module=\"kitchensink\" document=\"ConditionsFixture\" />";
		EngineRun run = engineString("nested tab", interactions(conditions + "<tabSelect path=\"Positive attributes, condition names::tab\" />",
																conditions + "<tabSelect path=\"No such tab::tab\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 5, "has no tab No such tab::tab"));
	}

	@Test
	void underNoneTheChecksDoNoWork() {
		EngineRun run = engineString("none", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"None\" xmlns=\"http://www.skyve.org/xml/sail\">" +
												"<interaction name=\"None\"><method>" + LOGIN + ACTIONS +
												"<testMessage contains=\"no such words\" />" +
												"<testWidget binding=\"noSuchBinding\" />" +
												"<testMenu module=\"kitchensink\" item=\"Lookup values\" present=\"false\" />" +
												"</method></interaction></automation>");
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(run), run.table());
	}

	@Test
	void whatTheEngineDoesNotAnswerIsNotSupported() {
		EngineRun run = engineString("not answered", interactions("<navigateList module=\"kitchensink\" document=\"LookupDescription\" />" +
																		"<captureTitle variable=\"title\" />",
																	ACTIONS + "<testWidget binding=\"rows\" enabled=\"true\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED),
										outcomes(run), run.table()),
					reasonHas(run, 2, "not yet supported: captureTitle of a list view"),
					reasonHas(run, 5, "not yet supported: testWidget of a grid's or display widget's enabled state"));
	}

	@Test
	void aCallThatCannotBeMadeOrGivesNoValueFails() {
		EngineRun run = engineString("bad calls", interactions("<call className=\"org.skyve.sail.EchoCall\" variable=\"echo\" />",
																"<call className=\"no.such.Call\" />",
																"<call className=\"sail.engine.SailEngineStepsH2Test$NoConstructorCall\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 1, "gave no value to keep in {var:echo}"),
					reasonHas(run, 3, "names a class that cannot be loaded"),
					reasonHas(run, 5, "cannot be made with a public no-argument constructor"));
	}

	@Test
	void aMenuPathThroughAnItemThatIsNotAGroupHasNoItem() {
		EngineRun run = engineString("menu paths", interactions("<navigateMenu module=\"kitchensink\" item=\"Lookup values/More\" />",
																"<testMenu module=\"noSuchModule\" present=\"false\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.PASSED), outcomes(run), run.table()),
					reasonHas(run, 1, "module kitchensink has no menu item Lookup values/More"));
	}

	@Test
	void testMessageReadsTheViewAfterASignInAndFailsAfterAStepThatDidNothing() {
		EngineRun run = engineString("testMessage sources", interactions(LOOKUP_VALUE + "<save testSuccess=\"false\" /><testMessage contains=\"required\" />",
																			ACTIONS + "<upload action=\"ActionsUpload\" file=\"sail/files/sail-upload.txt\" />" +
																				"<testMessage contains=\"ran\" />",
																			LOOKUP_VALUE + LOGIN + "<testMessage contains=\"required\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 7, "the step before did not run: not yet supported: upload"),
					reasonHas(run, 11, "but the messages are []"));
	}

	@Test
	void testWidgetOfABuiltInActionTheEngineDoesNotOfferIsHidden() {
		// a top-level record has no Remove, which the view does not name either: a built-in action is never unknown
		EngineRun run = engineString("built-in action", interactions(ACTIONS + "<testWidget action=\"Remove\" visible=\"false\" />",
																		ACTIONS + "<testWidget action=\"Remove\" visible=\"true\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonHas(run, 5, "expected the action Remove to be visible"));
	}

	@Test
	void captureCellOfAColumnTheGridDoesNotShowFails() {
		String rows = "<navigateEdit module=\"kitchensink\" document=\"OrderedGridFixture\" />" +
						"<dataEnter binding=\"name\" value=\"SAIL cells\" />" +
						"<dataGridNew binding=\"rows\" /><dataEnter binding=\"name\" value=\"First row\" /><zoomOut />";
		EngineRun run = engineString("captureCell column", interactions(rows + "<captureCell binding=\"rows\" row=\"0\" column=\"noSuchColumn\" variable=\"cell\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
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
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					reasonHas(run, 2, "not the outcome"));
	}

	@Test
	void navigateMenuToAModuleTheUserCannotSeeFails() {
		user("menuless", "menuless", "admin.BasicUser");
		EngineRun run = engineString("unseen module", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
															"<interaction name=\"Menuless\"><method><login user=\"menuless\" password=\"menuless\" />" +
															"<navigateMenu module=\"kitchensink\" item=\"Lookup values\" />" +
															"</method></interaction></automation>");
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					reasonHas(run, 1, "The menu of menuless does not offer an agent the item Lookup values of module kitchensink"));
	}

	@Test
	void testWidgetOfAViewTheEngineHasEndedFails() {
		// the next interaction signs in again, which ends the engine's conversations, but the context is still there;
		// before a testFailure the refusal is not thrown at once, but the check cannot be made, which ends the interaction
		EngineRun run = engineString("ended view", interactions(ACTIONS, "<testWidget binding=\"eventText\" /><testFailure />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN), outcomes(run), run.table()),
					reasonHas(run, 3, "The view cannot be observed: conversationEnded"));
	}

	@Test
	void aFilterThatDidNothingIsPutBackByALaterFilterOfItsColumnOrAClear() {
		// the engine cannot take notEquals on a date time shown as a date; a later filter of that column, or a clear,
		// leaves the list as a browser's, but a filter of another column does not
		String list = "<navigateList module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" />" +
						"<listGridFilter column=\"dateTimeAsDate\" operator=\"notEquals\" value=\"06/15/2021\" />";
		String none = "<testGridRows minRows=\"0\" maxRows=\"0\" />";
		EngineRun run = engineString("put back", interactions(list + none + "<listGridFilter column=\"dateTimeAsDate\" />" + none,
																list + "<listGridClearFilter />" + none,
																list + "<listGridFilter column=\"text\" value=\"SAIL\" />" + none));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.VACUOUS, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.PASSED, Outcome.VACUOUS),
										outcomes(run), run.table()),
					() -> assertEquals("step 3 did nothing", run.steps().get(15).reason(), run.table()));
	}
}
