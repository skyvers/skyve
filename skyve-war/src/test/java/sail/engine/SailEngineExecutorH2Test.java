package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Objects;
import java.util.function.Predicate;
import java.util.stream.IntStream;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.step.interaction.session.Login;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;
import org.skyve.sail.engine.SailEngineExecutor;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.Startup.StartupExtension;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import util.AbstractEngineSail;

/**
 * Tests the SAIL engine executor on H2 with small scripts over the Kitchen Sink's Agent Fixture (an expense claim):
 * signing in, data entry and display text, actions, save and delete, the test strategies, and the steps it does not
 * map yet.
 */
class SailEngineExecutorH2Test extends AbstractEngineSail {
	/** The user the scripts sign in as. */
	private static final String ADMIN = "admin";
	/** Its password. */
	private static final String ADMIN_PASSWORD = "admin";
	/** The steps that sign in, before each script's own. */
	private static final String LOGIN = "<login user=\"admin\" password=\"admin\" />";
	/** The step that opens a new grid fixture, whose HumanAction is held for a person. */
	private static final String NEW_GRID_FIXTURE = "<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" />";
	/** The step that opens a new dialogs fixture, whose actions ask. */
	private static final String NEW_DIALOGS_FIXTURE = "<navigateEdit module=\"kitchensink\" document=\"DialogsFixture\" />";
	/** The step that opens a new claim. */
	private static final String NEW_CLAIM = "<navigateEdit module=\"kitchensink\" document=\"AgentFixture\" />";
	/** The step that opens a new upload fixture, whose content fields take files. */
	private static final String NEW_UPLOAD_FIXTURE = "<navigateEdit module=\"kitchensink\" document=\"UploadFixture\" />";

	@BeforeEach
	@SuppressWarnings("static-method") // JUnit runs it on the instance
	void data() {
		user(ADMIN, ADMIN_PASSWORD);
		AgentFixtureCategory taxi = AgentFixtureCategory.newInstance();
		taxi.setName("Taxi");
		taxi.setKind(AgentFixtureCategory.Kind.travel);
		taxi.setTaxRate(new Decimal5("0.10000"));
		taxi.setTaxable(Boolean.TRUE);
		taxi.setActive(Boolean.TRUE);
		Persistence p = CORE.getPersistence();
		p.save(taxi);
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * Wraps steps in an automation of one interaction.
	 *
	 * @param strategy the automation's test strategy
	 * @param steps the steps
	 * @return the SAIL
	 */
	private static String automation(TestStrategy strategy, String... steps) {
		return "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"" + strategy +
				"\" xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Test\"><method>" +
				String.join("", steps) + "</method></interaction></automation>";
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
	 * Returns a step's reason.
	 *
	 * @param run the run
	 * @param index the step's position from 0
	 * @return the reason
	 */
	private static String reason(EngineRun run, int index) {
		return Objects.requireNonNull(run.steps().get(index).reason(), run.table());
	}

	/**
	 * Checks a step's reason, reading it once.
	 *
	 * @param run the run
	 * @param index the step's position from 0
	 * @param test what the reason must satisfy
	 * @return the check
	 */
	private static Executable reasonThat(EngineRun run, int index, Predicate<String> test) {
		return () -> {
			String reason = reason(run, index);
			assertTrue(test.test(reason), reason);
		};
	}

	/**
	 * Counts the claims saved.
	 *
	 * @return the count
	 */
	private static int claims() {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		return p.newDocumentQuery(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME).beanResults().size();
	}

	@Test
	void aWrongPasswordIsRefusedAndTestFailureSaysSo() {
		EngineRun run = engineString("login", automation(TestStrategy.Assert,
															"<login user=\"admin\" password=\"not the password\" />",
															"<testFailure message=\"not correct\" />",
															LOGIN,
															"<testSuccess />"));
		assertNull(run.failure(), run.table());
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(run));
	}

	@Test
	void aWrongPasswordFailsTheLoginStepWithoutCallingTheEngine() {
		EngineRun run = engineString("login", automation(TestStrategy.Verify,
															"<login user=\"admin\" password=\"not the password\" />",
															NEW_CLAIM));
		assertNotNull(run.failure(), run.table());
		assertAll(() -> assertEquals(List.of(Outcome.FAILED, Outcome.NOT_RUN), outcomes(run)),
					() -> assertEquals("IllegalStateException: Login as admin failed: The user name or password is not correct", reason(run, 0)));
	}

	@Test
	void anUnknownUserFailsTheLoginAsAWrongPasswordDoes() {
		EngineRun run = engineString("login", automation(TestStrategy.Assert,
															"<login user=\"nobody\" password=\"admin\" />",
															"<testFailure />",
															"<login user=\"nobody\" password=\"admin\" />",
															"<testSuccess />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN), outcomes(run)),
					() -> assertEquals("IllegalStateException: Login as nobody failed: The user name or password is not correct", reason(run, 2)));
	}

	@Test
	void aClaimIsEnteredApprovedAndSavedThroughTheEngine() {
		EngineRun run = sailResourceString(automation(TestStrategy.Assert,
														LOGIN,
														NEW_CLAIM,
														"<dataEnter binding=\"kind\" value=\"1\" />",
														"<testValue binding=\"kind\" value=\"Travel\" />",
														"<testValue binding=\"kind\" value=\"1\" />",
														"<testValue binding=\"kind\" value=\"Travel\" />",
														"<lookupDescriptionAutoComplete binding=\"category\" search=\"Tax\" />",
														"<testValue binding=\"category\" value=\"Taxi\" />",
														"<dataEnter binding=\"amount\" value=\"22.00\" />",
														"<testValue binding=\"amountExTax\" value=\"20.00\" />",
														"<testValue binding=\"amountTax\" value=\"2.00\" />",
														"<dataEnter binding=\"reference\" value=\"R-{run}\" />",
														"<captureValue binding=\"reference\" variable=\"reference\" />",
														"<testValue binding=\"reference\" value=\"{var:reference}\" />",
														"<action name=\"Approve\" confirm=\"false\" />",
														"<testValue binding=\"approved\" value=\"false\" />",
														"<action name=\"Approve\" />",
														"<testValue binding=\"approved\" value=\"true\" />",
														"<save />",
														"<testSuccess />",
														"<comment>Saved claim {var:reference}</comment>"));
		assertAll(() -> assertTrue(run.steps(Outcome.FAILED).isEmpty(), run.table()),
					() -> assertEquals(1, claims()));
	}

	@Test
	void aDeleteIsHeldThenConfirmedForThePerson() {
		EngineRun run = engineString("delete", automation(TestStrategy.Assert,
														LOGIN,
														NEW_CLAIM,
														"<dataEnter binding=\"reference\" value=\"R-{run}\" />",
														"<save />",
														"<delete confirm=\"false\" />",
														"<testSuccess />",
														"<delete />",
														"<testSuccess />",
														"<testValue binding=\"reference\" value=\"R-{run}\" />"));
		assertAll(() -> assertEquals(Outcome.PASSED, run.steps().get(6).outcome(), run.table()),
					() -> assertEquals(Outcome.FAILED, run.steps().get(8).outcome(), run.table()),
					() -> assertEquals("IllegalStateException: <testValue/> has no context: navigate to a view first", reason(run, 8)),
					() -> assertEquals(0, claims()));
	}

	/**
	 * Lists the confirmations a step met, each as the table describes it.
	 *
	 * @param run the run
	 * @param index the step's position from 0
	 * @return each hold, described
	 */
	private static List<String> holds(EngineRun run, int index) {
		return run.steps().get(index).holds().stream().map(EngineStepResult.Hold::describe).toList();
	}

	@Test
	void aHeldActionAndADeleteAreConfirmedWithNoConfirmOrConfirmTrueAndTheTraceShowsEach() {
		EngineRun run = engineString("holds", automation(TestStrategy.Assert,
															LOGIN,
															NEW_GRID_FIXTURE,
															"<action name=\"HumanAction\" />",
															"<testValue binding=\"humanCount\" value=\"1\" />",
															"<action name=\"HumanAction\" confirm=\"true\" />",
															"<testValue binding=\"humanCount\" value=\"2\" />",
															NEW_CLAIM,
															"<dataEnter binding=\"reference\" value=\"R-{run}\" />",
															"<save />",
															"<delete />",
															"<testSuccess />"));
		assertAll(() -> assertNull(run.failure(), run.table()),
					() -> assertEquals(Outcome.PASSED, run.steps().get(2).outcome(), run.table()),
					() -> assertEquals(1, holds(run, 2).size(), run.table()),
					() -> assertTrue(holds(run, 2).get(0).startsWith("human action held by action on "), run.table()),
					() -> assertTrue(holds(run, 2).get(0).endsWith(": confirmed"), run.table()),
					() -> assertEquals(holds(run, 2), holds(run, 4), run.table()),
					() -> assertEquals(List.of(), holds(run, 3), run.table()),
					() -> assertEquals(2, holds(run, 9).size(), run.table()),
					() -> assertTrue(holds(run, 9).get(0).startsWith("view confirmation held by delete on Delete ("), run.table()),
					() -> assertTrue(holds(run, 9).get(1).startsWith("delete held by delete on Agent Fixture"), run.table()),
					() -> assertTrue(holds(run, 9).get(1).endsWith(": confirmed"), run.table()),
					() -> assertEquals(0, claims()));
	}

	@Test
	void aHeldActionTheStepDeclinesDoesNotRunAndAnotherCallIsNotBlockedByIt() {
		EngineRun run = engineString("declined", automation(TestStrategy.Assert,
															LOGIN,
															NEW_GRID_FIXTURE,
															"<action name=\"HumanAction\" confirm=\"false\" />",
															"<testSuccess />",
															"<testValue binding=\"humanCount\" value=\"0\" />",
															"<action name=\"HumanAction\" />",
															"<testValue binding=\"humanCount\" value=\"1\" />"));
		assertAll(() -> assertNull(run.failure(), run.table()),
					() -> assertEquals(List.of(), run.steps(Outcome.FAILED), run.table()),
					() -> assertEquals(1, holds(run, 2).size(), run.table()),
					() -> assertTrue(holds(run, 2).get(0).startsWith("human action held by action on "), run.table()),
					() -> assertTrue(holds(run, 2).get(0).endsWith(": declined"), run.table()),
					() -> assertTrue(holds(run, 5).get(0).endsWith(": confirmed"), run.table()));
	}

	/**
	 * A question is answered OK or Yes as the person would answer it, and declined with Cancel or No: Ask Once's Cancel
	 * ends the call with nothing run (sent as the form's decline), and Ask Yes or No's No goes on; each is recorded.
	 */
	@Test
	void aQuestionIsAnsweredOkAndItsCancelRunsNothingWhileItsNoGoesOn() {
		EngineRun run = engineString("questions", automation(TestStrategy.Assert,
																LOGIN,
																NEW_DIALOGS_FIXTURE,
																"<action name=\"AskOnce\" confirm=\"false\" />",
																"<action name=\"AskYesNo\" confirm=\"false\" />",
																"<testValue binding=\"outcome\" value=\"Yes or No answered No\" />",
																"<action name=\"AskOnce\" />",
																"<testValue binding=\"outcome\" value=\"Ask once answered OK\" />"));
		assertAll(() -> assertNull(run.failure(), run.table()),
					() -> assertEquals(List.of(), run.steps(Outcome.FAILED), run.table()),
					() -> assertEquals(1, holds(run, 2).size(), run.table()),
					() -> assertTrue(holds(run, 2).get(0).startsWith("question held by action on "), run.table()),
					() -> assertTrue(holds(run, 2).get(0).endsWith(": declined"), run.table()),
					() -> assertTrue(holds(run, 3).get(0).endsWith(": declined"), run.table()),
					() -> assertEquals(1, holds(run, 5).size(), run.table()),
					() -> assertTrue(holds(run, 5).get(0).endsWith(": confirmed"), run.table()));
	}

	@Test
	void aStepThatDeclinesButMeetsNoConfirmationFails() {
		EngineRun action = engineString("not held", automation(TestStrategy.Assert, LOGIN, NEW_GRID_FIXTURE, "<action name=\"NoteSelection\" confirm=\"false\" />"));
		EngineRun save = engineString("not held", automation(TestStrategy.Assert, LOGIN, NEW_GRID_FIXTURE, "<save confirm=\"false\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(action), action.table()),
					() -> assertTrue(reason(action, 2).startsWith("IllegalStateException: Nothing was held or asked for <action/> to decline: "), reason(action, 2)),
					() -> assertEquals(List.of(), holds(action, 2), action.table()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(save), save.table()),
					() -> assertTrue(reason(save, 2).startsWith("IllegalStateException: Nothing was held or asked for <save/> to decline: "), reason(save, 2)));
	}

	@Test
	void anUnsupportedStepFailsAndAssertStopsThere() {
		EngineRun run = engineString("unsupported", automation(TestStrategy.Assert, LOGIN, "<pause millis=\"1\" />", "<comment>after</comment>"));
		assertAll(() -> assertNotNull(run.failure()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.NOT_RUN), outcomes(run)),
					() -> assertEquals("not yet supported: pause", reason(run, 1)));
	}

	@Test
	void anUnsupportedStepFailsAndVerifyCarriesOnWithTheNextStep() {
		EngineRun run = engineString("unsupported", automation(TestStrategy.Verify, LOGIN, "<pause millis=\"1\" />", "<comment>after</comment>"));
		AssertionError failure = run.failure();
		assertAll(() -> assertNotNull(failure),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.PASSED), outcomes(run)),
					() -> assertTrue(String.valueOf(failure).contains("not yet supported: pause"), String.valueOf(failure)));
	}

	@Test
	void aContextStepTheBrowsersImplementIsNotPassedSilently() {
		EngineRun run = engineString("unsupported", automation(TestStrategy.Verify,
																LOGIN,
																"<navigateLink href=\"?a=e&amp;m=kitchensink&amp;d=AgentFixture\" />",
																"<pushEditContext module=\"kitchensink\" document=\"AgentFixture\" />",
																"<testValue binding=\"reference\" value=\"\" />",
																"<navigateBack />",
																"<refresh />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.NOT_SUPPORTED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN, Outcome.NOT_RUN),
										outcomes(run), run.table()),
					reasonThat(run, 3, r -> r.contains("was pushed without one")));
	}

	@Test
	void pushingTheViewThatIsShowingKeepsItsConversation() {
		EngineRun run = engineString("contexts", automation(TestStrategy.Assert,
															LOGIN,
															NEW_CLAIM,
															"<dataEnter binding=\"reference\" value=\"R-1\" />",
															"<pushEditContext module=\"kitchensink\" document=\"AgentFixture\" />",
															"<testValue binding=\"reference\" value=\"R-1\" />",
															"<popContext />",
															"<testValue binding=\"reference\" value=\"R-1\" />",
															"<clearContext />",
															"<testValue binding=\"reference\" value=\"R-1\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					() -> assertEquals("IllegalStateException: <testValue/> has no context: navigate to a view first", reason(run, 8)));
	}

	@Test
	void assertStopsAtTheFirstFailedCheck() {
		EngineRun run = engineString("strategy", automation(TestStrategy.Assert,
															LOGIN,
															NEW_CLAIM,
															"<testValue binding=\"reference\" value=\"x\" />",
															"<testValue binding=\"reference\" value=\"y\" />"));
		assertAll(() -> assertNotNull(run.failure()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN), outcomes(run)),
					() -> assertEquals("expected [reference] to show 'x' but it shows ''", reason(run, 2)));
	}

	@Test
	void verifyRecordsEachFailedCheckAndCarriesOn() {
		EngineRun run = engineString("strategy", automation(TestStrategy.Verify,
															LOGIN,
															NEW_CLAIM,
															"<testValue binding=\"reference\" value=\"x\" />",
															"<testValue binding=\"reference\" value=\"y\" />",
															"<testValue binding=\"reference\" value=\"\" />"));
		AssertionError failure = run.failure();
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.FAILED, Outcome.PASSED), outcomes(run)),
					() -> assertNotNull(failure),
					() -> assertTrue(String.valueOf(failure).contains("with 2 failure(s)"), String.valueOf(failure)));
	}

	@Test
	void noneMakesNoAssertion() {
		EngineRun run = engineString("strategy", automation(TestStrategy.None,
															LOGIN,
															NEW_CLAIM,
															"<testValue binding=\"reference\" value=\"x\" />",
															"<testSuccess />"));
		assertAll(() -> assertNull(run.failure(), run.table()),
					() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(run)));
	}

	@Test
	void testFailureFailsWhenTheEngineAccepted() {
		EngineRun run = engineString("failure", automation(TestStrategy.Verify,
															LOGIN,
															NEW_CLAIM,
															"<dataEnter binding=\"reference\" value=\"R-{run}\" />",
															"<save />",
															"<testFailure />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run)),
					reasonThat(run, 4, r -> r.contains("expected a failure but it answered with the messages")));
	}

	@Test
	void testSuccessFailsWhenTheEngineRefused() {
		EngineRun run = engineString("success", automation(TestStrategy.Verify,
															LOGIN,
															NEW_CLAIM,
															"<action name=\"Approve\" testSuccess=\"false\" />",
															"<testSuccess />",
															"<testFailure message=\"Approve\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.PASSED), outcomes(run), run.table()),
					reasonThat(run, 3, r -> r.contains("expected success but the engine refused: actionNotOffered")));
	}

	@Test
	void anActionTheEngineRefusesFailsItsImplicitSuccessCheck() {
		EngineRun run = engineString("refused", automation(TestStrategy.Assert, LOGIN, NEW_CLAIM, "<action name=\"Approve\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run)),
					reasonThat(run, 2, r -> r.startsWith("expected no error messages after <action/> but the engine refused: actionNotOffered")));
	}

	@Test
	void displayTextTheConverterCannotParseIsRefused() {
		EngineRun run = engineString("conversion", automation(TestStrategy.Verify,
																LOGIN,
																NEW_CLAIM,
																"<dataEnter binding=\"amount\" value=\"twenty-two\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run)),
					reasonThat(run, 2, r -> r.startsWith("IllegalArgumentException: 'twenty-two' is not a decimal2 for [amount]: ")));
	}

	@Test
	void aCheckBoxTakesOnlyTrueOrFalse() {
		EngineRun run = engineString("conversion", automation(TestStrategy.Verify, LOGIN, NEW_CLAIM, "<dataEnter binding=\"locked\" value=\"yes\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run)),
					reasonThat(run, 2, r -> r.startsWith("IllegalArgumentException")));
	}

	@Test
	void aComboPositionCountsItsEmptyFirstEntry() {
		EngineRun run = engineString("combo", automation(TestStrategy.Verify,
														LOGIN,
														NEW_CLAIM,
														"<dataEnter binding=\"kind\" value=\"2\" />",
														"<testValue binding=\"kind\" value=\"Office\" />",
														"<dataEnter binding=\"kind\" value=\"Travel\" match=\"code\" />",
														"<testValue binding=\"kind\" value=\"Travel\" />",
														"<dataEnter binding=\"kind\" value=\"0\" />",
														"<testValue binding=\"kind\" value=\"\" />",
														"<dataEnter binding=\"kind\" value=\"3\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					() -> assertEquals("IllegalStateException: [kind] has no option at 3: it has 2", reason(run, 8)));
	}

	@Test
	void dataEnterOnALookupPicksTheFirstMatchOrClearsIt() {
		EngineRun run = engineString("lookup", automation(TestStrategy.Verify,
														LOGIN,
														NEW_CLAIM,
														"<dataEnter binding=\"kind\" value=\"Travel\" match=\"code\" />",
														"<dataEnter binding=\"category\" value=\"Tax\" />",
														"<testValue binding=\"category\" value=\"Taxi\" />",
														"<dataEnter binding=\"category\" value=\"\" />",
														"<testValue binding=\"category\" value=\"\" />",
														"<dataEnter binding=\"category\" value=\"Limousine\" />",
														"<lookupDescriptionPick binding=\"category\" row=\"0\" />",
														"<testValue binding=\"category\" value=\"Taxi\" />",
														"<lookupDescriptionPick binding=\"category\" rowContaining=\"Bus\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.NOT_RUN, Outcome.NOT_RUN, Outcome.NOT_RUN),
										outcomes(run), run.table()),
					() -> assertEquals("IllegalStateException: Lookup [category] offers no record for 'Limousine'", reason(run, 7)));
	}

	@Test
	void aLookupIsPickedByPositionOrContent() {
		EngineRun run = engineString("lookup", automation(TestStrategy.Verify,
														LOGIN,
														NEW_CLAIM,
														"<dataEnter binding=\"kind\" value=\"Travel\" match=\"code\" />",
														"<lookupDescriptionPick binding=\"category\" row=\"0\" />",
														"<testValue binding=\"category\" value=\"Taxi\" />",
														"<lookupDescriptionAutoComplete binding=\"category\" search=\"Ta\" pick=\"axi\" />",
														"<testValue binding=\"category\" value=\"Taxi\" />",
														"<lookupDescriptionPick binding=\"category\" rowContaining=\"Bus\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					() -> assertEquals("IllegalStateException: Lookup [category] offers no row containing 'Bus'", reason(run, 7)));
	}

	@Test
	void stepsBeforeAnyLoginFail() {
		EngineRun run = engineString("signed out", automation(TestStrategy.Verify, NEW_CLAIM));
		assertEquals("IllegalStateException: No one is signed in: a <login/> must succeed first", reason(run, 0));
	}

	@Test
	void logoutClearsTheContexts() {
		EngineRun run = engineString("logout", automation(TestStrategy.Verify, LOGIN, NEW_CLAIM, "<logout />", "<save />"));
		assertEquals("IllegalStateException: <save/> has no context: navigate to a view first", reason(run, 3));
	}

	/**
	 * Wraps interactions in an automation run under Verify, each its own interaction, so a step that throws ends only
	 * its own interaction.
	 *
	 * @param each each interaction's steps
	 * @return the SAIL
	 */
	private static String interactions(String... each) {
		StringBuilder result = new StringBuilder("<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">");
		for (int i = 0; i < each.length; i++) {
			result.append("<interaction name=\"Test ").append(i).append("\"><method>").append(each[i]).append("</method></interaction>");
		}
		return result.append("</automation>").toString();
	}

	@Test
	void everyStepOnlyABrowserTakesIsReportedNotYetSupported() {
		EngineRun run = engineString("browser only", automation(TestStrategy.Verify,
																LOGIN,
																NEW_CLAIM,
																"<switchMode />",
																"<navigateTree module=\"kitchensink\" query=\"qConditionsFixtureNodes\" />",
																"<navigateMap module=\"kitchensink\" document=\"ListAttributes\" geometryBinding=\"geometry\" />",
																"<navigateCalendar module=\"kitchensink\" document=\"ListAttributes\" startBinding=\"dateTime\" endBinding=\"dateTime\" />",
																"<closeWindow />",
																"<navigateBack />",
																"<refresh />",
																"<testMenu module=\"kitchensink\" />",
																"<tabSelect path=\"Details\" />",
																"<testDataEnter />",
																"<upload action=\"Import\" file=\"a.txt\" />",
																"<captureCell column=\"reference\" row=\"0\" variable=\"cell\" />",
																"<captureTitle variable=\"title\" />",
																"<dataGridMove binding=\"rows\" row=\"0\" to=\"1\" />",
																"<dataGridLink binding=\"rows\" row=\"0\" text=\"x\" />",
																"<listMembershipMove binding=\"rows\" row=\"0\" to=\"1\" />",
																"<listGridFilter column=\"name\" />",
																"<listGridClearFilter />",
																"<listGridSort column=\"name\" />",
																"<listGridTool tool=\"refresh\" />",
																"<testMessage contains=\"x\" />",
																"<testWidget binding=\"reference\" />",
																"<execute>1</execute>",
																"<executeAsync>1</executeAsync>",
																"<waitFor>true</waitFor>",
																"<testScript>true</testScript>",
																"<call className=\"x\" />",
																"<testValue binding=\"reference\" value=\"\" />",
																"<navigateMenu module=\"kitchensink\" item=\"Calendar\" />",
																"<navigateMenu module=\"kitchensink\" item=\"Converters Numbers Model\" />",
																"<listGridSelect row=\"0\" />",
																"<testGridRows minRows=\"1\" />"));
		assertAll(() -> assertEquals(List.of("switchMode", "navigateTree", "navigateMap", "navigateCalendar", "closeWindow", "navigateBack",
												"refresh", "testMenu", "tabSelect", "testDataEnter", "upload", "captureCell", "captureTitle", "dataGridMove",
												"dataGridLink", "listMembershipMove", "listGridFilter", "listGridClearFilter", "listGridSort",
												"listGridTool", "testMessage", "testWidget", "execute", "executeAsync", "waitFor", "testScript",
												"call", "navigateMenu", "listGridSelect", "testGridRows"),
										opCodes(run, Outcome.NOT_SUPPORTED), run.table()),
					() -> assertEquals(List.of("login", "navigateEdit", "testValue", "navigateMenu"), opCodes(run, Outcome.PASSED), run.table()),
					() -> assertEquals("not yet supported: navigateMenu to a LinkItem", reason(run, 30)),
					reasonThat(run, 32, r -> r.startsWith("not yet supported: listGridSelect on a list of a model")),
					reasonThat(run, 33, r -> r.startsWith("not yet supported: testGridRows on a list of a model")));
	}

	@Test
	void anUploadToABindingAttachesTheFileTheStepNames() {
		EngineRun run = engineString("upload", automation(TestStrategy.Verify,
															LOGIN,
															NEW_UPLOAD_FIXTURE,
															"<upload binding=\"contentLinkNone\" file=\"sail/files/sail-upload.txt\" />",
															"<upload binding=\"contentImageNone\" file=\"sail/files/sail-image.png\" />"));
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED), outcomes(run), run.table());
	}

	@Test
	void anUploadTheEngineRefusesFailsOrMeetsItsFailureCheck() {
		String fixture = LOGIN + NEW_UPLOAD_FIXTURE;
		EngineRun run = engineString("upload refused", interactions(fixture + "<upload binding=\"contentImageNone\" file=\"sail/files/sail-upload.txt\" />",
																	fixture + "<upload binding=\"contentImageNone\" file=\"sail/files/sail-upload.txt\" testSuccess=\"false\" /><testFailure />",
																	fixture + "<upload binding=\"contentLinkNone\" file=\"sail/files/no-such-file.txt\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonThat(run, 2, r -> r.contains("expected no error messages after <upload/> to [contentImageNone] but the engine refused: typeMismatch")),
					reasonThat(run, 9, r -> r.contains("sail/files/no-such-file.txt is not on the test classpath")));
	}

	@Test
	void eachStepThatCannotBeDoneFailsItsInteractionWithItsReason() {
		String claim = LOGIN + NEW_CLAIM;
		EngineRun run = engineString("cannot", interactions(claim + "<dataEnter binding=\"kind\" value=\"Nope\" match=\"code\" />",
															claim + "<dataEnter binding=\"kind\" value=\"second\" />",
															claim + "<dataEnter binding=\"kind\" value=\"9\" />",
															claim + "<dataEnter binding=\"reference\" value=\"x\" match=\"code\" />",
															claim + "<dataEnter binding=\"bizKey\" value=\"x\" />",
															claim + "<captureValue binding=\"reference\" variable=\"kept\" />",
															claim + "<dataEnter binding=\"reference\" value=\"R-1\" /><captureValue binding=\"reference\" variable=\"kept\" pattern=\"Z(\\d+)\" />",
															LOGIN + "<navigateMenu module=\"kitchensink\" item=\"No such item\" />",
															LOGIN + "<navigateMenu module=\"kitchensink\" item=\"Kitchen Sink/Child\" />",
															LOGIN + "<navigateList module=\"kitchensink\" document=\"AgentFixture\" /><dataEnter binding=\"reference\" value=\"x\" />"));
		List<String> reasons = run.steps(Outcome.FAILED).stream().map(EngineStepResult::reason).toList();
		List<String> expected = List.of("[kind] has no option with the code 'Nope'",
										"needs a zero-based index",
										"[kind] has no option at 9",
										"<dataEnter match=\"code\"/> needs a combo or radio, and [reference] shows no options",
										"[bizKey] is not an attribute that takes data entry",
										"[reference] shows no value to keep in {var:kept}",
										"[reference] shows 'R-1', which the pattern Z(\\d+) does not match",
										"<navigateMenu/> module kitchensink has no menu item No such item",
										"<navigateMenu/> module kitchensink has no menu item Kitchen Sink/Child",
										"<dataEnter/> needs an edit view, and the context is a list");
		assertEquals(expected.size(), reasons.size(), run.table());
		assertAll(IntStream.range(0, expected.size())
							.<Executable> mapToObj(i -> () -> assertTrue(reasons.get(i).contains(expected.get(i)), reasons.get(i))));
	}

	@Test
	void checksOfTheLoginAndOfAListFailWithWhatTheyFound() {
		EngineRun run = engineString("checks", automation(TestStrategy.Verify,
															LOGIN,
															"<testFailure />",
															"<login user=\"admin\" password=\"wrong\" />",
															"<testFailure message=\"locked\" />",
															LOGIN,
															"<navigateMenu module=\"kitchensink\" item=\"Agent Fixture Categories\" />",
															"<testGridRows minRows=\"1\" maxRows=\"1\" />",
															"<testGridRows rowContaining=\"Taxi\" minRows=\"2\" />",
															"<testGridRows maxRows=\"0\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED, Outcome.PASSED, Outcome.FAILED, Outcome.PASSED,
												Outcome.PASSED, Outcome.PASSED, Outcome.FAILED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonThat(run, 1, r -> r.endsWith(": expected the login to fail but it succeeded")),
					reasonThat(run, 3, r -> r.endsWith(": expected the login error to contain 'locked' but it was: The user name or password is not correct")),
					reasonThat(run, 7, r -> r.endsWith(": expected at least 2 rows containing 'Taxi' but found 1")),
					reasonThat(run, 8, r -> r.endsWith(": expected at most 0 rows but found 1")));
	}

	@Test
	void beforeAndAfterProceduresRunAroundTheSteps() {
		EngineRun run = sailResourceString("<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" xmlns=\"http://www.skyve.org/xml/sail\">" +
											"<before>" + LOGIN + "</before>" +
											"<interaction name=\"Test\"><before>" + NEW_CLAIM + "</before>" +
											"<method><dataEnter binding=\"reference\" value=\"R-1\" /><dataEnter binding=\"amount\" value=\"\" /></method>" +
											"<after><testValue binding=\"reference\" value=\"R-1\" /><testValue binding=\"amount\" value=\"\" /></after></interaction>" +
											"<after><logout /></after></automation>");
		assertEquals(List.of("login", "navigateEdit", "dataEnter", "dataEnter", "testValue", "testValue", "logout"), opCodes(run, Outcome.PASSED));
	}

	@Test
	void aListGridRowIsFoundOnAListView() {
		EngineRun run = engineString("list", automation(TestStrategy.Assert,
														LOGIN,
														"<navigateMenu module=\"kitchensink\" item=\"Agent Fixture Categories\" />",
														"<listGridSelect row=\"0\" />",
														"<listGridSelect rowContaining=\"Bus\" />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					reasonThat(run, 3, r -> r.contains("Bus")));
	}

	@Test
	void navigateEditOpensTheRecordItNames() {
		Persistence p = CORE.getPersistence();
		AgentFixtureCategory taxi = Objects.requireNonNull(p.newDocumentQuery(AgentFixtureCategory.MODULE_NAME, AgentFixtureCategory.DOCUMENT_NAME)
															.beanResult());
		sailResourceString(automation(TestStrategy.Assert,
										LOGIN,
										"<navigateEdit module=\"kitchensink\" document=\"AgentFixtureCategory\" bizId=\"" + taxi.getBizId() + "\" />",
										"<testValue binding=\"name\" value=\"Taxi\" />"));
	}

	@Test
	void aUsersRegisteredViewRolesAreTheRolesItSignsInWith() {
		viewRoles(ADMIN, "admin.BasicUser");
		EngineRun run = engineString("roles", automation(TestStrategy.Assert, LOGIN, NEW_CLAIM));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					reasonThat(run, 1, r -> r.startsWith("IllegalStateException: The engine refused: ")));
	}

	@Test
	void aUserWhoMustChangeTheirPasswordCannotSignIn() {
		UserExtension changer = user("changer", "changer");
		changer.setPasswordExpired(Boolean.TRUE);
		commit(changer);
		EngineRun run = engineString("password", automation(TestStrategy.Verify,
																"<login user=\"changer\" password=\"changer\" />",
																"<testFailure message=\"must change their password\" />",
																NEW_CLAIM));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					() -> assertEquals("IllegalStateException: No one is signed in: a <login/> must succeed first", reason(run, 2)));
	}

	@Test
	void thePublicUserCannotSignIn() {
		// retrieved again, as user() evicts what it commits and saving the configuration would merge a detached user
		UserExtension guest = Objects.requireNonNull(CORE.getPersistence().retrieve(AdminDocument.USER, user("guest", "guest").getBizId()));
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		StartupExtension startup = configuration.getStartup();
		startup.setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		startup.setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(guest);
		commit(configuration);
		EngineRun run = engineString("public", automation(TestStrategy.Verify,
															"<login user=\"guest\" password=\"guest\" />",
															"<testFailure message=\"public user\" />",
															NEW_CLAIM));
		assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table());
	}

	@Test
	@SuppressWarnings("static-method") // a JUnit test method cannot be static
	void theSignedInUserCarriesWhoActedForThem() {
		AbstractPersistence p = AbstractPersistence.get();
		// the thread's user before the login, to put back
		User before = CORE.getUser();
		SailEngineExecutor executor = new SailEngineExecutor();
		executor.useTestStrategy(TestStrategy.Assert);
		user("actor", "actor");
		Login login = new Login();
		login.setUser("actor");
		login.setPassword("actor");
		try {
			executor.executeLogin(login);
			assertEquals(SailEngineExecutor.ACTED_BY, p.getUser().getActedBy());
		}
		finally {
			p.setUser(before);
		}
	}

	@Test
	void aRegisteredRoleTheDatabaseDoesNotGiveIsRefused() {
		user("limited", "limited", "admin.BasicUser");
		viewRoles("limited", "admin.BasicUser", "kitchensink.dev");
		EngineRun run = engineString("roles", automation(TestStrategy.Assert, "<login user=\"limited\" password=\"limited\" />", NEW_CLAIM));
		String refused = reason(run, 0);
		assertAll(() -> assertEquals(List.of(Outcome.FAILED, Outcome.NOT_RUN), outcomes(run), run.table()),
					() -> assertTrue(refused.endsWith("include [kitchensink.dev], which the database does not give them"), refused));
	}

	@Test
	void aWrongPasswordAfterAGoodLoginLeavesNobodySignedIn() {
		EngineRun run = engineString("relogin", automation(TestStrategy.Verify,
															LOGIN,
															"<login user=\"admin\" password=\"not the password\" />",
															"<testFailure />",
															NEW_CLAIM));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED), outcomes(run), run.table()),
					() -> assertEquals("IllegalStateException: No one is signed in: a <login/> must succeed first", reason(run, 3)));
	}

	@Test
	void aCheckReadsOnlyWhatTheStepBeforeItDid() {
		EngineRun run = engineString("checks", automation(TestStrategy.Verify,
															LOGIN,
															NEW_CLAIM,
															"<action name=\"Approve\" testSuccess=\"false\" />",
															"<pushEditContext module=\"kitchensink\" document=\"AgentFixture\" />",
															"<testSuccess />",
															"<pause millis=\"1\" />",
															"<testSuccess />",
															"<pause millis=\"1\" />",
															"<testFailure />",
															"<logout />",
															"<testSuccess />",
															"<comment>signed out</comment>",
															"<testSuccess />"));
		assertAll(() -> assertEquals(List.of(Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.PASSED,
												Outcome.NOT_SUPPORTED, Outcome.FAILED, Outcome.NOT_SUPPORTED, Outcome.FAILED,
												Outcome.PASSED, Outcome.PASSED, Outcome.PASSED, Outcome.FAILED),
										outcomes(run), run.table()),
					reasonThat(run, 6, r -> r.endsWith(": expected success but the step before did not run: not yet supported: pause")),
					reasonThat(run, 8, r -> r.endsWith(": expected a failure but the step before did not run: not yet supported: pause")),
					reasonThat(run, 12, r -> r.endsWith(": expected success but no one is signed in")));
	}

	@Test
	void verifyKeepsWhatEachFailedStepThrew() {
		EngineRun run = engineString("thrown", interactions(NEW_CLAIM, LOGIN + "<navigateMenu module=\"kitchensink\" item=\"No such item\" />"));
		AssertionError failure = Objects.requireNonNull(run.failure(), run.table());
		Throwable[] suppressed = failure.getSuppressed();
		assertAll(() -> assertEquals(2, suppressed.length, run.table()),
					() -> assertTrue(suppressed[0] instanceof IllegalStateException, String.valueOf(suppressed[0])),
					() -> assertTrue(String.valueOf(suppressed[1].getMessage()).contains("has no menu item No such item"), String.valueOf(suppressed[1])));
	}

	/**
	 * Saves and commits a bean.
	 *
	 * @param bean the bean
	 */
	private static void commit(PersistentBean bean) {
		Persistence p = CORE.getPersistence();
		p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * Runs SAIL that must pass.
	 *
	 * @param sail the SAIL
	 * @return the run
	 */
	private EngineRun sailResourceString(String sail) {
		EngineRun result = engineString("script", sail);
		AssertionError failure = result.failure();
		if (failure != null) {
			throw new AssertionError(result.table(), failure);
		}
		return result;
	}
}
