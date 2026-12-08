package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyCollection;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.ElementClickInterceptedException;
import org.openqa.selenium.JavascriptException;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.Keys;
import org.openqa.selenium.NoSuchElementException;
import org.openqa.selenium.StaleElementReferenceException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriver.TargetLocator;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Interactive;
import org.skyve.impl.sail.execution.sc.Locator;
import org.skyve.impl.sail.execution.sc.Locator.Kind;
import org.skyve.sail.SmartClientSelenide.Found;
import org.skyve.sail.commands.impl.SmartClientButtonCommand;
import org.skyve.sail.commands.impl.SmartClientCheckboxCommand;
import org.skyve.sail.commands.impl.SmartClientDataGridButtonCommand;
import org.skyve.sail.commands.impl.SmartClientDataGridSelectCommand;
import org.skyve.sail.commands.impl.SmartClientListGridButtonCommand;
import org.skyve.sail.commands.impl.SmartClientListGridSelectCommand;
import org.skyve.sail.commands.impl.SmartClientLookupDescriptionByRowCommand;
import org.skyve.sail.commands.impl.SmartClientLookupDescriptionBySearchCommand;
import org.skyve.sail.commands.impl.SmartClientRadioCommand;
import org.skyve.sail.commands.impl.SmartClientSelectOneCommand;
import org.skyve.sail.commands.impl.SmartClientTabCommand;
import org.skyve.sail.commands.impl.SmartClientTextCommand;

import com.codeborne.selenide.Configuration;
import com.codeborne.selenide.WebDriverRunner;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Tests {@link SmartClientSelenide} against a SmartClient page faked in Java. The browser is a mock that answers each
 * script with the answer a test gives for it (by a fragment of the script, so {@code "_sail.find("} answers the
 * helper's find), and the elements those answers name are mocks, which Selenide clicks and types into. A test checks
 * what the harness clicked, typed and returned, and the failures it reports for a page that cannot do what a step says.
 * What a real browser does with the clicks is for the SmartClient SAIL ITs.
 */
class SmartClientSelenideTest {
	/** A data grid. */
	private static final String GRID = Locator.sail(null, Kind.dataGrid, "lines", null, null, null, null);
	/** A data grid's cell, with the row and column to format into it. */
	private static final String CELL = GRID + "/body/row[%d]/col[%d]";
	/** A field. */
	private static final String FIELD = Locator.sail(null, Kind.item, "text", null, null, null, null);
	/** A list grid. */
	private static final String LIST = Locator.sail(null, Kind.listGrid, "kitchensink.qList", null, Integer.valueOf(0), null, null);
	/** A list grid's tool button. */
	private static final String LIST_NEW = Locator.sail(null, Kind.listGrid, "kitchensink.qList", null, Integer.valueOf(0), "new", null);
	/** The dialog's OK button. */
	private static final String DIALOG_OK = Locator.sail(null, Kind.dialog, "ok", null, null, null, null);

	/** The browser, which answers every script with the page's answer for it. */
	private WebDriver driver;
	/** The browser's frame and window switching. */
	private TargetLocator switchTo;
	/** The page's answers to the scripts, by a fragment of the script they answer. */
	private final FakePage page = new FakePage();
	/** The helper's find results, by locator; any other locator finds a shown, enabled element. */
	private final Map<String, Function<Object[], Object>> finds = new LinkedHashMap<>();
	/** The elements the page has, by name (a locator, or a test's name for it). */
	private final Map<String, WebElement> elements = new LinkedHashMap<>();
	/** The trace written, in order. */
	private final List<String> traces = new ArrayList<>();
	/** Selenide's timeout before this test. */
	private long selenideTimeout;
	/** Whether Selenide took screenshots of failures before this test. */
	private boolean selenideScreenshots;
	/** Whether Selenide saved the page source of failures before this test. */
	private boolean selenidePageSource;
	/** The browser driver under test, tracing into {@link #traces}. */
	private SmartClientSelenide selenide;

	/** Fakes a settled SmartClient page with the helper, whose finds find a shown, enabled element, and makes Selenide drive it. */
	@BeforeEach
	void setUp() {
		driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class, Interactive.class));
		switchTo = mock(TargetLocator.class);
		when(driver.switchTo()).thenReturn(switchTo);
		when(driver.getCurrentUrl()).thenReturn("http://localhost/skyve/");
		when(driver.getTitle()).thenReturn("Skyve");
		when(((JavascriptExecutor) driver).executeScript(anyString(), any())).thenAnswer(invocation -> page.run(invocation.getArguments()));
		answer("return document.readyState", "complete");
		answer("window.isc.WindowStack", Boolean.TRUE);
		answer("_sail.settled()", "settled");
		answer("return !!window._sail", Boolean.TRUE);
		answer("_sail.clickWouldPair(", Boolean.FALSE);
		answerWith("_sail.find(", a -> find(String.valueOf(a[0])));
		answer("JSON.stringify(_sail.state())", "{\"windows\":0}");
		// a page with nothing in the way: revealing a widget and marking the old page answer nothing, and no dialog shows
		answer("_sail.reveal(", (Object) null);
		answer("_sail.dialogInTheWay(", (Object) null);
		answer("window._sailOldPage = true;", (Object) null);
		answer("window._sail ? _sail.dialog()", (Object) null);
		answer("_sail.hoverCovers(", (Object) null);
		answer("_sail.scrollToRow(", (Object) null);
		answer("_sail.hasChangeHandler(", Boolean.FALSE);
		answer("_sail.blurIfFocused(", Boolean.FALSE);
		answer("_sail.sameCanvasAt(", (Object) null);
		answer("if (arguments[0].select) arguments[0].select();", (Object) null);

		WebDriverRunner.setWebDriver(driver);
		selenideTimeout = Configuration.timeout;
		Configuration.timeout = 100;
		// a mock browser has nothing to show, and the reports would be written into the working directory
		selenideScreenshots = Configuration.screenshots;
		Configuration.screenshots = false;
		selenidePageSource = Configuration.savePageSource;
		Configuration.savePageSource = false;
		selenide = new SmartClientSelenide() {
			@Override
			public void trace(String comment) {
				traces.add(comment);
			}
		};
		selenide.driver = driver;
		// a wait that succeeds has the time a starved agent needs; a test that expects a wait to time out shortens it with timeoutAfter
		timeoutAfter(30);
	}

	/**
	 * Sets how long the driver's waits take before they time out.
	 *
	 * @param seconds	the timeout
	 */
	private void timeoutAfter(int seconds) {
		selenide.settings = SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().timeoutSeconds(seconds).layer()));
	}

	/** Lets go of the fake browser and puts Selenide's configuration back. */
	@AfterEach
	void tearDown() {
		com.codeborne.selenide.Selenide.closeWebDriver();
		Configuration.timeout = selenideTimeout;
		Configuration.screenshots = selenideScreenshots;
		Configuration.savePageSource = selenidePageSource;
	}

	// ------------------------------------------------------------------ the fake page

	/**
	 * Answers the scripts that contain a fragment with these results, in turn.
	 *
	 * @param fragment	the fragment
	 * @param results	the results: the last repeats, and an exception is thrown
	 */
	private void answer(@Nonnull String fragment, Object... results) {
		answerWith(fragment, FakePage.inTurn(results));
	}

	/**
	 * Answers the scripts that contain a fragment from their arguments.
	 *
	 * @param fragment	the fragment
	 * @param result	the answer, from the script's arguments
	 */
	private void answerWith(@Nonnull String fragment, @Nonnull Function<Object[], Object> result) {
		page.script(fragment, result);
	}

	/**
	 * Makes the helper's find answer these results for a locator, in turn.
	 *
	 * @param locator	the locator
	 * @param results	the results, from {@link #found}, {@link #missing} or a map
	 */
	private void finds(@Nonnull String locator, Object... results) {
		finds.put(locator, FakePage.inTurn(results));
	}

	/**
	 * Answers the helper's find.
	 *
	 * @param locator	the locator
	 * @return the result
	 */
	private @Nullable Object find(@Nonnull String locator) {
		Function<Object[], Object> inTurn = finds.get(locator);
		return (inTurn == null) ? found(locator, true, false) : inTurn.apply(null);
	}

	/**
	 * A find result for the element of a locator.
	 *
	 * @param locator	the locator
	 * @param shown	whether SmartClient shows it
	 * @param disabled	whether it is disabled
	 * @return the result
	 */
	private @Nonnull Map<String, Object> found(@Nonnull String locator, boolean shown, boolean disabled) {
		return map("element", element(locator), "shown", Boolean.valueOf(shown), "disabled", Boolean.valueOf(disabled), "locator", locator);
	}

	/**
	 * A find result for a locator that finds nothing.
	 *
	 * @param retry	whether a later find may succeed
	 * @return the result
	 */
	private static @Nonnull Map<String, Object> missing(boolean retry) {
		return map("error", "no such widget", "retry", Boolean.valueOf(retry));
	}

	/**
	 * Returns the page's element of a name, shown and enabled.
	 *
	 * @param name	the name
	 * @return the element
	 */
	private @Nonnull WebElement element(@Nonnull String name) {
		return elements.computeIfAbsent(name, k -> {
			WebElement result = mock(WebElement.class);
			when(Boolean.valueOf(result.isDisplayed())).thenReturn(Boolean.TRUE);
			when(Boolean.valueOf(result.isEnabled())).thenReturn(Boolean.TRUE);
			when(result.getSize()).thenReturn(new Dimension(100, 20));
			when(result.toString()).thenReturn(k);
			return result;
		});
	}

	/**
	 * A map that, unlike {@link Map#of}, takes nulls.
	 *
	 * @param keysAndValues	the keys and values, in turn
	 * @return the map
	 */
	private static @Nonnull Map<String, Object> map(Object... keysAndValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < keysAndValues.length; i += 2) {
			result.put((String) keysAndValues[i], keysAndValues[i + 1]);
		}
		return result;
	}

	/**
	 * Counts the scripts run that contain a fragment.
	 *
	 * @param fragment	the fragment
	 * @return the count
	 */
	private long ran(@Nonnull String fragment) {
		return page.ran(fragment);
	}

	/**
	 * The trace, a line each.
	 *
	 * @return the trace
	 */
	private @Nonnull String trace() {
		return String.join("\n", traces);
	}

	/**
	 * Verifies the keyboard and pointer actions performed.
	 *
	 * @param count	how many
	 */
	private void verifyActions(int count) {
		verify((Interactive) driver, times(count)).perform(anyCollection());
	}

	/**
	 * Makes a dialog show: the first answers of the dialog script, then none.
	 *
	 * @param kind	the dialog's kind
	 * @param message	its message
	 * @param seen	how many times the script sees it
	 */
	private void dialog(@Nonnull String kind, @Nonnull String message, int seen) {
		Object[] results = new Object[seen + 1];
		Arrays.fill(results, map("kind", kind, "message", message));
		results[seen] = null;
		answer("window._sail ? _sail.dialog()", results);
	}

	// ------------------------------------------------------------------ settling and finding

	/** Waiting for the page to settle injects the helper into a page without it, and waits while the page loads or SmartClient is busy. */
	@Test
	void settlingInjectsTheHelperAndWaitsForSmartClient() throws IOException {
		answer("_sail.settled()", new JavascriptException("replacing\nthe page"), "inject", "loading", "busy", "settled");

		selenide.settle();

		String helper;
		try (InputStream stream = getClass().getClassLoader().getResourceAsStream("org/skyve/sail/smartclient-sail.js")) {
			helper = new String(stream.readAllBytes(), StandardCharsets.UTF_8);
		}
		assertAll(() -> assertTrue(page.scripts().contains(helper), "the helper was injected"),
					() -> assertEquals(5, ran("_sail.settled()")));
	}

	/** A wait that times out says what it waited for, the last problem seen and the browser's state. */
	@Test
	void aTimedOutWaitSaysWhatItWaitedFor() {
		timeoutAfter(1); // the wait is expected to time out
		answer("_sail.settled()", "busy");

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.settle());

		assertEquals("Waited 1 s for SmartClient to load and settle (is the session using the SmartClient (desktop) UX/UI?): busy " +
						"(browser state {\"windows\":0})", e.getMessage());
	}

	/** Requiring an element waits while the helper says it may yet appear, and fails when it says it will not. */
	@Test
	void requireWaitsForTheElementOrFails() {
		finds(FIELD, missing(true), found(FIELD, true, false));
		finds(GRID, missing(false));

		Found found = selenide.require(FIELD);
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.require(GRID));

		assertAll(() -> assertSame(element(FIELD), found.element().toWebElement()),
					() -> assertTrue(found.shown()),
					() -> assertFalse(found.disabled()),
					() -> assertEquals(FIELD, found.locator()),
					() -> assertEquals("Could not find " + GRID + ": no such widget", e.getMessage()));
	}

	/** Finding now looks once. */
	@Test
	void findNowLooksOnce() {
		finds(FIELD, missing(true), found(FIELD, true, false));

		Found missing = selenide.findNow(FIELD);
		Found found = selenide.findNow(FIELD);

		assertNull(missing);
		assertNotNull(found);
		assertEquals(FIELD, found.locator());
	}

	/** The browser state is the helper's, or unknown when the browser cannot say. */
	@Test
	void stateIsTheHelpersOrUnknown() {
		String known = selenide.state();
		answer("JSON.stringify(_sail.state())", new WebDriverException("gone"));

		String unknown = selenide.state();

		assertAll(() -> assertEquals("{\"windows\":0}", known),
					() -> assertTrue(unknown.startsWith("unknown (gone"), unknown));
	}

	/** The window stack is counted, as none when SmartClient has no stack. */
	@Test
	void openWindowsCountsTheWindowStack() {
		answer("isc.WindowStack._stack", Long.valueOf(2), null);

		assertAll(() -> assertEquals(2, selenide.openWindows()),
					() -> assertEquals(0, selenide.openWindows()));
	}

	/** A grid's root is its locator before the first part after it. */
	@Test
	@SuppressWarnings("static-method")
	void rootIsTheLocatorBeforeItsParts() {
		assertAll(() -> assertEquals(GRID, SmartClientSelenide.root(String.format(CELL, Integer.valueOf(1), Integer.valueOf(0)))),
					() -> assertEquals(GRID, SmartClientSelenide.root(GRID)));
	}

	// ------------------------------------------------------------------ mode, views and lists

	/** Switching to SmartClient does nothing when it shows already. */
	@Test
	void switchingToSmartClientWhenItShowsDoesNothing() {
		selenide.switchToSmartClient();

		assertTrue(trace().contains("SmartClient is already showing"));
	}

	/** Switching from a page without the user menu fails, saying which page it is; so does a page that cannot run scripts. */
	@Test
	void switchingWithoutTheUserMenuFails() {
		answer("window.isc.WindowStack", new WebDriverException("reloading"));
		when(driver.findElement(any(By.class))).thenThrow(new NoSuchElementException("none"));

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.switchToSmartClient());

		assertEquals("Signed in, but http://localhost/skyve/ (Skyve) is not SmartClient and has no user menu with Switch mode: can this user switch modes?",
						e.getMessage());
	}

	/** Switching clicks the user menu's Switch mode, then waits for SmartClient to load; a menu without it fails. */
	@Test
	void switchingClicksSwitchModeInTheUserMenu() {
		answer("window.isc.WindowStack", Boolean.FALSE, Boolean.FALSE, Boolean.TRUE);
		WebElement avatar = element("avatar");
		WebElement overlay = element("overlay");
		WebElement other = element("other");
		WebElement switchMode = element("switch");
		when(other.getText()).thenReturn("Sign out");
		when(switchMode.getText()).thenReturn("Switch mode");
		when(driver.findElement(By.cssSelector("#avatar"))).thenReturn(avatar);
		when(driver.findElement(By.cssSelector(".profile-overlay"))).thenReturn(overlay);
		when(overlay.findElements(By.cssSelector("a.ui-menuitem-link"))).thenReturn(List.of(other, switchMode));

		selenide.switchToSmartClient();
		answer("window.isc.WindowStack", Boolean.FALSE);
		when(overlay.findElements(By.cssSelector("a.ui-menuitem-link"))).thenReturn(List.of(other));
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.switchToSmartClient());

		assertAll(() -> verify(switchMode).click(),
					() -> verify(avatar, times(2)).click(),
					() -> assertTrue(trace().contains("Switched the session to the SmartClient UX/UI")),
					() -> assertEquals("The user menu has no Switch mode item: this user cannot switch modes", e.getMessage()));
	}

	/** Waiting for a view or a list waits for the helper to describe the top view as it; showing a view says whether it is on top. */
	@Test
	void viewsAndListsAreWaitedFor() {
		answer("_sail.describe(_sail.topView())", "kitchensink.Other", "kitchensink.KitchenSink", "kitchensink.KitchenSink", "kitchensink.KitchenSink", "list");

		selenide.waitForView("kitchensink", "KitchenSink");
		boolean shows = selenide.showsView("kitchensink", "KitchenSink");
		selenide.waitForList();
		boolean showsList = selenide.showsView("kitchensink", "KitchenSink");

		assertAll(() -> assertTrue(shows),
					() -> assertFalse(showsList));
	}

	/** A view that does not show in time fails, naming it. */
	@Test
	void aViewThatDoesNotShowFails() {
		timeoutAfter(1); // the wait is expected to time out
		answer("_sail.describe(_sail.topView())", "kitchensink.Other");

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.waitForView("kitchensink", "KitchenSink"));

		assertTrue(e.getMessage().startsWith("Waited 1 s for the view kitchensink.KitchenSink to show"), e.getMessage());
	}

	/** The view's title is the helper's, or none. */
	@Test
	void viewTitleIsTheHelpers() {
		answer("_sail.title()", "Kitchen Sink", null);

		assertAll(() -> assertEquals("Kitchen Sink", selenide.viewTitle()),
					() -> assertNull(selenide.viewTitle()));
	}

	/** Waiting for the page settles SmartClient too, on a SmartClient page only. */
	@Test
	void waitingForThePageSettlesSmartClient() {
		selenide.waitForPageToSettle();
		long settled = ran("_sail.settled()");
		answer("window.isc.WindowStack", Boolean.FALSE);
		selenide.waitForPageToSettle();

		assertAll(() -> assertEquals(1, settled),
					() -> assertEquals(1, ran("_sail.settled()")));
	}

	// ------------------------------------------------------------------ dialogs and messages

	/** A question is answered yes, then a second question from the server; a question without Yes is answered OK. */
	@Test
	void questionsAreAnsweredYes() {
		dialog("ask", "Sure?", 4);
		finds(Locator.sail(null, Kind.dialog, "yes", null, null, null, null), found("yes", true, false), missing(true));

		boolean answered = selenide.answer(null, "Delete");

		assertAll(() -> assertTrue(answered),
					() -> verify(element("yes")).click(),
					() -> verify(element(DIALOG_OK)).click(),
					() -> assertTrue(trace().contains("Answer yes to: ask 'Sure?'"), trace()));
	}

	/** A question is answered no, with No or Cancel. */
	@Test
	void questionsAreAnsweredNo() {
		dialog("ask", "Sure?", 2);
		finds(Locator.sail(null, Kind.dialog, "no", null, null, null, null), missing(true));
		String cancel = Locator.sail(null, Kind.dialog, "cancel", null, null, null, null);

		boolean answered = selenide.answer(Boolean.FALSE, "Delete");

		assertAll(() -> assertTrue(answered),
					() -> verify(element(cancel)).click());
	}

	/** A question with no button to answer it fails; so does answering no when no question showed. */
	@Test
	void questionsThatCannotBeAnsweredFail() {
		dialog("ask", "Sure?", 2);
		finds(Locator.sail(null, Kind.dialog, "yes", null, null, null, null), missing(true));
		finds(DIALOG_OK, missing(true));

		IllegalStateException noButton = assertThrows(IllegalStateException.class, () -> selenide.answer(Boolean.TRUE, "Delete"));
		IllegalStateException noQuestion = assertThrows(IllegalStateException.class, () -> selenide.answer(Boolean.FALSE, "Delete"));
		dialog("ask", "Sure?", 2);
		finds(Locator.sail(null, Kind.dialog, "no", null, null, null, null), missing(true));
		finds(Locator.sail(null, Kind.dialog, "cancel", null, null, null, null), missing(true));
		IllegalStateException noNo = assertThrows(IllegalStateException.class, () -> selenide.answer(Boolean.FALSE, "Delete"));
		boolean none = selenide.answer(null, "Delete");

		assertAll(() -> assertEquals("A question is showing but it has no Yes or OK button: ask 'Sure?'", noButton.getMessage()),
					() -> assertEquals("Expected a confirmation to answer no to after clicking Delete, but none showed", noQuestion.getMessage()),
					() -> assertEquals("A question is showing but it has no No or Cancel button: ask 'Sure?'", noNo.getMessage()),
					() -> assertFalse(none));
	}

	/** A question that keeps showing is answered five times at most. */
	@Test
	void aQuestionIsAnsweredFiveTimesAtMost() {
		answer("window._sail ? _sail.dialog()", map("kind", "ask", "message", "Again?"));

		boolean answered = selenide.answer(null, "Run");

		assertAll(() -> assertTrue(answered),
					() -> verify(element(Locator.sail(null, Kind.dialog, "yes", null, null, null, null)), times(5)).click());
	}

	/** Confirming answers yes to the question the last click asked. */
	@Test
	void confirmAnswersYes() {
		dialog("ask", "Sure?", 2);

		assertAll(() -> assertTrue(selenide.confirm()),
					() -> verify(element(Locator.sail(null, Kind.dialog, "yes", null, null, null, null))).click());
	}

	/** OK dismisses a dialog with an OK button, and does nothing off SmartClient, without a dialog or without OK. */
	@Test
	void okDismissesADialog() {
		dialog("warn", "Careful", 2);
		boolean dismissed = selenide.ok();
		boolean noDialog = selenide.ok();
		dialog("warn", "Careful", 1);
		finds(DIALOG_OK, missing(true));
		boolean noOk = selenide.ok();
		answer("window.isc.WindowStack", Boolean.FALSE);
		boolean notSmartClient = selenide.ok();

		assertAll(() -> assertTrue(dismissed),
					() -> verify(element(DIALOG_OK)).click(),
					() -> assertTrue(trace().contains("Dismiss warn 'Careful'"), trace()),
					() -> assertFalse(noDialog),
					() -> assertFalse(noOk),
					() -> assertFalse(notSmartClient));
	}

	/** The dialog's message and kind are read from the helper, or none. */
	@Test
	void dialogMessageAndKind() {
		dialog("say", "Saved", 2);

		assertAll(() -> assertEquals("say 'Saved'", selenide.dialogMessage()),
					() -> assertEquals("say", selenide.dialogKind()),
					() -> assertNull(selenide.dialogMessage()),
					() -> assertNull(selenide.dialogKind()));
	}

	/** Success is no problem showing: an information message is not one, an error dialog or a field error is. */
	@Test
	void successIsNoProblem() {
		answer("_sail.problems()",
				map(),
				map("dialog", map("kind", "say", "message", "Saved")),
				map("dialog", map("kind", "error", "message", "Bad"), "errors", List.of("text: required")),
				map("dialog", map("kind", "ask", "message", "Sure?")));

		boolean none = selenide.verifySuccess();
		boolean info = selenide.verifySuccess();
		AssertionError error = assertThrows(AssertionError.class, () -> selenide.assertSuccess());
		boolean question = selenide.verifySuccess();
		selenide.answer(null, "nothing");

		assertAll(() -> assertTrue(none),
					() -> assertTrue(info),
					() -> assertEquals("Not successful - error message: Bad; field error text: required", error.getMessage()),
					() -> assertFalse(question));
	}

	/** Asserting success passes when no problem shows. */
	@Test
	void assertSuccessPasses() {
		answer("_sail.problems()", map());

		selenide.assertSuccess();

		assertEquals(1, ran("_sail.problems()"));
	}

	/** Failure is an error message, containing the text expected if one is. */
	@Test
	void failureIsAnErrorMessage() {
		answer("_sail.messages()",
				List.of(map("type", "error", "text", "Name is required"), map("type", "info", "text", "Saved")));

		assertAll(() -> assertTrue(selenide.verifyFailure()),
					() -> assertTrue(selenide.verifyFailure("required")),
					() -> assertFalse(selenide.verifyFailure("missing")),
					() -> selenide.assertFailure(),
					() -> selenide.assertFailure("Name"));
		AssertionError e = assertThrows(AssertionError.class, () -> selenide.assertFailure("missing"));
		assertEquals("Successful - expected a problem containing 'missing' but found [Name is required]", e.getMessage());
	}

	/** No error message is no failure, described by the messages that do show. */
	@Test
	void noErrorMessageIsNoFailure() {
		answer("_sail.messages()", List.of(map("type", "info", "text", "Saved")));
		answer("_sail.problems()", map("dialog", map("kind", "say", "message", "Saved")));

		AssertionError e = assertThrows(AssertionError.class, () -> selenide.assertFailure());

		assertEquals("Successful - no error message or field error is showing (say message: Saved)", e.getMessage());
	}

	/** Messages are the helper's, of a type or all; none when the helper returns none. */
	@Test
	void messagesAreFilteredByType() {
		answer("_sail.messages()",
				List.of(map("type", "error", "text", "Bad"), map("type", "info", "text", "Saved"), "not a message"),
				null);

		List<String> errors = selenide.messages("error");
		answer("_sail.messages()", List.of(map("type", "error", "text", "Bad"), map("type", "info", "text", "Saved")), null);
		List<String> all = selenide.messages(null);
		List<String> none = selenide.messages(null);

		assertAll(() -> assertEquals(List.of("Bad"), errors),
					() -> assertEquals(List.of("Bad", "Saved"), all),
					() -> assertEquals(List.of(), none));
	}

	/** The messages are described for a failure: off SmartClient, none, a question, or not readable. */
	@Test
	void describeMessages() {
		answer("_sail.problems()", map(), map("dialog", map("kind", "ask", "message", "Sure?")), new IllegalStateException(), new WebDriverException("lost\nmore"),
				new IllegalStateException("broken"));

		String none = selenide.describeMessages();
		String question = selenide.describeMessages();
		String nullMessage = selenide.describeMessages();
		String unreadable = selenide.describeMessages();
		String oneLine = selenide.describeMessages();
		answer("window.isc.WindowStack", Boolean.FALSE);
		String notSmartClient = selenide.describeMessages();

		assertAll(() -> assertEquals("no message, question or field error", none),
					() -> assertEquals("unanswered question: Sure?", question),
					() -> assertEquals("(could not read the messages: )", nullMessage),
					() -> assertEquals("(could not read the messages: lost)", unreadable),
					() -> assertEquals("(could not read the messages: broken)", oneLine),
					() -> assertEquals("(not a SmartClient page: http://localhost/skyve/)", notSmartClient));
	}

	// ------------------------------------------------------------------ clicking

	/** A button is clicked, then any question it asks is answered. */
	@Test
	void aButtonIsClickedAndItsQuestionAnswered() {
		dialog("ask", "Sure?", 2);

		boolean clicked = selenide.button(new SmartClientButtonCommand(FIELD, null));

		assertAll(() -> assertTrue(clicked),
					() -> verify(element(FIELD)).click(),
					() -> verify(element(Locator.sail(null, Kind.dialog, "yes", null, null, null, null))).click());
	}

	/** A disabled button is not clicked; a button not shown fails. */
	@Test
	void disabledOrHiddenButtons() {
		finds(FIELD, found(FIELD, true, true));
		finds(GRID, found(GRID, false, false));

		boolean disabled = selenide.button(new SmartClientButtonCommand(FIELD, null));
		IllegalStateException hidden = assertThrows(IllegalStateException.class, () -> selenide.button(new SmartClientButtonCommand(GRID, null)));

		assertAll(() -> assertFalse(disabled),
					() -> verify(element(FIELD), never()).click(),
					() -> assertTrue(trace().contains("The button is disabled")),
					() -> assertEquals("The button " + GRID + " is on the view but not shown (hidden here, or on a tab that is not selected)", hidden.getMessage()));
	}

	/** A grid's tool button is clicked, or not when disabled, or fails when not shown. */
	@Test
	void gridToolButtons() {
		String zoom = Locator.sail(null, Kind.dataGrid, "lines", null, null, "zoom", null);
		finds(zoom, found(zoom, true, true));
		String remove = Locator.sail(null, Kind.dataGrid, "lines", null, null, "remove", null);
		finds(remove, found(remove, false, false));

		boolean pressed = selenide.listGridButton(new SmartClientListGridButtonCommand(LIST_NEW, null));
		boolean disabled = selenide.dataGridButton(new SmartClientDataGridButtonCommand(zoom, null));
		IllegalStateException hidden = assertThrows(IllegalStateException.class, () -> selenide.dataGridButton(new SmartClientDataGridButtonCommand(remove, null)));

		assertAll(() -> assertTrue(pressed),
					() -> verify(element(LIST_NEW)).click(),
					() -> assertFalse(disabled),
					() -> assertTrue(trace().contains("The grid button is disabled")),
					() -> assertTrue(hidden.getMessage().startsWith("The grid button " + remove + " is on the view but not shown"), hidden.getMessage()));
	}

	/** A click waits out SmartClient's double-click interval when it would pair with the last click. */
	@Test
	void aClickWaitsOutTheDoubleClickInterval() {
		answer("_sail.clickWouldPair(", Boolean.TRUE, Boolean.TRUE, Boolean.FALSE);

		selenide.click(com.codeborne.selenide.Selenide.$(element("button")));

		assertAll(() -> verify(element("button")).click(),
					() -> assertEquals(3, ran("_sail.clickWouldPair(")));
	}

	/** A double click is a double click. */
	@Test
	void aDoubleClick() {
		selenide.doubleClick(com.codeborne.selenide.Selenide.$(element("row")));

		verifyActions(1);
	}

	/** A click that SmartClient's hover takes moves the pointer onto the element, which hides the hover, and clicks again. */
	@Test
	void aClickUnderTheHoverMovesThePointerFirst() {
		WebElement button = element("button");
		AtomicBoolean hover = new AtomicBoolean(true);
		doAnswer(i -> {
			if (hover.get()) {
				throw new ElementClickInterceptedException("the hover took it");
			}
			return null;
		}).when(button).click();
		AtomicInteger polls = new AtomicInteger();
		// the hover hides a poll after the pointer moves
		answerWith("_sail.hoverCovers(", a -> Boolean.valueOf(hover.get() || (polls.incrementAndGet() == 1)));
		doAnswer(i -> {
			hover.set(false);
			return null;
		}).when((Interactive) driver).perform(anyCollection());

		selenide.click(com.codeborne.selenide.Selenide.$(button));

		assertAll(() -> verifyActions(1),
					() -> assertTrue(trace().contains("SmartClient's hover covers the element"), trace()));
	}

	/** A click that a nested element of the same widget takes clicks that element. */
	@Test
	void aClickOnANestedElementClicksIt() {
		WebElement button = element("button");
		doAnswer(i -> {
			throw new ElementClickInterceptedException("the label took it");
		}).when(button).click();
		answer("_sail.sameCanvasAt(", element("label"));

		selenide.click(com.codeborne.selenide.Selenide.$(button));

		verify(element("label")).click();
	}

	/** A click that a floating element takes scrolls the element to the centre and clicks again. */
	@Test
	void aClickUnderAFloatingElementScrollsFirst() {
		WebElement button = element("button");
		AtomicBoolean covered = new AtomicBoolean(true);
		doAnswer(i -> {
			if (covered.get()) {
				throw new ElementClickInterceptedException("covered\nby a toolbar");
			}
			return null;
		}).when(button).click();
		answerWith("scrollIntoView({block: 'center'})", a -> {
			covered.set(false);
			return null;
		});

		selenide.click(com.codeborne.selenide.Selenide.$(button));

		assertAll(() -> assertEquals(1, ran("scrollIntoView({block: 'center'})")),
					() -> assertTrue(trace().contains("scroll it into view and try again"), trace()));
	}

	/** An element that goes stale before the click fails, saying the view may be re-rendering. */
	@Test
	void aStaleElementFails() {
		WebElement button = element("button");
		answerWith("_sail.reveal(", a -> {
			throw new StaleElementReferenceException("stale");
		});

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.click(com.codeborne.selenide.Selenide.$(button)));

		assertEquals("The element went stale before it could be clicked: is the view re-rendering?", e.getMessage());
	}

	/** A message left by an earlier step is dismissed before a click; an unanswered question fails it. */
	@Test
	void aDialogInTheWayIsDismissedOrFails() {
		answer("_sail.dialogInTheWay(", map("kind", "say", "message", "Saved"), null);
		dialog("say", "Saved", 2);

		selenide.click(com.codeborne.selenide.Selenide.$(element("button")));
		answer("_sail.dialogInTheWay(", map("kind", "ask", "message", "Sure?"));
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.click(com.codeborne.selenide.Selenide.$(element("button"))));

		assertAll(() -> verify(element(DIALOG_OK)).click(),
					() -> verify(element("button")).click(),
					() -> assertTrue(trace().contains("Dismiss the say message 'Saved' left by an earlier step"), trace()),
					() -> assertEquals("An unanswered question is showing: Sure?", e.getMessage()));
	}

	/** A page without the helper has no dialog in the way. */
	@Test
	void noHelperNoDialogInTheWay() {
		answer("return !!window._sail", Boolean.FALSE);
		answer("_sail.clickWouldPair(", Boolean.FALSE);

		selenide.click(com.codeborne.selenide.Selenide.$(element("button")));

		assertAll(() -> verify(element("button")).click(),
					() -> assertEquals(0, ran("_sail.dialogInTheWay(")));
	}

	// ------------------------------------------------------------------ fields

	/** A check box is clicked until it has the value, through its tri-state cycle, read from SmartClient. */
	@Test
	void aCheckboxIsClickedToItsValue() {
		answer("_sail.value(", map("value", "null"), map("value", "false"), map("value", "true"));

		boolean set = selenide.checkbox(new SmartClientCheckboxCommand(FIELD, Boolean.TRUE));

		assertAll(() -> assertTrue(set),
					() -> verify(element(FIELD), times(2)).click());
	}

	/** A check box that never reaches the value is clicked three times; a disabled one not at all. */
	@Test
	void aCheckboxThatCannotBeSet() {
		answer("_sail.value(", map("value", "false"));
		finds(GRID, found(GRID, true, true));

		boolean set = selenide.checkbox(new SmartClientCheckboxCommand(FIELD, Boolean.TRUE));
		boolean disabled = selenide.checkbox(new SmartClientCheckboxCommand(GRID, Boolean.TRUE));

		assertAll(() -> assertFalse(set),
					() -> verify(element(FIELD), times(3)).click(),
					() -> assertFalse(disabled),
					() -> assertTrue(trace().contains("The checkbox is disabled")));
	}

	/** A check box found by an AutoTest locator reads its value from aria-checked. */
	@Test
	void anAutoTestCheckboxReadsAriaChecked() {
		String locator = "//DynamicForm[ID=\"form\"]/item[name=check]/element";
		WebElement box = element(locator);
		when(box.getAttribute("aria-checked")).thenReturn("mixed", "true", "FALSE");
		when(box.getDomAttribute("aria-checked")).thenReturn("mixed", "true", "FALSE");

		boolean checked = selenide.checkbox(new SmartClientCheckboxCommand(locator, Boolean.TRUE));
		boolean unchecked = selenide.checkbox(new SmartClientCheckboxCommand(locator, Boolean.FALSE));

		assertAll(() -> assertTrue(checked),
					() -> assertTrue(unchecked),
					() -> verify(box, times(1)).click());
	}

	/**
	 * Text is typed as a user does: click, select, delete, type, Tab out, then committed. A field the click's blur
	 * redrew is clicked again; a field with a change handler is typed a key at a time; a field that keeps the focus
	 * after Tab is left.
	 */
	@Test
	void textIsTypedAndCommitted() {
		answer("_sail.hasFocus(", Boolean.FALSE, Boolean.TRUE);
		answer("_sail.hasChangeHandler(", Boolean.TRUE);
		answer("_sail.blurIfFocused(", Boolean.TRUE);
		answer("_sail.commit(", map("committed", Boolean.TRUE, "focused", Boolean.FALSE, "element", "abc", "plain", Boolean.TRUE));

		boolean typed = selenide.text(new SmartClientTextCommand(FIELD, "abc", false));

		assertAll(() -> assertTrue(typed),
					() -> verify(element(FIELD), times(2)).click(),
					() -> verifyActions(4),
					() -> verify(element(FIELD)).sendKeys(Keys.TAB),
					() -> assertTrue(trace().contains("The view was redrawn after the click: click into the field again")),
					() -> assertTrue(trace().contains("Left the field, which kept the focus after Tab")),
					() -> assertTrue(trace().contains("committed the value through SmartClient")));
	}

	/** Text without a change handler is typed at once; key presses are not committed; an inline cell is not left with Tab. */
	@Test
	void textTypedAtOnce() {
		answer("_sail.hasFocus(", Boolean.TRUE);
		answer("_sail.hasChangeHandler(", Boolean.FALSE);
		answer("_sail.commit(", map("committed", Boolean.TRUE, "focused", Boolean.TRUE, "element", "", "plain", Boolean.FALSE));
		String cell = Locator.sail(null, Kind.cell, "lines", "text", null, null, null);

		boolean keys = selenide.text(new SmartClientTextCommand(FIELD, "abc", true));
		boolean inline = selenide.text(new SmartClientTextCommand(cell, null, false));

		assertAll(() -> assertTrue(keys),
					() -> assertTrue(inline),
					() -> verifyActions(3),
					() -> verify(element(FIELD), never()).sendKeys(Keys.TAB),
					() -> verify(element(cell), never()).sendKeys(Keys.TAB),
					() -> assertEquals(1, ran("_sail.commit(")),
					() -> assertEquals(0, ran("_sail.blurIfFocused(")));
	}

	/** Text into an AutoTest locator is typed and Tabbed out of, without the SAIL helper's focus checks or commit. */
	@Test
	void textIntoAnAutoTestLocator() {
		String locator = "//DynamicForm[ID=\"form\"]/item[name=text]/element";

		boolean typed = selenide.text(new SmartClientTextCommand(locator, "", false));
		boolean value = selenide.text(new SmartClientTextCommand(locator, "x", true));

		assertAll(() -> assertTrue(typed),
					() -> assertTrue(value),
					() -> verifyActions(3),
					() -> verify(element(locator)).sendKeys(Keys.TAB),
					() -> assertEquals(0, ran("_sail.hasFocus(")),
					() -> assertEquals(0, ran("_sail.commit(")));
	}

	/** Text is not typed into a disabled, read only or HTML-disabled field. */
	@Test
	void textIsNotTypedIntoADisabledField() {
		finds(FIELD, found(FIELD, true, true));
		WebElement readOnly = element("readOnly");
		when(readOnly.getAttribute("readonly")).thenReturn("readonly");
		when(readOnly.getDomAttribute("readonly")).thenReturn("readonly");
		finds(GRID, found("readOnly", true, false));
		WebElement disabled = element("disabled");
		when(disabled.getAttribute("disabled")).thenReturn("disabled");
		when(disabled.getDomAttribute("disabled")).thenReturn("disabled");
		finds(LIST, found("disabled", true, false));
		WebElement notEnabled = element("notEnabled");
		when(Boolean.valueOf(notEnabled.isEnabled())).thenReturn(Boolean.FALSE);
		finds(LIST_NEW, found("notEnabled", true, false));

		assertAll(() -> assertFalse(selenide.text(new SmartClientTextCommand(FIELD, "x", false))),
					() -> assertFalse(selenide.text(new SmartClientTextCommand(GRID, "x", false))),
					() -> assertFalse(selenide.text(new SmartClientTextCommand(LIST, "x", false))),
					() -> assertFalse(selenide.text(new SmartClientTextCommand(LIST_NEW, "x", false))),
					() -> verifyActions(0));
	}

	/** A value that does not reach the field or the form's values fails, saying what the field shows. */
	@Test
	void anUncommittedValueFails() {
		answer("_sail.hasFocus(", Boolean.TRUE);
		answer("_sail.commit(",
				map("error", "no form"),
				map("element", "", "committed", Boolean.TRUE),
				map("element", "ab", "plain", Boolean.TRUE, "committed", Boolean.TRUE),
				map("element", "abc", "plain", Boolean.TRUE, "committed", Boolean.FALSE, "stored", "ab"));

		IllegalStateException error = assertThrows(IllegalStateException.class, () -> selenide.text(new SmartClientTextCommand(FIELD, "abc", false)));
		IllegalStateException nothing = assertThrows(IllegalStateException.class, () -> selenide.text(new SmartClientTextCommand(FIELD, "abc", false)));
		IllegalStateException other = assertThrows(IllegalStateException.class, () -> selenide.text(new SmartClientTextCommand(FIELD, "abc", false)));
		IllegalStateException stale = assertThrows(IllegalStateException.class, () -> selenide.text(new SmartClientTextCommand(FIELD, "abc", false)));

		assertAll(() -> assertEquals("Could not commit " + FIELD + ": no form", error.getMessage()),
					() -> assertEquals("Typed 'abc' into " + FIELD + " but the field shows nothing", nothing.getMessage()),
					() -> assertEquals("Typed 'abc' into " + FIELD + " but the field shows 'ab'", other.getMessage()),
					() -> assertEquals("Typed 'abc' into " + FIELD + " but the value (ab) did not reach the form's values", stale.getMessage()));
	}

	/** Rich text replaces the editor's content, leaves it and commits; a disabled editor is not typed into. */
	@Test
	void richText() {
		answer("_sail.commit(", map("committed", Boolean.TRUE, "focused", Boolean.TRUE, "element", "<p>x</p>"));
		// placing the caret in the editor and selecting its content answer nothing
		answer("const range = document.createRange();", (Object) null);
		finds(GRID, found(GRID, true, true));

		boolean typed = selenide.richText(FIELD, "x");
		boolean cleared = selenide.richText(FIELD, null);
		boolean blank = selenide.richText(FIELD, "");
		boolean disabled = selenide.richText(GRID, "x");

		WebElement editor = element(FIELD);
		assertAll(() -> assertTrue(typed),
					() -> assertTrue(cleared),
					() -> assertTrue(blank),
					() -> verify(editor, times(3)).sendKeys(Keys.DELETE),
					() -> verify(editor).sendKeys("x"),
					() -> verify(editor, times(3)).sendKeys(Keys.TAB),
					() -> assertFalse(disabled),
					() -> assertTrue(trace().contains("The rich text editor is disabled")));
	}

	/** A slider is set through SmartClient, and says whether it took the value. */
	@Test
	void sliders() {
		answer("_sail.slide(", map("value", Double.valueOf(5)), map("value", "6"), map(), map("error", "not a slider"), map("value", "5"));
		finds(GRID, found(GRID, true, true));

		boolean set = selenide.slider(FIELD, "5");
		boolean other = selenide.slider(FIELD, "5");
		boolean none = selenide.slider(FIELD, "5");
		IllegalStateException error = assertThrows(IllegalStateException.class, () -> selenide.slider(FIELD, "5"));
		IllegalArgumentException notANumber = assertThrows(IllegalArgumentException.class, () -> selenide.slider(FIELD, "five"));
		boolean disabled = selenide.slider(GRID, "5");

		assertAll(() -> assertTrue(set),
					() -> assertFalse(other),
					() -> assertFalse(none),
					() -> assertEquals("Could not set slider " + FIELD + ": not a slider", error.getMessage()),
					() -> assertEquals("A slider value must be a number, not five", notANumber.getMessage()),
					() -> assertFalse(disabled));
	}

	/** A radio button is clicked by index, unless its group is disabled. */
	@Test
	void radios() {
		finds(GRID, found(GRID, true, true));

		boolean clicked = selenide.radio(new SmartClientRadioCommand(FIELD, 1));
		boolean disabled = selenide.radio(new SmartClientRadioCommand(GRID, 1));

		assertAll(() -> assertTrue(clicked),
					() -> verify(element(FIELD + "/item[index=1]/element")).click(),
					() -> assertFalse(disabled),
					() -> assertTrue(trace().contains("The radio group is disabled")));
	}

	/** A tab is clicked, unless disabled; a tab not shown fails. */
	@Test
	void tabs() {
		finds(GRID, found(GRID, true, true));
		finds(LIST, found(LIST, false, false));

		boolean clicked = selenide.tab(new SmartClientTabCommand(FIELD));
		boolean disabled = selenide.tab(new SmartClientTabCommand(GRID));
		IllegalStateException hidden = assertThrows(IllegalStateException.class, () -> selenide.tab(new SmartClientTabCommand(LIST)));

		assertAll(() -> assertTrue(clicked),
					() -> verify(element(FIELD)).click(),
					() -> assertFalse(disabled),
					() -> assertTrue(hidden.getMessage().startsWith("The tab " + LIST + " is on the view but not shown"), hidden.getMessage()));
	}

	/** A combo's option is chosen from its pick list by index, unless the combo is disabled. */
	@Test
	void selectOne() {
		finds(GRID, found(GRID, true, true));

		boolean chosen = selenide.selectOne(new SmartClientSelectOneCommand(FIELD, 2));
		boolean disabled = selenide.selectOne(new SmartClientSelectOneCommand(GRID, 2));

		assertAll(() -> assertTrue(chosen),
					() -> verify(element(FIELD + "/[icon=\"picker\"]")).click(),
					() -> verify(element(FIELD + "/pickList/body/row[2]")).click(),
					() -> assertFalse(disabled),
					() -> assertTrue(trace().contains("The combo is disabled")));
	}

	/** An option's index is the helper's, or a failure that lists the options. */
	@Test
	void optionIndex() {
		answer("_sail.optionIndex(", map("index", Integer.valueOf(2)), map("error", "no option has the label Fourth", "options", List.of("1=One")));

		int index = selenide.optionIndex(FIELD, "Two", false);
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.optionIndex(FIELD, "Fourth", false));

		assertAll(() -> assertEquals(2, index),
					() -> assertEquals("Cannot choose an option of " + FIELD + ": no option has the label Fourth (the options, code=label, are [1=One])", e.getMessage()));
	}

	/** A field's value and its alternatives are read from the helper; an error fails. */
	@Test
	void values() {
		answer("_sail.value(", map("value", "a", "alternatives", List.of("b", Integer.valueOf(3))), map("value", "a"), map("error", "no field"));

		List<String> values = selenide.values(FIELD);
		String value = selenide.value(FIELD);
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.values(FIELD));

		assertAll(() -> assertEquals(List.of("a", "b", "3"), values),
					() -> assertEquals("a", value),
					() -> assertEquals("Could not read " + FIELD + ": no field", e.getMessage()));
	}

	/** A widget's state waits for the view the locator expects; an answer that is not a state is nothing found. */
	@Test
	void widgetState() {
		answer("_sail.widgetState(", map("wrongView", Boolean.TRUE), map("found", Boolean.TRUE, "shown", Boolean.TRUE), "not a state");

		assertAll(() -> assertArrayEquals(new boolean[] {true, true, false}, selenide.widgetState(FIELD)),
					() -> assertArrayEquals(new boolean[] {false, false, false}, selenide.widgetState(FIELD)));
	}

	/** Whether a field is multi-line is the helper's answer. */
	@Test
	void multiLine() {
		answer("_sail.multiLine(", Boolean.TRUE, null);

		assertAll(() -> assertTrue(selenide.multiLine(FIELD)),
					() -> assertFalse(selenide.multiLine(FIELD)));
	}

	/** An HTML field is edited in its editor window's frame, then applied. */
	@Test
	void html() {
		WebElement body = element("body");
		when(driver.findElement(By.tagName("body"))).thenReturn(body);
		answer("document.execCommand('selectAll', false, null);", (Object) null);
		answer("_sail.htmlEditor(", map("edit", element("edit")), map("edit", element("edit")), map("edit", element("edit"), "frame", element("frame")),
				map("edit", element("edit"), "frame", element("frame"), "apply", element("apply")));

		boolean edited = selenide.html(FIELD, "<b>x</b>");
		boolean cleared = selenide.html(FIELD, "");
		boolean nulled = selenide.html(FIELD, null);

		assertAll(() -> assertTrue(edited),
					() -> assertTrue(cleared),
					() -> assertTrue(nulled),
					() -> verify(switchTo, times(3)).frame(element("frame")),
					() -> verify(switchTo, times(3)).defaultContent(),
					() -> verify(body, times(3)).sendKeys(Keys.DELETE),
					() -> verify(body).sendKeys("<b>x</b>"),
					() -> verify(element("apply"), times(3)).click());
	}

	/** An HTML field without an Edit button fails; a disabled one is not edited. */
	@Test
	void htmlFailures() {
		answer("_sail.htmlEditor(", map("error", "not an HTML field"));
		finds(GRID, found(GRID, true, true));

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.html(FIELD, "x"));
		boolean disabled = selenide.html(GRID, "x");

		assertAll(() -> assertEquals("No Edit button for " + FIELD + ": not an HTML field", e.getMessage()),
					() -> assertFalse(disabled));
	}

	// ------------------------------------------------------------------ lookups

	/** A lookup's row is chosen from its drop-down by row, unless the lookup is disabled. */
	@Test
	void lookupByRow() {
		String combo = FIELD + "/item[Class=ComboBoxItem||name=_combo]";
		finds(GRID, found(GRID, true, true));

		boolean chosen = selenide.lookupDescriptionByRow(new SmartClientLookupDescriptionByRowCommand(FIELD, 1));
		boolean disabled = selenide.lookupDescriptionByRow(new SmartClientLookupDescriptionByRowCommand(GRID, 1));

		assertAll(() -> assertTrue(chosen),
					() -> verify(element(combo + "/[icon=\"picker\"]")).click(),
					() -> verify(element(combo + "/pickList/body/row[1]/col[0]")).click(),
					() -> assertFalse(disabled));
	}

	/** A lookup is searched, then its pick list's first row chosen once shown; a disabled lookup or search field is not. */
	@Test
	void lookupBySearch() {
		String combo = FIELD + "/item[Class=ComboBoxItem||name=_combo]";
		finds(combo + "/pickList", found(combo + "/pickList", true, false), missing(true), found(combo + "/pickList", false, false),
				found(combo + "/pickList", true, false));
		answer("_sail.hasFocus(", Boolean.TRUE);
		finds(GRID, found(GRID, true, true));
		String disabledSearch = LIST + "/item[Class=ComboBoxItem||name=_combo]/element";
		finds(disabledSearch, found(disabledSearch, true, true));

		boolean chosen = selenide.lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand(FIELD, "Wi"));
		boolean disabled = selenide.lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand(GRID, "Wi"));
		boolean searchDisabled = selenide.lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand(LIST, "Wi"));

		assertAll(() -> assertTrue(chosen),
					() -> verify(element(combo + "/pickList/body/row[0]/col[0]")).click(),
					() -> assertFalse(disabled),
					() -> assertFalse(searchDisabled));
	}

	/** A lookup's row containing a text is chosen from its drop-down, opened by its picker or by a search. */
	@Test
	void lookupContaining() {
		String combo = FIELD + "/item[Class=ComboBoxItem||name=_combo]";
		answer("_sail.pickListRow(", map("error", "loading"), map("row", Integer.valueOf(1)));
		answer("_sail.hasFocus(", Boolean.TRUE);
		String cell = Locator.sail(null, Kind.cell, "lines", "lookup", null, null, null);

		boolean byPicker = selenide.lookupDescriptionContaining(FIELD, null, "Wine");
		boolean bySearch = selenide.lookupDescriptionContaining(cell, "Wi", "Wine");

		assertAll(() -> assertTrue(byPicker),
					() -> assertTrue(bySearch),
					() -> verify(element(combo + "/[icon=\"picker\"]")).click(),
					() -> verify(element(combo + "/pickList/body/row[1]/col[0]")).click(),
					() -> verify(element(cell + "/pickList/body/row[1]/col[0]")).click());
	}

	/** A lookup without a row containing the text fails; a disabled lookup or search field chooses nothing. */
	@Test
	void lookupContainingFailures() {
		answer("_sail.pickListRow(", map("row", Integer.valueOf(-1), "rows", Integer.valueOf(3)));
		finds(GRID, found(GRID, true, true));
		String disabledSearch = LIST + "/item[Class=ComboBoxItem||name=_combo]/element";
		finds(disabledSearch, found(disabledSearch, true, true));

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.lookupDescriptionContaining(FIELD, null, "Beer"));
		boolean disabled = selenide.lookupDescriptionContaining(GRID, null, "Beer");
		boolean searchDisabled = selenide.lookupDescriptionContaining(LIST, "Be", "Beer");

		assertAll(() -> assertEquals("No row of the drop-down of " + FIELD + " contains 'Beer' (3 rows)", e.getMessage()),
					() -> assertFalse(disabled),
					() -> assertFalse(searchDisabled));
	}

	/** A lookup's New and Edit are chosen from its split button's menu, unless the lookup is disabled. */
	@Test
	void lookupNewAndEdit() {
		String splitButton = FIELD + "/item[Class=CanvasItem||name=_splitButton]/canvas/member[Class=MenuButton||index=1]";
		finds(GRID, found(GRID, true, true));

		boolean nu = selenide.lookupDescriptionNew(FIELD);
		boolean edit = selenide.lookupDescriptionEdit(FIELD);
		boolean disabled = selenide.lookupDescriptionEdit(GRID);

		assertAll(() -> assertTrue(nu),
					() -> assertTrue(edit),
					() -> verify(element(splitButton), times(2)).click(),
					() -> verify(element("//Menu[level=0]/body/row[title=New]/col[fieldName=title]")).click(),
					() -> verify(element("//Menu[level=0]/body/row[title=Edit]/col[fieldName=title]")).click(),
					() -> assertFalse(disabled));
	}

	// ------------------------------------------------------------------ grids

	/** A data grid row is selected by clicking its data column's cell, after scrolling to it; a selected row is left. */
	@Test
	void dataGridRowsAreSelected() {
		answer("_sail.dataColumn(", Integer.valueOf(1), "none");
		answer("_sail.rowSelected(", Boolean.FALSE, Boolean.FALSE, Boolean.TRUE);

		boolean selected = selenide.dataGridSelect(new SmartClientDataGridSelectCommand(CELL, 2));
		boolean firstColumn = selenide.listGridSelect(new SmartClientListGridSelectCommand(CELL, 3));
		boolean already = selenide.dataGridSelect(new SmartClientDataGridSelectCommand(CELL, 2));

		assertAll(() -> assertTrue(selected),
					() -> assertTrue(firstColumn),
					() -> assertTrue(already),
					() -> verify(element(String.format(CELL, Integer.valueOf(2), Integer.valueOf(1)))).click(),
					() -> verify(element(String.format(CELL, Integer.valueOf(3), Integer.valueOf(0)))).click(),
					() -> assertEquals(2, ran("_sail.scrollToRow(")),
					() -> assertTrue(trace().contains("Row 2 is already selected")));
	}

	/** A row found by an AutoTest locator is clicked in its first column. */
	@Test
	void anAutoTestRowIsClicked() {
		String locator = "//ListGrid[ID=\"grid\"]/body/row[%d]/col[%d]";

		boolean selected = selenide.listGridSelect(new SmartClientListGridSelectCommand(locator, 4));

		assertAll(() -> assertTrue(selected),
					() -> verify(element("//ListGrid[ID=\"grid\"]/body/row[4]/col[0]")).click(),
					() -> assertEquals(0, ran("_sail.scrollToRow(")));
	}

	/** The row containing a text is waited for, or fails when no row has it. */
	@Test
	void rowContaining() {
		answer("_sail.rowIndex(", map("error", "loading"), map("row", Integer.valueOf(2)), map("row", Integer.valueOf(-1), "rows", Integer.valueOf(5)));

		int row = selenide.rowContaining(CELL, "Wine");
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.rowContaining(CELL, "Beer"));

		assertAll(() -> assertEquals(2, row),
					() -> assertEquals("No row of " + GRID + " contains 'Beer' (5 rows)", e.getMessage()));
	}

	/** Rows are counted once loaded; an error fails. */
	@Test
	void countRows() {
		answer("_sail.countRows(", map("loaded", Boolean.FALSE), map("loaded", Boolean.TRUE, "count", Integer.valueOf(3)), map("error", "not a grid"));

		int count = selenide.countRows(GRID, null);
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.countRows(GRID, "x"));

		assertAll(() -> assertEquals(3, count),
					() -> assertEquals("Could not count the rows of " + GRID + ": not a grid", e.getMessage()));
	}

	/** Awaiting rows returns a count that holds at once, refetches until it holds, and gives the last count at the timeout. */
	@Test
	void awaitRows() {
		AtomicInteger count = new AtomicInteger(1);
		answerWith("_sail.countRows(", a -> map("loaded", Boolean.TRUE, "count", Integer.valueOf(count.get())));
		answerWith("_sail.refreshGrid(", a -> {
			count.incrementAndGet();
			return null;
		});

		int atOnce = selenide.awaitRows(GRID, null, c -> c == 1, 5000);
		int noWait = selenide.awaitRows(GRID, null, c -> c == 2, 0);
		int afterRefresh = selenide.awaitRows(GRID, null, c -> c == 2, 5000);
		int timedOut = selenide.awaitRows(GRID, null, c -> c == 0, 500);
		int last = count.get();

		assertAll(() -> assertEquals(1, atOnce),
					() -> assertEquals(1, noWait),
					() -> assertEquals(2, afterRefresh),
					() -> assertEquals(last, timedOut));
	}

	/** A cell's text is waited for, or fails for an error the helper will not get past. */
	@Test
	void cellText() {
		answer("_sail.cellText(", map("retry", Boolean.TRUE, "error", "loading"), map("text", Integer.valueOf(7)), map("error", "no field"));

		String text = selenide.cellText(CELL, 1, "amount");
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.cellText(CELL, 1, "nothing"));

		assertAll(() -> assertEquals("7", text),
					() -> assertEquals("Could not read field nothing of row 1 of " + GRID + ": no field", e.getMessage()));
	}

	/** The row being edited inline is the helper's, or none. */
	@Test
	void editRow() {
		answer("_sail.editRow(", Integer.valueOf(3), null);

		assertAll(() -> assertEquals(3, selenide.editRow(CELL)),
					() -> assertEquals(-1, selenide.editRow(CELL)));
	}

	/** Inline editing is ended with Enter, which a grid that stays in edit fails. */
	@Test
	void endInlineEditing() {
		WebElement active = element("active");
		when(switchTo.activeElement()).thenReturn(active);
		answer("_sail.inlineEditing()", Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.TRUE);

		boolean notEditing = selenide.endInlineEditing();
		boolean ended = selenide.endInlineEditing();
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.endInlineEditing());

		assertAll(() -> assertFalse(notEditing),
					() -> assertTrue(ended),
					() -> verify(active, times(2)).sendKeys(Keys.ENTER),
					() -> assertEquals("Enter did not end the inline edit of the data grid row", e.getMessage()));
	}

	/** A data grid is sorted by clicking its header until the sort is right, or fails. */
	@Test
	void sortDataGrid() {
		answer("_sail.gridHeader(", map("header", element("header")), map("header", element("header"), "sorted", Boolean.TRUE),
				map("sorted", Boolean.TRUE, "descending", Boolean.TRUE));

		selenide.sortDataGrid(GRID, "amount", true);
		answer("_sail.gridHeader(", map("error", "no column"));
		IllegalStateException error = assertThrows(IllegalStateException.class, () -> selenide.sortDataGrid(GRID, "nothing", false));
		answer("_sail.gridHeader(", map("header", element("header")));
		IllegalStateException never = assertThrows(IllegalStateException.class, () -> selenide.sortDataGrid(GRID, "amount", false));
		IllegalStateException neverDescending = assertThrows(IllegalStateException.class, () -> selenide.sortDataGrid(GRID, "amount", true));

		assertAll(() -> verify(element("header"), times(8)).click(),
					() -> assertEquals("Clicking the header of column amount did not sort " + GRID + " descending", neverDescending.getMessage()),
					() -> assertEquals("Cannot sort " + GRID + " by nothing: no column", error.getMessage()),
					() -> assertEquals("Clicking the header of column amount did not sort " + GRID + " ascending", never.getMessage()));
	}

	/** A data grid row is dragged to its position, or left there; a drag the grid does not show fails. */
	@Test
	void dataGridMove() {
		answer("_sail.dataGridMovePlan(", map(), map(), map(), map("error", "not orderable"));
		answer("_sail.dataColumn(", Integer.valueOf(1), "none");
		answer("_sail.dataGridMoved(", Boolean.TRUE, Boolean.FALSE);

		selenide.dataGridMove(CELL, 0, 2);
		IllegalStateException moved = assertThrows(IllegalStateException.class, () -> selenide.dataGridMove(CELL, 2, 0));
		selenide.dataGridMove(CELL, 1, 1);
		IllegalStateException error = assertThrows(IllegalStateException.class, () -> selenide.dataGridMove(CELL, 0, 1));

		assertAll(() -> verifyActions(2),
					() -> assertEquals("Dragged row 2 of " + GRID + " to position 0, but the grid does not show it there", moved.getMessage()),
					() -> assertTrue(trace().contains("Row 1 is already at position 1")),
					() -> assertEquals("Cannot move row 0 of " + GRID + ": not orderable", error.getMessage()));
	}

	/** A list membership member is dragged to its position, or left there; a drag the list does not show fails. */
	@Test
	void listMembershipMove() {
		String members = Locator.sail(null, Kind.membership, "members", null, null, null, null);
		answer("_sail.membershipMovePlan(", map("from", Integer.valueOf(0)), map("from", Integer.valueOf(2)), map("from", Integer.valueOf(1)),
				map("error", "not ordered"));
		answerWith("_sail.memberCell(", a -> element("member" + a[1]));
		answer("_sail.membershipMoved(", Boolean.TRUE, Boolean.FALSE, null);

		selenide.listMembershipMove(members, 0, null, 2);
		IllegalStateException moved = assertThrows(IllegalStateException.class, () -> selenide.listMembershipMove(members, 2, null, 0));
		selenide.listMembershipMove(members, -1, "Wine", 1);
		IllegalStateException error = assertThrows(IllegalStateException.class, () -> selenide.listMembershipMove(members, 0, null, 1));

		assertAll(() -> verifyActions(2),
					() -> assertEquals("Dragged member 2 of " + members + " to position 0, but the member list does not show it there", moved.getMessage()),
					() -> assertTrue(trace().contains("Member 1 is already at position 1")),
					() -> assertEquals("Cannot move a member of " + members + ": not ordered", error.getMessage()));
	}

	/** A list membership is set by unassigning the members not wanted and assigning the candidates wanted. */
	@Test
	void membership() {
		String members = Locator.sail(null, Kind.membership, "members", null, null, null, null);
		answer("_sail.membership(",
				map("members", List.of("a", "b"), "candidates", List.of("c")),
				map("members", List.of("b", "c"), "candidates", List.of("a")),
				map("members", List.of("b"), "candidates", List.of("a", "c")),
				map("members", List.of(), "candidates", List.of("a", "b", "c")));
		answerWith("_sail.membershipElement(", a -> element((a.length == 3) ? a[1] + ":" + a[2] : String.valueOf(a[1])));

		boolean set = selenide.membership(members, "b|  | c ");
		boolean cleared = selenide.membership(members, null);
		boolean none = selenide.membership(members, "a");

		assertAll(() -> assertTrue(set),
					() -> assertTrue(cleared),
					() -> assertFalse(none),
					() -> verify(element("member:a")).click(),
					() -> verify(element("candidate:c")).click(),
					() -> verify(element("member:b")).click(),
					() -> verify(element("unassign"), times(2)).click(),
					() -> verify(element("assign"), times(2)).click(),
					() -> assertTrue(trace().contains("Unassign 'a'")),
					() -> assertTrue(trace().contains("Assign 'c'")));
	}

	/** A membership that cannot be read, a value that is not a candidate, and a missing row or button fail. */
	@Test
	void membershipFailures() {
		String members = Locator.sail(null, Kind.membership, "members", null, null, null, null);
		answer("_sail.membership(", map("error", "not a membership"), map("members", List.of()), map("members", List.of(), "candidates", List.of("c")),
				map("members", List.of(), "candidates", List.of("c")), map("members", List.of(), "candidates", List.of("c")),
				map("members", List.of(), "candidates", List.of()), map("error", "redrawing"));
		answer("_sail.membershipElement(", null, element("row"), null);

		IllegalStateException error = assertThrows(IllegalStateException.class, () -> selenide.membership(members, "c"));
		IllegalStateException noCandidates = assertThrows(IllegalStateException.class, () -> selenide.membership(members, "c"));
		IllegalStateException notACandidate = assertThrows(IllegalStateException.class, () -> selenide.membership(members, "z"));
		IllegalStateException noRow = assertThrows(IllegalStateException.class, () -> selenide.membership(members, "c"));
		IllegalStateException noButton = assertThrows(IllegalStateException.class, () -> selenide.membership(members, "c"));
		boolean unread = selenide.membership(members, null);

		assertAll(() -> assertEquals("Could not read list membership " + members + ": not a membership", error.getMessage()),
					() -> assertEquals("Could not read list membership " + members + ": null", noCandidates.getMessage()),
					() -> assertEquals("'z' is not a candidate of " + members + "; the candidates are [c]", notACandidate.getMessage()),
					() -> assertEquals("No candidate row 'c' in " + members, noRow.getMessage()),
					() -> assertEquals("No assign button in " + members, noButton.getMessage()),
					() -> assertFalse(unread));
	}

	// ------------------------------------------------------------------ list grids

	/**
	 * Answers the list grid's state: loaded with these criteria (or sort) in turn.
	 *
	 * @param key	criteria or sort
	 * @param values	the values, in turn
	 */
	private void listStates(@Nonnull String key, Object... values) {
		Object[] states = new Object[values.length];
		for (int i = 0; i < values.length; i++) {
			states[i] = map("loaded", Boolean.TRUE, key, values[i], "filtered", Boolean.valueOf(values[i] != null));
		}
		answer("_sail.listState(", states);
	}

	/** A list grid is refreshed through the helper. */
	@Test
	void refreshGrid() {
		answer("_sail.refreshGrid(", (Object) null);

		selenide.refreshGrid(LIST_NEW);

		assertEquals(1, ran("_sail.refreshGrid("));
	}

	/** A text column is filtered by typing into its filter row cell and pressing Filter, then the new rows are waited for. */
	@Test
	void filterARowTextCell() {
		answer("_sail.listState(", map("error", "drawing"), map("loaded", Boolean.FALSE), map("loaded", Boolean.TRUE, "criteria", "a"), map("error", "fetching"),
				map("loaded", Boolean.FALSE, "criteria", "b"), map("loaded", Boolean.TRUE, "criteria", "b"));
		answer("_sail.listFilterPlan(", map("error", "drawing", "retry", Boolean.TRUE),
				map("mode", "row", "cell", "text", "current", "", "input", element("input"), "button", element("filter")));

		selenide.filterListGrid(LIST, "text", "Wine", "substring");

		assertAll(() -> verify(element("input")).click(),
					() -> verify(element("filter")).click(),
					() -> verifyActions(2),
					() -> assertTrue(trace().contains("type 'Wine' into column text")));
	}

	/** Clearing a text cell already clear presses Filter but expects no change. */
	@Test
	void clearAClearRowTextCell() {
		listStates("criteria", (Object) null);
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "text", "current", "", "input", element("input"), "button", element("filter")));

		selenide.filterListGrid(LIST, "text", null, "substring");
		selenide.filterListGrid(LIST, "text", "", "substring");

		assertAll(() -> verify(element("filter"), times(2)).click(),
					() -> verifyActions(2),
					() -> assertTrue(trace().contains("type '' into column text")),
					() -> assertTrue(trace().contains("clear column text")));
	}

	/** A check box column is filtered by clicking its filter row box the times the helper says, finding it again each time. */
	@Test
	void filterARowCheckbox() {
		listStates("criteria", "a", "b");
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "checkbox", "clicks", Integer.valueOf(2), "element", element("box1"),
												"button", element("filter")),
				map("element", element("box2")), map("element", element("box3")));

		selenide.filterListGrid(LIST, "check", "true", "equals");

		assertAll(() -> verify(element("box1")).click(),
					() -> verify(element("box3")).click(),
					() -> verify(element("filter")).click(),
					() -> assertTrue(trace().contains("click the check box of column check 2 time(s), to true"), trace()));
	}

	/** Clearing a check box column filter already clear clicks nothing but Filter. */
	@Test
	void clearAClearRowCheckbox() {
		listStates("criteria", (Object) null);
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "checkbox", "clicks", Integer.valueOf(0), "button", element("filter")));

		selenide.filterListGrid(LIST, "check", null, "equals");

		assertTrue(trace().contains("click the check box of column check 0 time(s), to clear it"), trace());
	}

	/** A select column is filtered by choosing its option from the filter row's pick list. */
	@Test
	void filterARowSelect() {
		listStates("criteria", "a", "b");
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "select", "opener", element("opener"), "button", element("filter")));
		answer("_sail.listSelectRows(", map("error", "fetching", "retry", Boolean.TRUE), map("rows", List.of(element("one")), "changed", Boolean.TRUE));

		selenide.filterListGrid(LIST, "enum", "One", "equals");

		assertAll(() -> verify(element("opener")).click(),
					() -> verify(element("one")).click(),
					() -> verifyActions(0));
	}

	/** A multiple select column chooses each option, then closes its pick list with Escape. */
	@Test
	void filterARowMultipleSelect() {
		listStates("criteria", "a", "b");
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "select", "multiple", Boolean.TRUE, "opener", element("opener"),
												"button", element("filter")));
		answer("_sail.listSelectRows(", map("rows", List.of(element("one"))), map("rows", List.of(element("two"))), map("rows", List.of()));

		selenide.filterListGrid(LIST, "enum", "One|Two", "equals");

		assertAll(() -> verify(element("one")).click(),
					() -> verify(element("two")).click(),
					() -> verifyActions(1),
					() -> assertTrue(trace().contains("Close the select's list with Escape")));
	}

	/** A select whose options cannot be chosen fails; so does a plan the helper refuses. */
	@Test
	void filterFailures() {
		listStates("criteria", "a");
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "select", "opener", element("opener"), "button", element("filter")),
				map("error", "an enum is filtered with equals"));
		answer("_sail.listSelectRows(", map("error", "no option Five"), map("rows", null));

		IllegalStateException select = assertThrows(IllegalStateException.class, () -> selenide.filterListGrid(LIST, "enum", "Five", "equals"));
		IllegalStateException plan = assertThrows(IllegalStateException.class, () -> selenide.filterListGrid(LIST, "enum", "One", "greaterThan"));

		assertAll(() -> assertEquals("Cannot filter " + LIST + ": no option Five", select.getMessage()),
					() -> assertEquals("Cannot filter " + LIST + ": an enum is filtered with equals", plan.getMessage()));
	}

	/** A select that chooses nothing new leaves the criteria as they are. */
	@Test
	void aSelectWithNothingToChoose() {
		listStates("criteria", "a");
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "select", "opener", element("opener"), "button", element("filter")));
		answer("_sail.listSelectRows(", map("rows", List.of(element("one")), "changed", Boolean.FALSE), map("rows", null));

		selenide.filterListGrid(LIST, "enum", "One", "equals");
		selenide.filterListGrid(LIST, "enum", null, "equals");

		assertAll(() -> verify(element("one")).click(),
					() -> verify(element("opener"), times(2)).click(),
					() -> assertTrue(trace().contains("open the select of column enum and choose nothing"), trace()));
	}

	/** A multiple select chooses fifty options at most. */
	@Test
	void aMultipleSelectChoosesFiftyAtMost() {
		listStates("criteria", "a", "b");
		answer("_sail.listFilterPlan(", map("mode", "row", "cell", "select", "multiple", Boolean.TRUE, "opener", element("opener"),
												"button", element("filter")));
		answer("_sail.listSelectRows(", map("rows", List.of(element("one"))));

		selenide.filterListGrid(LIST, "enum", "One", "equals");

		verify(element("one"), times(50)).click();
	}

	/** Another operator switches the grid to its advanced filter, sets its clauses and presses its Filter button. */
	@Test
	void filterAdvanced() {
		listStates("criteria", "a", "b");
		answer("_sail.listFilterPlan(", map("mode", "advanced", "toggle", element("toggle"), "criteria", "[x > 1]"),
				map("mode", "advanced", "criteria", "[x > 2]"));
		answer("_sail.listAdvancedCriteria(", map("button", element("filter")), map("error", "no advanced filter"));

		selenide.filterListGrid(LIST, "amount", "1", "greaterThan");
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.filterListGrid(LIST, "amount", "2", "greaterThan"));

		assertAll(() -> verify(element("toggle")).click(),
					() -> verify(element("filter")).click(),
					() -> assertTrue(trace().contains("Switch the grid to advanced filtering, for operator greaterThan")),
					() -> assertEquals("Cannot filter " + LIST + " with the advanced filter: no advanced filter", e.getMessage()));
	}

	/** A filter whose criteria do not change times out, saying the grid kept them. */
	@Test
	void aFilterThatChangesNothingTimesOut() {
		timeoutAfter(1); // the wait is expected to time out
		listStates("criteria", "a");
		answer("_sail.listFilterPlan(", map("mode", "advanced", "criteria", "[x > 1]"));
		answer("_sail.listAdvancedCriteria(", map("button", element("filter")));

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.filterListGrid(LIST, "amount", "1", "greaterThan"));

		assertTrue(e.getMessage().startsWith("Waited 1 s for the list grid to fetch its rows with the new filter: the grid still has its criteria a"),
					e.getMessage());
	}

	/** A list grid's filters are cleared with its Clear filter button, which must be there and enabled. */
	@Test
	void clearListGridFilters() {
		listStates("criteria", "a", null, null);
		answer("_sail.listClearButton(", map("button", element("clear")), map("button", element("clear"), "disabled", Boolean.TRUE),
				map("error", "no filter"));

		selenide.clearListGridFilters(LIST);
		IllegalStateException disabled = assertThrows(IllegalStateException.class, () -> selenide.clearListGridFilters(LIST));
		IllegalStateException missing = assertThrows(IllegalStateException.class, () -> selenide.clearListGridFilters(LIST));

		assertAll(() -> verify(element("clear")).click(),
					() -> assertEquals("The Clear filter button of " + LIST + " is disabled", disabled.getMessage()),
					() -> assertEquals("Cannot clear the filters of " + LIST + ": no filter", missing.getMessage()));
	}

	/** A list grid is sorted by clicking its header until it is sorted the way asked. */
	@Test
	void sortListGrid() {
		listStates("sort", "none", "text", "text", "-text");
		answer("_sail.listSortPlan(", map("canSort", Boolean.TRUE, "header", element("header")),
				map("canSort", Boolean.TRUE, "header", element("header"), "sorted", Boolean.TRUE),
				map("sorted", Boolean.TRUE, "descending", Boolean.TRUE));

		selenide.sortListGrid(LIST, "text", true);
		answer("_sail.listSortPlan(", map("sorted", Boolean.TRUE));
		selenide.sortListGrid(LIST, "text", false);

		assertAll(() -> verify(element("header"), times(2)).click(),
					() -> assertTrue(trace().contains("Sorted by text descending")),
					() -> assertTrue(trace().contains("Sorted by text ascending")));
	}

	/** Sorting fails for an error, a column that cannot sort or shows no header, and a sort that never comes right. */
	@Test
	void sortListGridFailures() {
		AtomicInteger sorts = new AtomicInteger();
		answerWith("_sail.listState(", a -> map("loaded", Boolean.TRUE, "sort", Integer.valueOf(sorts.incrementAndGet())));
		answer("_sail.listSortPlan(", map("error", "no column"), map("canSort", Boolean.FALSE), map("canSort", Boolean.TRUE),
				map("canSort", Boolean.TRUE, "header", element("header")));

		IllegalStateException error = assertThrows(IllegalStateException.class, () -> selenide.sortListGrid(LIST, "nothing", false));
		IllegalStateException cannot = assertThrows(IllegalStateException.class, () -> selenide.sortListGrid(LIST, "memo", false));
		IllegalStateException noHeader = assertThrows(IllegalStateException.class, () -> selenide.sortListGrid(LIST, "hidden", false));
		IllegalStateException never = assertThrows(IllegalStateException.class, () -> selenide.sortListGrid(LIST, "text", false));
		IllegalStateException neverDescending = assertThrows(IllegalStateException.class, () -> selenide.sortListGrid(LIST, "text", true));

		assertAll(() -> assertEquals("Cannot sort " + LIST + ": no column", error.getMessage()),
					() -> assertEquals("The list grid " + LIST + " cannot be sorted by memo", cannot.getMessage()),
					() -> assertEquals("The list grid " + LIST + " shows no header for hidden", noHeader.getMessage()),
					() -> assertEquals("Clicking the header of text did not sort " + LIST + " by it alone, ascending", never.getMessage()),
					() -> assertEquals("Clicking the header of text did not sort " + LIST + " by it alone, descending", neverDescending.getMessage()),
					() -> verify(element("header"), times(6)).click());
	}

	/** A list grid's tool is pressed, then its rows waited for; a Deselect that leaves rows selected fails. */
	@Test
	void pressListGridTool() {
		listStates("criteria", (Object) null);
		answer("_sail.listToolButton(", map("button", element("tool"), "title", "Refresh"), map("button", element("tool"), "title", "Deselect"),
				map("button", element("tool"), "title", "Deselect"), map("button", element("tool"), "title", "Deselect"),
				map("button", element("tool"), "title", "Zoom", "disabled", Boolean.TRUE), map("error", "no such tool"));
		answer("_sail.listSelectedCount(", Integer.valueOf(0), "none", Integer.valueOf(2));

		selenide.pressListGridTool(LIST, "refresh");
		selenide.pressListGridTool(LIST, "clearSelection");
		selenide.pressListGridTool(LIST, "clearSelection");
		IllegalStateException selected = assertThrows(IllegalStateException.class, () -> selenide.pressListGridTool(LIST, "clearSelection"));
		IllegalStateException disabled = assertThrows(IllegalStateException.class, () -> selenide.pressListGridTool(LIST, "zoom"));
		IllegalStateException missing = assertThrows(IllegalStateException.class, () -> selenide.pressListGridTool(LIST, "nothing"));

		assertAll(() -> verify(element("tool"), times(4)).click(),
					() -> assertTrue(trace().contains("Press the list grid's Refresh tool")),
					() -> assertEquals("The list grid " + LIST + " still has 2 selected row(s) after its Deselect tool", selected.getMessage()),
					() -> assertEquals("The Zoom tool of " + LIST + " is disabled", disabled.getMessage()),
					() -> assertEquals("Cannot press the nothing tool of " + LIST + ": no such tool", missing.getMessage()));
	}

	// ------------------------------------------------------------------ menu and links

	/** A menu entry is checked without a click, or not there. */
	@Test
	void menuWithoutAClick() {
		answer("_sail.menu(", map("present", Boolean.TRUE), map("present", Boolean.FALSE, "why", "no module Admin"));

		boolean present = selenide.menu("Kitchen Sink", List.of("List"), false);
		boolean absent = selenide.menu("Admin", List.of("Users"), true);

		assertAll(() -> assertTrue(present),
					() -> assertFalse(absent),
					() -> assertTrue(trace().contains("no module Admin")));
	}

	/** A menu entry is clicked after opening its module and each closed group on the way. */
	@Test
	void menuOpensItsWay() {
		answer("_sail.menu(", map("present", Boolean.TRUE, "header", element("header"), "folder", "Group", "folderRow", element("group")),
				map("present", Boolean.TRUE, "expanded", Boolean.TRUE, "folder", "Group", "folderRow", element("group")),
				map("present", Boolean.TRUE, "expanded", Boolean.TRUE, "row", element("item")));

		boolean clicked = selenide.menu("Kitchen Sink", List.of("Group", "List"), true);

		assertAll(() -> assertTrue(clicked),
					() -> verify(element("header")).click(),
					() -> verifyActions(1),
					() -> verify(element("item")).click(),
					() -> assertTrue(trace().contains("Open the Group menu group")));
	}

	/** A module's own entry (no labels) is clicked whatever group the helper names. */
	@Test
	void menuWithoutLabels() {
		answer("_sail.menu(", map("present", Boolean.TRUE, "expanded", Boolean.TRUE, "folder", "Group", "row", element("module")));

		boolean clicked = selenide.menu("Kitchen Sink", List.of(), true);

		assertAll(() -> assertTrue(clicked),
					() -> verify(element("module")).click(),
					() -> verifyActions(0));
	}

	/** An expanded menu with a header is not opened again; a group or entry not shown fails. */
	@Test
	void menuFailures() {
		answer("_sail.menu(", map("present", Boolean.TRUE, "expanded", Boolean.TRUE, "folder", "Group"),
				map("present", Boolean.TRUE, "header", "not an element"));

		IllegalStateException group = assertThrows(IllegalStateException.class, () -> selenide.menu("Kitchen Sink", List.of("Group", "List"), true));
		IllegalStateException entry = assertThrows(IllegalStateException.class, () -> selenide.menu("Kitchen Sink", List.of("List"), true));

		assertAll(() -> assertEquals("The menu group Group is not shown", group.getMessage()),
					() -> assertEquals("The menu entry Kitchen Sink / List is not shown", entry.getMessage()));
	}

	/** A link is followed in this page or into a new page; no link is not followed; a link to another window fails. */
	@Test
	void followLinks() {
		answer("_sail.link(", map("element", element("same"), "target", "_self"), map("element", element("page"), "target", "", "newPage", Boolean.TRUE),
				map(), map("element", element("blank"), "target", "_blank"));
		answer("!window._sailOldPage", new WebDriverException("between pages"), Boolean.FALSE, Boolean.TRUE);

		boolean same = selenide.followLinkContaining("Same");
		boolean page = selenide.followLinkContaining("Page", true);
		boolean none = selenide.followLinkContaining("None");
		IllegalStateException blank = assertThrows(IllegalStateException.class, () -> selenide.followLinkContaining("Blank"));

		assertAll(() -> assertTrue(same),
					() -> assertTrue(page),
					() -> assertFalse(none),
					() -> verify(element("same")).click(),
					() -> verify(element("page")).click(),
					() -> assertTrue(trace().contains("the link loaded a new page")),
					() -> assertEquals("The link containing 'Blank' opens another window (target _blank): follow it with <navigateLink window=\"new\" />",
										blank.getMessage()));
	}

	/** Links with the other targets of this window are followed here. */
	@Test
	void linksToThisWindow() {
		answer("_sail.link(", map("element", element("top"), "target", "_top"), map("element", element("parent"), "target", "_parent"));

		assertAll(() -> assertTrue(selenide.followLinkContaining("Top")),
					() -> assertTrue(selenide.followLinkContaining("Parent")));
	}

	/** A link is followed into the new window it opens, which is waited for; no link opens nothing. */
	@Test
	void followLinkIntoANewWindow() {
		when(driver.getWindowHandle()).thenReturn("opener");
		when(driver.getWindowHandles()).thenReturn(Set.of("opener")).thenReturn(Set.of("opener", "pdf"));
		answer("location.href !== 'about:blank'", Boolean.TRUE);
		answer("window.__sailDocument = arguments[0];", (Object) null);
		answer("return document.contentType;", "application/pdf");
		answer("_sail.link(", map("element", element("pdf")), map());

		String opener = selenide.followLinkContainingIntoNewWindow("PDF", false);
		String none = selenide.followLinkContainingIntoNewWindow("None", true);

		assertAll(() -> assertEquals("opener", opener),
					() -> assertNull(none),
					() -> verify(switchTo).window("pdf"),
					() -> verify(element("pdf")).click());
	}

	/** The page's link texts are the helper's, or none. */
	@Test
	void linkTexts() {
		answer("_sail.linkTexts()", List.of("Home"), null);

		assertAll(() -> assertEquals(List.of("Home"), selenide.linkTexts()),
					() -> assertEquals(List.of(), selenide.linkTexts()));
	}

	/** A row's link is clicked in the grid, into a new page; an action link's question is answered. */
	@Test
	void clickRowLinks() {
		answer("_sail.rowLink(", map("error", "scrolling", "retry", Boolean.TRUE),
				map("element", element("page"), "newPage", Boolean.TRUE, "href", "a"),
				map("element", element("action"), "newPage", Boolean.TRUE),
				map("element", element("action")),
				map("element", element("same")));
		answer("!window._sailOldPage", new WebDriverException("between pages"), Boolean.FALSE, Boolean.TRUE);
		dialog("ask", "Sure?", 2);

		boolean page = selenide.clickRowLink(CELL, 1, "Open", false, null);
		boolean declined = selenide.clickRowLink(CELL, 1, "Run", true, Boolean.FALSE);
		boolean noQuestion = selenide.clickRowLink(CELL, 1, "Run", true, null);
		boolean samePage = selenide.clickRowLink(CELL, 1, "Same", false, null);

		assertAll(() -> assertFalse(page),
					() -> assertTrue(declined),
					() -> assertFalse(noQuestion),
					() -> assertFalse(samePage),
					() -> verify(element("same")).click(),
					() -> verify(element("page")).click(),
					() -> verify(element("action"), times(2)).click(),
					() -> verify(element(Locator.sail(null, Kind.dialog, "no", null, null, null, null))).click(),
					() -> assertEquals(1, ran("window._sailOldPage = true;")));
	}

	/** A row without the link, or a row the helper cannot read, fails. */
	@Test
	void clickRowLinkFailures() {
		answer("_sail.rowLink(", map("links", List.of("Edit")), map("error", "no row 9"));

		IllegalStateException noLink = assertThrows(IllegalStateException.class, () -> selenide.clickRowLink(CELL, 1, "Open", false, null));
		IllegalStateException noRow = assertThrows(IllegalStateException.class, () -> selenide.clickRowLink(CELL, 9, "Open", false, null));

		assertAll(() -> assertEquals("Row 1 of " + GRID + " has no displayed link containing 'Open': its links are [Edit]", noLink.getMessage()),
					() -> assertEquals("Row 9 of " + GRID + ": no row 9", noRow.getMessage()));
	}

	// ------------------------------------------------------------------ uploads

	/**
	 * Gives the upload page a file input, which shows after a poll, and Upload buttons.
	 *
	 * @param first	the page's buttons at first
	 * @param then	the page's buttons from the next poll on
	 * @return the file input
	 */
	private @Nonnull WebElement uploadPage(@Nonnull List<WebElement> first, @Nonnull List<WebElement> then) {
		WebElement input = element("input");
		List<WebElement> none = List.of();
		when(driver.findElements(By.cssSelector("input[type=file]"))).thenReturn(none).thenReturn(List.of(input));
		when(driver.findElements(By.cssSelector(".ui-fileupload-upload, #crop"))).thenReturn(first).thenReturn(then);
		return input;
	}

	/** A file is chosen on the upload page, Upload pressed, and the page closing waited for. */
	@Test
	void uploadUntilThePageCloses() {
		File file = new File("photo.png");
		WebElement disabled = element("disabled");
		when(disabled.getDomAttribute("class")).thenReturn("ui-fileupload-upload ui-state-disabled");
		WebElement upload = element("upload");
		when(upload.getDomAttribute("class")).thenReturn("ui-fileupload-upload");
		WebElement hidden = element("hidden");
		when(Boolean.valueOf(hidden.isDisplayed())).thenReturn(Boolean.FALSE);
		WebElement notEnabled = element("notEnabled");
		when(Boolean.valueOf(notEnabled.isEnabled())).thenReturn(Boolean.FALSE);
		WebElement input = uploadPage(List.of(disabled), List.of(hidden, notEnabled, disabled, upload));
		answer("_sail.uploadFrame()", null, element("frame"), element("frame"), element("frame"), element("frame"), null);
		answer("(upload|bizImport)", new WebDriverException("between pages"), "not a list", List.of());

		selenide.upload(element("trigger"), file);

		assertAll(() -> verify(element("trigger")).click(),
					() -> verify(input).sendKeys(file.getAbsolutePath()),
					() -> verify(upload).click(),
					() -> verify(disabled, never()).click(),
					() -> assertTrue(trace().contains("    press Upload"), trace()));
	}

	/** An image is uploaded with the image editor's Upload button. */
	@Test
	void uploadAnImage() {
		WebElement crop = element("crop");
		when(crop.getDomAttribute("id")).thenReturn("crop");
		uploadPage(List.of(crop), List.of(crop));
		answer("_sail.uploadFrame()", element("frame"), null);

		selenide.upload(element("trigger"), new File("photo.png"));

		assertAll(() -> verify(crop).click(),
					() -> assertTrue(trace().contains("press the image editor's Upload"), trace()));
	}

	/** A page that takes the file by itself (no file input left) is not pressed. */
	@Test
	void uploadThatTakesTheFileByItself() {
		WebElement input = element("input");
		when(driver.findElements(By.cssSelector("input[type=file]"))).thenReturn(List.of(input)).thenReturn(List.of());
		answer("_sail.uploadFrame()", element("frame"), null);

		selenide.upload(element("trigger"), new File("data.csv"));

		assertAll(() -> verify(input).sendKeys(new File("data.csv").getAbsolutePath()),
					() -> assertFalse(trace().contains("press Upload"), trace()),
					() -> assertFalse(trace().contains("press the image editor's Upload"), trace()));
	}

	/**
	 * An upload page that reports a refusal is closed, giving the refusal; one that reports a success is closed too;
	 * a refusal fails an upload that may not be refused; a page without a close button fails.
	 */
	@Test
	void uploadOutcomes() {
		WebElement upload = element("upload");
		uploadPage(List.of(upload), List.of(upload));
		answer("_sail.uploadFrame()", element("frame"));
		answer("(upload|bizImport)", List.of("error", "Too big"), List.of("info", "Imported 3 rows"), List.of("error", "Too big"),
				List.of("info", "Imported"));
		answer("_sail.windowClose()", element("close"), element("close"), null);

		String refusal = selenide.uploadOrRefusal(element("trigger"), new File("big.png"));
		String success = selenide.uploadOrRefusal(element("trigger"), new File("rows.csv"));
		IllegalStateException failed = assertThrows(IllegalStateException.class, () -> selenide.upload(element("trigger"), new File("big.png")));
		IllegalStateException noClose = assertThrows(IllegalStateException.class, () -> selenide.upload(element("trigger"), new File("rows.csv")));

		assertAll(() -> assertEquals("Too big", refusal),
					() -> assertNull(success),
					() -> verify(element("close"), times(2)).click(),
					() -> assertTrue(trace().contains("the upload page refused the file: Too big - close it"), trace()),
					() -> assertTrue(trace().contains("the upload page says: Imported 3 rows - close it"), trace()),
					() -> assertEquals("The upload failed: Too big", failed.getMessage()),
					() -> assertEquals("The upload window has no close button", noClose.getMessage()));
	}

	/** The Upload button of a content widget or action is found enabled, or fails. */
	@Test
	void uploadButton() {
		answer("_sail.uploadButton(", map("element", element("upload")), map("element", element("upload"), "disabled", Boolean.TRUE),
				map("error", "no upload"));

		WebElement button = selenide.uploadButton(FIELD);
		IllegalStateException disabled = assertThrows(IllegalStateException.class, () -> selenide.uploadButton(FIELD));
		IllegalStateException missing = assertThrows(IllegalStateException.class, () -> selenide.uploadButton(FIELD));

		assertAll(() -> assertSame(element("upload"), button),
					() -> assertEquals("No enabled Upload button for " + FIELD + ": null", disabled.getMessage()),
					() -> assertEquals("No enabled Upload button for " + FIELD + ": no upload", missing.getMessage()));
	}
}
