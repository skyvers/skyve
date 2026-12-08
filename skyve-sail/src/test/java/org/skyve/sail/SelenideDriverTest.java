package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.time.Duration;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.List;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.NoSuchWindowException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;

/**
 * Tests the waits and window handling of {@link Selenide} against a driver that answers its scripts as a browser
 * does while a page is being replaced, loads slowly or never loads, which a real browser cannot be made to do on
 * demand. The browser's own behaviour is tested by {@link SelenideBrowserSailIT}.
 */
@SuppressWarnings({"java:S5960", "rawtypes"}) // test-only assertions; the renderer-neutral base is used as it is
class SelenideDriverTest {
	private static final String BACK_URL = "http://localhost/b";
	private static final String ANOTHER_DOCUMENT = "return (document.readyState === 'complete') &&";
	private static final String NOT_BLANK = "return (location.href !== 'about:blank')";

	private Selenide selenide;
	private WebDriver driver;
	private WebDriver.Navigation navigation;
	private WebDriver.TargetLocator locator;
	/** What the history's length script gives. */
	private Object history = Long.valueOf(2);
	/** What each document ready script gives, in order, the last one for good: a result, or an exception to throw. */
	private final Deque<Object> readyStates = new ArrayDeque<>();
	/** What each "is it another document" script gives, in order, the last one for good. */
	private final Deque<Object> anotherDocuments = new ArrayDeque<>();
	/** What each "has the new window left the blank page" script gives, in order, the last one for good. */
	private final Deque<Object> notBlanks = new ArrayDeque<>();
	private final List<Set<String>> windows = new ArrayList<>();
	private int windowsAsked;
	private Object lastReady = "complete";
	private Object lastAnother = Boolean.TRUE;
	private Object lastNotBlank = Boolean.TRUE;

	@BeforeEach
	void setUp() {
		selenide = mock(Selenide.class, CALLS_REAL_METHODS);
		driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
		navigation = mock(WebDriver.Navigation.class);
		locator = mock(WebDriver.TargetLocator.class, RETURNS_DEEP_STUBS);
		when(driver.navigate()).thenReturn(navigation);
		when(driver.switchTo()).thenReturn(locator);
		when(driver.getCurrentUrl()).thenReturn(BACK_URL);
		when(driver.getTitle()).thenReturn("B");
		when(driver.getWindowHandle()).thenReturn("w1");
		when(driver.getWindowHandles()).thenAnswer(i -> windows.get(Math.min(windowsAsked++, windows.size() - 1)));
		when(((JavascriptExecutor) driver).executeScript(anyString(), any())).thenAnswer(i -> script(i.getArgument(0)));
		selenide.driver = driver;
		// one second is the longest a wait lasts here
		selenide.recordStart(new BrowserConfiguration(),
								SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().timeoutSeconds(1).layer())));
	}

	@AfterEach
	@SuppressWarnings("static-method")
	void releaseTheLock() {
		SailServerLock.releaseAll();
	}

	private Object script(String script) {
		if ("return history.length;".equals(script)) {
			return history;
		}
		if ("return document.readyState".equals(script)) {
			return next(readyStates, lastReady);
		}
		if (script.startsWith(ANOTHER_DOCUMENT)) {
			return next(anotherDocuments, lastAnother);
		}
		if (script.startsWith(NOT_BLANK)) {
			return next(notBlanks, lastNotBlank);
		}
		return null;
	}

	private static Object next(Deque<Object> results, Object last) {
		Object result = results.isEmpty() ? last : results.poll();
		if (result instanceof RuntimeException e) {
			throw e;
		}
		return result;
	}

	/** A wait for the document to load goes on through the moment when the page is being replaced and answers nothing. */
	@Test
	void waitingForThePageToSettleGoesOnThroughAPageBeingReplaced() {
		readyStates.add(new WebDriverException("between pages"));
		readyStates.add("loading");
		selenide.waitForPageToSettle();
		verify((JavascriptExecutor) driver, times(3)).executeScript("return document.readyState");
	}

	/** Going back waits for the earlier page, through the moment between pages, then for it to settle. */
	@Test
	void goingBackWaitsForTheEarlierPage() {
		anotherDocuments.add(new WebDriverException("between pages"));
		anotherDocuments.add(Boolean.FALSE);
		selenide.back();
		verify(navigation).back();
		verify((JavascriptExecutor) driver, times(3)).executeScript(org.mockito.ArgumentMatchers.startsWith(ANOTHER_DOCUMENT), any());
	}

	/** Going back carries on when the browser does not say how long the history is. */
	@Test
	void goingBackCarriesOnWhenTheHistoryLengthIsNotKnown() {
		history = null;
		selenide.back();
		verify(navigation).back();
	}

	/** Going back fails when the window has no earlier page, or the browser stays where it is. */
	@Test
	void goingBackFailsWithNoEarlierPageOrWhenTheBrowserStays() {
		history = Long.valueOf(1);
		IllegalStateException none = assertThrows(IllegalStateException.class, () -> selenide.back());
		history = Long.valueOf(2);
		lastAnother = Boolean.FALSE;
		IllegalStateException stays = assertThrows(IllegalStateException.class, () -> selenide.back());
		String staysMessage = stays.getMessage();
		assertAll(() -> assertEquals("There is no earlier page in this window's history to go back to", none.getMessage()),
					() -> assertTrue(staysMessage.startsWith("The browser did not go back from " + BACK_URL + " in 1 s"), staysMessage));
	}

	/** A reload waits for the reloaded document, which is not there at first. */
	@Test
	void reloadingWaitsForTheReloadedDocument() {
		anotherDocuments.add(Boolean.FALSE);
		selenide.reload();
		verify(navigation).refresh();
		verify((JavascriptExecutor) driver, times(2)).executeScript(org.mockito.ArgumentMatchers.startsWith(ANOTHER_DOCUMENT), any());
	}

	/** A gesture that opens a window is waited for, then the window's page, which is blank at first. */
	@Test
	void aNewWindowIsEnteredOnceItHasLeftTheBlankPage() {
		windows.add(Set.of("w1"));
		windows.add(Set.of("w1", "w2"));
		notBlanks.add(new WebDriverException("between pages"));
		notBlanks.add(Boolean.FALSE);
		boolean[] made = {false};
		String opener = selenide.openNewWindow(() -> made[0] = true, "the link");
		assertAll(() -> assertEquals("w1", opener),
					() -> assertTrue(made[0], "the gesture was made"),
					() -> verify(locator).window("w2"));
	}

	/** A gesture that opens no window, or loads its page in the same window, fails. */
	@Test
	void aGestureThatOpensNoNewWindowFails() {
		windows.add(Set.of("w1"));
		lastAnother = Boolean.FALSE;
		IllegalStateException none = assertThrows(IllegalStateException.class, () -> selenide.openNewWindow(() -> { /* nothing happens */ }, "the link"));
		windowsAsked = 0;
		lastAnother = Boolean.TRUE;
		IllegalStateException same = assertThrows(IllegalStateException.class, () -> selenide.openNewWindow(() -> { /* its own page */ }, "the link"));
		assertAll(() -> assertEquals("the link opened no new window in 1 s", none.getMessage()),
					() -> assertEquals("the link opened its page in this window, not a new one: " + BACK_URL, same.getMessage()));
	}

	/** A new window that never leaves the blank page is closed, with the failure of closing it kept, and the opener returned to. */
	@Test
	void aNewWindowThatStaysBlankIsClosedAndTheOpenerReturnedTo() {
		windows.add(Set.of("w1"));
		windows.add(Set.of("w1", "w2"));
		lastNotBlank = Boolean.FALSE;
		doThrow(new WebDriverException("could not close")).when(driver).close();
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenide.openNewWindow(() -> { /* opens it */ }, "the link"));
		assertAll(() -> assertEquals("The new window that the link opened loaded no page in 1 s", e.getMessage()),
					() -> assertEquals(1, e.getSuppressed().length),
					() -> assertEquals("could not close", e.getSuppressed()[0].getMessage().lines().findFirst().orElse("")),
					() -> verify(locator).window("w1"));
	}

	/** A window that closed itself is not closed again, and the opener is returned to and waited for. */
	@Test
	void aWindowThatHadClosedAlreadyIsNotClosedAgain() {
		doThrow(new NoSuchWindowException("gone")).when(driver).close();
		selenide.closeWindowAndReturnTo("w1");
		verify(locator).window("w1");
	}

	/** The error page is recognised by its path, wherever the parameters and the fragment are, and a window with no page is not on it. */
	@Test
	void theServerErrorPageIsRecognisedByItsPath() {
		when(driver.getCurrentUrl()).thenReturn("http://localhost/skyve/pages/error.jsp?errorReference=r1");
		String shown = selenide.serverErrorPage();
		when(driver.getCurrentUrl()).thenThrow(new WebDriverException("no window"));
		assertAll(() -> assertEquals("http://localhost/skyve/pages/error.jsp?errorReference=r1", shown),
					() -> assertNull(selenide.serverErrorPage(), "no window"),
					() -> assertTrue(Selenide.isServerErrorPage("http://localhost/skyve/pages/error.jsp#frag?x=1")),
					() -> assertTrue(Selenide.isServerErrorPage("http://localhost/skyve/pages/error.jsp?x=1#frag")),
					() -> assertFalse(Selenide.isServerErrorPage("http://localhost/skyve/?next=/pages/error.jsp")),
					() -> assertFalse(Selenide.isServerErrorPage(null)));
	}

	/** The focus probe is what the page's script answers, or nothing when the answer is not a probe or the script fails. */
	@Test
	void theFocusProbeIsWhatThePageAnswersOrNothing() {
		JavascriptExecutor javascript = (JavascriptExecutor) driver;
		when(javascript.executeScript(org.mockito.ArgumentMatchers.contains("__sailBlurs"), any()))
				.thenReturn(List.of("page-1", Long.valueOf(3), Boolean.TRUE, Boolean.FALSE))
				.thenReturn("not a probe")
				.thenReturn(List.of("page-2"))
				.thenReturn(List.of("page-3", "many", Boolean.TRUE, Boolean.TRUE))
				.thenThrow(new WebDriverException("page being replaced"));
		Selenide.FocusProbe probe = selenide.focusProbe();
		assertAll(() -> assertEquals(new Selenide.FocusProbe("page-1", 3L, true, false), probe),
					() -> assertNull(selenide.focusProbe(), "an answer that is not a probe"),
					() -> assertNull(selenide.focusProbe(), "an answer that is too short"),
					() -> assertNull(selenide.focusProbe(), "an answer whose blur count is not a number"),
					() -> assertNull(selenide.focusProbe(), "a script that fails"));
	}

	/** The same browser carries on when its settings have not changed, and a change starts a new one. */
	@Test
	@SuppressWarnings("static-method")
	void aChangeOfBrowserSettingsStartsANewBrowserAndNoChangeKeepsTheBrowser() {
		List<String> events = new ArrayList<>();
		PrimeFacesSelenide started = new PrimeFacesSelenide() {
			@Override
			public void startBrowser(BrowserConfiguration config, SailSettings resolved) {
				recordStart(config, resolved);
				events.add("start");
			}

			@Override
			public void stopBrowser() {
				events.add("stop");
			}
		};
		started.driver = mock(WebDriver.class, RETURNS_DEEP_STUBS);
		String base = "http://localhost:1/skyve/";
		BrowserConfiguration configuration = new BrowserConfiguration();
		SailSettings headless = SailSettings.resolve(SailSettings.Environment.none(),
														List.of(SailSettings.code().baseUrl(base).headless(true).timeoutSeconds(20).layer()));
		SailSettings headed = SailSettings.resolve(SailSettings.Environment.none(),
													List.of(SailSettings.code().baseUrl(base).headless(false).timeoutSeconds(20).layer()));
		started.startBrowser(configuration, headless);
		started.useSettings(headless, configuration);
		started.useSettings(headless, new BrowserConfiguration().pageLoadTimeout(Duration.ofSeconds(9)));
		List<String> keeping = List.copyOf(events);
		started.useSettings(headed, configuration);
		assertAll(() -> assertEquals(List.of("start"), keeping, "the same browser carried on"),
					() -> assertEquals(List.of("start", "stop", "start"), events, "the changed settings started another"),
					() -> verify(started.driver.manage().timeouts(), times(1)).pageLoadTimeout(headless.timeout()));
	}

	/** A browser that never started stops quietly, and one that did is quit even by a thread that was interrupted, which keeps its interrupt. */
	@Test
	void aBrowserThatNeverStartedStopsQuietlyAndAnInterruptedThreadStillQuitsOneThatDid() {
		new PrimeFacesSelenide().stopBrowser();
		Thread.currentThread().interrupt();
		try {
			selenide.stopBrowser();
			assertTrue(Thread.currentThread().isInterrupted(), "the interrupt is put back");
		}
		finally {
			Thread.interrupted(); // clears it, for the tests that follow
		}
		verify(driver).quit();
	}

	/** The features that the configuration's arguments turn off join the built-in ones, once each, in the one argument Chrome honours. */
	@Test
	@SuppressWarnings("static-method")
	void theFeaturesTheConfigurationDisablesJoinTheBuiltInOnesOnce() {
		String builtIn = CrossBrowserSelenium.DISABLED_FEATURES.get(0);
		BrowserConfiguration configuration = new BrowserConfiguration().arguments("--disable-features=Foo, Bar,," + builtIn, "--other");
		List<?> chrome = (List<?>) ((java.util.Map<?, ?>) CrossBrowserSelenium.chromeOptions(configuration, true).asMap()
																				.get(org.openqa.selenium.chrome.ChromeOptions.CAPABILITY)).get("args");
		List<?> edge = (List<?>) ((java.util.Map<?, ?>) CrossBrowserSelenium.edgeOptions(configuration, true).asMap()
																				.get(org.openqa.selenium.edge.EdgeOptions.CAPABILITY)).get("args");
		for (List<?> arguments : List.of(chrome, edge)) {
			List<String> disabled = arguments.stream().map(String::valueOf).filter(a -> a.startsWith("--disable-features=")).toList();
			assertAll(() -> assertEquals(1, disabled.size(), arguments.toString()),
						() -> assertTrue(disabled.get(0).contains("Foo,Bar"), disabled.toString()),
						() -> assertEquals(1, disabled.get(0).split(builtIn, -1).length - 1, "once: " + disabled),
						() -> assertTrue(arguments.contains("--other"), arguments.toString()),
						() -> assertTrue(arguments.contains("--disable-component-update"), arguments.toString()));
		}
	}
}
