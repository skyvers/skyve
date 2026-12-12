package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;
import static org.skyve.sail.FakePage.assertMessage;
import static org.skyve.sail.FakePage.inTurn;
import static org.skyve.sail.FakePage.shown;

import java.io.File;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.Answers;
import org.mockito.invocation.InvocationOnMock;
import org.openqa.selenium.By;
import org.openqa.selenium.Dimension;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.NoSuchElementException;
import org.openqa.selenium.StaleElementReferenceException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Interactive;
import org.skyve.sail.PrimeFacesSelenide.VueFilterInput;
import org.skyve.sail.commands.impl.PrimeFacesButtonCommand;
import org.skyve.sail.commands.impl.PrimeFacesCheckboxCommand;
import org.skyve.sail.commands.impl.PrimeFacesDataGridButtonCommand;
import org.skyve.sail.commands.impl.PrimeFacesDataGridSelectCommand;
import org.skyve.sail.commands.impl.PrimeFacesListGridButtonCommand;
import org.skyve.sail.commands.impl.PrimeFacesListGridSelectCommand;
import org.skyve.sail.commands.impl.PrimeFacesLookupDescriptionByRowCommand;
import org.skyve.sail.commands.impl.PrimeFacesLookupDescriptionBySearchCommand;
import org.skyve.sail.commands.impl.PrimeFacesRadioCommand;
import org.skyve.sail.commands.impl.PrimeFacesSelectOneCommand;
import org.skyve.sail.commands.impl.PrimeFacesTabCommand;
import org.skyve.sail.commands.impl.PrimeFacesTextCommand;

import com.codeborne.selenide.Configuration;
import com.codeborne.selenide.WebDriverRunner;

/**
 * Tests the PrimeFaces Selenide driver's handling of what the PrimeFaces SAIL suites seldom or never meet: widgets that
 * are not on the page, questions with no answer, clicks a user could not make, pages being replaced mid-script, and
 * the failures of its gestures. The page is a mocked browser; what the scripts do in a real one is the PrimeFaces SAIL
 * suites' to test.
 */
class PrimeFacesSelenideTest {
	/** Selenide's timeout before the test, restored after it. */
	private long timeout;
	/** Selenide's screenshots setting before the test, restored after it. */
	private boolean screenshots;
	/** Selenide's page source setting before the test, restored after it. */
	private boolean savePageSource;

	/**
	 * Shortens Selenide's waits and stops it writing reports of failures (some tests fail Selenide's checks on purpose).
	 */
	@BeforeEach
	void configureSelenide() {
		timeout = Configuration.timeout;
		screenshots = Configuration.screenshots;
		savePageSource = Configuration.savePageSource;
		Configuration.timeout = 100;
		Configuration.screenshots = false;
		Configuration.savePageSource = false;
	}

	/**
	 * Restores Selenide's settings, and lets go of the mocked browser.
	 */
	@AfterEach
	void restoreSelenide() {
		com.codeborne.selenide.Selenide.closeWebDriver();
		Configuration.timeout = timeout;
		Configuration.screenshots = screenshots;
		Configuration.savePageSource = savePageSource;
	}

	/**
	 * A page in a mocked browser, which is Selenide's browser: its elements are found by their locators (any other is
	 * not on the page); each script is answered by the latest answer whose fragment it contains (a script with none fails
	 * the test); the page is idle, nothing covers an element, and a new page has loaded.
	 */
	private static final class Page {
		/** The page's elements by their locators. */
		private final Map<By, WebElement> elements = new HashMap<>();
		/** The locators of elements that a first look for does not find (they are still rendering). */
		private final List<By> late = new ArrayList<>();
		/** The page's answers to the scripts. */
		private final FakePage scripts = new FakePage();
		/** The browser. */
		final WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class, Interactive.class)
																		.defaultAnswer(this::answer));
		/** Switches the browser into and out of frames (the upload page's). */
		final WebDriver.TargetLocator frames = mock(WebDriver.TargetLocator.class);
		/** The driver under test. */
		final PrimeFacesSelenide selenide = new PrimeFacesSelenide();

		/** Makes the page Selenide's browser; a wait that succeeds has the time a starved agent needs (see {@link #timesOutAfter}). */
		Page() {
			selenide.driver = driver;
			timesOutAfter(30);
			WebDriverRunner.setWebDriver(driver);
			// the page's plumbing, and a page that asks no question, answer nothing (these come first, so the page's other answers below override them)
			script("window.sailHooked = true;", (Object) null);
			script("jakarta.faces.ViewState", (Object) null);
			script("window.sailPage = true;", (Object) null);
			script("var centre = function(e)", (Object) null);
			script("window.sailListFetchObserver = new PerformanceObserver", (Object) null);
			script("return navigator.platform || '';", (Object) null);
			script("return !! (d && d.getClientRects().length > 0);", Boolean.FALSE);
			script("var b = document.getElementById('confirmOK'); return !! b", Boolean.FALSE);
			script("var m = document.getElementById('skyveQuestionMessage')", (Object) null);
			script("if (document.readyState !== 'complete') return false;", Boolean.TRUE);
			script("if ((r.width === 0) && (r.height === 0)) return true;", Boolean.TRUE);
			script("return (! window.sailPage) && document.readyState === 'complete';", Boolean.TRUE);
		}

		/** Sets how long the driver's waits take before they time out, for a test that expects one to. */
		Page timesOutAfter(int seconds) {
			selenide.settings = SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().timeoutSeconds(seconds).layer()));
			return this;
		}

		/** Makes the scripts that nothing answers answer null: a page with nothing on it. */
		Page ignoreOthers() {
			scripts.ignoreOthers();
			return this;
		}

		/** Makes the page Selenide's browser again (each page made since took its place), for its driver. */
		PrimeFacesSelenide use() {
			WebDriverRunner.setWebDriver(driver);
			return selenide;
		}

		/** Answers a script containing the fragment with the result. */
		Page script(String fragment, Object result) {
			return script(fragment, arguments -> result);
		}

		/** Answers a script containing the fragment with what the function makes of its arguments. */
		Page script(String fragment, Function<Object[], Object> result) {
			scripts.script(fragment, result);
			return this;
		}

		/** Puts a shown and enabled element on the page, with the id. */
		WebElement element(String id) {
			return element(By.id(id));
		}

		/** Puts a shown and enabled element on the page, with the locator. */
		WebElement element(By by) {
			WebElement result = shown();
			elements.put(by, result);
			return result;
		}

		/** Puts a shown and enabled element on the page that a first look for (by a wait) does not find. */
		WebElement late(By by) {
			late.add(by);
			return element(by);
		}

		/** Counts the scripts the page has run that contain the fragment. */
		long ran(String fragment) {
			return scripts.ran(fragment);
		}

		/** Answers the browser's calls: scripts by their fragments, elements by their locators. */
		private Object answer(InvocationOnMock invocation) throws Throwable {
			String name = invocation.getMethod().getName();
			Object[] arguments = invocation.getArguments();
			if ("executeScript".equals(name)) {
				return scripts.run(arguments);
			}
			if ("findElement".equals(name)) {
				WebElement result = elements.get(arguments[0]);
				if (result == null) {
					throw new NoSuchElementException(String.valueOf(arguments[0]));
				}
				return result;
			}
			if ("switchTo".equals(name)) {
				return frames;
			}
			if ("findElements".equals(name)) {
				if (late.remove(arguments[0])) {
					return List.of();
				}
				WebElement result = elements.get(arguments[0]);
				return (result == null) ? List.of() : List.of(result);
			}
			return Answers.RETURNS_DEFAULTS.answer(invocation);
		}
	}

	/**
	 * A button command presses its button, and gives a positive answer when it asks for confirmation; without one it
	 * gives no answer.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aButtonCommandPressesItsButton() {
		PrimeFacesSelenide selenide = mock(PrimeFacesSelenide.class);
		when(Boolean.valueOf(selenide.button(any(PrimeFacesButtonCommand.class)))).thenCallRealMethod();
		when(Boolean.valueOf(selenide.button("s1", true, Boolean.TRUE))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.button("s2", false, null))).thenReturn(Boolean.FALSE);

		boolean confirmed = selenide.button(new PrimeFacesButtonCommand("s1", true, true));
		boolean unasked = selenide.button(new PrimeFacesButtonCommand("s2", false, false));

		assertAll(() -> assertTrue(confirmed),
					() -> assertFalse(unasked),
					() -> verify(selenide).button("s1", true, Boolean.TRUE),
					() -> verify(selenide).button("s2", false, null));
	}

	/**
	 * A gesture on a widget that is not on the page does nothing, and says so: a user cannot use it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void gesturesOnWidgetsNotOnThePageDoNothing() {
		Page page = new Page().ignoreOthers();
		PrimeFacesSelenide s = page.selenide;
		assertAll(() -> assertFalse(s.button("b", true, null)),
					() -> assertFalse(s.redirectButton("b", true)),
					() -> assertFalse(s.checkbox(new PrimeFacesCheckboxCommand("c", Boolean.TRUE))),
					() -> assertFalse(s.dataGridButton(new PrimeFacesDataGridButtonCommand("g", "g:0:b", true))),
					() -> assertFalse(s.listGridButton(new PrimeFacesListGridButtonCommand("g", "g:0:b", true))),
					() -> assertFalse(s.dataGridSelect(new PrimeFacesDataGridSelectCommand("g", 0))),
					() -> assertFalse(s.listGridSelect(new PrimeFacesListGridSelectCommand("g", 0))),
					() -> assertFalse(s.zoomRowBySelection("g", 0)),
					() -> assertFalse(s.vueListGridNew("g")),
					() -> assertFalse(s.vueListGridZoom("g", 0)),
					() -> assertFalse(s.lookupDescriptionByRow(new PrimeFacesLookupDescriptionByRowCommand("l", 0))),
					() -> assertFalse(s.lookupDescriptionBySearch(new PrimeFacesLookupDescriptionBySearchCommand("l", "a"))),
					() -> assertFalse(s.lookupDescriptionContaining("l", null, "a")),
					() -> assertFalse(s.radio(new PrimeFacesRadioCommand("r", 0))),
					() -> assertFalse(s.tab(new PrimeFacesTabCommand("t"))),
					() -> assertFalse(s.text(new PrimeFacesTextCommand("t", "a", false))),
					() -> assertFalse(s.typeOver("t", "a")),
					() -> assertFalse(s.spinner("s", "1")),
					() -> assertFalse(s.selectOne(new PrimeFacesSelectOneCommand("o", 0))),
					() -> assertFalse(s.slider("s", "1")),
					() -> assertFalse(s.textEditor("e", "a")),
					() -> assertFalse(s.colourPicker("c", "#000000")),
					() -> assertNull(s.pickList("p", List.of("Alpha"))),
					() -> assertFalse(s.upload("u", new File("upload.txt"))),
					() -> assertNull(s.uploadTrigger("u")),
					() -> assertNull(s.followLinkContainingIntoNewWindow("Home", false)),
					() -> assertNull(s.elementById("x")),
					() -> verify((Interactive) page.driver, never()).perform(any()));
	}

	/**
	 * A question the button raises is answered with its buttons: one that aborts the gesture declines it; a question
	 * without buttons fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aButtonsQuestionIsAnsweredWithItsButtons() {
		Page declining = new Page();
		WebElement button = declining.element("b");
		WebElement no = shown();
		declining.script("return !! (d && d.getClientRects().length > 0);", Boolean.TRUE)
					.script("skyveQuestionMessage", "Sure?")
					.script("var chosen = arguments[0]", Arrays.asList(no, Boolean.TRUE));

		boolean pressed = declining.selenide.button("b", true, Boolean.FALSE);

		Page unanswerable = new Page();
		unanswerable.element("b");
		unanswerable.script("return !! (d && d.getClientRects().length > 0);", Boolean.TRUE)
					.script("skyveQuestionMessage", "Sure?")
					.script("var buttons = Array.from(d.querySelectorAll('.ui-dialog-buttonpane button'));", (Object) null);

		assertAll(() -> assertTrue(pressed),
					() -> assertTrue(declining.selenide.wasDeclined()),
					() -> verify(button).click(),
					() -> verify(no).click(),
					() -> assertMessage("The question \"Sure?\" has no button to answer it with", () -> unanswerable.selenide.button("b", true, null)));
	}

	/**
	 * Declining a button that asks nothing fails: the step expected a question.
	 */
	@Test
	@SuppressWarnings("static-method")
	void decliningAButtonThatAsksNothingFails() {
		Page page = new Page();
		page.element("b");
		assertMessage("Expected a confirmation or question to decline, but none was shown", () -> page.selenide.button("b", true, Boolean.FALSE));
	}

	/**
	 * A button whose page is being replaced shows no confirmation, and its new page is waited for; a confirmed button
	 * whose page unloads has sent its request.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aButtonWhosePageIsReplacedLeadsToTheNewPage() {
		Page replaced = new Page();
		replaced.element("b");
		replaced.script("var b = document.getElementById('confirmOK'); return !! b", inTurn(new WebDriverException("the page is being replaced")))
				.script("jakarta.faces.ViewState", inTurn("before", "after"));

		boolean pressed = replaced.selenide.button("b", false, null);

		Page unloading = new Page();
		unloading.element("b");
		WebElement ok = unloading.element("confirmOK");
		unloading.script("var b = document.getElementById('confirmOK'); return !! b", Boolean.TRUE)
					.script("(window.sailUnloading === true);", inTurn(new WebDriverException("the page is unloading")))
					.script("jakarta.faces.ViewState", inTurn("before", "after"));

		boolean confirmed = unloading.selenide.redirectButton("b", true);

		assertAll(() -> assertTrue(pressed),
					() -> assertFalse(replaced.selenide.wasDeclined()),
					() -> assertTrue(confirmed),
					() -> verify(ok).click());
	}

	/**
	 * A check box is clicked until it shows the value, or no value; one that never does fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCheckBoxIsClickedUntilItShowsTheValue() {
		Page cleared = new Page();
		WebElement box = cleared.element("c");
		cleared.element("c_input");
		cleared.script("getCheckboxValue", inTurn(Boolean.TRUE, Boolean.FALSE, null));

		boolean clicked = cleared.selenide.checkbox(new PrimeFacesCheckboxCommand("c", null));

		Page stuck = new Page();
		stuck.element("c");
		stuck.element("c_input");
		stuck.script("getCheckboxValue", Boolean.FALSE);

		assertAll(() -> assertTrue(clicked),
					() -> verify(box, times(2)).click(),
					() -> assertMessage("Could not set checkbox to true", () -> stuck.selenide.checkbox(new PrimeFacesCheckboxCommand("c", Boolean.TRUE))),
					() -> assertMessage("Could not set checkbox to null or unknown value", () -> stuck.selenide.checkbox(new PrimeFacesCheckboxCommand("c", null))));
	}

	/**
	 * Success is no error message; a failure is an error message, containing the text when one is given; each says what
	 * the page shows when it does not hold, with any script errors.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theMessagesSayWhetherAGestureSucceeded() {
		Page failed = new Page();
		failed.script("var out = [];", List.of("Name is required"))
				.script("window.sailScriptErrors.join", "x is not a function");
		Page succeeded = new Page().ignoreOthers();

		AssertionError notSuccessful = assertThrows(AssertionError.class, failed.selenide::assertSuccess);
		AssertionError successful = assertThrows(AssertionError.class, () -> failed.selenide.assertFailure("Code"));
		AssertionError noFailure = assertThrows(AssertionError.class, succeeded.selenide::assertFailure);

		assertAll(() -> assertEquals("Not successful: Name is required (page script errors: x is not a function)", notSuccessful.getMessage()),
					() -> assertEquals("Successful: Name is required (page script errors: x is not a function)", successful.getMessage()),
					() -> assertEquals("Successful: no messages", noFailure.getMessage()),
					() -> assertDoesNotThrow(() -> failed.selenide.assertFailure()),
					() -> assertDoesNotThrow(() -> failed.selenide.assertFailure("required")),
					() -> assertDoesNotThrow(succeeded.selenide::assertSuccess));
	}

	/**
	 * A confirmation is confirmed with its OK button.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aConfirmationIsConfirmedWithItsOkButton() {
		Page page = new Page();
		WebElement ok = page.element("confirmOK");
		assertAll(() -> assertTrue(page.selenide.confirm()),
					() -> verify(ok).click());
	}

	/**
	 * A click a user could not make fails, saying what was in the way (the first line of the browser's reason) and where
	 * the element is; or, for an element that is gone, what it was.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aClickAUserCouldNotMakeFails() {
		Page covered = new Page().timesOutAfter(1); // the wait for the button to be uncovered is expected to time out
		WebElement button = covered.element("b");
		doThrow(new WebDriverException("Other element would receive the click\nmore detail")).when(button).click();
		covered.script("the fixed action bar is", "<button id=b> at [0,0 10x10]");

		WebElement gone = shown();
		doThrow(new WebDriverException("gone")).when(gone).click();
		Page stale = new Page().timesOutAfter(1); // the waits are expected to time out
		stale.script("centre(arguments[0]);", inTurn(new WebDriverException("not scrollable")))
				.script("if ((r.width === 0) && (r.height === 0)) return true;", inTurn(new StaleElementReferenceException("re-rendered")))
				.script("the fixed action bar is", inTurn(new WebDriverException("gone")));

		assertAll(() -> assertMessage("A user could not click <button id=b> at [0,0 10x10]: Other element would receive the click",
										() -> covered.selenide.click(com.codeborne.selenide.Selenide.$(button))),
					() -> assertMessage("A user could not click " + gone + ": ",
										() -> stale.selenide.click(com.codeborne.selenide.Selenide.$(gone))));
	}

	/**
	 * Between pages the page has no view state, no new errors and no marker: the waits carry on until the new page has
	 * loaded, or a response with errors has arrived.
	 */
	@Test
	@SuppressWarnings("static-method")
	void betweenPagesTheWaitsCarryOn() {
		Page page = new Page();
		page.script("jakarta.faces.ViewState", inTurn(new WebDriverException("between pages")));
		Page loading = new Page();
		loading.script("return (! window.sailPage) && document.readyState === 'complete';", inTurn(new WebDriverException("between pages"), Boolean.TRUE));
		Page erring = new Page();
		erring.script("jakarta.faces.ViewState", "same")
				.script("if (window.sailUnloading) return false;", inTurn(new WebDriverException("between pages"), Boolean.TRUE))
				.script("return (window.sailAjaxMark === undefined)", Boolean.TRUE);

		assertAll(() -> assertNull(page.selenide.getViewState()),
					() -> assertDoesNotThrow(loading.selenide::waitForNewPage),
					() -> assertEquals(2, loading.ran("return (! window.sailPage)")),
					() -> assertDoesNotThrow(() -> erring.selenide.waitForFullPageResponse("same")),
					() -> assertEquals(2, erring.ran("if (window.sailUnloading) return false;")));
	}

	/**
	 * A script step that navigates waits for the new page, through the moment between pages.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aScriptThatNavigatesWaitsForTheNewPage() {
		Page page = new Page();
		page.script("return !! window.sailUnloading;", Boolean.TRUE)
			.script("return (window.sailUnloading === undefined) && document.readyState", inTurn(new WebDriverException("between pages"), Boolean.TRUE));
		AtomicInteger ran = new AtomicInteger();

		page.selenide.runScript(ran::incrementAndGet);

		assertAll(() -> assertEquals(1, ran.get()),
					() -> assertEquals(2, page.ran("return (window.sailUnloading === undefined)")));
	}

	/**
	 * A grid's row is selected with a click on its first cell, or opened by selecting it; a grid without the row fails.
	 * A Vue list grid's row already selected (restored by the grid) is clicked twice; one that does not show as selected
	 * after the click fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aGridsRowIsSelectedWithAClick() {
		Page page = new Page();
		page.element("g");
		WebElement cell = shown();
		page.script("var r = rows[arguments[1]]; return r ? r.querySelector('td') : null;", arguments -> Integer.valueOf(0).equals(arguments[1]) ? cell : null)
			.script("return r.classList.contains('p-highlight')", arguments -> Integer.valueOf(0).equals(arguments[1]) ? Boolean.TRUE : null);

		boolean zoomed = page.selenide.zoomRowBySelection("g", 0);
		boolean selected = page.selenide.vueListGridSelect("g", 0);

		Page unselected = new Page();
		unselected.element("g");
		unselected.script("var r = rows[arguments[1]]; return r ? r.querySelector('td') : null;", shown())
					.script("return r.classList.contains('p-highlight')", Boolean.FALSE);

		assertAll(() -> assertTrue(zoomed),
					() -> assertTrue(selected),
					() -> verify(cell, times(3)).click(),
					() -> assertEquals(1, page.ran("return (! window.sailPage)")),
					() -> assertMessage("Grid g has no row 3", () -> page.selenide.dataGridSelect(new PrimeFacesDataGridSelectCommand("g", 3))),
					() -> assertMessage("Grid g has no row 5", () -> page.selenide.vueListGridSelect("g", 5)),
					() -> assertMessage("Row 0 of grid g does not show as selected after clicking it", () -> unselected.selenide.vueListGridSelect("g", 0)));
	}

	/**
	 * A pick list member is moved with the move buttons, one click a position; a member at the position already is left;
	 * a pick list not on the page, one that refuses the move, or one that does not show the member at the position
	 * afterwards fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aPickListMemberIsMovedWithTheMoveButtons() {
		String plan = "if ((! up) || (! down)) return {error:";
		WebElement up = shown();
		Page page = new Page();
		page.script(plan, Map.of("from", Integer.valueOf(2), "label", "Gamma", "item", shown(), "up", up, "down", shown()))
			.script("w.jq.find(':animated').length === 0", Boolean.TRUE)
			.script("return w.targetList.children('li.ui-picklist-item').toArray().map", List.of("Alpha", "Beta", "Gamma"));
		Page refusing = new Page();
		refusing.script(plan, Map.of("error", "it has no member 9 (it has 3 members)"));

		page.selenide.pickListMove("p", 2, null, 2);

		assertAll(() -> verify(up, never()).click(),
					() -> assertMessage("Moved 'Gamma' of pick list p to position 0, but its members are [Alpha, Beta, Gamma]", () -> page.selenide.pickListMove("p", 2, null, 0)),
					() -> verify(up, times(2)).click(),
					() -> assertMessage("Cannot move a member of pick list p: it is not on the page", () -> new Page().ignoreOthers().selenide.pickListMove("p", 0, null, 1)),
					() -> assertMessage("Cannot move a member of pick list p: it has no member 9 (it has 3 members)", () -> refusing.selenide.pickListMove("p", 9, null, 1)));
	}

	/**
	 * An ordered grid's row is dragged to its position; a row at the position already is left; a grid not on the page,
	 * one that refuses the move, or one that does not show the row there afterwards fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anOrderedGridsRowIsDragged() {
		String plan = "it is not an ordered grid, so its rows cannot be dragged";
		WebElement target = shown();
		when(target.getSize()).thenReturn(new Dimension(200, 40));
		Page page = new Page();
		page.script(plan, Map.of("handle", shown(), "target", target, "signature", "Alpha"))
			.script("var r = rows[arguments[1]]; return r ? signature(r) : null;", "Beta");
		Page refusing = new Page();
		refusing.script(plan, Map.of("error", "it has no row 7 (it has 2 rows)"));

		page.selenide.dataGridMove("g", 1, 1);

		assertAll(() -> verify((Interactive) page.driver, never()).perform(any()),
					() -> assertMessage("Dragged row 1 of g to position 0, but the grid does not show it there", () -> page.selenide.dataGridMove("g", 1, 0)),
					() -> verify((Interactive) page.driver).perform(any()),
					() -> assertMessage("Cannot move row 1 of g: the grid is not on the page", () -> new Page().ignoreOthers().selenide.dataGridMove("g", 1, 0)),
					() -> assertMessage("Cannot move row 7 of g: it has no row 7 (it has 2 rows)", () -> refusing.selenide.dataGridMove("g", 7, 0)));
	}

	/**
	 * A Vue list grid is refreshed by telling it it was rendered again, and its fetch waited for (or not, when it has
	 * fetched already); a data table is refreshed by filtering it again.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aGridIsRefreshed() {
		String vue = "return !! (e && e.querySelector('.skyve-vue-list-grid'));";
		String spinner = "(e && e.querySelector('.skyve-vue-list-grid-spinner-active'))";
		Page fetching = new Page().ignoreOthers().timesOutAfter(1); // the wait for the spinner to go is expected to time out
		fetching.script(vue, Boolean.TRUE).script(spinner, Boolean.TRUE);
		Page fetched = new Page().ignoreOthers().timesOutAfter(1); // the wait for the spinner to show is expected to time out
		fetched.script(vue, Boolean.TRUE);
		Page table = new Page().ignoreOthers();

		fetching.selenide.refreshGrid("g");
		fetched.selenide.refreshGrid("g");
		table.selenide.refreshGrid("g");

		assertAll(() -> assertEquals(1, fetching.ran("app.skyveConfig.renderedAt = Date.now();")),
					() -> assertEquals(1, fetched.ran("app.skyveConfig.renderedAt = Date.now();")),
					() -> assertTrue(fetched.ran(spinner) > 1),
					() -> assertEquals(0, table.ran("app.skyveConfig.renderedAt")),
					() -> assertEquals(1, table.ran("w.filter();")));
	}

	/**
	 * A row's link is followed, through the moment between pages; a row without the link, or with it disabled, fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRowsLinkIsFollowed() {
		String links = "var r = rows[arguments[1]]; if (! r) return [null, false, []];";
		WebElement link = shown();
		Page page = new Page();
		page.script(links, Arrays.asList(link, Boolean.FALSE, List.of("Open")))
			.script("if (! window.sailPage) return (document.readyState === 'complete') ? 'page' : null;",
					inTurn(new WebDriverException("between pages"), "page"));
		Page missing = new Page();
		missing.script(links, Arrays.asList(null, Boolean.FALSE, List.of("Edit")));
		Page disabled = new Page();
		disabled.script(links, Arrays.asList(link, Boolean.TRUE, List.of("Open")));

		boolean declined = page.selenide.clickRowLink("g", 0, "Open", false, null);

		assertAll(() -> assertFalse(declined),
					() -> verify(link).click(),
					() -> assertMessage("Row 0 of grid g has no displayed link containing 'Open': its links are [Edit]",
										() -> missing.selenide.clickRowLink("g", 0, "Open", false, null)),
					() -> assertMessage("The link containing 'Open' in row 0 of grid g is disabled",
										() -> disabled.selenide.clickRowLink("g", 0, "Open", true, null)));
	}

	/**
	 * A grid's button is pressed when the grid and the button are shown: a question it raises can decline it; an ajax
	 * button's response is waited for.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aGridsButtonIsPressed() {
		Page declining = new Page();
		declining.element("g");
		WebElement button = declining.element("g:0:b");
		when(button.getDomAttribute("class")).thenReturn("ui-button");
		declining.script("return !! (d && d.getClientRects().length > 0);", Boolean.TRUE)
					.script("var chosen = arguments[0]", Arrays.asList(shown(), Boolean.TRUE));
		Page answered = new Page();
		answered.element("g");
		WebElement listButton = answered.element("g:0:b");
		when(listButton.getDomAttribute("class")).thenReturn("ui-button");

		boolean dataGrid = declining.selenide.dataGridButton(new PrimeFacesDataGridButtonCommand("g", "g:0:b", true));
		boolean listGridDeclined = declining.selenide.listGridButton(new PrimeFacesListGridButtonCommand("g", "g:0:b", true));
		boolean listGrid = answered.selenide.listGridButton(new PrimeFacesListGridButtonCommand("g", "g:0:b", true));

		assertAll(() -> assertTrue(dataGrid),
					() -> assertTrue(listGridDeclined),
					() -> verify(button, times(2)).click(),
					() -> assertTrue(listGrid),
					() -> verify(listButton).click());
	}

	/**
	 * A lookup's drop down without the row to pick, or a search without a match, fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aLookupWithoutTheRowFails() {
		Page page = new Page();
		page.element("l");
		page.element(By.xpath("//span[@id='l']/button"));
		page.element(By.xpath("//*[@id='l_panel']"));
		assertAll(() -> assertMessage("Lookup l has no row 2 to pick", () -> page.selenide.lookupDescriptionByRow(new PrimeFacesLookupDescriptionByRowCommand("l", 2))),
					() -> assertMessage("Lookup l has no match for 'zz'", () -> page.selenide.lookupDescriptionBySearch(new PrimeFacesLookupDescriptionBySearchCommand("l", "zz"))));
	}

	/**
	 * A spinner whose key filter drops what was typed fails, showing what it took (here, nothing).
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSpinnerThatDropsWhatWasTypedFails() {
		Page page = new Page();
		WebElement input = page.element("s_input");
		assertAll(() -> assertMessage("Spinner s shows 'null' after '-1' was typed into it", () -> page.selenide.spinner("s", "-1")),
					() -> verify(input).click());
	}

	/**
	 * A slider's handle is dragged and then stepped with the arrow keys to the value; a slider that does not keep the
	 * value fails, showing what it does.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSliderThatDoesNotKeepTheValueFails() {
		Page page = new Page();
		WebElement slider = page.element("s");
		WebElement handle = shown();
		when(slider.findElement(By.cssSelector(".ui-slider-handle"))).thenReturn(handle);
		when(slider.getRect()).thenReturn(new org.openqa.selenium.Rectangle(0, 0, 10, 100));
		page.script("w.jq.slider('option');", List.of(Integer.valueOf(0), Integer.valueOf(10), Integer.valueOf(1), Integer.valueOf(0)))
			.script("return [r.left, r.top, r.width, r.height];", List.of(Integer.valueOf(0), Integer.valueOf(0), Integer.valueOf(100), Integer.valueOf(10)))
			.script("jq.slider('value');", inTurn(Integer.valueOf(4), Integer.valueOf(5), Integer.valueOf(2)));

		assertAll(() -> assertMessage("Could not set slider s to 5 (range 0.0 to 10.0, step 1.0): it shows 2.0", () -> page.selenide.slider("s", "5")),
					() -> verify(handle).sendKeys(org.openqa.selenium.Keys.ARROW_RIGHT),
					() -> verify((Interactive) page.driver).perform(any()));
	}

	/**
	 * A text editor is emptied by selecting its text and deleting it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aTextEditorIsEmptied() {
		Page page = new Page().ignoreOthers();
		page.element("e");
		WebElement editor = page.element(By.cssSelector("[id='e'] .ql-editor"));

		boolean typed = page.selenide.textEditor("e", "");

		assertAll(() -> assertTrue(typed),
					() -> verify(editor).sendKeys(org.openqa.selenium.Keys.BACK_SPACE));
	}

	/**
	 * A pick list that does not show the members afterwards fails, naming what it shows.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aPickListWithoutTheMembersAfterwardsFails() {
		Page page = new Page().ignoreOthers();
		page.script("var missing = wanted.filter", List.of())
			.script("return w.targetList.children('li.ui-picklist-item').toArray().map", List.of("Alpha"));
		assertMessage("The pick list p has members [Alpha] instead of [Beta]", () -> page.selenide.pickList("p", List.of("Beta")));
	}

	/**
	 * A link containing the text is followed to its page.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aLinkContainingTheTextIsFollowed() {
		Page page = new Page();
		WebElement link = shown();
		page.script("var t = arguments[0], exact = arguments[1];", link)
			.script("if (! window.sailPage) return (document.readyState === 'complete') ? 'page' : null;", "page");

		boolean followed = page.selenide.followLinkContaining("Home");

		assertAll(() -> assertTrue(followed),
					() -> verify(link).click());
	}

	/**
	 * A menu item that is gone once its module is expanded is not clicked.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aMenuItemGoneOnceExpandedIsNotClicked() {
		Page page = new Page().ignoreOthers();
		WebElement item = shown();
		AtomicInteger finds = new AtomicInteger();
		page.script("if (arguments[3] === 'header') return header;", arguments -> ("item".equals(arguments[3]) && (finds.getAndIncrement() == 0)) ? item : null);

		boolean clicked = page.selenide.menu("Admin", List.of(), "Users", true);

		assertAll(() -> assertFalse(clicked),
					() -> assertEquals(2, finds.get()),
					() -> verify(item, never()).click());
	}

	/**
	 * Returns a page with a Vue list grid g whose column f has a filter menu (ov), active or not, that opens; the grid's
	 * fetches complete.
	 */
	private static Page vueFilterMenu(WebElement button, boolean active) {
		when(button.getDomAttribute("aria-controls")).thenReturn("ov");
		when(button.getDomAttribute("class")).thenReturn(active ? "p-column-filter-menu-button p-column-filter-menu-button-active" : "p-column-filter-menu-button");
		Page result = new Page().ignoreOthers();
		result.script("return th ? th.querySelector('.p-column-filter-menu-button')", button)
				.script("(! /-enter-/.test(o.className))) ? true : null", Boolean.TRUE)
				.script("return window.sailListFetches;", Long.valueOf(0))
				.script("return (window.sailListFetches > arguments[0])", Boolean.TRUE);
		return result;
	}

	/**
	 * Returns a drop down whose label shows the text, and controls the list with the id.
	 */
	private static WebElement dropdown(String shows, String listId) {
		WebElement label = shown();
		when(label.getText()).thenReturn(shows);
		when(label.getDomAttribute("aria-controls")).thenReturn(listId);
		WebElement result = shown();
		when(result.findElement(By.cssSelector(".p-dropdown-label"))).thenReturn(label);
		return result;
	}

	/**
	 * A Vue list grid column's filter fails, saying why, when its column has no filter menu, the grid matches any filter,
	 * or the menu has no match modes or no input, or no filter shows after Apply; clearing a column with no filter does
	 * nothing.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aVueListGridFilterFailsSayingWhy() {
		String what = "column f of list grid g";
		WebElement unfiltered = shown();
		Page clear = vueFilterMenu(unfiltered, false);
		Page any = vueFilterMenu(shown(), false);
		any.script("return l.textContent.trim() === 'Match Any';", Boolean.TRUE);
		WebElement modeless = shown();
		Page noModes = vueFilterMenu(modeless, false);
		Page noInput = vueFilterMenu(shown(), false);
		noInput.script("'.p-column-filter-constraint .p-column-filter-matchmode-dropdown');", dropdown("Contains", "modes"));
		Page notApplied = vueFilterMenu(shown(), false);
		WebElement input = shown();
		WebElement apply = shown();
		notApplied.script("'.p-column-filter-constraint .p-column-filter-matchmode-dropdown');", dropdown("Contains", "modes"))
					.script("c = arguments[2] ? c[c.length - 1] : c[0];", input)
					.script("[data-pc-name=filterapplybutton]", apply);

		clear.selenide.vueListGridFilter("g", "f", null, null, VueFilterInput.TEXT);

		assertAll(() -> verify(unfiltered, never()).click(),
					() -> assertMessage("Column f of list grid g is not shown or has no filter menu",
										() -> new Page().ignoreOthers().selenide.vueListGridFilter("g", "f", "Contains", "a", VueFilterInput.TEXT)),
					() -> assertMessage("List grid g matches any of its filters (its toolbar shows Match Any)",
										() -> any.selenide.vueListGridFilter("g", "f", "Contains", "a", VueFilterInput.TEXT)),
					() -> assertMessage("The filter menu of " + what + " offers no match modes",
										() -> noModes.selenide.vueListGridFilter("g", "f", "Contains", "a", VueFilterInput.TEXT)),
					() -> verify(modeless).click(),
					() -> assertMessage("The filter menu of " + what + " has no text input",
										() -> noInput.selenide.vueListGridFilter("g", "f", "Contains", "a", VueFilterInput.TEXT)),
					() -> assertMessage("Column f of list grid g does not show a filter after Apply",
										() -> notApplied.selenide.vueListGridFilter("g", "f", "Contains", "abc", VueFilterInput.TEXT)),
					() -> verify(input).sendKeys("abc"),
					() -> verify(apply).click());
	}

	/**
	 * A Vue list grid's filter check box that never shows the value, or a calendar that does not take the date, fails
	 * saying what it shows.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aVueListGridFilterInputThatDoesNotTakeTheValueFails() {
		String what = "column f of list grid g";
		Page check = vueFilterMenu(shown(), false).timesOutAfter(1); // the waits for the filter to take the value are expected to time out
		WebElement box = shown();
		check.script("'.p-column-filter-constraint .p-column-filter-matchmode-dropdown');", dropdown("Equals", "modes"))
				.script("c = arguments[2] ? c[c.length - 1] : c[0];", box)
				.script("querySelector('[role=status]')", "Not Selected");
		Page calendar = vueFilterMenu(shown(), false).timesOutAfter(1);
		WebElement date = shown();
		calendar.script("'.p-column-filter-constraint .p-column-filter-matchmode-dropdown');", dropdown("Equals", "modes"))
				.script("c = arguments[2] ? c[c.length - 1] : c[0];", date)
				.script(".p-datepicker:not(.p-datepicker-inline)", shown());

		assertAll(() -> assertMessage("The filter check box of " + what + " shows Not Selected, not True, after 3 clicks",
										() -> check.selenide.vueListGridFilter("g", "f", "Equals", "true", VueFilterInput.CHECK)),
					() -> verify(box, times(3)).click(),
					() -> assertMessage("The filter calendar of " + what + " did not take '31/31/2026' (it shows 'null')",
										() -> calendar.selenide.vueListGridFilter("g", "f", "Equals", "31/31/2026", VueFilterInput.CALENDAR)),
					() -> verify(date).sendKeys("31/31/2026", org.openqa.selenium.Keys.ENTER));
	}

	/**
	 * Adding a rule to a Vue list grid column's filter fails, saying why, when the column has no filter yet, or its menu
	 * offers no operator, no Add Rule, or no match modes for the new rule.
	 */
	@Test
	@SuppressWarnings("static-method")
	void addingAVueListGridFilterRuleFailsSayingWhy() {
		String what = "column f of list grid g";
		String count = "'.p-column-filter-constraint').length;";
		Page unfiltered = vueFilterMenu(shown(), false);
		Page noOperator = vueFilterMenu(shown(), true);
		Page noAdd = vueFilterMenu(shown(), true);
		noAdd.script(count, Long.valueOf(1));
		Page noModes = vueFilterMenu(shown(), true);
		WebElement add = shown();
		noModes.script(count, inTurn(Long.valueOf(1), Long.valueOf(1), Long.valueOf(2)))
				.script(".p-column-filter-add-rule button", add);

		assertAll(() -> assertMessage("The " + what + " has no filter to add a rule to: filter it first",
										() -> unfiltered.selenide.vueListGridAddFilterRule("g", "f", null, "Equals", "a")),
					() -> assertMessage("The filter menu of " + what + " offers no choice of Match All or Match Any",
										() -> noOperator.selenide.vueListGridAddFilterRule("g", "f", "Match Any", "Equals", "a")),
					() -> assertMessage("The filter menu of " + what + " offers no Add Rule",
										() -> noAdd.selenide.vueListGridAddFilterRule("g", "f", null, "Equals", "a")),
					() -> assertMessage("The new rule of " + what + " offers no match modes",
										() -> noModes.selenide.vueListGridAddFilterRule("g", "f", null, "Equals", "a")),
					() -> verify(add).click());
	}

	/**
	 * A Vue drop down without the option, or showing another after the choice, fails, naming what it offers or shows.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aVueDropDownThatDoesNotTakeTheChoiceFails() {
		String options = "l.closest('.p-dropdown-panel')";
		Page missing = new Page();
		missing.script(options, "A, B");
		Page other = new Page().ignoreOthers();
		WebElement b = shown();
		other.script(options, b);

		assertAll(() -> assertMessage("The drop down has no option C: its options are A, B",
										() -> missing.selenide.chooseVueDropdownOption(dropdown("A", "list"), "C")),
					() -> assertMessage("The drop down shows A after choosing B",
										() -> other.selenide.chooseVueDropdownOption(dropdown("A", "list"), "B")),
					() -> verify(b).click());
	}

	/**
	 * A Vue list grid's sort fails when its column is not shown, or does not show the sort, alone, after three clicks on
	 * its title.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aVueListGridSortThatDoesNotApplyFails() {
		WebElement title = shown();
		Page page = new Page();
		page.script("th.getAttribute('aria-sort'), others];", Arrays.asList(title, "none", Boolean.FALSE))
			.script("return (window.sailListFetches > arguments[0])", Boolean.TRUE);

		assertAll(() -> assertMessage("Column f of list grid g does not show a sort ascending, alone, after 3 clicks on its title",
										() -> page.selenide.vueListGridSort("g", "f", false)),
					() -> verify(title, times(3)).click(),
					() -> assertMessage("Column f of list grid g is not shown", () -> new Page().ignoreOthers().selenide.vueListGridSort("g", "f", true)));
	}

	/**
	 * A data table's filter already showing the value, or the option, is left; one that is not on the page, is hidden
	 * without a toggle, is not a text filter, is disabled, or never shows the value fails, saying why.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aDataTableFilterFailsSayingWhy() {
		Page page = new Page();
		WebElement text = page.element("c:filter");
		when(text.getTagName()).thenReturn("input");
		when(text.getDomProperty("value")).thenReturn("abc");
		WebElement notText = page.element("d:filter");
		when(notText.getTagName()).thenReturn("div");
		WebElement combo = page.element("m");
		when(combo.getAttribute("class")).thenReturn("ui-selectonemenu ui-state-disabled");
		WebElement hidden = page.element("h");
		when(Boolean.valueOf(hidden.isDisplayed())).thenReturn(Boolean.FALSE);
		WebElement check = page.element("k");
		WebElement box = shown();
		when(check.findElement(By.cssSelector(".ui-chkbox-box"))).thenReturn(box);
		page.script("var s = document.getElementById(arguments[0] + '_input'); if (! s) return null;", List.of("1", "v", "V"))
			.script("return e ? (e.value == null ? '' : String(e.value)) : null;", "0")
			.script("(window.sailUnloading === true);", Boolean.TRUE);

		page.selenide.facesListGridFilter("c", null, "abc");
		page.selenide.facesListGridChooseFilter("m", null, 1);

		assertAll(() -> verify(text, never()).click(),
					() -> verify(combo, never()).click(),
					() -> assertMessage("Column d of the data table has no text filter", () -> page.selenide.facesListGridFilter("d", null, "a")),
					() -> assertMessage("The combo filter m is disabled", () -> page.selenide.facesListGridChooseFilter("m", null, 2)),
					() -> assertMessage("The data table filter x is not on the page", () -> page.selenide.facesListGridChooseFilter("x", null, 0)),
					() -> assertMessage("The data table filter h is hidden and the table has no filter toggle to show it",
										() -> page.selenide.facesListGridChooseFilter("h", null, 0)),
					() -> assertMessage("The data table filter h is hidden and the table has no filter toggle to show it",
										() -> page.selenide.facesListGridChooseFilter("h", "toggle", 0)),
					() -> assertMessage("The check box filter k does not show true after 3 clicks",
										() -> page.selenide.facesListGridCheckFilter("k", null, Boolean.TRUE)),
					() -> verify(box, times(3)).click());
	}

	/**
	 * A data table's typed filter waits until the table has answered a filter request carrying the typed text (no text,
	 * when the filter is deleted), however many other requests it answers first; it does not stop at the first request
	 * sent. A table that never answers one fails, naming the text and the filter.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aDataTableTypedFilterWaitsForTheRequestCarryingItsText() {
		List<Object> asked = new ArrayList<>();
		List<Object> askedDeleted = new ArrayList<>();
		String answered = "(window.sailFiltersAnswered || []).some(";
		Page typed = new Page();
		WebElement input = typed.element("c:filter");
		when(input.getTagName()).thenReturn("input");
		when(input.getDomProperty("value")).thenReturn("old");
		when(input.getDomAttribute("id")).thenReturn("c:filter");
		typed.script(answered, arguments -> {
			asked.add(arguments[1]);
			return Boolean.valueOf(asked.size() == 3);
		});
		Page deleted = new Page();
		WebElement deleting = deleted.element("c:filter");
		when(deleting.getTagName()).thenReturn("input");
		when(deleting.getDomProperty("value")).thenReturn("old");
		deleted.script(answered, arguments -> {
			askedDeleted.add(arguments[1]);
			return Boolean.valueOf(askedDeleted.size() == 2);
		});
		Page never = new Page().timesOutAfter(1); // the wait for the request is expected to time out
		WebElement unanswered = never.element("c:filter");
		when(unanswered.getTagName()).thenReturn("input");
		when(unanswered.getDomAttribute("id")).thenReturn("c:filter");
		never.script(answered, Boolean.FALSE);

		typed.use().facesListGridFilter("c", null, "new");
		deleted.use().facesListGridFilter("c", null, null);

		assertAll(() -> assertEquals(List.of("new", "new", "new"), asked, "the text each poll asked for"),
					() -> verify(input).sendKeys("new"),
					() -> assertEquals(0, typed.ran("(window.sailUnloading === true);"), "a request sent does not end the wait"),
					() -> verify(deleting).sendKeys(org.openqa.selenium.Keys.BACK_SPACE.toString()),
					() -> assertEquals(List.of("", ""), askedDeleted, "the text each poll of the deleted filter asked for"),
					() -> assertTrue(assertThrows(org.openqa.selenium.TimeoutException.class, () -> never.use().facesListGridFilter("c", null, "new"))
										.getMessage().contains("waiting for the data table to answer a filter request carrying 'new' in filter c:filter"),
										"the timeout names the text and the filter"));
	}

	/**
	 * A data table's sort fails when its column is not on the page, or does not show the sort, alone, after three clicks
	 * on its title.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aDataTableSortThatDoesNotApplyFails() {
		String state = "return [h.querySelector('.ui-column-title'), sorted, others, rows.length];";
		WebElement title = shown();
		Page page = new Page();
		page.script(state, Arrays.asList(title, Boolean.FALSE, Boolean.TRUE, Integer.valueOf(3)))
			.script("(window.sailUnloading === true);", Boolean.TRUE);
		Page untitled = new Page();
		untitled.script(state, Arrays.asList(null, Boolean.FALSE, Boolean.FALSE, Integer.valueOf(3)));

		assertAll(() -> assertMessage("Column c of data table g does not show a sort descending, alone, after 3 clicks on its title",
										() -> page.selenide.facesListGridSort("g", "c", true)),
					() -> assertMessage("Column c of data table g does not show a sort ascending, alone, after 3 clicks on its title",
										() -> page.selenide.facesListGridSort("g", "c", false)),
					() -> verify(title, times(6)).click(),
					() -> assertMessage("Column c of data table g is not on the page or cannot be sorted", () -> untitled.selenide.facesListGridSort("g", "c", true)),
					() -> assertMessage("Column c of data table g is not on the page or cannot be sorted", () -> new Page().ignoreOthers().selenide.facesListGridSort("g", "c", true)));
	}

	/**
	 * Switching to SmartClient fails when the user menu has no Switch mode item, or SmartClient does not load after it;
	 * switching back fails when SmartClient's user menu has no Switch Mode item.
	 */
	@Test
	@SuppressWarnings("static-method")
	void switchingModeFailsSayingWhy() {
		String overlay = "var o = document.querySelector('.profile-overlay');";
		Page noItem = new Page();
		noItem.element("avatar");
		WebElement menu = shown();
		when(menu.getTagName()).thenReturn("div");
		noItem.script(overlay, menu);
		Page noLoad = new Page().ignoreOthers().timesOutAfter(1); // the wait for SmartClient to load is expected to time out
		noLoad.element("avatar");
		WebElement item = shown();
		when(item.getTagName()).thenReturn("a");
		noLoad.script(overlay, item);
		Page smartClient = new Page().ignoreOthers();
		WebElement avatar = shown();
		smartClient.script("x._userMenu && x.isDrawn && x.isDrawn();", avatar)
					.script("c._userMenu.isVisible()", Boolean.TRUE);

		assertAll(() -> assertMessage("The PrimeFaces user menu has no Switch mode item: this user cannot switch mode", () -> noItem.use().switchToSmartClient()),
					() -> assertMessage("Switch mode was chosen but SmartClient did not load", () -> noLoad.use().switchToSmartClient()),
					() -> verify(item).click(),
					() -> assertMessage("The SmartClient user menu has no Switch Mode item: this user cannot switch mode", smartClient.selenide::switchFromSmartClient),
					() -> verify(avatar).click());
	}

	/**
	 * In a small window the menu is in a side bar, which is opened with its toggle, pressed with the pointer where it is
	 * drawn; a toggle with something else drawn over it fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSmallWindowsMenuIsOpenedWithItsToggle() {
		String toggle = "return (s && s.classList.contains('inactive')) ? s.querySelector('a.toggle') : null;";
		String point = "document.elementFromPoint(x, y);";
		WebElement item = shown();
		Page page = new Page();
		page.script("if (arguments[3] === 'header') return header;", arguments -> "item".equals(arguments[3]) ? item : null)
			.script(toggle, shown())
			.script("return (r.width > 0 && r.height > 0) ? true : null;", Boolean.TRUE)
			.script(point, List.of(Long.valueOf(10), Long.valueOf(20)))
			.script("(r.left >= 0)) ? true : null;", Boolean.TRUE);
		Page covered = new Page().ignoreOthers();
		covered.script("if (arguments[3] === 'header') return header;", arguments -> "item".equals(arguments[3]) ? shown() : null)
				.script(toggle, shown())
				.script("return (r.width > 0 && r.height > 0) ? true : null;", Boolean.TRUE);

		boolean opened = page.selenide.menu("Admin", List.of(), "Users", true);

		assertAll(() -> assertTrue(opened),
					() -> verify((Interactive) page.driver).perform(any()),
					() -> verify(item).click(),
					() -> assertMessage("A user could not click the side bar menu toggle", () -> covered.selenide.menu("Admin", List.of(), "Users", true)),
					() -> verify((Interactive) covered.driver, never()).perform(any()));
	}

	/**
	 * Returns a page whose upload page opens in a frame, takes the file by itself (or with its Upload button), and then
	 * says the outcome, with the upload page in each state in turn.
	 */
	private static Page uploadPage(WebElement button, List<String> outcome, Object... states) {
		Page result = new Page().ignoreOthers();
		WebElement frame = result.element(By.tagName("iframe"));
		when(frame.getDomAttribute("src")).thenReturn("/skyve/upload.xhtml");
		result.element(By.cssSelector("input[type=file]"));
		result.script("document.getElementById('cropperUpload');", (button == null) ? "none" : button)
				.script("var p = document.querySelector('#problems table');", outcome)
				.script("o.classList.contains('ui-connected-overlay-exit')", inTurn(states));
		return result;
	}

	/**
	 * An upload the upload page refuses fails, or gives the refusal when it may be refused; an upload page that stays
	 * open is closed with its close icon, or waited for while it closes by itself; one with no close icon fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theUploadPagesOutcomeIsRead() {
		File file = new File("upload.txt");
		List<String> refused = List.of("error", "Too big");
		List<String> saved = List.of("info", "Saved");
		String closeIcon = ".ui-overlaypanel-close, .ui-dialog-titlebar-close";
		Page failing = uploadPage(null, refused, "open");
		Page refusing = uploadPage(null, refused, "open", "closed");
		WebElement close = shown();
		refusing.script(closeIcon, close);
		WebElement button = shown();
		Page closing = uploadPage(button, saved, "open", "closing", "closing", "closed");
		Page staying = uploadPage(null, saved, "open");
		Page closed = uploadPage(null, saved, "open", "closed");
		WebElement icon = shown();
		closed.script(closeIcon, icon);

		String refusal = refusing.selenide.uploadOrRefusal(shown(), file);

		assertAll(() -> assertMessage("The upload failed: Too big", () -> failing.selenide.upload(shown(), file)),
					() -> verify(failing.driver.findElement(By.cssSelector("input[type=file]"))).sendKeys(file.getAbsolutePath()),
					() -> assertEquals("Too big", refusal),
					() -> verify(close).click(),
					() -> assertTrue(closing.selenide.upload(shown(), file)),
					() -> verify(button).click(),
					() -> assertMessage("The upload page stayed open after \"Saved\" and has no close icon a user could press", () -> staying.selenide.upload(shown(), file)),
					() -> assertTrue(closed.selenide.upload(shown(), file)),
					() -> verify(icon).click());
	}

	/**
	 * Puts an element on the page that a user cannot use as the case says: hidden, disabled (by its class, its disabled
	 * attribute or its enabled state) or read only.
	 */
	private static void unusable(Page page, String id, String why) {
		WebElement result = page.element(id);
		switch (why) {
			case "hidden" -> when(Boolean.valueOf(result.isDisplayed())).thenReturn(Boolean.FALSE);
			case "not enabled" -> when(Boolean.valueOf(result.isEnabled())).thenReturn(Boolean.FALSE);
			case "disabled class" -> {
				when(result.getAttribute("class")).thenReturn("ui-state-disabled");
				when(result.getDomAttribute("class")).thenReturn("ui-state-disabled");
			}
			case "disabled" -> when(result.getAttribute("disabled")).thenReturn("disabled");
			case "read only" -> when(result.getAttribute("readonly")).thenReturn("readonly");
			default -> throw new IllegalArgumentException(why);
		}
	}

	/**
	 * A widget a user cannot use (hidden, disabled or read only) is left alone: its gesture says it did nothing.
	 */
	@Test
	@SuppressWarnings("static-method")
	void widgetsAUserCannotUseAreLeftAlone() {
		List<Executable> checks = new ArrayList<>();
		for (String why : List.of("hidden", "not enabled", "disabled class", "disabled", "read only")) {
			Page page = new Page();
			for (String id : List.of("b", "t", "s_input", "c", "u", "r")) {
				unusable(page, id, why);
			}
			page.element("g");
			unusable(page, "h", why);
			unusable(page, "h:0:b", why);
			when(page.driver.findElement(By.id("h:0:b")).getDomAttribute("class")).thenReturn("disabled class".equals(why) ? "ui-state-disabled" : "ui-button");
			page.script("var w = PrimeFaces.getWidgetById(arguments[0]); return (! w) || w.disabled;", Boolean.valueOf("disabled".equals(why)));
			if ("hidden".equals(why) || "disabled class".equals(why) || "disabled".equals(why)) {
				checks.add(() -> assertFalse(page.use().button("b", true, null), why + ": button"));
				checks.add(() -> assertFalse(page.use().redirectButton("b", false), why + ": redirect button"));
			}
			if (! "disabled class".equals(why)) {
				checks.add(() -> assertFalse(page.use().text(new PrimeFacesTextCommand("t", "a", true)), why + ": text"));
				checks.add(() -> assertFalse(page.use().typeOver("t", "a"), why + ": type over"));
				checks.add(() -> assertFalse(page.use().spinner("s", "1"), why + ": spinner"));
			}
			if ("hidden".equals(why) || "disabled".equals(why) || "read only".equals(why)) {
				checks.add(() -> assertFalse(page.use().colourPicker("c", "#000000"), why + ": colour picker"));
			}
			if ("hidden".equals(why) || "disabled".equals(why)) {
				checks.add(() -> assertFalse(page.use().textEditor("c", "a"), why + ": text editor"));
			}
			if ("disabled class".equals(why) || "disabled".equals(why)) {
				checks.add(() -> assertNull(page.use().uploadTrigger("u"), why + ": upload trigger"));
			}
			if ("disabled class".equals(why)) {
				checks.add(() -> assertFalse(page.use().radio(new PrimeFacesRadioCommand("r", 0)), why + ": radio"));
			}
			if ("hidden".equals(why) || "not enabled".equals(why)) {
				checks.add(() -> assertFalse(page.use().dataGridButton(new PrimeFacesDataGridButtonCommand("h", "h:0:b", true)), why + ": data grid button"));
				checks.add(() -> assertFalse(page.use().listGridButton(new PrimeFacesListGridButtonCommand("h", "h:0:b", true)), why + ": list grid button"));
				checks.add(() -> assertFalse(page.use().dataGridSelect(new PrimeFacesDataGridSelectCommand("h", 0)), why + ": select"));
			}
			if ("hidden".equals(why) || "not enabled".equals(why) || "disabled class".equals(why)) {
				checks.add(() -> assertFalse(page.use().dataGridButton(new PrimeFacesDataGridButtonCommand("g", "h:0:b", true)), why + ": button of a data grid"));
				checks.add(() -> assertFalse(page.use().listGridButton(new PrimeFacesListGridButtonCommand("g", "h:0:b", true)), why + ": button of a list grid"));
			}
		}
		assertAll(checks);
	}

	/**
	 * A question answered positively that keeps being asked is answered ten times at most; a question whose answer has no
	 * button fails; a confirmed gesture waits for its request to start.
	 */
	@Test
	@SuppressWarnings("static-method")
	void questionsAreAnsweredTenTimesAtMost() {
		Page asking = new Page();
		asking.element("b");
		WebElement yes = shown();
		asking.script("return !! (d && d.getClientRects().length > 0);", Boolean.TRUE)
				.script("var chosen = arguments[0]", Arrays.asList(yes, Boolean.FALSE));
		Page buttonless = new Page();
		buttonless.element("b");
		buttonless.script("return !! (d && d.getClientRects().length > 0);", Boolean.TRUE)
					.script("skyveQuestionMessage", "Sure?")
					.script("var chosen = arguments[0]", Arrays.asList(null, Boolean.FALSE));
		Page confirming = new Page();
		confirming.element("b");
		confirming.element("confirmOK");
		confirming.script("var b = document.getElementById('confirmOK'); return !! b", Boolean.TRUE)
					.script("(window.sailUnloading === true);", inTurn(Boolean.FALSE, Boolean.TRUE));

		boolean answered = asking.use().button("b", true, null);
		boolean confirmed = confirming.use().button("b", true, null);

		assertAll(() -> assertTrue(answered),
					() -> verify(yes, times(10)).click(),
					() -> assertTrue(confirmed),
					() -> assertEquals(2, confirming.ran("(window.sailUnloading === true);")),
					() -> assertMessage("The question \"Sure?\" has no button to answer it with", () -> buttonless.use().button("b", true, null)));
	}

	/**
	 * A check box already showing the value, or no value, is not clicked.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCheckBoxShowingTheValueIsNotClicked() {
		Page page = new Page();
		WebElement box = page.element("c");
		page.element("c_input");
		page.script("getCheckboxValue", arguments -> null);
		Page ticked = new Page();
		WebElement tickedBox = ticked.element("c");
		ticked.element("c_input");
		ticked.script("getCheckboxValue", Boolean.TRUE);

		assertAll(() -> assertTrue(page.use().checkbox(new PrimeFacesCheckboxCommand("c", null))),
					() -> verify(box, never()).click(),
					() -> assertTrue(ticked.use().checkbox(new PrimeFacesCheckboxCommand("c", Boolean.TRUE))),
					() -> verify(tickedBox, never()).click());
	}

	/**
	 * A lookup without a row containing the text fails, naming its rows, or saying it has none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aLookupWithoutARowContainingTheTextFails() {
		Page page = new Page();
		page.element("l");
		page.element(By.xpath("//*[@id='l_panel']"));
		page.script("var items = Array.from(p.querySelectorAll('li.ui-autocomplete-item'));", arguments -> "x".equals(arguments[1]) ? "" : "Alpha | Beta");

		assertAll(() -> assertMessage("Lookup l has no row containing 'x': its rows are (none)", () -> page.use().lookupDescriptionContaining("l", "a", "x")),
					() -> assertMessage("Lookup l has no row containing 'y': its rows are Alpha | Beta", () -> page.use().lookupDescriptionContaining("l", "a", "y")));
	}

	/**
	 * Text is typed as key presses, or set and the field left with Tab; no text clears the field; typing over a field
	 * deletes its text for no text.
	 */
	@Test
	@SuppressWarnings("static-method")
	void textIsTypedOrSet() {
		Page page = new Page().ignoreOthers();
		WebElement field = page.element("t");
		WebElement spinner = page.element("s_input");
		when(spinner.getAttribute("value")).thenReturn("");

		boolean pressed = page.selenide.text(new PrimeFacesTextCommand("t", null, true));
		boolean set = page.selenide.text(new PrimeFacesTextCommand("t", null, false));
		boolean typedOver = page.selenide.typeOver("t", null);
		boolean spun = page.selenide.spinner("s", null);
		boolean coloured = page.selenide.colourPicker("t", null);
		WebElement editor = page.element(By.cssSelector("[id='t'] .ql-editor"));
		boolean edited = page.selenide.textEditor("t", null);

		assertAll(() -> assertTrue(pressed),
					() -> assertTrue(set),
					() -> assertTrue(typedOver),
					() -> assertTrue(spun),
					() -> assertTrue(coloured),
					() -> assertTrue(edited),
					() -> verify(editor).sendKeys(org.openqa.selenium.Keys.BACK_SPACE),
					// the two texts, Selenide's val() and the colour picker
					() -> verify(field, times(4)).clear(),
					() -> verify(field).sendKeys(org.openqa.selenium.Keys.BACK_SPACE.toString()));
	}

	/**
	 * A vertical slider's handle is dragged, then stepped down with the arrow keys; a slider with no range takes its
	 * minimum, as does no value.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aVerticalSliderIsSteppedDownToTheValue() {
		Page page = new Page();
		WebElement slider = page.element("s");
		WebElement handle = shown();
		when(slider.findElement(By.cssSelector(".ui-slider-handle"))).thenReturn(handle);
		when(slider.getRect()).thenReturn(new org.openqa.selenium.Rectangle(0, 0, 100, 10));
		page.script("w.jq.slider('option');", List.of(Integer.valueOf(5), Integer.valueOf(5), Integer.valueOf(1), Integer.valueOf(1)))
			.script("return [r.left, r.top, r.width, r.height];", List.of(Integer.valueOf(0), Integer.valueOf(0), Integer.valueOf(10), Integer.valueOf(100)))
			.script("jq.slider('value');", inTurn(Integer.valueOf(6), Integer.valueOf(5)));

		assertAll(() -> assertTrue(page.selenide.slider("s", " ")),
					() -> verify(handle).sendKeys(org.openqa.selenium.Keys.ARROW_LEFT),
					() -> assertTrue(page.selenide.slider("s", null)));
	}

	/**
	 * A pick list missing members says which; one that shows no members afterwards fails; a moved member not at its
	 * position, or past the members shown, fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aPickListsMembersAreChecked() {
		Page missing = new Page();
		missing.script("var missing = wanted.filter", List.of("Delta", "(the items are: Alpha)"));
		Page empty = new Page().ignoreOthers();
		empty.script("var missing = wanted.filter", List.of());
		String plan = "if ((! up) || (! down)) return {error:";
		Page moved = new Page();
		moved.script(plan, Map.of("from", Integer.valueOf(0), "label", "Alpha", "item", shown(), "up", shown(), "down", shown()))
				.script("w.jq.find(':animated').length === 0", Boolean.TRUE)
				.script("return w.targetList.children('li.ui-picklist-item').toArray().map", List.of("Alpha"));
		Page gone = new Page().ignoreOthers();
		gone.script(plan, Map.of("from", Integer.valueOf(0), "label", "Alpha", "item", shown(), "up", shown(), "down", shown()))
				.script("w.jq.find(':animated').length === 0", Boolean.TRUE);

		assertAll(() -> assertEquals(List.of("Delta", "(the items are: Alpha)"), missing.selenide.pickList("p", List.of("Delta"))),
					() -> assertMessage("The pick list p has members null instead of [Alpha]", () -> empty.selenide.pickList("p", List.of("Alpha"))),
					() -> assertMessage("Moved 'Alpha' of pick list p to position 1, but its members are [Alpha]", () -> moved.selenide.pickListMove("p", 0, null, 1)),
					() -> assertMessage("Moved 'Alpha' of pick list p to position 1, but its members are null", () -> gone.selenide.pickListMove("p", 0, null, 1)));
	}

	/**
	 * Reads of a page without the grid, links, rows or messages give their defaults.
	 */
	@Test
	@SuppressWarnings("static-method")
	void readsOfAnEmptyPageGiveTheirDefaults() {
		Page page = new Page().ignoreOthers();
		page.script("var out = [];", arguments -> String.valueOf(arguments[0]).contains("warn") ? List.of("Careful") : null);
		assertAll(() -> assertEquals(-2, page.selenide.rowContaining("g", "a")),
					() -> assertEquals(-1, page.selenide.countRows("g", null)),
					() -> assertEquals(List.of(), page.selenide.linkTexts()),
					() -> assertEquals(List.of(), page.selenide.cellText("g", 0, null, "Name")),
					() -> assertEquals(List.of("Careful"), page.selenide.messagesOfType("warning")),
					() -> assertEquals(List.of(), page.selenide.messagesOfType("info")),
					() -> assertMessage("Row 0 of grid g has no displayed link containing 'Open': its links are []",
										() -> page.selenide.clickRowLink("g", 0, "Open", true, null)));
	}

	/**
	 * A link is followed to its page, or to an ajax request, when it opens in this window; one that opens another
	 * window fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aLinkIsFollowedInThisWindowOnly() {
		String outcome = "if (! window.sailPage) return (document.readyState === 'complete') ? 'page' : null;";
		List<Executable> checks = new ArrayList<>();
		for (String target : Arrays.asList("", "_self", "_top", "_parent")) {
			Page page = new Page();
			WebElement link = shown();
			when(link.getDomAttribute("target")).thenReturn(target);
			page.script("var t = arguments[0], exact = arguments[1];", link)
				.script(outcome, "ajax");
			checks.add(() -> assertTrue(page.use().followLinkContaining("Home"), target));
		}
		Page blank = new Page();
		WebElement link = shown();
		when(link.getDomAttribute("target")).thenReturn("_blank");
		blank.script("var t = arguments[0], exact = arguments[1];", link);
		checks.add(() -> assertMessage("The link containing 'Home' opens another window (target _blank)", () -> blank.use().followLinkContaining("Home")));
		checks.add(() -> verify(link, never()).click());
		assertAll(checks);
	}

	/**
	 * Waits carry on while the page is busy, has no view state, or has not had its response; a script that navigates
	 * waits while the new page loads.
	 */
	@Test
	@SuppressWarnings("static-method")
	void waitsCarryOnUntilTheResponse() {
		Page busy = new Page();
		busy.script("jakarta.faces.ViewState", inTurn(null, "same"))
			.script("if (document.readyState !== 'complete') return false;", inTurn(Boolean.TRUE, Boolean.FALSE, Boolean.TRUE))
			.script("if (window.sailUnloading) return false;", Boolean.TRUE)
			.script("return (window.sailAjaxMark === undefined)", inTurn(Boolean.FALSE, Boolean.TRUE));
		Page loading = new Page();
		loading.script("return !! window.sailUnloading;", Boolean.TRUE)
				.script("return (window.sailUnloading === undefined) && document.readyState", inTurn(Boolean.FALSE, Boolean.TRUE));

		busy.use().waitForFullPageResponse("same");
		loading.use().runScript(() -> { /* the script navigated */ });

		assertAll(() -> assertEquals(2, busy.ran("return (window.sailAjaxMark === undefined)")),
					() -> assertEquals(2, loading.ran("return (window.sailUnloading === undefined)")));
	}

	/**
	 * Sorts and filters that need a second click, or a second poll, get them: a column sorted the right way while
	 * another also shows a sort is clicked again; a check box filter's request is waited for; a filter hidden behind a
	 * toggle is shown with it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void sortsAndFiltersTakeAnotherClick() {
		WebElement vueTitle = shown();
		Page vue = new Page();
		vue.script("th.getAttribute('aria-sort'), others];", inTurn(Arrays.asList(vueTitle, "ascending", Boolean.TRUE), Arrays.asList(vueTitle, "ascending", Boolean.FALSE)))
			.script("return (window.sailListFetches > arguments[0])", Boolean.TRUE);
		WebElement facesTitle = shown();
		Page faces = new Page();
		faces.script("return [h.querySelector('.ui-column-title'), sorted, others, rows.length];",
						inTurn(Arrays.asList(facesTitle, Boolean.TRUE, Boolean.TRUE, Integer.valueOf(3)), Arrays.asList(facesTitle, Boolean.TRUE, Boolean.FALSE, Integer.valueOf(3))))
				.script("(window.sailUnloading === true);", inTurn(Boolean.FALSE, Boolean.TRUE));
		Page check = new Page();
		WebElement box = shown();
		when(check.element("k").findElement(By.cssSelector(".ui-chkbox-box"))).thenReturn(box);
		check.script("return e ? (e.value == null ? '' : String(e.value)) : null;", inTurn("0", "1"))
				.script("(window.sailUnloading === true);", inTurn(Boolean.FALSE, Boolean.TRUE));
		Page toggled = new Page();
		WebElement filter = toggled.element("f");
		// found (a look that checks it is not stale), checked, then waited for until the toggle shows it
		when(Boolean.valueOf(filter.isDisplayed())).thenReturn(Boolean.FALSE).thenReturn(Boolean.FALSE).thenReturn(Boolean.FALSE).thenReturn(Boolean.TRUE);
		WebElement toggle = toggled.element("toggle");
		WebElement hiddenToggle = shown();
		when(Boolean.valueOf(hiddenToggle.isDisplayed())).thenReturn(Boolean.FALSE);
		toggled.script("var s = document.getElementById(arguments[0] + '_input'); if (! s) return null;", List.of("0", "", ""));

		vue.use().vueListGridSort("g", "f", false);
		faces.use().facesListGridSort("g", "c", false);
		check.use().facesListGridCheckFilter("k", null, Boolean.TRUE);
		toggled.use().facesListGridChooseFilter("f", "toggle", 0);

		assertAll(() -> verify(vueTitle).click(),
					() -> verify(facesTitle).click(),
					() -> assertEquals(2, faces.ran("(window.sailUnloading === true);")),
					() -> verify(box).click(),
					() -> verify(toggle).click(),
					() -> assertMessage("Column x of the data table has no text filter", () -> toggled.use().facesListGridFilter("x", null, "a")));
	}

	/**
	 * A combo filter not yet read is chosen from: a disabled one fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anUnreadComboFilterIsChosenFrom() {
		Page page = new Page().ignoreOthers();
		WebElement combo = page.element("n");
		when(combo.getAttribute("class")).thenReturn("ui-selectonemenu ui-state-disabled");
		assertMessage("The combo filter n is disabled", () -> page.selenide.facesListGridChooseFilter("n", null, 1));
	}

	/**
	 * A menu group already expanded is not clicked.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anExpandedMenuGroupIsNotClicked() {
		WebElement item = shown();
		WebElement group = shown();
		Page page = new Page().ignoreOthers();
		page.script("if (arguments[3] === 'header') return header;", arguments -> "item".equals(arguments[3]) ? item : ("group0".equals(arguments[3]) ? group : null))
			.script("var u = arguments[0].parentElement.querySelector(':scope > ul');return (! u)", Boolean.FALSE);

		assertAll(() -> assertTrue(page.selenide.menu("Admin", List.of("Security"), "Users", true)),
					() -> verify(group, never()).click(),
					() -> verify(item).click());
	}

	/**
	 * An upload page found by its frame's live source, whose Upload button and outcome take a poll to show, and which
	 * closes by itself, takes the file; an upload page with no state is closed.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anUploadPageTakesAPollToAnswer() {
		File file = new File("upload.txt");
		Page page = uploadPage(null, List.of("info", "Saved"), "open", "closing", "closing", "closed");
		WebElement frame = page.driver.findElement(By.tagName("iframe"));
		when(frame.getDomAttribute("src")).thenReturn(null);
		page.script("return arguments[0].src;", "/skyve/upload.xhtml")
			.script("document.getElementById('cropperUpload');", inTurn(null, "none"))
			.script("var p = document.querySelector('#problems table');", inTurn(null, List.of("info", "Saved")));
		Page stateless = uploadPage(null, List.of(), new Object[] {null});
		when(stateless.driver.findElement(By.tagName("iframe")).getDomAttribute("src")).thenReturn("about:blank");
		stateless.script("return arguments[0].src;", inTurn(null, "/skyve/upload.xhtml"));
		stateless.late(By.cssSelector("input[type=file]"));

		assertAll(() -> assertTrue(page.use().upload(shown(), file)),
					() -> assertTrue(page.ran("o.classList.contains('ui-connected-overlay-exit')") >= 4),
					() -> assertTrue(stateless.use().upload(shown(), file)));
	}

	/**
	 * More guards: a grid's button not on the page is not pressed; a check box with no value is clicked to the value;
	 * typing over a field types the text; a column whose filter button has no class has no filter; a filter hidden behind
	 * a hidden toggle fails; a menu group not found is not expanded; a text editor still rendering is waited for.
	 */
	@Test
	@SuppressWarnings("static-method")
	void moreGuardsHold() {
		Page page = new Page().ignoreOthers();
		page.element("g");
		WebElement box = page.element("c");
		page.element("c_input");
		WebElement field = page.element("t");
		WebElement hidden = page.element("f");
		when(Boolean.valueOf(hidden.isDisplayed())).thenReturn(Boolean.FALSE);
		WebElement toggle = page.element("toggle");
		when(Boolean.valueOf(toggle.isDisplayed())).thenReturn(Boolean.FALSE);
		page.element("e");
		WebElement editor = page.late(By.cssSelector("[id='e'] .ql-editor"));
		page.script("getCheckboxValue", inTurn(null, Boolean.TRUE))
			.script("return th ? th.querySelector('.p-column-filter-menu-button')", shown());
		WebElement item = shown();
		Page menu = new Page().ignoreOthers();
		menu.script("if (arguments[3] === 'header') return header;", arguments -> "item".equals(arguments[3]) ? item : null);

		assertAll(() -> assertFalse(page.use().dataGridButton(new PrimeFacesDataGridButtonCommand("g", "g:0:b", true))),
					() -> assertFalse(page.use().listGridButton(new PrimeFacesListGridButtonCommand("g", "g:0:b", true))),
					() -> assertTrue(page.use().checkbox(new PrimeFacesCheckboxCommand("c", Boolean.TRUE))),
					() -> verify(box).click(),
					() -> assertTrue(page.use().typeOver("t", "abc")),
					() -> verify(field).sendKeys("abc"),
					() -> assertMessage("The column f of list grid g has no filter to add a rule to", () -> page.use().vueListGridAddFilterRule("g", "f", null, "Equals", "a")),
					() -> assertMessage("The data table filter f is hidden and the table has no filter toggle to show it",
										() -> page.use().facesListGridChooseFilter("f", "toggle", 0)),
					() -> assertTrue(page.use().textEditor("e", "abc")),
					() -> verify(editor).sendKeys("abc"),
					() -> assertTrue(menu.use().menu("Admin", List.of("Missing"), "Users", true)),
					() -> verify(item).click());
	}

	/**
	 * The gestures' safety limits hold: a slider stepped a thousand times that never shows the value fails; a pick list
	 * whose members keep moving fails after a thousand moves; clearing filters stops after a thousand.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theSafetyLimitsHold() {
		Page slider = new Page();
		WebElement track = slider.element("s");
		WebElement handle = shown();
		when(track.findElement(By.cssSelector(".ui-slider-handle"))).thenReturn(handle);
		when(track.getRect()).thenReturn(new org.openqa.selenium.Rectangle(0, 0, 10, 100));
		slider.script("w.jq.slider('option');", List.of(Integer.valueOf(0), Integer.valueOf(10), Integer.valueOf(1), Integer.valueOf(0)))
				.script("return [r.left, r.top, r.width, r.height];", List.of(Integer.valueOf(0), Integer.valueOf(0), Integer.valueOf(100), Integer.valueOf(10)))
				.script("jq.slider('value');", Integer.valueOf(0));
		Page pickList = new Page();
		WebElement member = shown();
		when(member.getText()).thenReturn("Beta");
		pickList.script("var missing = wanted.filter", List.of())
				.script("if (out) return [out,", List.of(member, shown()))
				.script("(w.targetInput.children().length === w.targetList.children('li.ui-picklist-item').length);", Boolean.TRUE)
				.script("return w.targetList.children('li.ui-picklist-item').toArray().map", List.of("Alpha"));
		WebElement active = shown();
		when(active.getDomAttribute("aria-controls")).thenReturn("ov");
		Page vue = new Page().ignoreOthers();
		vue.script("return grid ? grid.querySelector('.p-datatable-thead .p-column-filter-menu-button-active') : null;", active)
			.script("(! /-enter-/.test(o.className))) ? true : null", Boolean.TRUE)
			.script("[data-pc-name=filterclearbutton]", shown())
			.script("return (window.sailListFetches > arguments[0])", Boolean.TRUE);
		Page faces = new Page();
		WebElement filter = faces.element("c:filter");
		when(filter.getTagName()).thenReturn("input");
		faces.script("if (s) return ['combo',", List.of("text", "c"))
				.script("(window.sailFiltersAnswered || []).some(", Boolean.TRUE);

		assertAll(() -> assertMessage("Could not set slider s to 5 (range 0.0 to 10.0, step 1.0): it shows 0.0", () -> slider.use().slider("s", "5")),
					() -> verify(handle, times(1000)).sendKeys(org.openqa.selenium.Keys.ARROW_RIGHT),
					() -> assertMessage("The pick list p has members [Alpha] instead of [Beta]", () -> pickList.use().pickList("p", List.of("Beta"))),
					() -> assertEquals(1000, vue.use().vueListGridClearFilters("g")),
					() -> assertEquals(1000, faces.use().facesListGridClearFilters("g", null)));
	}

	/**
	 * A check box that never shows a value fails; typing over a field with empty text deletes its text; a combo filter
	 * is chosen from with its drop down, and its filter request waited for.
	 */
	@Test
	@SuppressWarnings("static-method")
	void lastGuardsHold() {
		Page page = new Page();
		page.element("c");
		page.element("c_input");
		WebElement field = page.element("t");
		page.element("m");
		page.element("m_label");
		page.element("m_panel");
		WebElement option = page.element("m_1");
		page.script("getCheckboxValue", arguments -> null)
			.script("var s = document.getElementById(arguments[0] + '_input'); if (! s) return null;", List.of("0", "", ""))
			.script("return ((! w) || (! w.panel) || (! w.panel.is(':visible'))) ? true : null;", Boolean.TRUE)
			.script("(window.sailUnloading === true);", inTurn(Boolean.FALSE, Boolean.TRUE));

		page.selenide.facesListGridChooseFilter("m", null, 1);

		assertAll(() -> verify(option).click(),
					() -> assertEquals(2, page.ran("(window.sailUnloading === true);")),
					() -> assertMessage("Could not set checkbox to true", () -> page.selenide.checkbox(new PrimeFacesCheckboxCommand("c", Boolean.TRUE))),
					() -> assertTrue(page.selenide.typeOver("t", "")),
					() -> verify(field).sendKeys(org.openqa.selenium.Keys.BACK_SPACE.toString()));
	}
}
