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
	 * not on the page); each script is answered by the latest answer whose fragment it contains, or null; the page is
	 * idle, nothing covers an element, and a new page has loaded.
	 */
	private static final class Page {
		/** The page's elements by their locators. */
		private final Map<By, WebElement> elements = new HashMap<>();
		/** Each script fragment with its answer, latest first. */
		private final List<Map.Entry<String, Function<Object[], Object>>> scripts = new ArrayList<>();
		/** The scripts the page has run, in order. */
		final List<String> ran = new ArrayList<>();
		/** The browser. */
		final WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class, Interactive.class)
																		.defaultAnswer(this::answer));
		/** The driver under test. */
		final PrimeFacesSelenide selenide = new PrimeFacesSelenide();

		/** Makes the page Selenide's browser, with a short timeout. */
		Page() {
			selenide.driver = driver;
			selenide.settings = SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().timeoutSeconds(1).layer()));
			WebDriverRunner.setWebDriver(driver);
			script("if (document.readyState !== 'complete') return false;", Boolean.TRUE);
			script("if ((r.width === 0) && (r.height === 0)) return true;", Boolean.TRUE);
			script("return (! window.sailPage) && document.readyState === 'complete';", Boolean.TRUE);
		}

		/** Answers a script containing the fragment with the result. */
		Page script(String fragment, Object result) {
			return script(fragment, arguments -> result);
		}

		/** Answers a script containing the fragment with what the function makes of its arguments. */
		Page script(String fragment, Function<Object[], Object> result) {
			scripts.add(0, Map.entry(fragment, result));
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

		/** Counts the scripts the page has run that contain the fragment. */
		long ran(String fragment) {
			return ran.stream().filter(s -> s.contains(fragment)).count();
		}

		/** Answers the browser's calls: scripts by their fragments, elements by their locators. */
		private Object answer(InvocationOnMock invocation) throws Throwable {
			String name = invocation.getMethod().getName();
			Object[] arguments = invocation.getArguments();
			if ("executeScript".equals(name)) {
				String script = (String) arguments[0];
				ran.add(script);
				for (Map.Entry<String, Function<Object[], Object>> entry : scripts) {
					if (script.contains(entry.getKey())) {
						return entry.getValue().apply(arguments);
					}
				}
				return null;
			}
			if ("findElement".equals(name)) {
				WebElement result = elements.get(arguments[0]);
				if (result == null) {
					throw new NoSuchElementException(String.valueOf(arguments[0]));
				}
				return result;
			}
			if ("findElements".equals(name)) {
				WebElement result = elements.get(arguments[0]);
				return (result == null) ? List.of() : List.of(result);
			}
			return Answers.RETURNS_DEFAULTS.answer(invocation);
		}
	}

	/**
	 * Returns an element that is shown and enabled.
	 */
	private static WebElement shown() {
		WebElement result = mock(WebElement.class);
		when(Boolean.valueOf(result.isDisplayed())).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(result.isEnabled())).thenReturn(Boolean.TRUE);
		return result;
	}

	/**
	 * Returns answers that give each result in turn, then the last one from then on (a page that changes as it is
	 * polled); a result that is a runtime exception is thrown.
	 */
	private static Function<Object[], Object> inTurn(Object... results) {
		AtomicInteger next = new AtomicInteger();
		return arguments -> {
			Object result = results[Math.min(next.getAndIncrement(), results.length - 1)];
			if (result instanceof RuntimeException e) {
				throw e;
			}
			return result;
		};
	}

	/**
	 * Asserts that a gesture fails with an illegal state, with a message starting as expected.
	 */
	private static void assertMessage(String expected, Executable gesture) {
		IllegalStateException e = assertThrows(IllegalStateException.class, gesture);
		assertTrue(e.getMessage().startsWith(expected), e::getMessage);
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
		Page page = new Page();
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
					.script("skyveQuestionMessage", "Sure?");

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
		Page succeeded = new Page();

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
		Page covered = new Page();
		WebElement button = covered.element("b");
		doThrow(new WebDriverException("Other element would receive the click\nmore detail")).when(button).click();
		covered.script("the fixed action bar is", "<button id=b> at [0,0 10x10]");

		WebElement gone = shown();
		doThrow(new WebDriverException("gone")).when(gone).click();
		Page stale = new Page();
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
		page.script("var r = rows[arguments[1]]; return r ? r.querySelector('td') : null;", arguments -> Integer.valueOf(0).equals(arguments[2]) ? cell : null)
			.script("return r.classList.contains('p-highlight')", arguments -> Integer.valueOf(0).equals(arguments[2]) ? Boolean.TRUE : null);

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
					() -> assertMessage("Cannot move a member of pick list p: it is not on the page", () -> new Page().selenide.pickListMove("p", 0, null, 1)),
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
					() -> assertMessage("Cannot move row 1 of g: the grid is not on the page", () -> new Page().selenide.dataGridMove("g", 1, 0)),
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
		Page fetching = new Page();
		fetching.script(vue, Boolean.TRUE).script(spinner, Boolean.TRUE);
		Page fetched = new Page();
		fetched.script(vue, Boolean.TRUE);
		Page table = new Page();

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
		Page page = new Page();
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
		Page page = new Page();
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
		Page page = new Page();
		WebElement item = shown();
		AtomicInteger finds = new AtomicInteger();
		page.script("if (arguments[3] === 'header') return header;", arguments -> ("item".equals(arguments[4]) && (finds.getAndIncrement() == 0)) ? item : null);

		boolean clicked = page.selenide.menu("Admin", List.of(), "Users", true);

		assertAll(() -> assertFalse(clicked),
					() -> assertEquals(2, finds.get()),
					() -> verify(item, never()).click());
	}
}
