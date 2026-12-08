package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.InOrder;
import org.mockito.stubbing.OngoingStubbing;
import org.openqa.selenium.By;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.NoSuchElementException;
import org.openqa.selenium.StaleElementReferenceException;
import org.openqa.selenium.TimeoutException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.opentest4j.AssertionFailedError;
import org.skyve.domain.messages.DomainException;

/**
 * Unit tests of {@link PrimeFacesSelenium}, the base of the Java tests the Control Panel generates, with a mocked driver.
 * A missing element costs the settings' timeout, which the tests set short.
 */
class PrimeFacesSeleniumTest {
	/**
	 * Every view has the messages element, shown even when empty, and a Save puts a "Saved" information message in it:
	 * only an error or fatal message is a failure.
	 */
	@Test
	@SuppressWarnings("static-method")
	void onlyErrorAndFatalMessagesAreUnsuccessful() {
		assertAll(() -> assertTrue(withMessages("").verifySuccess(), "no message"),
					() -> assertTrue(withMessages("<div class=\"ui-messages-info ui-corner-all\"><ul><li>Saved</li></ul></div>").verifySuccess(),
										"an information message"),
					() -> assertFalse(withMessages("<div class=\"ui-messages-error ui-corner-all\"><ul><li>Required</li></ul></div>").verifySuccess(),
										"an error message"),
					() -> assertFalse(withMessages("<div class=\"ui-messages-fatal ui-corner-all\"><ul><li>Broken</li></ul></div>").verifySuccess(),
										"a fatal message"));
	}

	/**
	 * A gesture on an element that is not on the page, is hidden or is disabled fails the test, naming the element,
	 * rather than doing nothing, so a generated test cannot pass without doing what its script says.
	 */
	@Test
	@SuppressWarnings("static-method")
	void gesturesOnMissingHiddenOrDisabledElementsFail() {
		WebElement hidden = element(false, true, null, null);
		WebElement disabled = element(true, false, null, null);
		WebElement disabledAttribute = element(true, true, "disabled", null);
		WebElement disabledStyle = element(true, true, null, "ui-button ui-state-disabled");
		WebElement readOnly = readOnly();
		WebDriver driver = mock(WebDriver.class);
		when(driver.getCurrentUrl()).thenReturn("http://localhost/skyve/?a=e");
		when(driver.findElement(By.id("missing"))).thenThrow(new NoSuchElementException("missing"));
		when(driver.findElement(By.id("hidden"))).thenReturn(hidden);
		when(driver.findElement(By.id("disabled"))).thenReturn(disabled);
		when(driver.findElement(By.id("disabledAttribute"))).thenReturn(disabledAttribute);
		when(driver.findElement(By.id("disabledStyle"))).thenReturn(disabledStyle);
		when(driver.findElement(By.id("readOnly"))).thenReturn(readOnly);
		PrimeFacesSelenium selenium = new PrimeFacesSelenium();
		selenium.driver = driver;
		selenium.settings = timeoutSeconds(1);

		assertAll(() -> assertMessage("#missing is not on the page http://localhost/skyve/?a=e", () -> selenium.button("missing", true, false)),
					() -> assertMessage("#hidden is not displayed on http://localhost/skyve/?a=e", () -> selenium.text("hidden", "x")),
					() -> assertMessage("#disabled is disabled on http://localhost/skyve/?a=e", () -> selenium.radio("disabled", 0)),
					() -> assertMessage("#disabledAttribute is disabled", () -> selenium.selectOne("disabledAttribute", 0)),
					() -> assertMessage("#disabledStyle is disabled", () -> selenium.listGridButton("disabledStyle", "x", false)),
					() -> assertMessage("#readOnly is read only", () -> selenium.text("readOnly", "x")));
	}

	/**
	 * The assertions are JUnit 5's, so a generated test needs no JUnit 4.
	 */
	@Test
	@SuppressWarnings("static-method")
	void assertionsAreJUnit5s() {
		PrimeFacesSelenium selenium = withMessages("<div class=\"ui-messages-error\"><ul><li>Required</li></ul></div>");
		assertThrows(AssertionFailedError.class, selenium::assertSuccess);
	}

	/**
	 * A lookup waits for its element up to the settings' timeout ({@code sail.timeoutSeconds}), not a fixed second: an
	 * element that a slow page shows at the fifth lookup (the wait looks twice a second, so two seconds in) is found
	 * within a 30 second timeout, and a missing element is given up on, with no answer, once the timeout has passed.
	 * Nothing here measures time, so a slow machine cannot break it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void lookupsWaitForTheSettingsTimeout() {
		WebElement late = element(true, true, null, null);
		AtomicInteger lookups = new AtomicInteger();
		WebDriver driver = mock(WebDriver.class);
		when(driver.findElement(By.id("late"))).thenAnswer(invocation -> {
			if (lookups.incrementAndGet() < 5) {
				throw new NoSuchElementException("late");
			}
			return late;
		});
		when(driver.findElement(By.id("missing"))).thenThrow(new NoSuchElementException("missing"));
		PrimeFacesSelenium selenium = new PrimeFacesSelenium();
		selenium.driver = driver;
		selenium.settings = timeoutSeconds(30);
		WebElement found = selenium.byId("late");
		selenium.settings = timeoutSeconds(1);
		WebElement missing = selenium.byId("missing");

		assertAll(() -> assertSame(late, found, "the late element"),
					() -> assertEquals(5, lookups.get(), "the lookup tried again until the element was there"),
					() -> assertNull(missing, "no missing element"));
	}

	/**
	 * A button that goes to another page waits for the page by its view state, and pauses for nothing else: with the
	 * view state changed at the first check, it returns after that one check, and it never sleeps (a sleep on a thread
	 * whose interrupt flag is set would end at once and clear the flag). No time is measured.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRedirectButtonWaitsOnlyForThePage() {
		WebElement button = element(true, true, null, null);
		WebElement before = viewState("before");
		WebElement after = viewState("after");
		WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
		when(driver.findElement(By.id("go"))).thenReturn(button);
		List<WebElement> beforeState = List.of(before);
		List<WebElement> afterState = List.of(after);
		when(driver.findElements(By.name("jakarta.faces.ViewState"))).thenReturn(beforeState).thenReturn(afterState);
		when(driver.findElement(By.name("jakarta.faces.ViewState"))).thenReturn(before, after);
		when(((JavascriptExecutor) driver).executeScript("return document.readyState")).thenReturn("complete");
		PrimeFacesSelenium selenium = new PrimeFacesSelenium();
		selenium.driver = driver;
		selenium.settings = timeoutSeconds(1);

		boolean stillInterrupted;
		try {
			Thread.currentThread().interrupt();
			selenium.redirectButton("go", false);
		}
		finally {
			stillInterrupted = Thread.interrupted(); // reads and clears the flag
		}

		// the view state is read once before the click, then once by the one condition check
		assertAll(() -> assertTrue(stillInterrupted, "nothing slept"),
					() -> verify(driver, times(2)).findElements(By.name("jakarta.faces.ViewState")),
					() -> verify((JavascriptExecutor) driver, times(1)).executeScript("return document.readyState"));
	}

	/**
	 * Signing in opens the base URL, types the customer (when one is given), the user and the password into their fields,
	 * ticks Remember me (with a click on its label, as the box itself is hidden) when asked, and submits the form.
	 */
	@Test
	@SuppressWarnings("static-method")
	void loginTypesTheCredentialsAndTicksRememberMe() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement customer = page.element(By.name("customer"));
		WebElement user = page.element(By.name("user"));
		WebElement password = page.element(By.name("password"));
		WebElement submit = page.element(By.cssSelector("input[type=\"submit\"]"));
		WebElement remember = page.element(By.id("remember"));
		WebElement rememberLabel = page.element(By.cssSelector("label[for=\"remember\"]"));
		when(Boolean.valueOf(remember.isSelected())).thenReturn(Boolean.FALSE, Boolean.TRUE);

		page.selenium.login("demo", "admin", "secret", Boolean.TRUE);

		InOrder order = inOrder(page.driver, customer, user, password, rememberLabel, submit);
		assertAll(() -> order.verify(page.driver).get(BASE_URL),
					() -> order.verify(customer).sendKeys("demo"),
					() -> order.verify(user).click(),
					() -> order.verify(user).sendKeys("admin"),
					() -> order.verify(password).sendKeys("secret"),
					() -> order.verify(rememberLabel).click(),
					() -> order.verify(submit).click());
	}

	/**
	 * Without a customer the page's customer field is left alone, and without a Remember me value so is the box.
	 */
	@Test
	@SuppressWarnings("static-method")
	void loginWithoutACustomerOrRememberMeLeavesThoseFieldsAlone() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement user = page.element(By.name("user"));
		WebElement password = page.element(By.name("password"));
		WebElement submit = page.element(By.cssSelector("input[type=\"submit\"]"));

		page.selenium.login("admin", "secret");

		assertAll(() -> verify(user).sendKeys("admin"),
					() -> verify(password).sendKeys("secret"),
					() -> verify(submit).click(),
					() -> verify(page.driver, never()).findElement(By.name("customer")),
					() -> verify(page.driver, never()).findElement(By.id("remember")));
	}

	/**
	 * Signing out opens the signed out page, and waits while it loads.
	 */
	@Test
	@SuppressWarnings("static-method")
	void logoutOpensTheSignedOutPage() throws ReflectiveOperationException {
		Page page = new Page();
		when(page.js().executeScript("return document.readyState")).thenReturn("loading").thenReturn("complete");

		page.selenium.logout();

		assertAll(() -> verify(page.driver).get(BASE_URL + "loggedOut"),
					() -> verify(page.js(), times(2)).executeScript("return document.readyState"));
	}

	/**
	 * Opening a page by its URL relative to the base URL waits for the new page's view state.
	 */
	@Test
	@SuppressWarnings("static-method")
	void getOpensTheUrlAndWaitsForTheNewPage() throws ReflectiveOperationException {
		Page page = new Page();
		page.viewStates("before", "after");
		page.readyState("complete");

		page.selenium.get("?a=e&m=admin&d=User");

		assertAll(() -> verify(page.driver).get(BASE_URL + "?a=e&m=admin&d=User"),
					() -> verify(page.driver, times(2)).findElements(By.name("jakarta.faces.ViewState")));
	}

	/**
	 * A tab, and a wizard step, is selected with a click on its link, and then the ajax request's spinner is waited for.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aTabOrStepIsSelectedByItsLink() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement tab = page.element(By.xpath("//a[contains(@href, '#s1:tab1')]"));
		WebElement step = page.element(By.xpath("//a[contains(@href, '#s1:step2')]"));
		WebElement spinner = element(false, true, null, null);
		when(page.driver.findElements(By.id("wheelOfDeath_start"))).thenReturn(List.of(spinner));

		page.selenium.tab("s1:tab1");
		page.selenium.step("s1:step2");

		assertAll(() -> verify(tab).click(),
					() -> verify(step).click(),
					() -> verify(page.driver, times(2)).findElements(By.id("wheelOfDeath_start")));
	}

	/**
	 * A check box is clicked until it shows the value: true from false, and the unknown value (null) of a tri-state
	 * check box from true, through false.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCheckBoxIsClickedUntilItShowsTheValue() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement box = page.element(By.id("box"));
		page.element(By.id("box_input"));
		WebElement triState = page.element(By.id("tri"));
		page.element(By.id("tri_input"));
		when(page.js().executeScript("return window.SKYVE.PF.getCheckboxValue('box')")).thenReturn(Boolean.FALSE, Boolean.TRUE);
		when(page.js().executeScript("return window.SKYVE.PF.getCheckboxValue('tri')")).thenReturn(Boolean.TRUE, Boolean.FALSE, null);

		page.selenium.checkbox("box", Boolean.TRUE);
		page.selenium.checkbox("tri", null);

		assertAll(() -> verify(box, times(1)).click(),
					() -> verify(triState, times(2)).click());
	}

	/**
	 * A check box that does not take the value after two clicks fails the step, and an element with no check box input is
	 * not a check box.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCheckBoxThatDoesNotTakeTheValueFails() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement stuck = page.element(By.id("stuck"));
		page.element(By.id("stuck_input"));
		page.element(By.id("stuckTri"));
		page.element(By.id("stuckTri_input"));
		page.element(By.id("plain"));
		when(page.driver.findElement(By.id("plain_input"))).thenThrow(new NoSuchElementException("plain_input"));
		when(page.js().executeScript("return window.SKYVE.PF.getCheckboxValue('stuck')")).thenReturn(Boolean.FALSE);
		when(page.js().executeScript("return window.SKYVE.PF.getCheckboxValue('stuckTri')")).thenReturn(Boolean.TRUE);

		IllegalStateException notTrue = assertThrows(IllegalStateException.class, () -> page.selenium.checkbox("stuck", Boolean.TRUE));
		IllegalStateException notUnknown = assertThrows(IllegalStateException.class, () -> page.selenium.checkbox("stuckTri", null));
		assertAll(() -> assertEquals("Could not set checkbox to true", notTrue.getMessage()),
					() -> assertEquals("Could not set checkbox to null or unknown value", notUnknown.getMessage()),
					() -> verify(stuck, times(2)).click(),
					() -> assertMessage("#plain is not a check box (it has no input) on " + BASE_URL, () -> page.selenium.checkbox("plain", Boolean.TRUE)));
	}

	/**
	 * Text replaces what a field had, a null value clears it, and an input that a response made stale is found again.
	 */
	@Test
	@SuppressWarnings("static-method")
	void textReplacesTheFieldsTextAndFindsAStaleFieldAgain() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement field = page.element(By.id("name"));
		WebElement stale = element(true, true, null, null);
		WebElement fresh = element(true, true, null, null);
		when(page.driver.findElement(By.id("lookup_input"))).thenReturn(stale, fresh);
		doThrow(new StaleElementReferenceException("re-rendered")).when(stale).clear();

		page.selenium.text("name", null);
		page.selenium._input("lookup", "Smith");

		assertAll(() -> verify(field).clear(),
					() -> verify(field).sendKeys(""),
					() -> verify(stale).clear(),
					() -> verify(fresh).sendKeys("Smith"));
	}

	/**
	 * A radio button's option is clicked by its label.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRadioOptionIsClickedByItsLabel() throws ReflectiveOperationException {
		Page page = new Page();
		page.element(By.id("radio"));
		WebElement option = page.element(By.xpath("//label[@for='radio:2']"));

		page.selenium.radio("radio", 2);

		verify(option).click();
	}

	/**
	 * A select menu is opened with its label, and its option clicked once its panel shows fully (opacity 1); the step
	 * ends when the panel has gone.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSelectMenuOptionIsClickedOnceItsPanelShows() throws ReflectiveOperationException {
		Page page = new Page();
		page.element(By.id("combo"));
		WebElement label = page.element(By.id("combo_label"));
		WebElement panel = element(true, true, null, null);
		when(panel.getAttribute("opacity")).thenReturn("1");
		when(page.driver.findElement(By.id("combo_panel"))).thenReturn(panel, panel, panel, panel)
														.thenThrow(new NoSuchElementException("closed"));
		when(page.driver.findElements(By.id("combo_panel"))).thenReturn(List.of(panel)).thenReturn(List.of());
		WebElement option = page.element(By.id("combo_3"));

		page.selenium.selectOne("combo", 3);

		InOrder order = inOrder(label, page.js(), option);
		assertAll(() -> order.verify(label).click(),
					() -> order.verify(page.js()).executeScript("arguments[0].scrollIntoView()", option),
					() -> order.verify(option).click());
	}

	/**
	 * A select menu option that is not on the page fails the step, naming it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aMissingSelectMenuOptionFails() throws ReflectiveOperationException {
		Page page = new Page();
		page.element(By.id("combo"));
		page.element(By.id("combo_label"));
		WebElement panel = element(true, true, null, null);
		when(panel.getAttribute("opacity")).thenReturn("1");
		when(page.driver.findElement(By.id("combo_panel"))).thenReturn(panel);
		when(page.driver.findElements(By.id("combo_panel"))).thenReturn(List.of(panel));
		when(page.driver.findElement(By.id("combo_9"))).thenThrow(new NoSuchElementException("combo_9"));

		assertMessage("#combo has no option 9 to pick on " + BASE_URL, () -> page.selenium.selectOne("combo", 9));
	}

	/**
	 * An ajax button waits for its request's spinner; a button that goes to another page waits for the page's new view
	 * state; either answers the confirmation first when asked to.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aButtonAnswersItsConfirmationAndWaitsForItsResponse() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement save = page.element(By.id("save"));
		WebElement delete = page.element(By.id("delete"));
		WebElement ok = page.element(By.id("confirmOK"));
		// read before the save, before the delete, then the delete's new page
		page.viewStates("v1", "v2", "v3");
		page.readyState("complete");

		page.selenium.button("save", true, true);
		page.selenium.button("delete", false, false);

		InOrder order = inOrder(save, ok, delete);
		assertAll(() -> order.verify(save).click(),
					() -> order.verify(ok).click(),
					() -> order.verify(delete).click(),
					() -> verify(page.driver).findElements(By.id("wheelOfDeath_start")),
					() -> verify(page.js()).executeScript("return document.readyState"));
	}

	/**
	 * A button that goes to another page answers its confirmation when asked to.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRedirectButtonAnswersItsConfirmation() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement delete = page.element(By.id("delete"));
		WebElement ok = page.element(By.id("confirmOK"));
		page.viewStates("before", "after");
		page.readyState("complete");

		page.selenium.redirectButton("delete", true);

		InOrder order = inOrder(delete, ok);
		assertAll(() -> order.verify(delete).click(),
					() -> order.verify(ok).click());
	}

	/**
	 * A confirmation that never shows fails the gesture once its short wait is up.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aConfirmationThatNeverShowsFails() throws ReflectiveOperationException {
		Page page = new Page();
		when(page.driver.findElement(By.id("confirmOK"))).thenThrow(new NoSuchElementException("confirmOK"));

		assertThrows(TimeoutException.class, page.selenium::confirm);
	}

	/**
	 * Waiting for a new page fails, rather than waiting on, when reading the page throws something other than a stale
	 * element.
	 */
	@Test
	@SuppressWarnings("static-method")
	void waitingForANewPageFailsWhenThePageCannotBeRead() throws ReflectiveOperationException {
		Page page = new Page();
		when(page.driver.findElements(By.name("jakarta.faces.ViewState"))).thenThrow(new WebDriverException("the browser has gone"));

		WebDriverException e = assertThrows(WebDriverException.class, () -> page.selenium.waitForFullPageResponse("before"));
		assertTrue(e.getMessage().startsWith("the browser has gone"), e::getMessage);
	}

	/**
	 * A lookup description's row is picked from the drop down that its button opens; a search is typed into its input
	 * and the first suggestion picked.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aLookupDescriptionPicksARowOrTheFirstSuggestion() throws ReflectiveOperationException {
		Page page = new Page();
		page.element(By.id("lookup"));
		WebElement dropDown = page.element(By.xpath("//span[@id='lookup']/button"));
		page.element(By.xpath("//*[@id='lookup_panel']"));
		WebElement row = page.element(By.xpath("//*[@id='lookup_panel']//ul/li[3]"));
		WebElement input = page.element(By.id("lookup_input"));
		WebElement first = page.element(By.xpath("//*[@id='lookup_panel']//ul/li"));

		page.selenium.lookupDescription("lookup", 2);
		page.selenium.lookupDescription("lookup", "Smi");

		assertAll(() -> verify(dropDown).click(),
					() -> verify(row).click(),
					() -> verify(input).sendKeys("Smi"),
					() -> verify(first).click());
	}

	/**
	 * A data grid's or list grid's button is clicked, waiting for an ajax response or a new page; a row is clicked by its
	 * first cell.
	 */
	@Test
	@SuppressWarnings("static-method")
	void gridButtonsAndRowsAreClicked() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement dataGrid = page.element(By.id("dg"));
		WebElement list = page.element(By.id("lg"));
		WebElement add = page.element(By.id("dg:add"));
		WebElement zoom = page.element(By.id("lg:0:zoom"));
		WebElement dataCell = element(true, true, null, null);
		WebElement listCell = element(true, true, null, null);
		when(dataGrid.findElement(By.xpath(".//tr[2]/td"))).thenReturn(dataCell);
		when(list.findElement(By.xpath(".//tr[1]/td"))).thenReturn(listCell);
		// read before the data grid's button, before the list's, then the list's new page
		page.viewStates("v1", "v2", "v3");
		page.readyState("complete");

		page.selenium.dataGridButton("dg", "dg:add", true);
		page.selenium.listGridButton("lg", "lg:0:zoom", false);
		page.selenium.dataGridSelect("dg", 1);
		page.selenium.listGridSelect("lg", 0);

		assertAll(() -> verify(add).click(),
					() -> verify(zoom).click(),
					() -> verify(dataCell).click(),
					() -> verify(listCell).click());
	}

	/**
	 * A failure is an error or fatal message, containing the text when one is given; an information message, or no
	 * messages, is not.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aFailureIsAnErrorMessageContainingTheText() {
		PrimeFacesSelenium error = withMessages("<div class=\"ui-messages-error\"><ul><li>Name is required</li></ul></div>");
		PrimeFacesSelenium info = withMessages("<div class=\"ui-messages-info\"><ul><li>Saved</li></ul></div>");
		assertAll(() -> assertTrue(error.verifyFailure(), "any error"),
					() -> assertTrue(error.verifyFailure("Name is required"), "the error"),
					() -> assertFalse(error.verifyFailure("Code is required"), "another error"),
					() -> assertFalse(info.verifyFailure(), "an information message"),
					() -> assertThrows(AssertionFailedError.class, info::assertFailure),
					() -> assertThrows(AssertionFailedError.class, () -> info.assertFailure("Saved")),
					() -> error.assertFailure("required"),
					() -> error.assertFailure(),
					() -> info.assertSuccess());
	}

	/**
	 * A page with no messages element (a page that is not a view) fails nothing and shows no failure.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aPageWithNoMessagesHasNeitherSuccessNorFailureMessages() {
		PrimeFacesSelenium selenium = new PrimeFacesSelenium();
		selenium.driver = mock(WebDriver.class);
		assertAll(() -> assertTrue(selenium.verifySuccess()),
					() -> assertFalse(selenium.verifyFailure()),
					() -> assertNull(selenium.getViewState()));
	}

	/**
	 * A script runs in the page, and then its ajax request is waited for.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aScriptRunsInThePage() throws ReflectiveOperationException {
		Page page = new Page();

		page.selenium.execute("SKYVE.PF.rerender()");

		InOrder order = inOrder(page.js(), page.driver);
		assertAll(() -> order.verify(page.js()).executeScript("SKYVE.PF.rerender()"),
					() -> order.verify(page.driver).findElements(By.id("wheelOfDeath_start")));
	}

	/**
	 * A pause sleeps; an interrupted pause fails the step, keeping the interruption as its cause.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anInterruptedPauseFails() {
		PrimeFacesSelenium selenium = new PrimeFacesSelenium();
		selenium.pause(0);
		selenium.trace("a comment");
		DomainException e;
		try {
			Thread.currentThread().interrupt();
			e = assertThrows(DomainException.class, () -> selenium.pause(60_000));
		}
		finally {
			Thread.interrupted(); // clears the flag, should the sleep not have
		}
		assertTrue(e.getCause() instanceof InterruptedException, () -> String.valueOf(e.getCause()));
	}

	/**
	 * A click that something covers is tried again after scrolling the element into view, then after scrolling to the top
	 * of the page, then after scrolling to its bottom.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCoveredClickIsTriedAgainAfterScrolling() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement intoView = element(true, true, null, null);
		doThrow(new WebDriverException("covered")).doNothing().when(intoView).click();
		WebElement top = element(true, true, null, null);
		doThrow(new WebDriverException("covered")).doThrow(new WebDriverException("covered")).doNothing().when(top).click();
		WebElement bottom = element(true, true, null, null);
		doThrow(new WebDriverException("covered")).doThrow(new WebDriverException("covered")).doThrow(new WebDriverException("covered"))
				.doNothing().when(bottom).click();

		page.selenium.click(intoView);
		page.selenium.click(top);
		page.selenium.click(bottom);

		assertAll(() -> verify(intoView, times(2)).click(),
					() -> verify(top, times(3)).click(),
					() -> verify(bottom, times(4)).click(),
					() -> verify(page.js()).executeScript("arguments[0].scrollIntoView(true);", intoView),
					() -> verify(page.js(), times(2)).executeScript("javascript:window.scrollTo(0, 0)"),
					() -> verify(page.js()).executeScript("javascript:window.scrollTo(0, 999999)"));
	}

	/**
	 * Elements are found by class, CSS selector, XPath and name; a class or selector that matches nothing finds an empty
	 * list.
	 */
	@Test
	@SuppressWarnings("static-method")
	void elementsAreFoundByClassSelectorXpathAndName() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement found = element(true, true, null, null);
		when(page.driver.findElements(By.className("ui-button"))).thenReturn(List.of(found));
		when(page.driver.findElements(By.cssSelector(".ui-button"))).thenReturn(List.of(found));
		when(page.driver.findElements(By.className("gone"))).thenReturn(List.of());
		when(page.driver.findElements(By.cssSelector(".gone"))).thenReturn(List.of());
		WebElement byXpath = page.element(By.xpath("//div"));
		WebElement byName = page.element(By.name("user"));

		assertAll(() -> assertEquals(List.of(found), page.selenium.byClass("ui-button")),
					() -> assertEquals(List.of(found), page.selenium.byCss(".ui-button")),
					() -> assertEquals(List.of(), page.selenium.byClass("gone")),
					() -> assertEquals(List.of(), page.selenium.byCss(".gone")),
					() -> assertSame(byXpath, page.selenium.byXpath("//div")),
					() -> assertSame(byName, page.selenium.byName("user")));
	}

	/**
	 * A check box with no value yet is clicked to take a value, and one that already shows the unknown value is left alone.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCheckBoxWithNoValueIsClickedOnlyForAValue() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement box = page.element(By.id("box"));
		page.element(By.id("box_input"));
		WebElement tri = page.element(By.id("tri"));
		page.element(By.id("tri_input"));
		when(page.js().executeScript("return window.SKYVE.PF.getCheckboxValue('box')")).thenReturn(null, Boolean.FALSE);
		when(page.js().executeScript("return window.SKYVE.PF.getCheckboxValue('tri')")).thenReturn(null);

		page.selenium.checkbox("box", Boolean.FALSE);
		page.selenium.checkbox("tri", null);

		assertAll(() -> verify(box, times(1)).click(),
					() -> verify(tri, never()).click());
	}

	/**
	 * A check box that never shows a value cannot be set to one.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aCheckBoxThatNeverShowsAValueFails() throws ReflectiveOperationException {
		Page page = new Page();
		page.element(By.id("box"));
		page.element(By.id("box_input"));
		when(page.js().executeScript("return window.SKYVE.PF.getCheckboxValue('box')")).thenReturn(null);

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> page.selenium.checkbox("box", Boolean.TRUE));
		assertEquals("Could not set checkbox to true", e.getMessage());
	}

	/**
	 * A select menu's option that is disabled cannot be picked; an element with other style classes is not disabled.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aDisabledSelectMenuOptionFails() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement combo = element(true, true, null, "ui-selectonemenu ui-widget");
		when(page.driver.findElement(By.id("combo"))).thenReturn(combo);
		page.element(By.id("combo_label"));
		WebElement panel = element(true, true, null, null);
		when(panel.getAttribute("opacity")).thenReturn("1");
		when(page.driver.findElement(By.id("combo_panel"))).thenReturn(panel);
		when(page.driver.findElements(By.id("combo_panel"))).thenReturn(List.of(panel));
		WebElement option = element(true, false, null, null);
		when(page.driver.findElement(By.id("combo_1"))).thenReturn(option);

		assertMessage("#combo has no option 1 to pick on " + BASE_URL, () -> page.selenium.selectOne("combo", 1));
	}

	/**
	 * A messages element that is hidden shows no message: no failure, and success.
	 */
	@Test
	@SuppressWarnings("static-method")
	void hiddenMessagesAreNoMessages() {
		WebElement messages = mock(WebElement.class);
		WebDriver driver = mock(WebDriver.class);
		when(driver.findElements(By.id("messages"))).thenReturn(List.of(messages));
		PrimeFacesSelenium selenium = new PrimeFacesSelenium();
		selenium.driver = driver;
		assertAll(() -> assertTrue(selenium.verifySuccess()),
					() -> assertFalse(selenium.verifyFailure()),
					() -> assertTrue(withMessages("<div class=\"ui-messages-fatal\"><ul><li>Broken</li></ul></div>").verifyFailure("Broken")));
	}

	/**
	 * A new page is waited for while its view state cannot be read or is the old page's, and while it is loading.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aNewPageIsWaitedForWhileItLoads() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement after = viewState("after");
		WebElement before = viewState("before");
		// The wait reads the view state once per check
		when(page.driver.findElements(By.name("jakarta.faces.ViewState"))).thenReturn(List.of())
																			.thenReturn(List.of(before))
																			.thenReturn(List.of(before))
																			.thenReturn(List.of(after));
		when(page.js().executeScript("return document.readyState")).thenReturn("loading", "complete");

		page.selenium.waitForFullPageResponse("before");

		verify(page.js(), times(2)).executeScript("return document.readyState");
	}

	/**
	 * A view state that goes between checks (the old page being replaced) is waited past: each check reads the view
	 * state once, so a check never compares a view state other than the one it read.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aViewStateThatGoesWhileTheNewPageIsWaitedForIsReadOncePerCheck() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement before = viewState("before");
		WebElement after = viewState("after");
		when(page.driver.findElements(By.name("jakarta.faces.ViewState"))).thenReturn(List.of(before))
																			.thenReturn(List.of())
																			.thenReturn(List.of(after));
		page.readyState("complete");

		page.selenium.waitForFullPageResponse("before");

		verify(page.driver, times(3)).findElements(By.name("jakarta.faces.ViewState"));
	}

	/**
	 * A shown messages element whose content cannot be read fails the check, rather than passing it unread.
	 */
	@Test
	@SuppressWarnings("static-method")
	void unreadableMessagesAreNotSuccess() {
		PrimeFacesSelenium selenium = withMessages(null);

		IllegalStateException e = assertThrows(IllegalStateException.class, selenium::verifySuccess);

		assertEquals("The messages element on the page has no innerHTML", e.getMessage());
	}

	/**
	 * With no settings, an element is looked for for the default timeout, and one on the page is found at once.
	 */
	@Test
	@SuppressWarnings("static-method")
	void withNoSettingsAnElementOnThePageIsFound() throws ReflectiveOperationException {
		Page page = new Page();
		WebElement element = page.element(By.id("here"));
		page.selenium.settings = null;

		assertSame(element, page.selenium.byId("here"));
	}

	/** The base URL the tests' pages are under. */
	private static final String BASE_URL = "http://localhost:1/skyve/";

	/**
	 * A page in a mocked browser: a driver that runs scripts, behind a {@link PrimeFacesSelenium} with a short timeout and
	 * the base URL.
	 */
	private static final class Page {
		/** The browser. */
		final WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
		/** The driver under test. */
		final PrimeFacesSelenium selenium = new PrimeFacesSelenium();

		/** Points the driver at the browser, with a short timeout and the base URL. */
		Page() throws ReflectiveOperationException {
			when(driver.getCurrentUrl()).thenReturn(BASE_URL);
			selenium.driver = driver;
			selenium.settings = timeoutSeconds(1);
			// startBrowser() sets the base URL as it starts a real browser: set it as that would
			Field baseUrl = PrimeFacesSelenium.class.getDeclaredField("baseUrl");
			baseUrl.setAccessible(true);
			baseUrl.set(selenium, BASE_URL);
		}

		/** Returns the browser's script runner. */
		JavascriptExecutor js() {
			return (JavascriptExecutor) driver;
		}

		/** Puts a shown, enabled element on the page. */
		WebElement element(By locator) {
			WebElement result = PrimeFacesSeleniumTest.element(true, true, null, null);
			when(driver.findElement(locator)).thenReturn(result);
			return result;
		}

		/** Gives the page these view states, one per read, the last one from then on. */
		void viewStates(String... states) {
			// the elements are made (and stubbed) before the driver is stubbed to return them
			List<List<WebElement>> elements = new ArrayList<>(states.length);
			for (String state : states) {
				elements.add(List.of(viewState(state)));
			}
			OngoingStubbing<List<WebElement>> stubbing = when(driver.findElements(By.name("jakarta.faces.ViewState")));
			for (List<WebElement> element : elements) {
				stubbing = stubbing.thenReturn(element);
			}
		}

		/** Gives the page the ready state. */
		void readyState(String state) {
			when(js().executeScript("return document.readyState")).thenReturn(state);
		}
	}

	/**
	 * Returns a view state element with the value.
	 */
	private static WebElement viewState(String value) {
		WebElement result = element(true, true, null, null);
		when(result.getDomProperty("value")).thenReturn(value);
		return result;
	}

	/**
	 * Returns settings with the timeout and nothing else.
	 */
	private static SailSettings timeoutSeconds(long seconds) {
		return SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().timeoutSeconds(seconds).layer()));
	}

	/**
	 * Asserts that a gesture fails an assertion, with a message starting as expected.
	 */
	private static void assertMessage(String expected, Executable gesture) {
		AssertionError e = assertThrows(AssertionError.class, gesture);
		assertTrue(e.getMessage().startsWith(expected), e::getMessage);
	}

	/**
	 * Returns an element, shown and enabled or not, with its disabled and class attributes.
	 */
	private static WebElement element(boolean displayed, boolean enabled, String disabled, String classes) {
		WebElement result = mock(WebElement.class);
		when(Boolean.valueOf(result.isDisplayed())).thenReturn(Boolean.valueOf(displayed));
		when(Boolean.valueOf(result.isEnabled())).thenReturn(Boolean.valueOf(enabled));
		when(result.getDomAttribute("disabled")).thenReturn(disabled);
		when(result.getDomAttribute("class")).thenReturn(classes);
		return result;
	}

	/**
	 * Returns a shown, enabled, read only element.
	 */
	private static WebElement readOnly() {
		WebElement result = element(true, true, null, null);
		when(result.getDomAttribute("readonly")).thenReturn("readonly");
		return result;
	}

	/**
	 * Returns a PrimeFacesSelenium whose page shows the messages element with the given content.
	 */
	private static PrimeFacesSelenium withMessages(String innerHTML) {
		WebElement messages = mock(WebElement.class);
		when(Boolean.valueOf(messages.isDisplayed())).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(messages.isEnabled())).thenReturn(Boolean.TRUE);
		when(messages.getDomProperty("innerHTML")).thenReturn(innerHTML);
		WebDriver driver = mock(WebDriver.class);
		when(driver.findElements(By.id("messages"))).thenReturn(List.of(messages));
		when(driver.findElement(By.id("messages"))).thenReturn(messages);
		PrimeFacesSelenium result = new PrimeFacesSelenium();
		result.driver = driver;
		return result;
	}
}
