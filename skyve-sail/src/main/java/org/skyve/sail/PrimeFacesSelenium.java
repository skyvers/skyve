package org.skyve.sail;

import java.time.Duration;
import java.util.List;

import org.junit.jupiter.api.Assertions;
import org.openqa.selenium.By;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.StaleElementReferenceException;
import org.openqa.selenium.TimeoutException;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.support.ui.ExpectedConditions;
import org.openqa.selenium.support.ui.WebDriverWait;
import org.skyve.domain.messages.DomainException;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/** Drives a PrimeFaces Skyve application in a browser with plain Selenium, for the tests that SAIL generates. */
public class PrimeFacesSelenium extends CrossBrowserSelenium {
	/** Banner line printed around a message that the page shows. */
	private static final String BANNER = "**************";
	/** Heading printed (and asserted) when the page shows an error. */
	private static final String NOT_SUCCESSFUL = "Not successful";
	/** The application's base URL, with which the browser was started. */
	private String baseUrl;

	/**
	 * Creates a driver with no browser. It drives no page until {@link #startBrowser(BrowserConfiguration)} starts one,
	 * which also sets the base URL that {@link #get(String)} opens pages under; {@link #stopBrowser()} quits it.
	 */
	public PrimeFacesSelenium() {
		// the browser and the base URL are set when it starts
	}
	
	@Override
	public void startBrowser(@SuppressWarnings("hiding") BrowserConfiguration configuration, @Nonnull SailSettings resolved) {
		super.startBrowser(configuration, resolved);
		this.baseUrl = resolved.requireBaseUrl();
	}
	
	/**
	 * Opens a page of the application, and waits until the page's view state changes.
	 *
	 * @param url	the URL, relative to the application's base URL
	 */
	public void get(String url) {
		String viewState = getViewState();
		driver.get(baseUrl + url);
		waitForFullPageResponse(viewState);
	}

	/**
	 * Selects a tab by its link.
	 *
	 * @param id	the tab's client id
	 * @throws AssertionError	if the page has no such tab, or it is not displayed or is disabled
	 */
	public void tab(String id) {
		String xpath = String.format("//a[contains(@href, '#%s')]", id);
		click(usable(byXpath(xpath), "tab " + id));
		waitForAjaxResponse();
	}

	/**
	 * Selects a wizard step by its link, as {@link #tab(String)} selects a tab.
	 *
	 * @param id	the step's client id
	 */
	public void step(String id) {
		// a wizard step is selected by its link, like a tab
		tab(id);
	}

	/**
	 * Signs in on the sign in page, which asks for no customer.
	 *
	 * @param username	the user name
	 * @param password	the password
	 * @throws AssertionError	if the page has no field for a value given
	 */
	public void login(String username, String password) {
		login(null, username, password);
	}
	
	/**
	 * Signs in on the sign in page.
	 *
	 * @param customer	the customer, or null if the page asks for none
	 * @param username	the user name
	 * @param password	the password
	 * @throws AssertionError	if the page has no field for a value given
	 */
	public void login(String customer, String username, String password) {
		login(customer, username, password, null);
	}

	/**
	 * Signs in on the sign in page, setting the Remember me box first when asked.
	 *
	 * @param customer	the customer, or null if the page asks for none
	 * @param username	the user name
	 * @param password	the password
	 * @param remember	true to tick the Remember me box, false to untick it, or null to leave it as the page shows it
	 * @throws AssertionError	if the page has no field for a value given
	 * @throws IllegalStateException	if the box does not take the value
	 */
	public void login(@Nullable String customer, @Nonnull String username, @Nonnull String password, @Nullable Boolean remember) {
		driver.get(baseUrl);

		WebElement element = null;
		if (customer != null) {
			element = usable(byName("customer"), "the customer field");
			element.clear();
			element.sendKeys(customer);
		}

		element = usable(byName("user"), "the user field");
		element.click();
		element.clear();
		element.sendKeys(username);

		element = usable(byName("password"), "the password field");
		element.clear();
		element.sendKeys(password);

		if (remember != null) {
			setRememberMe(remember.booleanValue());
		}

		driver.findElement(By.cssSelector("input[type=\"submit\"]")).click();
	}

	/** Signs out by opening the logged out page, and waits for it to load. */
	public void logout() {
		driver.get(baseUrl + "loggedOut");
		WebDriverWait wait = new WebDriverWait(driver, Duration.ofSeconds(10));
		wait.until(d -> ((JavascriptExecutor) d).executeScript("return document.readyState").equals("complete") ? Boolean.TRUE : Boolean.FALSE);
	}

	/**
	 * Sets a check box, clicking it until it shows the value.
	 *
	 * @param id	the check box's client id
	 * @param value	true, false, or null for a tri-state check box's unknown state
	 * @throws AssertionError	if the page has no such check box, or it is not displayed or is disabled
	 * @throws IllegalStateException	if two clicks do not set the value
	 */
	@SuppressWarnings({
		"java:S3776", // one sequence of checks and clicks with the same try-at-most-twice loop for each case
		"java:S5960" // the harness is test support: a failed check must fail the test with a JUnit assertion
	})
	public void checkbox(String id, Boolean value) {
		WebElement element = usable(id);
		if (byId(String.format("%s_input", id)) == null) {
			Assertions.fail("#" + id + " is not a check box (it has no input) on " + driver.getCurrentUrl());
		}
		// check the value and only click if we need a different value
		String js = String.format("return window.SKYVE.PF.getCheckboxValue('%s')", id);
		Boolean checkboxValue = (Boolean) ((JavascriptExecutor) driver).executeScript(js);
		if (value == null) {
			for (int i = 0, l = 2; i < l; i++) { // try at most twice
				if (checkboxValue != null) {
					click(element);
					waitForAjaxResponse();
					checkboxValue = (Boolean) ((JavascriptExecutor) driver).executeScript(js);
				}
			}
			if (checkboxValue != null) {
				throw new IllegalStateException("Could not set checkbox to null or unknown value");
			}
		}
		else {
			for (int i = 0, l = 2; i < l; i++) { // try at most twice
				if ((checkboxValue == null) || (value.booleanValue() != checkboxValue.booleanValue())) {
					click(element);
					waitForAjaxResponse();
					checkboxValue = (Boolean) ((JavascriptExecutor) driver).executeScript(js);
				}
			}
			if ((checkboxValue == null) || (value.booleanValue() != checkboxValue.booleanValue())) {
				throw new IllegalStateException("Could not set checkbox to " + value);
			}
		}
	}

	/**
	 * Enters text in the input of a PrimeFaces widget, the element whose id is the widget's id plus {@code _input}, replacing what it had.
	 *
	 * @param id	the widget's client id (without the {@code _input} suffix)
	 * @param value	the text, or null to clear the field
	 * @throws AssertionError	if the page has no such field, or it is not displayed, is disabled or is read only
	 */
	@SuppressWarnings("java:S100") // named for the _input suffix of the PrimeFaces widget it drives, and called by that name
	public void _input(String id, String value) {
		text(String.format("%s_input", id), value);
	}

	/**
	 * Enters text in a field, replacing what it had.
	 *
	 * @param id	the field's client id
	 * @param value	the text, or null to clear the field
	 * @throws AssertionError	if the page has no such field, or it is not displayed, is disabled or is read only
	 */
	public void text(String id, String value) {
		boolean success = false;
		while (! success) {
			WebElement element = usable(id);
			if (element.getDomAttribute("readonly") != null) {
				Assertions.fail("#" + id + " is read only on " + driver.getCurrentUrl());
			}
			try {
				element.clear();
				element.sendKeys((value == null) ? "" : value);
				success = true;
			}
			catch (@SuppressWarnings("unused") StaleElementReferenceException e) {
				// do nothing - we'll try again
			}
		}
		waitForAjaxResponse();
	}

	/**
	 * Clicks a radio button's option.
	 *
	 * @param id	the radio button's client id
	 * @param index	the option's zero-based position
	 * @throws AssertionError	if the page has no such radio button or option, or it is not displayed or is disabled
	 */
	public void radio(String id, int index) {
		usable(id);
		click(usable(byXpath("//label[@for='" + id + ":" + index + "']"), "option " + index + " of #" + id));
		waitForAjaxResponse();
	}

	/**
	 * Picks a select menu's option.
	 *
	 * @param id	the select menu's client id
	 * @param index	the option's zero-based position, counting an empty first option
	 * @throws AssertionError	if the page has no such select menu or option, or it is not displayed or is disabled
	 */
	public void selectOne(String id, int index) {
		usable(id);
		click(usable(byId(String.format("%s_label", id)), "the label of #" + id));

		// Wait for pick list drop down
		By panelXpath = By.id(String.format("%s_panel", id));
		WebDriverWait wait = new WebDriverWait(driver, Duration.ofSeconds(1));
		wait.until(ExpectedConditions.and(ExpectedConditions.presenceOfElementLocated(panelXpath),
											ExpectedConditions.visibilityOfElementLocated(panelXpath),
											ExpectedConditions.attributeToBe(panelXpath, "opacity", "1")));

		// Value here should be an index in the drop down starting from 0
		WebElement element = byId(String.format("%s_%s", id, String.valueOf(index)));
		if ((element == null) || (! element.isEnabled())) { // NB it may not be displayed
			Assertions.fail("#" + id + " has no option " + index + " to pick on " + driver.getCurrentUrl());
		}
		// Scroll the drop down panel so the item is visible
		((JavascriptExecutor) driver).executeScript("arguments[0].scrollIntoView()", element);

		// Wait for pick list element to scroll into view
		wait = new WebDriverWait(driver, Duration.ofSeconds(1));
		wait.until(ExpectedConditions.visibilityOf(element));

		click(element);

		// Wait for pick list drop down to disappear (opacity is taken into account)
		wait = new WebDriverWait(driver, Duration.ofSeconds(1));
		wait.until(ExpectedConditions.and(ExpectedConditions.presenceOfElementLocated(panelXpath),
											ExpectedConditions.invisibilityOfElementLocated(panelXpath)));

		waitForAjaxResponse();
	}

	/**
	 * Clicks a button, answers its confirmation, and waits for its response.
	 *
	 * @param id	the button's client id
	 * @param ajax	true to wait for an AJAX response, false for a new page
	 * @param confirm	true to click OK on the confirmation the click raises, which must then show within 2 seconds;
	 * 					false if the click raises none
	 * @throws AssertionError	if the page has no such button, or it is not displayed or is disabled
	 * @throws RuntimeException	if confirm is true and the confirmation does not show in time
	 */
	public void button(String id, boolean ajax, boolean confirm) {
		WebElement element = usable(id);
		String viewState = getViewState();
		click(element);
		if (confirm) {
			confirm();
		}
		if (ajax) {
			waitForAjaxResponse();
		}
		else {
			waitForFullPageResponse(viewState);
		}
	}

	/**
	 * Clicks a button that goes to another page, answers its confirmation, and waits for the page.
	 *
	 * @param id	the button's client id
	 * @param confirm	true to click OK on the confirmation the click raises, which must then show within 2 seconds;
	 * 					false if the click raises none
	 * @throws AssertionError	if the page has no such button, or it is not displayed or is disabled
	 * @throws RuntimeException	if confirm is true and the confirmation does not show in time
	 */
	public void redirectButton(String id, boolean confirm) {
		WebElement element = usable(id);
		String viewState = getViewState();
		click(element);
		if (confirm) {
			confirm();
		}
		waitForFullPageResponse(viewState);
	}

	/**
	 * Picks a row from a lookup description's drop down.
	 *
	 * @param id	the lookup description's client id
	 * @param row	the row's zero-based position
	 * @throws AssertionError	if the page has no such lookup, drop down button or row, or one is not displayed or is
	 * 							disabled
	 */
	public void lookupDescription(String id, int row) {
		usable(id);
		// Click the drop down button
		click(usable(byXpath(String.format("//span[@id='%s']/button", id)), "the drop down button of #" + id));

		// Wait for pick list drop down - can be a span or div depending on theme
		By xpath = By.xpath(String.format("//*[@id='%s_panel']", id));
		WebDriverWait wait = new WebDriverWait(driver, Duration.ofSeconds(30));
		wait.until(ExpectedConditions.and(ExpectedConditions.presenceOfElementLocated(xpath),
											ExpectedConditions.visibilityOfElementLocated(xpath)));

		// Select the row
		// NB could be <div><div><ul><li> or <span><ul><li>
		// in the middle means find the <ul> anywhere below
		WebElement element = usable(byXpath(String.format("//*[@id='%s_panel']//ul/li[%d]", id, Integer.valueOf(row + 1))),
									"row " + row + " of #" + id);
		// Scroll the drop down panel so the item is visible
		((JavascriptExecutor) driver).executeScript("arguments[0].scrollIntoView()", element);
		click(element);
		waitForAjaxResponse();
	}

	/**
	 * Types a search into a lookup description and picks the first suggestion.
	 *
	 * @param id	the lookup description's client id
	 * @param search	the search
	 * @throws AssertionError	if the page has no such lookup, or it suggests nothing, or one is not displayed or is
	 * 							disabled
	 */
	public void lookupDescription(String id, String search) {
		usable(id);
		_input(id, search);

		// Wait for pick list drop down - can be a span or div depending on theme
		By xpath = By.xpath(String.format("//*[@id='%s_panel']", id));
		WebDriverWait wait = new WebDriverWait(driver, Duration.ofSeconds(30));
		wait.until(ExpectedConditions.and(ExpectedConditions.presenceOfElementLocated(xpath),
											ExpectedConditions.visibilityOfElementLocated(xpath)));

		// Select the first row
		// NB could be <div><div><ul><li> or <span><ul><li>
		// in the middle means find the <ul> anywhere below
		click(usable(byXpath(String.format("//*[@id='%s_panel']//ul/li", id)), "the first suggestion of #" + id));
		waitForAjaxResponse();
	}

	/**
	 * Clicks a data grid's button.
	 *
	 * @param dataGridId	the data grid's client id
	 * @param buttonId	the button's client id
	 * @param ajax	true to wait for an AJAX response, false for a new page
	 * @throws AssertionError	if the page has no such data grid or button, or one is not displayed or is disabled
	 */
	public void dataGridButton(String dataGridId, String buttonId, boolean ajax) {
		usable(dataGridId);
		gridButton(buttonId, ajax);
	}

	/**
	 * Clicks a data grid's row.
	 *
	 * @param dataGridId	the data grid's client id
	 * @param row	the row's zero-based position
	 * @throws AssertionError	if the page has no such data grid, or it is not displayed or is disabled
	 * @throws org.openqa.selenium.NoSuchElementException	if the grid has no such row
	 */
	public void dataGridSelect(String dataGridId, int row) {
		gridRow(dataGridId, row);
	}

	/**
	 * Clicks a list grid's button.
	 *
	 * @param listGridId	the list grid's client id
	 * @param buttonId	the button's client id
	 * @param ajax	true to wait for an AJAX response, false for a new page
	 * @throws AssertionError	if the page has no such list grid or button, or one is not displayed or is disabled
	 */
	public void listGridButton(String listGridId, String buttonId, boolean ajax) {
		usable(listGridId);
		gridButton(buttonId, ajax);
	}

	/**
	 * Clicks a list grid's row.
	 *
	 * @param listGridId	the list grid's client id
	 * @param row	the row's zero-based position
	 * @throws AssertionError	if the page has no such list grid, or it is not displayed or is disabled
	 * @throws org.openqa.selenium.NoSuchElementException	if the grid has no such row
	 */
	public void listGridSelect(String listGridId, int row) {
		gridRow(listGridId, row);
	}

	/**
	 * Clicks a grid's button, and waits for its ajax response or for the page to be replaced.
	 *
	 * @param buttonId	the button's client id
	 * @param ajax	true to wait for the ajax response, false to wait for the view state to change
	 * @throws AssertionError	if the page has no such button, or it is not displayed or is disabled
	 */
	private void gridButton(String buttonId, boolean ajax) {
		WebElement element = usable(buttonId);
		String viewState = getViewState();
		click(element);
		if (ajax) {
			waitForAjaxResponse();
		}
		else {
			waitForFullPageResponse(viewState);
		}
	}

	/**
	 * Clicks the first cell of a grid's row, and waits for the ajax response.
	 *
	 * @param gridId	the grid's client id
	 * @param row	the row's index, from 0
	 * @throws AssertionError	if the page has no such grid, or it is not displayed or is disabled
	 * @throws org.openqa.selenium.NoSuchElementException	if the grid has no such row
	 */
	private void gridRow(String gridId, int row) {
		WebElement element = usable(gridId).findElement(By.xpath(String.format(".//tr[%s]/td", String.valueOf(row + 1))));
		click(element);
		waitForAjaxResponse();
	}

	/**
	 * Returns the element with an id, for a gesture on it.
	 *
	 * @param id	the element's id
	 * @return	the element
	 * @throws AssertionError	if the page has no such element, or it is not displayed or is disabled
	 */
	private @Nonnull WebElement usable(@Nonnull String id) {
		return usable(byId(id), "#" + id);
	}

	/**
	 * Returns an element found for a gesture, failing the test if it was not found or cannot be used, so that a
	 * generated test never passes without doing what its script says.
	 *
	 * @param element	the element found, or null
	 * @param what	what the element is, for the failure message
	 * @return	the element
	 * @throws AssertionError	if the element is null, not displayed, or disabled (by its {@code disabled} attribute or
	 * 							PrimeFaces' {@code ui-state-disabled} style)
	 */
	private @Nonnull WebElement usable(@Nullable WebElement element, @Nonnull String what) {
		if (element == null) {
			return Assertions.fail(what + " is not on the page " + driver.getCurrentUrl());
		}
		if (! element.isDisplayed()) {
			Assertions.fail(what + " is not displayed on " + driver.getCurrentUrl());
		}
		String classes = element.getDomAttribute("class");
		if ((! element.isEnabled()) || (element.getDomAttribute("disabled") != null) ||
				((classes != null) && classes.contains("ui-state-disabled"))) {
			Assertions.fail(what + " is disabled on " + driver.getCurrentUrl());
		}
		return element;
	}

	/**
	 * Indicates whether the page shows no error or fatal message. The messages element is always on a view, and shows
	 * information messages such as "Saved" too, so only its error and fatal messages count.
	 *
	 * @return	false if the page shows an error or fatal message (printed to standard error)
	 * @throws IllegalStateException	if the shown messages element has no {@code innerHTML} to read
	 */
	@SuppressWarnings("java:S106") // the harness reports its progress and failures on the console of the test run; there is no logger to send them to
	public boolean verifySuccess() {
		WebElement messages = present(By.id("messages"));
		if ((messages != null) && messages.isDisplayed()) {
			String innerHTML = messages.getDomProperty("innerHTML");
			if (innerHTML == null) {
				throw new IllegalStateException("The messages element on the page has no innerHTML");
			}
			if (innerHTML.contains("ui-messages-error") || innerHTML.contains("ui-messages-fatal")) {
				System.err.println(BANNER);
				System.err.println(NOT_SUCCESSFUL);
				System.err.println(innerHTML);
				System.err.println(BANNER);
				return false;
			}
		}

		return true;
	}

	/**
	 * Asserts that the page shows no error or fatal message.
	 *
	 * @throws org.opentest4j.AssertionFailedError	if {@link #verifySuccess()} is false
	 */
	public void assertSuccess() {
		Assertions.assertTrue(verifySuccess(), NOT_SUCCESSFUL);
	}

	/**
	 * Indicates whether the page shows an error or fatal message that contains a text, printing to standard error what it shows if it does not.
	 *
	 * @param messageToCheck	the text to look for, or null to accept any error or fatal message
	 * @return true if the page shows such a message
	 */
	@SuppressWarnings("java:S106") // the harness reports its progress and failures on the console of the test run; there is no logger to send them to
	public boolean verifyFailure(String messageToCheck) {
		WebElement messages = present(By.id("messages"));
		if ((messages != null) && messages.isDisplayed()) {
			String innerHTML = messages.getDomProperty("innerHTML");
			if ((innerHTML != null) && (innerHTML.contains("ui-messages-error") || innerHTML.contains("ui-messages-fatal"))) {
				if ((messageToCheck == null) || innerHTML.contains(messageToCheck)) {
					return true;
				}

				System.err.println(BANNER);
				System.err.println(NOT_SUCCESSFUL);
				System.err.println(innerHTML);
				System.err.println(BANNER);
			}
		}

		System.err.println(BANNER);
		System.err.println("Not successful - no error or fatal messages.");
		System.err.println(BANNER);
		return false;
	}

	/**
	 * Indicates whether the page shows an error or fatal message.
	 *
	 * @return true if the page shows such a message
	 */
	public boolean verifyFailure() {
		return verifyFailure(null);
	}

	/**
	 * Asserts that the page shows an error or fatal message that contains a text.
	 *
	 * @param messageToCheck	the text to look for, or null to accept any error or fatal message
	 */
	public void assertFailure(String messageToCheck) {
		Assertions.assertTrue(verifyFailure(messageToCheck), "Successful");
	}

	/** Asserts that the page shows an error or fatal message. */
	public void assertFailure() {
		Assertions.assertTrue(verifyFailure(), "Successful");
	}

	/**
	 * Clicks the OK button of the confirmation dialog, which the page must show within 2 seconds.
	 *
	 * @throws RuntimeException	if the dialog is not shown in time (its absence is printed first)
	 */
	@SuppressWarnings("java:S106") // the harness reports its progress and failures on the console of the test run; there is no logger to send them to
	public void confirm() {
		// Wait for confirm dialog to appear
		By id = By.id("confirmOK");
		WebDriverWait wait = new WebDriverWait(driver, Duration.ofSeconds(2));
		try {
			wait.until(ExpectedConditions.and(ExpectedConditions.presenceOfElementLocated(id),
												ExpectedConditions.visibilityOfElementLocated(id)));
		}
		catch (RuntimeException e) {
			System.out.println("Confirm dialog was never shown");
			throw e;
		}
		click(byId("confirmOK"));
	}

	/** Waits up to 30 seconds for the ajax wheel of death, if the page has one, to be hidden. */
	public void waitForAjaxResponse() {
		// Wait until wheelOfDeath is invisible after AJAX
		WebElement element = present(By.id("wheelOfDeath_start"));
		if (element != null) {
			WebDriverWait wait = new WebDriverWait(driver, Duration.ofSeconds(30));
			wait.until(ExpectedConditions.invisibilityOf(element));
		}
	}

	/**
	 * Waits for the page to be replaced by a new one: its view state must change (within 30 seconds), and the page then load (within 5 seconds).
	 *
	 * @param oldViewState	the view state of the page that is being replaced
	 */
	@SuppressWarnings("java:S106") // the harness reports its progress and failures on the console of the test run; there is no logger to send them to
	public void waitForFullPageResponse(String oldViewState) {
		WebDriverWait wait = new WebDriverWait(driver, Duration.ofSeconds(30));
		try {
			wait.ignoring(StaleElementReferenceException.class)
					.until(d -> {
						// read once: the old page can go between two reads
						String viewState = getViewState();
						return ((viewState == null) || viewState.equals(oldViewState)) ? Boolean.FALSE : Boolean.TRUE;
					});
		}
		catch (RuntimeException e) {
			System.err.println("Timed out waiting for a navigation from " + driver.getCurrentUrl() + " : oldViewState = " + oldViewState);
			throw e;
		}
		wait = new WebDriverWait(driver, Duration.ofSeconds(5));
		wait.until(d -> ((JavascriptExecutor) d).executeScript("return document.readyState").equals("complete") ? Boolean.TRUE : Boolean.FALSE);
	}

	/**
	 * Runs JavaScript in the page, as a SAIL {@code <execute>} step does, and waits for any AJAX request it starts.
	 *
	 * @param script	the JavaScript
	 */
	public void execute(String script) {
		((JavascriptExecutor) driver).executeScript(script);
		waitForAjaxResponse();
	}

	/**
	 * Prints a line of the test's progress to standard output.
	 *
	 * @param comment	the line
	 */
	@SuppressWarnings({
		"static-method", // an instance method, so that callers trace through the browser they drive, and tests can mock it
		"java:S106" // the harness reports its progress and failures on the console of the test run; there is no logger to send them to
	})
	public void trace(String comment) {
		System.out.println(comment);
	}
	
	/**
	 * Sleeps the current thread.
	 *
	 * @param millis	the time to sleep, in milliseconds
	 * @throws DomainException	if the thread is interrupted (the interrupt flag is set again)
	 */
	@SuppressWarnings("static-method")
	public void pause(long millis) {
		try {
			Thread.sleep(millis);
		}
		catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			throw new DomainException("Couldn't pause", e);
		}
	}

	/**
	 * Returns the value of the page's view state field.
	 *
	 * @return the view state, or null if the page has no such field
	 */
	public String getViewState() {
		String result = null;

		WebElement element = present(By.name("jakarta.faces.ViewState"));
		if (element != null) {
			result = element.getDomProperty("value");
		}

		return result;
	}

	/**
	 * Clicks an element, scrolling and retrying if the click is refused (for example because a floating element is over it).
	 *
	 * <p>The retries scroll the element into view, then to the top of the page, then to its bottom, and click again after each.
	 *
	 * @param element	the element
	 * @throws org.openqa.selenium.WebDriverException	if the click is still refused after the last retry
	 */
	public void click(WebElement element) {
		try {
			element.click();
		}
		// This could occur when the control is behind a floating element
		catch (@SuppressWarnings("unused") WebDriverException e) {
			JavascriptExecutor js = (JavascriptExecutor) driver;
			// Scroll the element into view on the page and see if the element can be made visible
			try {
				trace("    Could not click on the element - scroll to the element and try again");
				js.executeScript("arguments[0].scrollIntoView(true);", element);
				element.click();
			}
			// Scroll to the top of the page and see if the element can be made visible
			catch (@SuppressWarnings("unused") WebDriverException e1) {
				try {
					trace("    Could not click on the element - scroll to the top of the page and try again");
					js.executeScript("javascript:window.scrollTo(0, 0)");
					element.click();
				}
				// Scroll to the bottom of the page and try again in case the floating element is at the bottom
				catch (@SuppressWarnings("unused") WebDriverException e2) {
					trace("    Could not click on the element - scroll to the bottom of the page and try again");
					js.executeScript("javascript:window.scrollTo(0, 999999)");
					element.click();
				}
				
			}
		}
	}

	/**
	 * Finds the elements with a CSS class, without waiting.
	 *
	 * @param className	the class
	 * @return the elements; an empty list if none match
	 */
	public List<WebElement> byClass(String className) {
		return driver.findElements(By.className(className));
	}

	/**
	 * Finds the elements that match a CSS selector, without waiting.
	 *
	 * @param selector	the selector
	 * @return the elements; an empty list if none match
	 */
	public List<WebElement> byCss(String selector) {
		return driver.findElements(By.cssSelector(selector));
	}

	/**
	 * Returns the element with an id, waiting for it as {@link #by(By)} does.
	 *
	 * @param id	the id
	 * @return	the element, or null if it is not on the page by the timeout
	 */
	public WebElement byId(String id) {
		return by(By.id(id));
	}

	/**
	 * Returns the first element an XPath finds, waiting for it as {@link #by(By)} does.
	 *
	 * @param xpath	the XPath
	 * @return	the element, or null if it is not on the page by the timeout
	 */
	public WebElement byXpath(String xpath) {
		return by(By.xpath(xpath));
	}

	/**
	 * Returns the first element with a name, waiting for it as {@link #by(By)} does.
	 *
	 * @param name	the name
	 * @return	the element, or null if it is not on the page by the timeout
	 */
	public WebElement byName(String name) {
		return by(By.name(name));
	}

	/*
	By.linkText(linkText)
	By.partialLinkText(linkText)
	By.tagName(name)
	 */

	/**
	 * Returns an element that a gesture needs, waiting until it is on the page (and not stale) for up to the settings'
	 * timeout ({@value SailSettings#TIMEOUT_SECONDS}): the page may still be rendering after a request.
	 *
	 * @param locator	how to find the element
	 * @return	the element, or null if it is not on the page by the timeout
	 */
	private @Nullable WebElement by(@Nonnull By locator) {
		SailSettings resolved = settings;
		Duration timeout = (resolved == null) ? Duration.ofSeconds(SailSettings.DEFAULT_TIMEOUT_SECONDS) : resolved.timeout();
		try {
			// WebDriverWait ignores NotFoundException; a stale element is looked for again
			return new WebDriverWait(driver, timeout).ignoring(StaleElementReferenceException.class).until(d -> {
				WebElement result = d.findElement(locator);
				result.isDisplayed(); // check for stale element
				result.isEnabled(); // check for stale element
				return result;
			});
		}
		catch (@SuppressWarnings("unused") TimeoutException e) {
			return null;
		}
	}

	/**
	 * Returns an element that a page may or may not have, such as its messages, without waiting.
	 *
	 * @param locator	how to find the element
	 * @return	the first element found, or null if there is none
	 */
	private @Nullable WebElement present(@Nonnull By locator) {
		List<WebElement> found = driver.findElements(locator);
		return found.isEmpty() ? null : found.get(0);
	}
}
