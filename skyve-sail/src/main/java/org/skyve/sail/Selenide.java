package org.skyve.sail;

import static com.codeborne.selenide.Selectors.byName;
import static com.codeborne.selenide.Selenide.$;
import static com.codeborne.selenide.Selenide.open;

import java.time.Duration;
import java.util.List;

import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.support.ui.WebDriverWait;
import org.skyve.domain.messages.DomainException;

import com.codeborne.selenide.SelenideElement;
import com.codeborne.selenide.WebDriverRunner;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

import org.skyve.sail.commands.ButtonCommand;
import org.skyve.sail.commands.CheckboxCommand;
import org.skyve.sail.commands.DataGridButtonCommand;
import org.skyve.sail.commands.DataGridSelectCommand;
import org.skyve.sail.commands.ListGridButtonCommand;
import org.skyve.sail.commands.ListGridSelectCommand;
import org.skyve.sail.commands.LookupDescriptionByRowCommand;
import org.skyve.sail.commands.LookupDescriptionBySearchCommand;
import org.skyve.sail.commands.RadioCommand;
import org.skyve.sail.commands.SelectOneCommand;
import org.skyve.sail.commands.TabCommand;
import org.skyve.sail.commands.TextCommand;

/**
 * Abstract base class for UI testing using Selenide, parameterised by
 * a family of command types representing different UI interaction categories.
 * <p>
 * Subclasses bind concrete command implementations corresponding to
 * specific UI frameworks, enabling type-safe and reusable automation logic.
 *
 * @param <BTNC> ButtonCommand type
 * @param <CHKC> CheckboxCommand type
 * @param <DGBC> DataGridButtonCommand type
 * @param <DGSC> DataGridSelectCommand type
 * @param <LGBC> ListGridButtonCommand type
 * @param <LGSC> ListGridSelectCommand type
 * @param <LDRC> LookupDescriptionByRowCommand type
 * @param <LDSC> LookupDescriptionBySearchCommand type
 * @param <RADC> RadioCommand type
 * @param <TABC> TabCommand type
 * @param <TXTC> TextCommand type
 * @param <SELC> SelectOneCommand type
 * @author simeonsolomou
 */
@SuppressWarnings("java:S119") // twelve command types: mnemonic names say which is which, single letters would not
public abstract class Selenide<
		BTNC extends ButtonCommand,
		CHKC extends CheckboxCommand,
		DGBC extends DataGridButtonCommand,
		DGSC extends DataGridSelectCommand,
		LGBC extends ListGridButtonCommand,
		LGSC extends ListGridSelectCommand,
		LDRC extends LookupDescriptionByRowCommand,
		LDSC extends LookupDescriptionBySearchCommand,
		RADC extends RadioCommand,
		TABC extends TabCommand,
		TXTC extends TextCommand,
		SELC extends SelectOneCommand> extends CrossBrowserSelenium {
	/** Name of the sign in page's password field. */
	private static final String PASSWORD = "password";

	/**
	 * System property naming the timeout in seconds for every wait on the browser (default 30).
	 * @deprecated	use {@link SailSettings#TIMEOUT_SECONDS}
	 */
	@SuppressWarnings("java:S1133") // deprecated on purpose: callers get a warning naming the replacement until a later release removes it
	@Deprecated(since = "10")
	public static final String TIMEOUT_PROPERTY = SailSettings.TIMEOUT_SECONDS;
	/**
	 * The timeout for every wait on the browser from the settings outside code ({@code -D}, the environment and the
	 * properties file) when this class was loaded; the default if they were invalid then.
	 * @deprecated	use {@link #timeout()}, the timeout of this browser's own settings, which code can set too
	 */
	@SuppressWarnings("java:S1133") // deprecated on purpose: callers get a warning naming the replacement until a later release removes it
	@Deprecated(since = "10")
	public static final Duration TIMEOUT = initialTimeout();

	/** The application's base URL, taken from the settings when the browser starts. */
	private String baseUrl;
	/** The error the last sign in showed, or null if it showed none. */
	private String loginError;

	/**
	 * Returns the timeout from the settings outside code, or the default if they are invalid.
	 *
	 * @return the timeout
	 */
	private static @Nonnull Duration initialTimeout() {
		try {
			return SailSettings.resolve().timeout();
		}
		catch (@SuppressWarnings("unused") IllegalArgumentException e) {
			// an invalid setting fails the run when its browser starts, with the reason
			return Duration.ofSeconds(SailSettings.DEFAULT_TIMEOUT_SECONDS);
		}
	}

	/**
	 * Returns the timeout for every wait on this browser, for an asynchronous event (a page or ajax response, an element
	 * appearing): the browser's resolved {@value SailSettings#TIMEOUT_SECONDS}. It is a limit, not a delay: waits end
	 * as soon as their event happens.
	 *
	 * @return the timeout; before the browser starts, the timeout of the settings outside code
	 */
	@SuppressWarnings("java:S1845") // the name is API that SAIL scripts and tests call: renaming it would break them
	public @Nonnull Duration timeout() {
		SailSettings resolved = settings;
		return (resolved == null) ? TIMEOUT : resolved.timeout();
	}

	@SuppressWarnings("java:S2696") // Selenide's global timeout is Selenide's own static state: it is set to this browser's timeout when the browser starts or changes settings
	@Override
	public void startBrowser(@SuppressWarnings("hiding") BrowserConfiguration configuration, @Nonnull SailSettings resolved) {
		super.startBrowser(configuration, resolved);

		WebDriverRunner.setWebDriver(driver);
		// Selenide's should...() conditions share the one timeout
		com.codeborne.selenide.Configuration.timeout = timeout().toMillis();
		this.baseUrl = resolved.requireBaseUrl();
	}

	/**
	 * Drives the browser that another instance started (see {@link CrossBrowserSelenium#useBrowserOf}), and makes it
	 * Selenide's browser.
	 *
	 * @param other	the instance whose browser to drive
	 */
	@SuppressWarnings("java:S2696") // Selenide's global timeout is Selenide's own static state: it is set to this browser's timeout when the browser starts or changes settings
	@Override
	public void useBrowserOf(@Nonnull CrossBrowserSelenium other) {
		super.useBrowserOf(other);
		WebDriverRunner.setWebDriver(driver);
		com.codeborne.selenide.Configuration.timeout = timeout().toMillis();
		SailSettings shared = settings;
		if (shared != null) {
			this.baseUrl = shared.requireBaseUrl();
		}
	}

	/**
	 * Applies the settings that the next script runs with. If they, or the configuration, ask for another browser than
	 * the one started (another browser, headless mode, server, user agent or window size), the browser restarts with
	 * them, taking the server lock for a new server; otherwise the browser carries on, with their timeout (for its waits,
	 * and for page loads unless the configuration gives a page load timeout).
	 *
	 * <p>Side effects: may stop and start the browser (which ends its session), and says so in the trace; sets
	 * Selenide's timeout.
	 *
	 * @param resolved	the next script's settings, resolved from the configuration
	 * @param next	the next script's configuration
	 */
	@SuppressWarnings("java:S2696") // Selenide's global timeout is Selenide's own static state: it is set to this browser's timeout when the browser starts or changes settings
	public void useSettings(@Nonnull SailSettings resolved, @Nonnull BrowserConfiguration next) {
		String change = browserChange(resolved, next);
		if (change == null) {
			settings = resolved;
			com.codeborne.selenide.Configuration.timeout = timeout().toMillis();
			if ((driver != null) && (next.getPageLoadTimeout() == null)) {
				// the page load timeout follows the settings' timeout, unless the configuration gives its own
				driver.manage().timeouts().pageLoadTimeout(resolved.timeout());
			}
		}
		else {
			trace("SAIL: the browser's settings changed (" + change + "): starting a new browser");
			stopBrowser();
			SailServerLock.acquire(resolved.requireBaseUrl());
			startBrowser(next, resolved);
		}
	}

	/**
	 * Returns the base URL of the server this browser runs against.
	 *
	 * @return the URL, ending in {@code /}
	 * @throws IllegalStateException	if the browser has not started
	 */
	public @Nonnull String getBaseUrl() {
		String result = baseUrl;
		if (result == null) {
			throw new IllegalStateException("The browser has not started");
		}
		return result;
	}

	/**
	 * Waits for an asynchronous event in the browser: the one wait mechanism of the SAIL harness.
	 *
	 * @param <T> the condition's result type
	 * @param condition	true (or non-null) when the event has happened
	 * @return the condition's result
	 * @throws org.openqa.selenium.TimeoutException	if the event does not happen within {@link #timeout()}
	 */
	public <T> T waitFor(@Nonnull java.util.function.Function<org.openqa.selenium.WebDriver, T> condition) {
		return waitFor(timeout(), Duration.ofMillis(100), condition);
	}

	/**
	 * Waits for an asynchronous event in the browser, naming the event so that a timeout says what was waited for
	 * (instead of the condition's class).
	 *
	 * @param <T> the condition's result type
	 * @param what	what is waited for, e.g. {@code the filter menu of column text of list grid g to open}
	 * @param condition	true (or non-null) when the event has happened
	 * @return the condition's result
	 * @throws org.openqa.selenium.TimeoutException	if the event does not happen within {@link #timeout()}; its message says
	 * 													"waiting for" and {@code what}
	 */
	public <T> T waitFor(@Nonnull String what, @Nonnull java.util.function.Function<org.openqa.selenium.WebDriver, T> condition) {
		return new WebDriverWait(driver, timeout(), Duration.ofMillis(100))
					.ignoring(org.openqa.selenium.StaleElementReferenceException.class)
					.withMessage("waiting for " + what)
					.until(condition);
	}

	/**
	 * Waits for an asynchronous event in the browser with a timeout and polling interval of the script author's choosing
	 * (e.g. a {@code timeoutMillis} that polls a server job).
	 *
	 * @param <T> the condition's result type
	 * @param timeout	the timeout
	 * @param polling	how often to evaluate the condition
	 * @param condition	true (or non-null) when the event has happened
	 * @return the condition's result
	 * @throws org.openqa.selenium.TimeoutException	if the event does not happen in time
	 */
	public <T> T waitFor(@Nonnull Duration timeout,
							@Nonnull Duration polling,
							@Nonnull java.util.function.Function<org.openqa.selenium.WebDriver, T> condition) {
		return new WebDriverWait(driver, timeout, polling)
					.ignoring(org.openqa.selenium.StaleElementReferenceException.class)
					.until(condition);
	}

	/**
	 * Opens the specified relative URL on the base site.
	 * 
	 * @param url relative URL path
	 */
	public void get(@Nonnull String url) {
		open(baseUrl + url);
	}

	/**
	 * Opens the specified absolute URL.
	 * 
	 * @param url absolute URL
	 */
	@SuppressWarnings("static-method")
	public void openUrl(@Nonnull String url) {
		open(url);
	}

	/**
	 * Performs login using username and password.
	 * 
	 * @param username login username
	 * @param password login password
	 */
	public void login(String username, String password) {
		login(null, username, password);
	}

	/**
	 * Performs login using optional customer, username, and password, and waits for the outcome:
	 * either the page after sign in, or the sign in page showing an error.
	 * {@link #getLoginError()} then says which.
	 * 
	 * @param customer optional customer identifier
	 * @param username login username
	 * @param password login password
	 */
	public void login(@Nullable String customer, @Nonnull String username, @Nonnull String password) {
		login(customer, username, password, null);
	}

	/**
	 * Performs login as {@link #login(String, String, String)} does, setting the Remember me box first when asked.
	 * 
	 * @param customer optional customer identifier
	 * @param username login username
	 * @param password login password
	 * @param remember true to tick the Remember me box, false to untick it, or null to leave it as the page shows it
	 */
	@SuppressWarnings("java:S3776") // one sign-in sequence: type with retry, submit, wait for the next page, read any error
	public void login(@Nullable String customer, @Nonnull String username, @Nonnull String password, @Nullable Boolean remember) {
		loginError = null;
		open(baseUrl);
		if (! $(byName("user")).exists()) {
			// Still signed in (e.g. an earlier script stopped before its logout): sign out first
			logout();
			open(baseUrl);
		}
		// The page's own scripts can move the focus while typing (seen with headed browsers): check what landed and retry
		boolean typed = false;
		for (int attempt = 1; (attempt <= 3) && (! typed); attempt++) {
			if (customer != null) {
				$(byName("customer")).val(customer);
			}
			$(byName("user")).val(username);
			$(byName(PASSWORD)).val(password);
			typed = username.equals($(byName("user")).getValue()) &&
						password.equals($(byName(PASSWORD)).getValue()) &&
						((customer == null) || customer.equals($(byName("customer")).getValue()));
			if (! typed) {
				trace("    the sign in fields did not take the typed values - type them again");
			}
		}
		if (! typed) {
			// Submitting garbled credentials could make a sign in that should succeed fail (or a testFailure pass)
			throw new IllegalStateException("The sign in fields did not take the typed values after 3 attempts");
		}

		if (remember != null) {
			setRememberMe(remember.booleanValue());
		}

		SelenideElement submit = $("input[type=\"submit\"]");
		WebElement submitElement = submit.getWrappedElement();
		submit.click();

		// Wait for the sign in page to be replaced by the next page (home, or the sign in page with its error), and for that page to load
		waitFor(d -> {
			try {
				submitElement.isEnabled();
				return null;
			}
			catch (@SuppressWarnings("unused") org.openqa.selenium.WebDriverException e) {
				return Boolean.TRUE; // stale, or no longer in the document: the page has been replaced
			}
		});
		waitFor(d -> Boolean.valueOf("complete".equals(((JavascriptExecutor) d).executeScript("return document.readyState"))));

		// A failed sign in comes back to the sign in page with an error message
		if ($("input[type=\"submit\"]").exists() && $(byName(PASSWORD)).exists()) {
			SelenideElement error = $(".ui.error.message");
			loginError = signInFailure(error.exists() ? error.text() : null);
		}
	}

	/**
	 * What a failed sign in is reported as: the text of the page's error message with its white space collapsed, or that the
	 * browser is still on the sign in page when the message has none (the sign in page always has the element, empty when
	 * nothing has gone wrong).
	 * 
	 * @param bannerText	the text of the error message element, or null if there is none
	 * @return	the failure to report, never empty
	 */
	static String signInFailure(String bannerText) {
		String result = (bannerText == null) ? "" : bannerText.replaceAll("\\s+", " ").trim();
		return result.isEmpty() ? "still on the sign in page" : result;
	}

	/**
	 * Says whether the current page is Skyve's sign in page, which is what a signed out browser is sent to: it is the
	 * only page with the {@code loginForm} form, so the URL does not matter (it is the requested page's, after a
	 * redirect). Does not wait.
	 * 
	 * @return true if the page shows the sign in form
	 */
	@SuppressWarnings("static-method")
	public boolean isLoginPage() {
		return $("form[name=\"loginForm\"]").exists();
	}

	/**
	 * Returns the error that the last {@link #login(String, String, String)} showed.
	 * 
	 * @return the error text, or null if the last sign in succeeded
	 */
	public @Nullable String getLoginError() {
		return loginError;
	}

	/**
	 * What a page says about the browser window's OS focus, for a failure's diagnosis.
	 *
	 * @param page		a token for the page (each page load gets a new one)
	 * @param blurs		how often the window lost the OS focus since the counter was installed in this page
	 * @param installed	whether the counter was installed by this probe, so that losses before it are unknown
	 * @param hasFocus	whether the page had the OS focus ({@code document.hasFocus()}) when probed
	 */
	public record FocusProbe(@Nonnull String page, long blurs, boolean installed, boolean hasFocus) {
	}

	/**
	 * Probes the page's count of window blur events (the browser window losing the OS focus), installing the counter
	 * ({@code window.__sailBlurs}) if the page does not have it yet. A diagnostic only: it never throws.
	 * A page that is not HTML, such as a PDF the browser shows in its viewer, gives no probe: its blurs (the viewer
	 * taking the focus) say nothing about the window's OS focus.
	 * <p>
	 * Focus moving into, within or out of the page's frames (such as SmartClient's upload page) blurs the window it
	 * leaves while the browser window keeps the OS focus: Chrome has already moved the focus when it fires the blur, so
	 * the page's {@code document.hasFocus()} is still true, and the blur does not count. Once a frame has the focus, the
	 * page's window does not blur again when the OS focus goes, the frame's does: so the counter also watches the
	 * same-origin frames that hold the focus (found as each blur, and each probe, finds them). A frame of another
	 * origin cannot be watched, and the loss of the OS focus from it is not counted.
	 *
	 * @return the probe, or {@code null} if there is no HTML page to ask or the script fails
	 */
	public @Nullable FocusProbe focusProbe() {
		try {
			Object result = ((JavascriptExecutor) driver).executeScript(
					"if (! /html/.test(String(document.contentType))) return null;" +
					"var c = window.__sailBlurs, installed = false;" +
					"if (! c) {" +
					"  var page = window;" +
					"  c = window.__sailBlurs = {page: String(Date.now()) + '-' + Math.random(), n: 0, watch: function() {" +
					// watches the page's window and each frame on the way to the focused element
					"    for (var w = page; w; ) {" +
					"      try {" +
					"        if (! w.__sailBlurWatched) {" +
					"          w.__sailBlurWatched = true;" +
					// a blur that leaves the page with the focus moved it between the page and its frames
					"          w.addEventListener('blur', function() {if (page.document.hasFocus()) c.watch(); else c.n++;});" +
					"        }" +
					"        var a = w.document.activeElement;" +
					"        w = (a && /^i?frame$/i.test(a.tagName)) ? a.contentWindow : null;" +
					"      }" +
					"      catch (e) {w = null;}" + // a frame of another origin
					"    }" +
					"  }};" +
					"  installed = true;" +
					"}" +
					"c.watch();" +
					"return [c.page, c.n, installed, document.hasFocus()];");
			if ((result instanceof List<?> list) && (list.size() == 4) && (list.get(1) instanceof Number blurs)) {
				return new FocusProbe(String.valueOf(list.get(0)), blurs.longValue(),
										Boolean.TRUE.equals(list.get(2)), Boolean.TRUE.equals(list.get(3)));
			}
		}
		catch (@SuppressWarnings("unused") RuntimeException e) {
			// no page, a page being replaced, or no driver: say nothing
		}
		return null;
	}

	/**
	 * Asks the server for the signed-in user's effective roles, in the browser's own session: {@code module.Role}
	 * names, with the roles the user's groups give. The server answers only when {@code sail.recording} is on
	 * (see docs/sail.md, The test user).
	 *
	 * @return the role names, or {@code null} if the server does not answer (recording off, an older server, or no
	 * 			page to ask from)
	 */
	@SuppressWarnings("unchecked")
	public @Nullable List<String> signedInRoleNames() {
		Object result;
		try {
			result = ((org.openqa.selenium.JavascriptExecutor) driver).executeAsyncScript(
					"var done = arguments[arguments.length - 1];" +
					"fetch(arguments[0], {credentials: 'same-origin'})" +
					".then(function (r) { return r.ok ? r.json() : null; })" +
					".then(function (j) { done(j && Array.isArray(j.roles) ? j.roles : null); }, function () { done(null); });",
					baseUrl + "sailrecording?roles");
		}
		catch (org.openqa.selenium.WebDriverException e) {
			trace("    could not ask the server for the user's roles: " + e.getClass().getSimpleName());
			return null;
		}
		return (result instanceof List<?> list) ? (List<String>) list : null;
	}

	/**
	 * Performs logout by navigating to the logged out URL.
	 */
	public void logout() {
		open(baseUrl + "loggedOut");
	}

	/**
	 * Waits for the page in the current window to load, then for the renderer's page to settle. This waits only for
	 * the document; the renderers' subclasses also wait for their own pages (SmartClient to settle, the PrimeFaces ajax
	 * queue to empty), and leave any other page, such as a PDF, once it has loaded.
	 */
	public void waitForPageToSettle() {
		// Waits for the window's document to finish loading
		waitFor(d -> {
			try {
				return "complete".equals(((JavascriptExecutor) d).executeScript("return document.readyState")) ? Boolean.TRUE : null;
			}
			catch (@SuppressWarnings("unused") org.openqa.selenium.WebDriverException e) {
				return null; // between pages
			}
		});
	}

	/**
	 * Marks the current window's document with a token that a new document will not have, so that a wait can tell when
	 * the window shows another document (a new page, or one the browser kept from before).
	 *
	 * @return the token
	 */
	@Nonnull String markDocument() {
		String token = java.util.UUID.randomUUID().toString();
		((JavascriptExecutor) driver).executeScript("window.__sailDocument = arguments[0];", token);
		return token;
	}

	/**
	 * Indicates if the current window shows a document that has loaded and is not the one {@link #markDocument()} marked
	 * with the token, or, when {@code url} is given, is that document at another URL (as after a back to a fragment).
	 *
	 * @param driver	the driver
	 * @param token	the token
	 * @param url	the URL the marked document had, or null to ignore the URL
	 * @return true when the window shows another document, or the same one at another URL; false between pages
	 */
	static boolean anotherDocument(@Nonnull org.openqa.selenium.WebDriver driver, @Nonnull String token, @Nullable String url) {
		try {
			return Boolean.TRUE.equals(((JavascriptExecutor) driver).executeScript(
					"return (document.readyState === 'complete') && " +
					"((window.__sailDocument !== arguments[0]) || ((arguments[1] !== null) && (location.href !== arguments[1])));",
					token, url));
		}
		catch (@SuppressWarnings("unused") org.openqa.selenium.WebDriverException e) {
			return false; // between pages
		}
	}

	/**
	 * Makes a gesture that opens a new tab or window, such as a click on a link with {@code target="_blank"}, switches to
	 * the new window and waits for its page (see {@link #waitForPageToSettle()}). A page that is not HTML, such as a PDF,
	 * counts as loaded once the browser shows it.
	 *
	 * <p>Side effects: the driver drives the new window from now on; {@link #closeWindowAndReturnTo(String)} closes it.
	 *
	 * @param gesture	makes the gesture in the current window
	 * @param what	describes the gesture for the messages, such as {@code the link containing 'Print'}
	 * @return the handle of the window that the gesture was made in (the opener)
	 * @throws IllegalStateException	if the gesture opened its page in the current window instead, or no new window
	 * 									opened, or the new window loaded no page
	 */
	public @Nonnull String openNewWindow(@Nonnull Runnable gesture, @Nonnull String what) {
		String opener = driver.getWindowHandle();
		java.util.Set<String> before = driver.getWindowHandles();
		String token = markDocument();
		gesture.run();
		String opened;
		try {
			// Waits for the gesture to open a new window, or to load its page in this window instead
			opened = waitFor(d -> {
				for (String handle : d.getWindowHandles()) {
					if (! before.contains(handle)) {
						return handle;
					}
				}
				return anotherDocument(d, token, null) ? "" : null;
			});
		}
		catch (org.openqa.selenium.TimeoutException e) {
			throw new IllegalStateException(String.format("%s opened no new window in %d s", what, Long.valueOf(timeout().toSeconds())), e);
		}
		if (opened.isEmpty()) {
			throw new IllegalStateException(String.format("%s opened its page in this window, not a new one: %s", what, driver.getCurrentUrl()));
		}
		driver.switchTo().window(opened);
		enterNewWindow(opener, what, () -> { /* the gesture opened it */ });
		return opener;
	}

	/**
	 * Opens a URL in a new tab, as a user does with "Open link in new tab", switches to it and waits for its page (see
	 * {@link #waitForPageToSettle()}).
	 *
	 * <p>Side effects: the driver drives the new window from now on; {@link #closeWindowAndReturnTo(String)} closes it.
	 *
	 * @param url	the absolute URL
	 * @return the handle of the window the driver was in (the opener)
	 */
	public @Nonnull String openUrlInNewWindow(@Nonnull String url) {
		String opener = driver.getWindowHandle();
		driver.switchTo().newWindow(org.openqa.selenium.WindowType.TAB);
		enterNewWindow(opener, url, () -> open(url));
		return opener;
	}

	/**
	 * Opens a URL relative to the base URL in a new tab, as {@link #openUrlInNewWindow(String)} does.
	 *
	 * @param url	the URL relative to the base URL
	 * @return the handle of the window the driver was in (the opener)
	 */
	public @Nonnull String getInNewWindow(@Nonnull String url) {
		return openUrlInNewWindow(baseUrl + url);
	}

	/**
	 * Loads the page of the new window the driver has just switched to, and waits for it (see
	 * {@link #awaitNewWindowPage(String)}). If that fails, the new window is closed and the driver goes back to the
	 * opener before the failure is thrown, so a failed step leaves the automation in the window it was in: nothing
	 * tracks a window that did not open properly, so nothing else would close it.
	 *
	 * @param opener	the handle of the window that opened the new one
	 * @param what	what opened the window, for the messages
	 * @param load	loads the new window's page, or does nothing when the gesture that opened it loads it
	 * @throws RuntimeException	what the load or the wait threw, once the driver is back in the opener
	 */
	private void enterNewWindow(@Nonnull String opener, @Nonnull String what, @Nonnull Runnable load) {
		try {
			load.run();
			awaitNewWindowPage(what);
		}
		catch (RuntimeException e) {
			trace("    the new window did not load its page: close it and go back to the window that opened it");
			try {
				driver.close();
			}
			catch (RuntimeException closing) {
				e.addSuppressed(closing);
			}
			driver.switchTo().window(opener);
			throw e;
		}
	}

	/**
	 * Waits for a new window to load a page, then for the page to settle.
	 *
	 * @param what	what opened the window, for the messages
	 * @throws IllegalStateException	if the window stays blank
	 */
	private void awaitNewWindowPage(@Nonnull String what) {
		try {
			// Waits for the new window to leave the blank page it opens with and load the page it was opened for
			waitFor(d -> {
				try {
					return Boolean.TRUE.equals(((JavascriptExecutor) d).executeScript(
							"return (location.href !== 'about:blank') && (document.readyState === 'complete');")) ? Boolean.TRUE : null;
				}
				catch (@SuppressWarnings("unused") org.openqa.selenium.WebDriverException e) {
					return null; // between pages
				}
			});
		}
		catch (org.openqa.selenium.TimeoutException e) {
			throw new IllegalStateException(String.format("The new window that %s opened loaded no page in %d s", what, Long.valueOf(timeout().toSeconds())), e);
		}
		waitForPageToSettle();
		trace(String.format("    In the new window: %s (%s, %s)", driver.getCurrentUrl(), driver.getTitle(),
								((JavascriptExecutor) driver).executeScript("return document.contentType;")));
	}

	/**
	 * Closes the current window, if the page has not closed it already, and switches back to the window that opened it,
	 * then waits for that window's page to settle (see {@link #waitForPageToSettle()}).
	 *
	 * @param opener	the handle of the window to return to
	 * @throws org.openqa.selenium.NoSuchWindowException	if the opener has been closed
	 */
	public void closeWindowAndReturnTo(@Nonnull String opener) {
		try {
			driver.close();
		}
		catch (@SuppressWarnings("unused") org.openqa.selenium.NoSuchWindowException e) {
			trace("    the window had closed already");
		}
		driver.switchTo().window(opener);
		waitForPageToSettle();
		trace(String.format("    Back in: %s (%s)", driver.getCurrentUrl(), driver.getTitle()));
	}

	/**
	 * Goes back to the previous page in the window's history, as the browser's Back button does, and waits for it: a
	 * page that loads (or that the browser kept), or the same page at an earlier URL (a fragment); then for the page to
	 * settle (see {@link #waitForPageToSettle()}).
	 *
	 * @throws IllegalStateException	if the window's history has no earlier page, or the browser does not go back
	 */
	public void back() {
		Object entries = ((JavascriptExecutor) driver).executeScript("return history.length;");
		if ((entries instanceof Number length) && (length.longValue() <= 1L)) {
			throw new IllegalStateException("There is no earlier page in this window's history to go back to");
		}
		String url = driver.getCurrentUrl();
		String token = markDocument();
		driver.navigate().back();
		try {
			// Waits for the earlier page: another document that has loaded, or this one at another URL
			waitFor(d -> anotherDocument(d, token, url) ? Boolean.TRUE : null);
		}
		catch (org.openqa.selenium.TimeoutException e) {
			throw new IllegalStateException(String.format("The browser did not go back from %s in %d s: is there an earlier page in this window's history?",
															url, Long.valueOf(timeout().toSeconds())), e);
		}
		waitForPageToSettle();
		trace(String.format("    Back at: %s (%s)", driver.getCurrentUrl(), driver.getTitle()));
	}

	/**
	 * The path, under the context, of the page that Skyve sends the browser to when a request fails unexpectedly
	 * ({@code SkyveFacesFilter}'s {@code error} parameter in web.xml), with the failure's reference as a parameter.
	 */
	static final String SERVER_ERROR_PAGE = "/pages/error.jsp";

	/**
	 * Returns the window's URL if the window shows Skyve's error page, which the server sends the browser to when a
	 * request fails unexpectedly. The page shows no error message that a step's success check looks for, so without
	 * this check a step whose request failed would pass, and so would a following check that a widget is not shown.
	 *
	 * @return the error page's URL, with the failure's reference, or null if the window shows another page (or none)
	 */
	public @Nullable String serverErrorPage() {
		try {
			String url = driver.getCurrentUrl();
			return isServerErrorPage(url) ? url : null;
		}
		catch (@SuppressWarnings("unused") org.openqa.selenium.WebDriverException e) {
			return null; // between pages, or no window
		}
	}

	/**
	 * Indicates if a URL is Skyve's error page: its path, without parameters or a fragment, ends with
	 * {@link #SERVER_ERROR_PAGE}.
	 *
	 * @param url	the URL, or null
	 * @return true for the error page
	 */
	static boolean isServerErrorPage(@Nullable String url) {
		if (url == null) {
			return false;
		}
		int end = url.length();
		int query = url.indexOf('?');
		if (query >= 0) {
			end = query;
		}
		int fragment = url.indexOf('#');
		if ((fragment >= 0) && (fragment < end)) {
			end = fragment;
		}
		return url.substring(0, end).endsWith(SERVER_ERROR_PAGE);
	}

	/**
	 * Reloads the page, as the browser's Reload button does, and waits for the reloaded page, then for it to settle (see
	 * {@link #waitForPageToSettle()}).
	 */
	public void reload() {
		String token = markDocument();
		driver.navigate().refresh();
		// Waits for the reloaded page: a new document that has loaded
		waitFor(d -> anotherDocument(d, token, null) ? Boolean.TRUE : null);
		waitForPageToSettle();
	}

	/**
	 * Performs a button interaction based on the given command.
	 * 
	 * @param command parameters defining the button interaction
	 * @return true if the button interaction was successful, false otherwise
	 */
	public abstract boolean button(BTNC command);

	/**
	 * Performs a checkbox interaction based on the given command.
	 * 
	 * @param command parameters defining the checkbox interaction
	 * @return true if successful, false otherwise
	 */
	public abstract boolean checkbox(CHKC command);

	/**
	 * Performs a data grid button interaction using the specified command.
	 * 
	 * @param command parameters for the data grid button action
	 * @return true if successful, false otherwise
	 */
	public abstract boolean dataGridButton(DGBC command);

	/**
	 * Performs a data grid selection action using the specified command.
	 * 
	 * @param command parameters for data grid selection
	 * @return true if successful, false otherwise
	 */
	public abstract boolean dataGridSelect(DGSC command);

	/**
	 * Performs a list grid button interaction based on the given command.
	 * 
	 * @param command parameters defining the list grid button action
	 * @return true if successful, false otherwise
	 */
	public abstract boolean listGridButton(LGBC command);

	/**
	 * Performs a list grid selection action based on the given command.
	 * 
	 * @param command parameters defining the list grid selection
	 * @return true if successful, false otherwise
	 */
	public abstract boolean listGridSelect(LGSC command);

	/**
	 * Looks up description by row using the specified command.
	 * 
	 * @param command parameters for lookup by row
	 * @return true if successful, false otherwise
	 */
	public abstract boolean lookupDescriptionByRow(LDRC command);

	/**
	 * Looks up description by search using the specified command.
	 * 
	 * @param command parameters for lookup by search
	 * @return true if successful, false otherwise
	 */
	public abstract boolean lookupDescriptionBySearch(LDSC command);

	/**
	 * Performs a radio button interaction using the given command.
	 * 
	 * @param command parameters defining the radio button action
	 * @return true if successful, false otherwise
	 */
	public abstract boolean radio(RADC command);

	/**
	 * Performs a tab interaction using the given command.
	 * 
	 * @param command parameters defining the tab action
	 * @return true if successful, false otherwise
	 */
	public abstract boolean tab(TABC command);

	/**
	 * Performs a text input interaction using the given command.
	 * 
	 * @param command parameters defining the text input
	 * @return true if successful, false otherwise
	 */
	public abstract boolean text(TXTC command);

	/**
	 * Performs a select-one interaction using the given command.
	 * 
	 * @param command parameters defining the selection
	 * @return true if successful, false otherwise
	 */
	public abstract boolean selectOne(SELC command);

	/**
	 * Confirms a modal prompt.
	 * 
	 * @return true if successful, false otherwise
	 */
	public abstract boolean confirm();

	/**
	 * Verifies if the last operation succeeded.
	 * 
	 * @return true if successful, false otherwise
	 */
	public abstract boolean verifySuccess();

	/**
	 * Asserts that the last operation succeeded.
	 * <p>
	 * Throws an assertion error if it failed.
	 */
	public abstract void assertSuccess();

	/**
	 * Verifies if the last operation failed.
	 * 
	 * @return true if failure detected, false otherwise
	 */
	public abstract boolean verifyFailure();

	/**
	 * Verifies if the last operation failed with the specified message.
	 * 
	 * @param messageToCheck message to check for failure
	 * @return true if failure detected, false otherwise
	 */
	public abstract boolean verifyFailure(String messageToCheck);

	/**
	 * Asserts that the last operation failed.
	 * <p>
	 * Throws an assertion error if it succeeded.
	 */
	public abstract void assertFailure();

	/**
	 * Asserts that the last operation failed with the specified message.
	 * <p>
	 * Throws an assertion error if it succeeded.
	 * 
	 * @param messageToCheck message to check for failure
	 */
	public abstract void assertFailure(String messageToCheck);

	/**
	 * Describes the messages the page shows, for failure reports.
	 * 
	 * @return the message text, or a description of their absence; never null
	 */
	@SuppressWarnings("static-method")
	public @Nonnull String describeMessages() {
		return "(no message details available)";
	}

	/**
	 * Outputs a trace comment to the console.
	 * 
	 * @param comment comment to output
	 */
	@SuppressWarnings({
		"static-method", // an instance method, so that callers trace through the browser they drive, and tests can mock it
		"java:S106" // the harness reports its progress and failures on the console of the test run; there is no logger to send them to
	})
	public void trace(String comment) {
		System.out.println(comment);
	}

	/**
	 * Pauses the current thread for the specified milliseconds.
	 * 
	 * @param millis time to pause in milliseconds
	 * @throws DomainException if interrupted during sleep
	 */
	@SuppressWarnings("static-method")
	public void pause(long millis) {
		try {
			Thread.sleep(millis);
		} catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			throw new DomainException("Couldn't pause", e);
		}
	}
}
