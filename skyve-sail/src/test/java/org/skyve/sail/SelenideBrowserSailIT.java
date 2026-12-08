package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.OutputStream;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executors;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.By;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.TimeoutException;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;

import jakarta.annotation.Nonnull;

/**
 * Tests the browser behaviour that every renderer shares ({@link Selenide}: signing in and out, waiting, opening pages
 * and windows, going back and reloading) in a headless Chrome against a stand-in for Skyve's pages, served by a JDK
 * {@link HttpServer}: a sign in page with the fields, the Remember me box and the error message of Skyve's, a home page,
 * and the pages that the steps open. It needs no Skyve server, only Chrome. PrimeFaces' browser is the vehicle, and
 * none of what is tested here is specific to it.
 * <p>
 * Every wait is on a named event with the (short) timeout the test sets; the one server request that never answers
 * waits for a latch that the test's clean up opens.
 */
@Tag("sail")
@SuppressWarnings("java:S5960") // test-only assertions
class SelenideBrowserSailIT {
	/** The password that the stand-in server accepts for the user {@code good}. */
	private static final String PASSWORD = "pw";

	@Nonnull private final PrimeFacesSelenide selenium = new PrimeFacesSelenide();
	private HttpServer server;
	private String baseUrl;
	/** Whether the browser is signed in (the stand-in has one user at a time). */
	private volatile boolean signedIn;
	/** The form fields of the last sign in request. */
	private volatile Map<String, String> lastSignIn = Map.of();
	/** When set, the sign in page empties its password each time it is typed in, so that the typing never takes. */
	private volatile boolean stubborn;
	/** When set, the page shows the sign in page's field once, then lets it take the value: the first typing is undone. */
	private volatile boolean fickle;
	/** When set, the roles request never answers (until the clean up). */
	private volatile boolean silent;
	private final CountDownLatch cleanedUp = new CountDownLatch(1);

	@BeforeEach
	void startTheServerAndBrowser() throws IOException {
		server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0);
		// the request that never answers must not stop the others being served
		server.setExecutor(Executors.newCachedThreadPool(r -> {
			Thread result = new Thread(r, "sail-selenide-it-server");
			result.setDaemon(true);
			return result;
		}));
		server.createContext("/skyve/", this::serve);
		server.start();
		baseUrl = "http://localhost:" + server.getAddress().getPort() + "/skyve/";
		// the settings come from the code alone, so that a -Dsail.baseUrl for the other tests does not move this one
		SailSettings settings = SailSettings.resolve(SailSettings.Environment.none(),
														List.of(SailSettings.code().baseUrl(baseUrl).timeoutSeconds(3).layer()));
		selenium.startBrowser(new BrowserConfiguration().browser(BrowserConfiguration.Browsers.chrome), settings);
	}

	@AfterEach
	void cleanUp() {
		cleanedUp.countDown();
		selenium.stopBrowser();
		SailServerLock.releaseAll();
		server.stop(0);
	}

	/** Serves the stand-in's pages. */
	private void serve(@Nonnull HttpExchange exchange) throws IOException {
		String path = exchange.getRequestURI().getPath().substring("/skyve/".length());
		String query = exchange.getRequestURI().getQuery();
		switch (path) {
			case "" -> html(exchange, signedIn ? page("Home", "<a id='next' href='second'>second</a>" +
															"<a id='blank' target='_blank' href='second'>second, in a new window</a>") :
												signInPage(query));
			case "loginCheck" -> {
				String body;
				try (java.io.InputStream in = exchange.getRequestBody()) {
					body = new String(in.readAllBytes(), StandardCharsets.UTF_8);
				}
				Map<String, String> fields = new HashMap<>();
				for (String pair : body.split("&")) {
					String[] parts = pair.split("=", 2);
					fields.put(URLDecoder.decode(parts[0], StandardCharsets.UTF_8),
								(parts.length == 1) ? "" : URLDecoder.decode(parts[1], StandardCharsets.UTF_8));
				}
				lastSignIn = fields;
				String user = fields.get("user");
				signedIn = "good".equals(user) && PASSWORD.equals(fields.get("password"));
				redirect(exchange, signedIn ? "" : ("plain".equals(user) ? "?plain" : "?error"));
			}
			case "loggedOut" -> {
				signedIn = false;
				html(exchange, signInPage(null));
			}
			case "second" -> html(exchange, page("Second", "<a id='home' href='.'>home</a>"));
			case "other" -> html(exchange, page("Other", "<p>another page</p>"));
			case "pages/error.jsp" -> html(exchange, page("Error", "<p>The server failed</p>"));
			case "sailrecording" -> roles(exchange);
			default -> {
				exchange.sendResponseHeaders(404, -1);
				exchange.close();
			}
		}
	}

	/** Answers the roles request: the user's roles, none when signed out, or not at all. */
	private void roles(@Nonnull HttpExchange exchange) throws IOException {
		if (silent) {
			try {
				// the browser's script gives up first (an event on the browser's side), or the test has ended
				cleanedUp.await();
			}
			catch (@SuppressWarnings("unused") InterruptedException e) {
				Thread.currentThread().interrupt();
			}
			exchange.close();
			return;
		}
		if (! signedIn) {
			exchange.sendResponseHeaders(404, -1);
			exchange.close();
			return;
		}
		byte[] body = "{\"roles\":[\"admin.BasicUser\",\"admin.Other\"]}".getBytes(StandardCharsets.UTF_8);
		exchange.getResponseHeaders().add("Content-Type", "application/json");
		exchange.sendResponseHeaders(200, body.length);
		try (OutputStream out = exchange.getResponseBody()) {
			out.write(body);
		}
	}

	private static String page(String title, String body) {
		return "<html><head><title>" + title + "</title></head><body>" + body + "</body></html>";
	}

	private String signInPage(String query) {
		String script = "";
		if (stubborn) {
			// whatever is typed in the password is wiped, as a page that moves the focus loses what is typed
			script = "<script>document.addEventListener('DOMContentLoaded', function () {" +
						"document.getElementsByName('password')[0].addEventListener('input', function (e) {e.target.value = '';});});</script>";
		}
		else if (fickle) {
			// only the first typing is lost
			script = "<script>document.addEventListener('DOMContentLoaded', function () {" +
						"var first = true;" +
						"document.getElementsByName('password')[0].addEventListener('input', function (e) {" +
						"if (first) {first = false; e.target.value = '';}});});</script>";
		}
		String error = "?error".equals("?" + query) ? "<div class='ui error message'>  Invalid\n   credentials </div>" : "";
		return page("Sign in", "<form name='loginForm' method='post' action='loginCheck'>" +
								"<input name='customer'><input name='user'><input type='password' name='password'>" +
								"<input type='checkbox' id='remember' name='remember'><label for='remember'>Remember me</label>" +
								"<input type='submit' value='Sign in'></form>" + error + script);
	}

	private static void html(@Nonnull HttpExchange exchange, @Nonnull String page) throws IOException {
		byte[] body = page.getBytes(StandardCharsets.UTF_8);
		exchange.getResponseHeaders().add("Content-Type", "text/html; charset=utf-8");
		exchange.sendResponseHeaders(200, body.length);
		try (OutputStream out = exchange.getResponseBody()) {
			out.write(body);
		}
	}

	private void redirect(@Nonnull HttpExchange exchange, @Nonnull String location) throws IOException {
		exchange.getResponseHeaders().add("Location", baseUrl + location);
		exchange.sendResponseHeaders(302, -1);
		exchange.close();
	}

	@Test
	void theBaseUrlIsTheServersAndAnUnstartedBrowserHasNone() {
		assertAll(() -> assertEquals(baseUrl, selenium.getBaseUrl()),
					() -> assertEquals("The browser has not started", assertThrows(IllegalStateException.class, () -> new PrimeFacesSelenide().getBaseUrl()).getMessage()));
	}

	@Test
	void signingInOpensTheHomePageAndSigningOutTheSignInPage() {
		selenium.login(null, "good", PASSWORD, null);
		assertAll(() -> assertNull(selenium.getLoginError()),
					() -> assertFalse(selenium.isLoginPage(), "the home page"),
					() -> assertEquals("Home", selenium.driver.getTitle()));
		selenium.logout();
		assertAll(() -> assertTrue(selenium.isLoginPage(), "signed out"),
					() -> assertTrue(selenium.driver.getCurrentUrl().endsWith("/loggedOut"), selenium.driver.getCurrentUrl()));
	}

	@Test
	void aCustomerAndTheRememberMeBoxAreSentWithTheSignIn() {
		selenium.login("acme", "good", PASSWORD, Boolean.TRUE);
		assertAll(() -> assertNull(selenium.getLoginError()),
					() -> assertEquals("acme", lastSignIn.get("customer")),
					() -> assertEquals("on", lastSignIn.get("remember"), "the box was ticked: " + lastSignIn));
		selenium.logout();
		selenium.login("good", PASSWORD); // not remembered, and no customer
		assertAll(() -> assertNull(selenium.getLoginError()),
					() -> assertEquals("", lastSignIn.get("customer")),
					() -> assertNull(lastSignIn.get("remember"), "the box was left as the page shows it: " + lastSignIn));
		selenium.logout();
		selenium.login(null, "good", PASSWORD, Boolean.FALSE);
		assertNull(lastSignIn.get("remember"), "the box was unticked: " + lastSignIn);
	}

	@Test
	void aRefusedSignInSaysWhyAndASignInWithoutAMessageSaysSo() {
		selenium.login("bad", "nope");
		assertEquals("Invalid credentials", selenium.getLoginError());
		selenium.login(null, "plain", "x", null);
		assertEquals("still on the sign in page", selenium.getLoginError());
		selenium.login("good", PASSWORD);
		assertNull(selenium.getLoginError(), "the error is of the last sign in");
	}

	@Test
	void signingInWhileSignedInSignsOutFirst() {
		selenium.login("good", PASSWORD);
		assertFalse(selenium.isLoginPage());
		selenium.login("good", PASSWORD);
		assertAll(() -> assertNull(selenium.getLoginError()),
					() -> assertFalse(selenium.isLoginPage()));
	}

	@Test
	void aSignInWhoseTypingIsUndoneTypesAgain() {
		fickle = true;
		selenium.login("good", PASSWORD);
		assertNull(selenium.getLoginError());
	}

	@Test
	void aSignInWhoseTypingNeverTakesFails() {
		stubborn = true;
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenium.login("good", PASSWORD));
		assertEquals("The sign in fields did not take the typed values after 3 attempts", e.getMessage());
	}

	@Test
	void theUsersRolesAreAskedOfTheServerInTheBrowsersSession() {
		selenium.login("good", PASSWORD);
		assertEquals(List.of("admin.BasicUser", "admin.Other"), selenium.signedInRoleNames());
		selenium.logout();
		assertNull(selenium.signedInRoleNames(), "the server does not answer a signed out browser");
	}

	@Test
	void aRolesRequestThatNeverAnswersIsNoRoles() {
		selenium.login("good", PASSWORD);
		silent = true;
		// the script's own timeout is the event: the browser gives up on the request
		selenium.driver.manage().timeouts().scriptTimeout(Duration.ofMillis(500));
		assertNull(selenium.signedInRoleNames());
	}

	@Test
	void anEventThatNeverHappensTimesOutNamingWhatWasWaitedFor() {
		TimeoutException e = assertThrows(TimeoutException.class, () -> selenium.waitFor("the page to turn blue", d -> null));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("waiting for the page to turn blue"), eMessage);
		assertThrows(TimeoutException.class, () -> selenium.waitFor(Duration.ofMillis(300), Duration.ofMillis(100), d -> null));
		selenium.get("second");
		assertEquals("Second", selenium.waitFor(d -> d.getTitle()));
		assertEquals("Second", selenium.waitFor("the title", d -> d.getTitle()));
		assertEquals("Second", selenium.waitFor(Duration.ofSeconds(2), Duration.ofMillis(50), d -> d.getTitle()));
	}

	@Test
	void pagesOpenRelativeToTheBaseUrlOrAsTheyAre() {
		selenium.get("second");
		assertEquals(baseUrl + "second", selenium.driver.getCurrentUrl());
		selenium.openUrl(baseUrl + "other");
		assertEquals("Other", selenium.driver.getTitle());
	}

	@Test
	void theServerErrorPageIsRecognisedWhereTheBrowserIs() {
		selenium.get("second");
		assertNull(selenium.serverErrorPage());
		selenium.get("pages/error.jsp?ref=1");
		assertEquals(baseUrl + "pages/error.jsp?ref=1", selenium.serverErrorPage());
	}

	@Test
	void backGoesToTheEarlierPageAndFailsWhereThereIsNone() {
		// a new tab has no history; the window the browser started in has its start page's
		selenium.driver.switchTo().newWindow(org.openqa.selenium.WindowType.TAB);
		IllegalStateException none = assertThrows(IllegalStateException.class, () -> selenium.back());
		String noneMessage = none.getMessage();
		assertTrue(noneMessage.contains("no earlier page"), noneMessage);
		selenium.get("second");
		selenium.get("other");
		selenium.back();
		assertEquals("Second", selenium.driver.getTitle());
		selenium.get("second#fragment");
		selenium.back(); // the same page at an earlier URL
		assertEquals(baseUrl + "second", selenium.driver.getCurrentUrl());
	}

	@Test
	void reloadWaitsForTheReloadedPage() {
		selenium.get("second");
		((JavascriptExecutor) selenium.driver).executeScript("window.sailMarked = true;");
		selenium.reload();
		assertEquals(Boolean.TRUE, ((JavascriptExecutor) selenium.driver).executeScript("return window.sailMarked === undefined;"),
						"the page is a new document");
	}

	@Test
	void aLinkThatOpensANewWindowIsFollowedIntoItAndClosedBackToItsOpener() {
		selenium.login("good", PASSWORD);
		String home = selenium.driver.getWindowHandle();
		String opener = selenium.openNewWindow(() -> selenium.driver.findElement(By.id("blank")).click(), "the blank link");
		assertAll(() -> assertEquals(home, opener),
					() -> assertEquals("Second", selenium.driver.getTitle()),
					() -> assertEquals(2, selenium.driver.getWindowHandles().size()));
		selenium.closeWindowAndReturnTo(opener);
		assertAll(() -> assertEquals(home, selenium.driver.getWindowHandle()),
					() -> assertEquals("Home", selenium.driver.getTitle()),
					() -> assertEquals(1, selenium.driver.getWindowHandles().size()));
	}

	@Test
	void aGestureThatLoadsItsPageInTheSameWindowIsRefused() {
		selenium.login("good", PASSWORD);
		IllegalStateException e = assertThrows(IllegalStateException.class,
												() -> selenium.openNewWindow(() -> selenium.driver.findElement(By.id("next")).click(), "the link"));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("the link opened its page in this window, not a new one"), eMessage);
	}

	@Test
	void aGestureThatOpensNothingTimesOut() {
		selenium.login("good", PASSWORD);
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> selenium.openNewWindow(() -> { /* nothing happens */ }, "the idle gesture"));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("the idle gesture opened no new window in 3 s"), eMessage);
	}

	@Test
	void aUrlIsOpenedInANewTabAndClosedBackToTheOpener() {
		selenium.get("second");
		String opener = selenium.getInNewWindow("other");
		assertAll(() -> assertEquals("Other", selenium.driver.getTitle()),
					() -> assertEquals(2, selenium.driver.getWindowHandles().size()));
		selenium.closeWindowAndReturnTo(opener);
		assertEquals("Second", selenium.driver.getTitle());
		String again = selenium.openUrlInNewWindow(baseUrl + "other");
		selenium.closeWindowAndReturnTo(again);
		assertEquals(1, selenium.driver.getWindowHandles().size());
	}

	@Test
	void aWindowThatHasClosedAlreadyIsNotAnError() {
		selenium.get("second");
		String opener = selenium.getInNewWindow("other");
		// the window is closed before the step is: the driver's close then finds no window
		selenium.driver.close();
		selenium.closeWindowAndReturnTo(opener);
		assertEquals("Second", selenium.driver.getTitle());
	}
}
