package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.openqa.selenium.Dimension;
import org.skyve.sail.BrowserConfiguration.Browsers;

/**
 * Tests {@link BrowserConfiguration}: the values set on it, how they resolve under the sources of a run and under the
 * test's settings, and that a {@link BrowserConfiguration#fixed()} configuration resolves only its own values. Every
 * resolution is of given sources (or of a fixed configuration), never this JVM's system properties or environment.
 */
@SuppressWarnings("static-method")
class BrowserConfigurationTest {
	private static SailSettings.Environment sources(Map<String, String> systemProperties) {
		return new SailSettings.Environment(systemProperties, Map.of(), null, Path.of("").toAbsolutePath());
	}

	@Test
	void aFixedConfigurationResolvesOnlyItsOwnValues() {
		BrowserConfiguration configuration = new BrowserConfiguration().fixed()
																		.browser(Browsers.firefox)
																		.baseUrl("http://localhost:8180/skyve/")
																		.headless(false);
		assertAll(() -> assertEquals(Browsers.firefox, configuration.getBrowser()),
					() -> assertEquals("http://localhost:8180/skyve/", configuration.getBaseUrl()),
					() -> assertFalse(configuration.isHeadless()),
					// a system property naming another server never applies to it
					() -> assertEquals("http://localhost:8180/skyve/",
										configuration.resolve(sources(Map.of(SailSettings.BASE_URL, "http://elsewhere/skyve/"))).requireBaseUrl()));
	}

	@Test
	void aFixedConfigurationWithoutABrowserIsChromeHeadlessAndHasNoBaseUrl() {
		BrowserConfiguration configuration = new BrowserConfiguration().fixed();
		assertAll(() -> assertEquals(Browsers.chrome, configuration.getBrowser()),
					() -> assertTrue(configuration.isHeadless()),
					() -> assertThrows(IllegalStateException.class, configuration::getBaseUrl));
	}

	@Test
	void clearingTheBrowserAndTheBaseUrlLeavesTheDefaults() {
		BrowserConfiguration configuration = new BrowserConfiguration().fixed().browser(Browsers.edge).baseUrl("http://localhost:8180/skyve/");
		assertEquals(Browsers.edge, configuration.getBrowser());

		configuration.browser(null).baseUrl(null);

		assertAll(() -> assertEquals(Browsers.chrome, configuration.getBrowser()),
					() -> assertThrows(IllegalStateException.class, configuration::getBaseUrl));
	}

	@Test
	void theRunsSourcesBeatTheConfigurationsOwnValues() {
		BrowserConfiguration configuration = new BrowserConfiguration().browser(Browsers.firefox).baseUrl("http://own/skyve/").headless(true);
		SailSettings resolved = configuration.resolve(sources(Map.of(SailSettings.BROWSER, "edge",
																		SailSettings.BASE_URL, "http://run/skyve/",
																		SailSettings.HEADLESS, "false")));
		assertAll(() -> assertEquals(Browsers.edge, resolved.browser()),
					() -> assertEquals("http://run/skyve/", resolved.requireBaseUrl()),
					() -> assertFalse(resolved.headless()));
	}

	@Test
	void theConfigurationsOwnValuesApplyWhenTheRunSetsNone() {
		BrowserConfiguration configuration = new BrowserConfiguration().browser(Browsers.safari).baseUrl("http://own/skyve/").headless(false);
		SailSettings resolved = configuration.resolve(SailSettings.Environment.none());
		assertAll(() -> assertEquals(Browsers.safari, resolved.browser()),
					() -> assertEquals("http://own/skyve/", resolved.requireBaseUrl()),
					() -> assertFalse(resolved.headless()));
	}

	@Test
	void theTestsSettingsBeatTheConfigurationsOwnValues() {
		SailSettings.Code code = SailSettings.code();
		code.set(SailSettings.BASE_URL, "http://test/skyve/");
		BrowserConfiguration configuration = new BrowserConfiguration().baseUrl("http://own/skyve/").browser(Browsers.firefox);
		assertSame(configuration, configuration.settings(code));

		SailSettings resolved = configuration.resolve(SailSettings.Environment.none());

		assertAll(() -> assertEquals("http://test/skyve/", resolved.requireBaseUrl()),
					// the test's settings say nothing of the browser, so the configuration's own applies
					() -> assertEquals(Browsers.firefox, resolved.browser()));
	}

	@Test
	void aFixedConfigurationIgnoresTheTestsSettings() {
		SailSettings.Code code = SailSettings.code();
		code.set(SailSettings.BASE_URL, "http://test/skyve/");
		BrowserConfiguration configuration = new BrowserConfiguration().fixed().baseUrl("http://own/skyve/").settings(code);
		assertEquals("http://own/skyve/", configuration.getBaseUrl());
	}

	@Test
	void theProfileIsMadeAbsoluteAndNormalisedAndCanBeCleared() {
		BrowserConfiguration configuration = new BrowserConfiguration();
		assertNull(configuration.getProfile());

		configuration.profile(Path.of("target", "x", "..", "device"));
		Path profile = java.util.Objects.requireNonNull(configuration.getProfile());
		assertAll(() -> assertTrue(profile.isAbsolute()),
					() -> assertEquals(Path.of("target", "device").toAbsolutePath(), profile));

		configuration.profile(null);
		assertNull(configuration.getProfile());
	}

	@Test
	void extraArgumentsAreKeptInOrderAndCannotBeChanged() {
		BrowserConfiguration configuration = new BrowserConfiguration();
		assertTrue(configuration.getArguments().isEmpty());

		assertSame(configuration, configuration.arguments("--a", "--b=1"));
		configuration.arguments("--c");

		List<String> arguments = configuration.getArguments();
		assertAll(() -> assertEquals(List.of("--a", "--b=1", "--c"), arguments),
					() -> assertThrows(UnsupportedOperationException.class, () -> arguments.add("--d")));
	}

	@Test
	void theUserDataDirectoryIsSetByTheProfileOnly() {
		BrowserConfiguration configuration = new BrowserConfiguration();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> configuration.arguments("--ok", "--user-data-dir=/tmp/x"));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("--user-data-dir=/tmp/x"), eMessage),
					() -> assertTrue(eMessage.contains("profile()"), eMessage),
					// the argument before it was kept, the refused one was not
					() -> assertEquals(List.of("--ok"), configuration.getArguments()));
	}

	@Test
	void theWindowAndTimeoutsAndUserAgentAreKept() {
		BrowserConfiguration configuration = new BrowserConfiguration();
		assertAll(() -> assertNull(configuration.getResolution()),
					() -> assertNull(configuration.getPageLoadTimeout()),
					() -> assertNull(configuration.getImplicitlyWait()),
					() -> assertNull(configuration.getScriptTimeout()),
					() -> assertNull(configuration.getUserAgentString()));

		configuration.resolution(800, 600)
						.pageLoadTimeout(Duration.ofSeconds(1))
						.implicitlyWait(Duration.ofSeconds(2))
						.scriptTimeout(Duration.ofSeconds(3))
						.userAgentString("agent/1");

		assertAll(() -> assertEquals(new Dimension(800, 600), configuration.getResolution()),
					() -> assertEquals(Duration.ofSeconds(1), configuration.getPageLoadTimeout()),
					() -> assertEquals(Duration.ofSeconds(2), configuration.getImplicitlyWait()),
					() -> assertEquals(Duration.ofSeconds(3), configuration.getScriptTimeout()),
					() -> assertEquals("agent/1", configuration.getUserAgentString()));
	}
}
