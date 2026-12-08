package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

import org.junit.jupiter.api.Test;
import org.openqa.selenium.firefox.FirefoxProfile;

/**
 * Tests the options that {@link CrossBrowserSelenium} starts Firefox with, without a browser.
 */
class CrossBrowserSeleniumFirefoxTest {
	/** Firefox's preference that replaces the user agent it sends. */
	private static final String USER_AGENT_OVERRIDE = "general.useragent.override";

	/** A configuration's user agent becomes the profile's user agent override; with none, the profile overrides nothing. */
	@Test
	@SuppressWarnings("static-method")
	void firefoxSendsTheConfiguredUserAgent() {
		String iPad = Devices.ipad.userAgentString;
		FirefoxProfile device = CrossBrowserSelenium.firefoxOptions(new BrowserConfiguration().userAgentString(iPad), true).getProfile();
		FirefoxProfile plain = CrossBrowserSelenium.firefoxOptions(new BrowserConfiguration(), false).getProfile();

		assertAll(() -> assertEquals(iPad, device.getStringPreference(USER_AGENT_OVERRIDE, null)),
					() -> assertNull(plain.getStringPreference(USER_AGENT_OVERRIDE, null)));
	}
}
