package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

/**
 * Tests what {@link Selenide#signInFailure(String)} reports for a failed sign in, without a browser.
 */
class SelenideSignInFailureTest {
	private static final String STILL = "still on the sign in page";

	/** The sign in page always has the error element, so a failed sign in with no message has an empty one. */
	@Test
	@SuppressWarnings("static-method")
	void aBannerWithNoTextReportsThatTheBrowserIsStillOnTheSignInPage() {
		assertEquals(STILL, Selenide.signInFailure(""));
		assertEquals(STILL, Selenide.signInFailure(" \n\t "));
		assertEquals(STILL, Selenide.signInFailure(null));
	}

	@Test
	@SuppressWarnings("static-method")
	void aBannerWithTextReportsItWithItsWhiteSpaceCollapsed() {
		assertEquals("Invalid credentials Try again", Selenide.signInFailure("  Invalid\n credentials\tTry   again "));
	}
}
