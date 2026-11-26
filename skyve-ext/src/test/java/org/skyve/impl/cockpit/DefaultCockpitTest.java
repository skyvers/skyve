package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

import org.junit.jupiter.api.Test;

/**
 * Tests how the default cockpit shortens text to fit its fields; its persistence is tested by H2 tests in skyve-war.
 */
@SuppressWarnings("static-method")
class DefaultCockpitTest {
	@Test
	void textThatFitsIsKeptAsItIs() {
		assertEquals("12345", DefaultCockpit.shorten("12345", 5));
		assertNull(DefaultCockpit.shorten(null, 5));
	}

	@Test
	void textThatIsTooLongIsShortenedToTheLengthWithAnEllipsis() {
		assertEquals("1234\u2026", DefaultCockpit.shorten("123456", 5));
	}
}
