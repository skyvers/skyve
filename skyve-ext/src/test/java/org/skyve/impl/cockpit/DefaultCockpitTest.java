package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

/**
 * Tests how the default cockpit shortens text to fit its fields and what it refuses before any query; its persistence
 * is tested by H2 tests in skyve-war.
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

	@Test
	void aPageAfterANotificationNeedsBothItsCreatedTimeAndItsId() {
		DefaultCockpit cockpit = new DefaultCockpit();
		User user = mock(User.class);
		Timestamp time = new Timestamp();

		assertThrows(IllegalArgumentException.class, () -> cockpit.getNotifications(user, time, null, 5));
		assertThrows(IllegalArgumentException.class, () -> cockpit.getNotifications(user, null, "n1", 5));
	}
}
