package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.impl.web.service.agent.mcp.McpServlet.FailureThrottle;

/**
 * Tests {@link FailureThrottle} with no server, at chosen times: an address may fail
 * {@value McpServlet#FAILURES_PER_MINUTE} times in a window of a minute that starts with its first failure, is then
 * told how long to wait until the window ends, and starts afresh once it has; addresses are counted apart.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class McpFailureThrottleTest {
	private static final String ADDRESS = "192.0.2.1";
	private static final String OTHER = "192.0.2.2";
	private static final long START = 1_000_000L;

	@Test
	void anAddressIsRefusedOnceItHasFailedTooOftenUntilItsWindowEnds() {
		FailureThrottle throttle = new FailureThrottle();
		for (int i = 0; i < McpServlet.FAILURES_PER_MINUTE - 1; i++) {
			throttle.fail(ADDRESS, START + i);
		}
		int beforeLast = throttle.retryAfterSeconds(ADDRESS, START + 100L);
		throttle.fail(ADDRESS, START + 100L);

		assertAll(() -> assertEquals(0, beforeLast, "one failure to spare"),
					() -> assertEquals(60, throttle.retryAfterSeconds(ADDRESS, START + 100L), "the minute, rounded up"),
					() -> assertEquals(1, throttle.retryAfterSeconds(ADDRESS, START + 59_999L), "a millisecond is a second"),
					() -> assertEquals(30, throttle.retryAfterSeconds(ADDRESS, START + 30_000L)),
					() -> assertEquals(0, throttle.retryAfterSeconds(OTHER, START + 100L), "another address"),
					() -> assertEquals(0, throttle.retryAfterSeconds(ADDRESS, START + 60_000L), "the window has ended"));
	}

	@Test
	void aFailureAfterTheWindowEndsStartsANewWindow() {
		FailureThrottle throttle = new FailureThrottle();
		for (int i = 0; i < McpServlet.FAILURES_PER_MINUTE; i++) {
			throttle.fail(ADDRESS, START);
		}
		throttle.fail(ADDRESS, START + 60_000L);
		int afterOne = throttle.retryAfterSeconds(ADDRESS, START + 60_001L);
		for (int i = 1; i < McpServlet.FAILURES_PER_MINUTE; i++) {
			throttle.fail(ADDRESS, START + 61_000L);
		}

		assertAll(() -> assertEquals(0, afterOne, "one failure in the new window"),
					() -> assertEquals(59, throttle.retryAfterSeconds(ADDRESS, START + 61_000L), "the new window, from its first failure"));
	}

	@Test
	void endedWindowsAreForgottenAtMostOnceAMinute() {
		FailureThrottle throttle = new FailureThrottle();
		throttle.fail(ADDRESS, START);
		throttle.fail(OTHER, START + 30_000L);
		// the first check forgets nothing, as no window has ended, and remembers when it looked
		throttle.retryAfterSeconds(OTHER, START + 1L);
		Set<String> during = Set.copyOf(throttle.windows.keySet());
		// ADDRESS's window has ended, but a minute has not passed since the last look
		throttle.retryAfterSeconds(OTHER, START + 60_000L);
		Set<String> tooSoon = Set.copyOf(throttle.windows.keySet());
		throttle.retryAfterSeconds(OTHER, START + 60_001L);
		Set<String> after = Set.copyOf(throttle.windows.keySet());

		assertAll(() -> assertEquals(Set.of(ADDRESS, OTHER), during),
					() -> assertEquals(Set.of(ADDRESS, OTHER), tooSoon),
					() -> assertEquals(Set.of(OTHER), after, "only the window that has not ended"));
	}
}
