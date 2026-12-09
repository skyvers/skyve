package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.lang.reflect.Field;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;

/**
 * Tests {@link FixedWindowCounter} at chosen times: a key may have a limit's events in a window of a minute that
 * starts with its first event, is then told how long to wait until the window ends, and starts afresh once it has;
 * keys are counted apart; an ended window restarts at once; ended windows leave memory once a minute; and a full
 * counter forgets ended windows when a new key arrives, else counts no new key.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class FixedWindowCounterTest {
	private static final String KEY = "192.0.2.1";
	private static final String OTHER = "192.0.2.2";
	private static final int LIMIT = 20;
	private static final long START = 1_000_000L;

	/**
	 * A key is refused once it has had the limit's events, with the seconds left in its window rounded up, until the
	 * window ends; another key is not affected, and checking counts nothing.
	 */
	@Test
	void aKeyIsRefusedOnceItHasReachedTheLimitUntilItsWindowEnds() {
		FixedWindowCounter counter = new FixedWindowCounter("test", 10);
		for (int i = 0; i < LIMIT - 1; i++) {
			assertEquals(0, counter.count(KEY, LIMIT, START + i));
		}
		int beforeLast = counter.retryAfterSeconds(KEY, LIMIT, START + 100L);
		int last = counter.count(KEY, LIMIT, START + 100L);

		assertAll(() -> assertEquals(0, beforeLast, "one event to spare, and checking counts nothing"),
					() -> assertEquals(0, last, "the last event counted"),
					() -> assertEquals(60, counter.count(KEY, LIMIT, START + 100L), "the minute, rounded up"),
					() -> assertEquals(60, counter.retryAfterSeconds(KEY, LIMIT, START + 100L)),
					() -> assertEquals(1, counter.retryAfterSeconds(KEY, LIMIT, START + 59_999L), "a millisecond is a second"),
					() -> assertEquals(30, counter.retryAfterSeconds(KEY, LIMIT, START + 30_000L)),
					() -> assertEquals(0, counter.count(OTHER, LIMIT, START + 100L), "another key"),
					() -> assertEquals(0, counter.retryAfterSeconds(KEY, LIMIT, START + 60_000L), "the window has ended"));
	}

	/**
	 * An event after the window ends starts a new window, a minute from that event.
	 */
	@Test
	void anEventAfterTheWindowEndsStartsANewWindow() {
		FixedWindowCounter counter = new FixedWindowCounter("test", 10);
		for (int i = 0; i < LIMIT; i++) {
			counter.count(KEY, LIMIT, START);
		}
		int newWindow = counter.count(KEY, LIMIT, START + 60_000L);
		int afterOne = counter.retryAfterSeconds(KEY, LIMIT, START + 60_001L);
		for (int i = 1; i < LIMIT; i++) {
			counter.count(KEY, LIMIT, START + 61_000L);
		}

		assertAll(() -> assertEquals(0, newWindow),
					() -> assertEquals(0, afterOne, "one event in the new window"),
					() -> assertEquals(59, counter.retryAfterSeconds(KEY, LIMIT, START + 61_000L), "the new window, from its first event"));
	}

	/**
	 * A full counter counts a kept key but not a new one, until the kept windows end: the first new key's event then
	 * forgets them and is counted.
	 */
	@Test
	void aFullCounterForgetsEndedWindowsAndElseCountsNoNewKey() {
		FixedWindowCounter counter = new FixedWindowCounter("test", 2);
		counter.count("a", LIMIT, START);
		counter.count("b", LIMIT, START + 30_000L);
		// full of windows that have not ended: a new key is not counted, a kept one still is
		for (int i = 0; i < LIMIT; i++) {
			counter.count(KEY, LIMIT, START + 30_001L);
			counter.count("a", LIMIT, START + 30_001L);
		}
		int whileFull = counter.retryAfterSeconds(KEY, LIMIT, START + 30_001L);
		int kept = counter.retryAfterSeconds("a", LIMIT, START + 30_001L);
		// a's window has ended and b's has not: a new key takes a's place
		for (int i = 0; i < LIMIT; i++) {
			counter.count(KEY, LIMIT, START + 60_000L);
		}
		int afterEnded = counter.retryAfterSeconds(KEY, LIMIT, START + 60_000L);
		// b and KEY are kept, so another new key is not counted
		for (int i = 0; i < LIMIT; i++) {
			counter.count(OTHER, LIMIT, START + 60_000L);
		}
		int stillFull = counter.retryAfterSeconds(OTHER, LIMIT, START + 60_000L);

		assertAll(() -> assertEquals(0, whileFull, "a new key while full"),
					() -> assertEquals(30, kept, "a kept key"),
					() -> assertEquals(60, afterEnded, "the ended window forgotten at once"),
					() -> assertEquals(0, stillFull, "full again"));
	}

	/**
	 * A key whose window ended before the once-a-minute forgetting has run starts a new window at its next event, so it
	 * is refused again once it has had the limit's events in that window, not let through until its old window is
	 * forgotten.
	 */
	@Test
	void anEndedWindowNotYetForgottenRestartsAtTheNextEvent() {
		FixedWindowCounter counter = new FixedWindowCounter("test", 10);
		// forgets at START, and at START + 60,000 when KEY's window, from START + 1, has not quite ended
		counter.retryAfterSeconds(OTHER, LIMIT, START);
		countToLimit(counter, KEY, START + 1L);
		counter.retryAfterSeconds(OTHER, LIMIT, START + 60_000L);
		// KEY's window has ended; the next forgetting is a minute away
		countToLimit(counter, KEY, START + 60_001L);
		assertEquals(60, counter.count(KEY, LIMIT, START + 60_001L), "refused in the new window");
	}

	/**
	 * A full counter forgets ended windows when a new key arrives, without waiting for the once-a-minute forgetting, and
	 * counts the new key.
	 */
	@Test
	void aFullCounterForgetsEndedWindowsWhenANewKeyArrives() {
		FixedWindowCounter counter = new FixedWindowCounter("test", 1);
		// forgets at START, and at START + 60,000 when KEY's window, from START + 1, has not quite ended
		counter.retryAfterSeconds(OTHER, 1, START);
		counter.count(KEY, 1, START + 1L);
		counter.retryAfterSeconds(OTHER, 1, START + 60_000L);
		// full, of a window that has ended: OTHER takes its place and is counted
		int first = counter.count(OTHER, 1, START + 60_001L);
		assertAll(() -> assertEquals(0, first),
					() -> assertEquals(60, counter.count(OTHER, 1, START + 60_001L), "counted, so refused at the limit"));
	}

	/**
	 * Ended windows leave memory once a minute even when the counter is not full, so a counter of many keys holds only
	 * the last minute's.
	 */
	@Test
	void endedWindowsAreForgottenOnceAMinute() throws Exception {
		FixedWindowCounter counter = new FixedWindowCounter("test", Integer.MAX_VALUE);
		counter.count(KEY, LIMIT, START);
		counter.count(OTHER, LIMIT, START + 30_000L);
		int beforeAMinute = windows(counter).size();
		// a minute after the last forgetting: KEY's window has ended, OTHER's has not
		counter.retryAfterSeconds(OTHER, LIMIT, START + 60_000L);
		Map<?, ?> afterAMinute = windows(counter);
		assertAll(() -> assertEquals(2, beforeAMinute),
					() -> assertEquals(Set.of(OTHER), afterAMinute.keySet()));
	}

	/**
	 * A counter keeps at least one key.
	 */
	@Test
	void aCounterKeepsAtLeastOneKey() {
		assertThrows(IllegalArgumentException.class, () -> new FixedWindowCounter("test", 0));
	}

	/** Counts a key's events up to the limit at one time, each of which must be counted. */
	private static void countToLimit(FixedWindowCounter counter, String key, long now) {
		for (int i = 0; i < LIMIT; i++) {
			assertEquals(0, counter.count(key, LIMIT, now), key + " event " + i);
		}
	}

	/** Reads a counter's windows, which it does not expose, to see what it keeps in memory. */
	@SuppressWarnings("java:S3011") // the windows are private; a test of what leaves memory must read them
	private static Map<?, ?> windows(FixedWindowCounter counter) throws Exception {
		Field windows = FixedWindowCounter.class.getDeclaredField("windows");
		windows.setAccessible(true);
		return (Map<?, ?>) windows.get(counter);
	}
}
