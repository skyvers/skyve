package org.skyve.impl.web.service.agent;

import java.util.HashMap;
import java.util.Map;

import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;

/**
 * Counts events by key in fixed windows of a minute, each starting with its key's first event, and says how long a
 * key that has reached a limit must wait until its window ends. In memory on one node. The agent service's per-user
 * rate limit and the MCP transport's failed-authentication throttle count with it.
 *
 * <p>Windows that have ended are forgotten at most once a minute. At most a given number of keys are kept, so that
 * keys made up by the thousand cannot exhaust memory: when the counter is full, ended windows are forgotten at once,
 * and if it is still full a new key's event is not counted (logged at WARN at most once a minute).
 *
 * <p>Times are passed in, in milliseconds since the epoch, so that a caller decides what "now" is.
 *
 * <p>Threading: thread-safe; its state is guarded by the instance's monitor.
 */
public final class FixedWindowCounter {
	/** The length of a window. */
	private static final long WINDOW_MILLIS = 60_000L;

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(FixedWindowCounter.class);

	/**
	 * A key's window: when it started and the events counted in it. Guarded by the counter's monitor.
	 */
	private static final class Window {
		/** When the window started, in milliseconds since the epoch. */
		private final long start;
		/** The events counted in the window. */
		private int events;

		/**
		 * Starts a window with no events.
		 *
		 * @param start when the window starts, in milliseconds since the epoch
		 */
		private Window(long start) {
			this.start = start;
		}
	}

	/** What is counted, for the log line of a full counter. */
	private final @Nonnull String name;
	/** The most keys kept. */
	private final int maxKeys;
	/** Each key's window, from its first event until the window is forgotten. */
	private final Map<String, Window> windows = new HashMap<>();
	/** When ended windows were last forgotten, in milliseconds since the epoch. */
	private long lastForgotten = 0L;
	/** When a full counter was last logged, in milliseconds since the epoch. */
	private long lastFull = 0L;

	/**
	 * Creates a counter.
	 *
	 * @param name what is counted, for the log line of a full counter, such as "MCP failed authentications"; must not
	 * 			be {@code null}
	 * @param maxKeys the most keys kept, at least 1
	 * @throws IllegalArgumentException if {@code maxKeys} is less than 1
	 */
	public FixedWindowCounter(@Nonnull String name, int maxKeys) {
		if (maxKeys < 1) {
			throw new IllegalArgumentException("A counter keeps at least one key, not " + maxKeys);
		}
		this.name = name;
		this.maxKeys = maxKeys;
	}

	/**
	 * Returns how long a key must wait, once it has reached a limit, until its window ends. Counts nothing.
	 *
	 * <p>Complexity: O(1) time, and O(k) at most once a minute to forget the ended windows of the k keys kept.
	 *
	 * @param key the key; must not be {@code null}
	 * @param limit the events a key may have in a window
	 * @param now the time, in milliseconds since the epoch
	 * @return the seconds until the key's window ends, rounded up (at least 1), if the key has had {@code limit}
	 * 			events in its window; else 0
	 */
	public synchronized int retryAfterSeconds(@Nonnull String key, int limit, long now) {
		forget(now);
		Window window = windows.get(key);
		if ((window == null) || (now - window.start >= WINDOW_MILLIS) || (window.events < limit)) {
			return 0;
		}
		long remaining = window.start + WINDOW_MILLIS - now;
		return (int) ((remaining + 999L) / 1000L);
	}

	/**
	 * Counts an event of a key, unless the key has reached a limit, in which case it says how long to wait.
	 *
	 * <p>Side effects: starts a new window for the key when it has none or its window has ended; a new key is not
	 * counted while the counter is full of windows that have not ended.
	 *
	 * <p>Complexity: as {@link #retryAfterSeconds}, and O(k) when a new key finds the counter full.
	 *
	 * @param key the key; must not be {@code null}
	 * @param limit the events a key may have in a window
	 * @param now the time, in milliseconds since the epoch
	 * @return 0 if the event was counted (or was not, the counter being full), else the seconds until the key's window
	 * 			ends, rounded up (at least 1), the key having had {@code limit} events in it
	 */
	public synchronized int count(@Nonnull String key, int limit, long now) {
		int result = retryAfterSeconds(key, limit, now);
		if (result == 0) {
			Window window = windows.get(key);
			if ((window == null) || (now - window.start >= WINDOW_MILLIS)) {
				window = start(key, now);
			}
			if (window != null) {
				window.events++;
			}
		}
		return result;
	}

	/**
	 * Starts a key's window, unless the key is new and the counter is full of windows that have not ended.
	 *
	 * @param key the key; must not be {@code null}
	 * @param now the time, in milliseconds since the epoch
	 * @return the new window, or {@code null} if the counter is full
	 */
	private Window start(@Nonnull String key, long now) {
		if ((! windows.containsKey(key)) && (windows.size() >= maxKeys)) {
			forgetEnded(now);
			if (windows.size() >= maxKeys) {
				if (now - lastFull >= WINDOW_MILLIS) {
					LOGGER.warn("{} from {} keys in a minute: new keys are not counted", name, Integer.valueOf(maxKeys));
					lastFull = now;
				}
				return null;
			}
		}
		Window result = new Window(now);
		windows.put(key, result);
		return result;
	}

	/**
	 * Forgets the windows that have ended, at most once a window's length.
	 *
	 * @param now the time, in milliseconds since the epoch
	 */
	private void forget(long now) {
		if (now - lastForgotten >= WINDOW_MILLIS) {
			forgetEnded(now);
		}
	}

	/**
	 * Forgets the windows that have ended, now.
	 *
	 * <p>Complexity: O(k) time, where k is the number of keys kept.
	 *
	 * @param now the time, in milliseconds since the epoch
	 */
	private void forgetEnded(long now) {
		windows.values().removeIf(window -> now - window.start >= WINDOW_MILLIS);
		lastForgotten = now;
	}
}
