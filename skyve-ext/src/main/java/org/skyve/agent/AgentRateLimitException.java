package org.skyve.agent;

import jakarta.annotation.Nonnull;

/**
 * Refuses a request whose principal is over its rate limit. {@link AgentService#authenticate(String)} throws it for a
 * good token once the token's principal has made more requests than its limit allows in the current window; a
 * transport answers it as too many requests (HTTP 429 with {@code Retry-After}).
 *
 * <p>A refusal is expected: it has no stack trace. Its message is plain text, for an agent or a person to read, and
 * holds no value the caller sent.
 *
 * <p>Threading: immutable.
 */
public final class AgentRateLimitException extends RuntimeException {
	private static final long serialVersionUID = 6146911538392517840L;

	/** The seconds to wait before the next request, at least 1. */
	private final int retryAfterSeconds;

	/**
	 * Creates a refusal.
	 *
	 * @param message what was refused and why, in plain text; never {@code null}
	 * @param retryAfterSeconds the seconds to wait before the next request; at least 1
	 * @throws IllegalArgumentException if {@code retryAfterSeconds} is less than 1
	 */
	public AgentRateLimitException(@Nonnull String message, int retryAfterSeconds) {
		super(message, null, false, false);
		if (retryAfterSeconds < 1) {
			throw new IllegalArgumentException("A rate limit refusal must say how long to wait, not " + retryAfterSeconds + " seconds");
		}
		this.retryAfterSeconds = retryAfterSeconds;
	}

	/**
	 * Returns the seconds to wait before the next request.
	 *
	 * @return the seconds; at least 1
	 */
	public int getRetryAfterSeconds() {
		return retryAfterSeconds;
	}
}
