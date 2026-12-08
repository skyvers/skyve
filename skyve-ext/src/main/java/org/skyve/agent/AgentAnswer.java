package org.skyve.agent;

import java.util.Map;

import jakarta.annotation.Nullable;

/**
 * What a tool call answered: either a result, or a refusal with a code and a message.
 *
 * <p>Invariant: exactly one of {@code result} and {@code code} is {@code null}; {@code message} is set exactly when
 * {@code code} is; {@code retryAfterSeconds} is more than 0 only for the {@code rateLimited} refusal.
 *
 * <p>The refusal codes are {@code notFound} (no such tool, module, document or query, or one the principal cannot
 * see), {@code security} (Skyve refused the user), {@code badRequest} (arguments the tool does not take),
 * {@code typeMismatch} (a value of the wrong type for its attribute), {@code unsupported} (something the tool cannot
 * do yet) and {@code rateLimited} (too many calls; try again after {@code retryAfterSeconds}). A message is plain text,
 * never markup.
 *
 * <p>Threading: the record is immutable, and its result is not changed after it is made.
 *
 * @param result the tool's result, as maps, lists and scalars that {@link org.skyve.util.JSON#marshall(Object)}
 * 			writes, or {@code null} for a refusal
 * @param code the refusal's code, or {@code null} for a result
 * @param message the refusal's message, for an agent or a person to read, or {@code null} for a result
 * @param retryAfterSeconds the seconds to wait before calling again, for {@code rateLimited}; otherwise 0
 */
public record AgentAnswer(@Nullable Map<String, Object> result,
							@Nullable String code,
							@Nullable String message,
							int retryAfterSeconds) {
	/** The refusal code that alone carries {@code retryAfterSeconds}. */
	private static final String RATE_LIMITED = "rateLimited";

	/**
	 * Creates an answer, enforcing its invariant.
	 *
	 * @param result the tool's result, or {@code null} for a refusal
	 * @param code the refusal's code, or {@code null} for a result
	 * @param message the refusal's message, or {@code null} for a result
	 * @param retryAfterSeconds more than 0 for {@code rateLimited}; otherwise 0
	 * @throws IllegalArgumentException if the arguments break the invariant
	 */
	public AgentAnswer {
		if ((result == null) == (code == null)) {
			throw new IllegalArgumentException("An agent answer has exactly one of a result and a refusal code");
		}
		if ((message == null) != (code == null)) {
			throw new IllegalArgumentException("An agent answer has a message exactly when it has a refusal code");
		}
		if (RATE_LIMITED.equals(code) ? (retryAfterSeconds <= 0) : (retryAfterSeconds != 0)) {
			throw new IllegalArgumentException("An agent answer waits more than 0 seconds when it is rateLimited, and 0 otherwise");
		}
	}
}
