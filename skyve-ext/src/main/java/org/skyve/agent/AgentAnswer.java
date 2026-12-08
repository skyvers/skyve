package org.skyve.agent;

import java.util.Map;

import jakarta.annotation.Nullable;

/**
 * What a tool call answered: either a result, or a refusal with a code and a message.
 *
 * <p>Invariant: exactly one of {@code result} and {@code code} is {@code null}; {@code message} is set exactly when
 * {@code code} is.
 *
 * <p>The refusal codes are {@code notFound} (no such tool, module, document or query, or one the principal cannot
 * see), {@code security} (Skyve refused the user), {@code badRequest} (arguments the tool does not take),
 * {@code typeMismatch} (a value of the wrong type for its attribute) and {@code unsupported} (something the tool
 * cannot do yet). A message is plain text, never markup. A principal over its rate limit is refused before any call, by
 * {@link AgentService#authenticate(String)} throwing {@link AgentRateLimitException}.
 *
 * <p>Threading: the record is immutable, and its result is not changed after it is made.
 *
 * @param result the tool's result, as maps, lists and scalars that {@link org.skyve.util.JSON#marshall(Object)}
 * 			writes, or {@code null} for a refusal
 * @param code the refusal's code, or {@code null} for a result
 * @param message the refusal's message, for an agent or a person to read, or {@code null} for a result
 */
public record AgentAnswer(@Nullable Map<String, Object> result,
							@Nullable String code,
							@Nullable String message) {
	/**
	 * Creates an answer, enforcing its invariant.
	 *
	 * @param result the tool's result, or {@code null} for a refusal
	 * @param code the refusal's code, or {@code null} for a result
	 * @param message the refusal's message, or {@code null} for a result
	 * @throws IllegalArgumentException if the arguments break the invariant
	 */
	public AgentAnswer {
		if ((result == null) == (code == null)) {
			throw new IllegalArgumentException("An agent answer has exactly one of a result and a refusal code");
		}
		if ((message == null) != (code == null)) {
			throw new IllegalArgumentException("An agent answer has a message exactly when it has a refusal code");
		}
	}
}
