package org.skyve.impl.web.service.agent;

import jakarta.annotation.Nonnull;

/**
 * Refuses a tool call, or a value, for a reason the agent can act on; {@link DefaultAgentService} answers it as an
 * {@link org.skyve.agent.AgentAnswer} with its code and message.
 *
 * <p>A refusal is expected: its code is logged, without a stack trace. Its message is plain text and may quote a
 * value the caller sent, so it is answered but never logged.
 *
 * <p>Threading: immutable.
 */
public final class AgentRefusal extends RuntimeException {
	/** The serialisation version of this class. */
	private static final long serialVersionUID = -4021886447165339146L;

	/** The code of a tool, module, document or query that does not exist or that the principal cannot see. */
	public static final String NOT_FOUND = "notFound";
	/** The code of an operation Skyve's security refused for the user. */
	public static final String SECURITY = "security";
	/** The code of arguments the tool does not take. */
	public static final String BAD_REQUEST = "badRequest";
	/** The code of a value of the wrong JSON type or format for its attribute. */
	public static final String TYPE_MISMATCH = "typeMismatch";
	/** The code of something the tool cannot do yet, such as an attribute type it cannot convert. */
	public static final String UNSUPPORTED = "unsupported";
	/**
	 * The code of a request over the principal's rate limit, which a transport answers when
	 * {@link org.skyve.agent.AgentService#authenticate(String)} throws {@link org.skyve.agent.AgentRateLimitException}.
	 */
	public static final String RATE_LIMITED = "rateLimited";

	/** The reason code, one of the constants of this class. */
	private final @Nonnull String code;

	/**
	 * Creates a refusal.
	 *
	 * @param code the reason code, one of the constants of this class; never {@code null}
	 * @param message what was refused and why, in plain text, for the caller only; never {@code null}
	 */
	public AgentRefusal(@Nonnull String code, @Nonnull String message) {
		super(message, null, false, false);
		this.code = code;
	}

	/**
	 * Returns the reason code.
	 *
	 * @return the code, one of the constants of this class; never {@code null}
	 */
	public @Nonnull String getCode() {
		return code;
	}
}
