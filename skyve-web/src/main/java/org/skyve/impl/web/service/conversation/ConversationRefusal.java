package org.skyve.impl.web.service.conversation;

import jakarta.annotation.Nonnull;
import jakarta.servlet.http.HttpServletResponse;

/**
 * Refuses a conversation operation for a reason the caller can act on, answered as
 * {@code {"error":{"code":code,"message":message}}} with an HTTP status.
 *
 * <p>A refusal is expected: the conversation is rolled back and not cached again, and no error is logged. Its message
 * is plain text, not markup like Skyve's messages, so it is answered as it is (a value it quotes keeps its {@code <}
 * and {@code &}).
 *
 * <p>Threading: immutable.
 */
final class ConversationRefusal extends RuntimeException {
	private static final long serialVersionUID = 2860345791873409154L;

	/** The reason code, such as {@code disabled}. */
	private final @Nonnull String code;
	/** The HTTP status to answer with. */
	private final int status;

	/**
	 * Creates a refusal.
	 *
	 * @param status the HTTP status to answer with
	 * @param code the reason code, which clients branch on; must not be {@code null}
	 * @param message what was refused and why, for a person or an agent to read; must not be {@code null}
	 */
	private ConversationRefusal(int status, @Nonnull String code, @Nonnull String message) {
		super(message, null, false, false);
		this.status = status;
		this.code = code;
	}

	/**
	 * Creates a refusal of something the view or the user's permissions do not offer, answered with status 403.
	 *
	 * @param code the reason code; must not be {@code null}
	 * @param message what was refused and why; must not be {@code null}
	 * @return the refusal; never {@code null}
	 */
	static @Nonnull ConversationRefusal forbidden(@Nonnull String code, @Nonnull String message) {
		return new ConversationRefusal(HttpServletResponse.SC_FORBIDDEN, code, message);
	}

	/**
	 * Creates a refusal of a request that is malformed or asks for something the engine does not support, answered with
	 * status 422.
	 *
	 * @param code the reason code; must not be {@code null}
	 * @param message what was refused and why; must not be {@code null}
	 * @return the refusal; never {@code null}
	 */
	static @Nonnull ConversationRefusal unprocessable(@Nonnull String code, @Nonnull String message) {
		return new ConversationRefusal(HttpServletResponse.SC_UNPROCESSABLE_CONTENT, code, message);
	}

	/**
	 * Returns the reason code.
	 *
	 * @return the code; never {@code null}
	 */
	@Nonnull String getCode() {
		return code;
	}

	/**
	 * Returns the HTTP status to answer with.
	 *
	 * @return the status
	 */
	int getStatus() {
		return status;
	}
}
