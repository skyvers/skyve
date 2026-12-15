package org.skyve.agent;

import java.util.Map;

import jakarta.annotation.Nullable;

/**
 * What a tool call answered: either a result, or a refusal with a code, a message, and perhaps a detail and a
 * confirmation.
 *
 * <p>Invariant: exactly one of {@code result} and {@code code} is {@code null}; {@code message} is set exactly when
 * {@code code} is; {@code detail} and {@code confirmation} are set only with a code, and {@code confirmation} only with
 * {@value #HUMAN_CONFIRMATION_REQUIRED}.
 *
 * <p>The refusal codes of the read tools are {@code notFound} (no such tool, module, document or query, or one the
 * principal cannot see), {@code security} (Skyve refused the user), {@code badRequest} (arguments the tool does not
 * take), {@code typeMismatch} (a value of the wrong type for its attribute) and {@code unsupported} (something the
 * tool cannot do yet). The conversation tools add {@code notOnView}, {@code invisible} and {@code disabled} (what the
 * view does not let the user see or change; {@code notOnView} also answers what is not the agent's to see),
 * {@code notOffered}, {@code outOfRange}, {@code actionNotOffered}, {@code invalid}
 * (Skyve's validation, with the messages under {@code detail.messages}), {@code busy}, {@code conversationEnded},
 * {@code confirmationRequired} (with {@code detail.action} and {@code detail.confirm}),
 * {@value #HUMAN_CONFIRMATION_REQUIRED}, {@code confirmationExpired}, {@value #QUESTION_PENDING} (a question application
 * code asked, or one that waits, with {@code detail.pendingQuestion} and {@code detail.asked}), {@code notForAgents} (an
 * action no agent may run), {@code zoomedIn} (a save, ok or delete below the record), {@code notZoomedIn} (a zoom out
 * at the record) and {@code tooLarge} (a file over the upload limit, or a download over its limit). The task tools add
 * {@code taskInvalid}, {@code taskFailed}, {@code taskExpression}, {@code taskLimit} and {@code taskEnded} (a run that
 * is unknown, expired, ended or lost one of its conversations, as {@code conversationEnded} says of a conversation);
 * a run that waits answers {@value #QUESTION_PENDING} or {@value #HUMAN_CONFIRMATION_REQUIRED} under the run's own id,
 * with {@code detail.run}, never an id of a call made inside it (see {@link TaskRunner}).
 * A message is plain text, never markup. A
 * principal over its rate limit is refused before any call, by {@link AgentService#authenticate(String)} throwing
 * {@link AgentRateLimitException}.
 *
 * <p>Threading: the record is immutable, and its result and detail are not changed after it is made.
 *
 * @param result the tool's result, as maps, lists and scalars that {@link org.skyve.util.JSON#marshall(Object)}
 * 			writes, or {@code null} for a refusal
 * @param code the refusal's code, or {@code null} for a result
 * @param message the refusal's message, for an agent or a person to read, or {@code null} for a result
 * @param detail the refusal's structured extra, as maps, lists and scalars, or {@code null} for none
 * @param confirmation what the person must confirm, set exactly when the code is
 * 			{@value #HUMAN_CONFIRMATION_REQUIRED}; a transport never shows its id to the agent
 * @param question the question the call asked, set only with the code {@value #QUESTION_PENDING}, and only when the
 * 			call itself asked it ({@code detail.asked} is {@code true}), not when it was refused because an earlier
 * 			call's question waits
 */
public record AgentAnswer(@Nullable Map<String, Object> result,
							@Nullable String code,
							@Nullable String message,
							@Nullable Map<String, Object> detail,
							@Nullable AgentConfirmation confirmation,
							@Nullable AgentQuestion question) {
	/** The refusal code of a change the person must confirm, which alone carries a {@link AgentConfirmation}. */
	public static final String HUMAN_CONFIRMATION_REQUIRED = "humanConfirmationRequired";
	/** The refusal code of a question that waits for its answer, which alone carries a {@link AgentQuestion}. */
	public static final String QUESTION_PENDING = "questionPending";

	/**
	 * Creates an answer, enforcing its invariant.
	 *
	 * @param result the tool's result, or {@code null} for a refusal
	 * @param code the refusal's code, or {@code null} for a result
	 * @param message the refusal's message, or {@code null} for a result
	 * @param detail the refusal's structured extra, or {@code null} for none
	 * @param confirmation what the person must confirm, or {@code null} for none
	 * @param question the question the call asked, or {@code null} for none
	 * @throws IllegalArgumentException if the arguments break the invariant
	 */
	public AgentAnswer {
		if ((result == null) == (code == null)) {
			throw new IllegalArgumentException("An agent answer has exactly one of a result and a refusal code");
		}
		if ((message == null) != (code == null)) {
			throw new IllegalArgumentException("An agent answer has a message exactly when it has a refusal code");
		}
		if ((detail != null) && (code == null)) {
			throw new IllegalArgumentException("An agent answer has a detail only with a refusal code");
		}
		if ((confirmation != null) != HUMAN_CONFIRMATION_REQUIRED.equals(code)) {
			throw new IllegalArgumentException("An agent answer has a confirmation exactly when its code is " + HUMAN_CONFIRMATION_REQUIRED);
		}
		if ((question != null) && (! QUESTION_PENDING.equals(code))) {
			throw new IllegalArgumentException("An agent answer has a question only when its code is " + QUESTION_PENDING);
		}
	}

	/**
	 * Creates a result, or a refusal with no detail, confirmation or question.
	 *
	 * @param result the tool's result, or {@code null} for a refusal
	 * @param code the refusal's code, or {@code null} for a result
	 * @param message the refusal's message, or {@code null} for a result
	 * @throws IllegalArgumentException if the arguments break the invariant
	 */
	public AgentAnswer(@Nullable Map<String, Object> result, @Nullable String code, @Nullable String message) {
		this(result, code, message, null, null, null);
	}
}
