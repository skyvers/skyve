package org.skyve.impl.web.service.agent;

import java.util.Map;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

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
	/** The code of a value the widget would not offer: a lookup's record, or a combo's or radio group's value. */
	public static final String NOT_OFFERED = "notOffered";
	/** The code of an action the view does not offer the user directly. */
	public static final String ACTION_NOT_OFFERED = "actionNotOffered";
	/** The code of a number outside a spinner's or slider's range. */
	public static final String OUT_OF_RANGE = "outOfRange";
	/** The code of Skyve's validation failing, with the messages under {@value #MESSAGES_KEY} in the detail. */
	public static final String INVALID = "invalid";
	/** The code of a conversation that another request is working on. */
	public static final String BUSY = "busy";
	/** The code of a conversation that has ended, is unknown, or is not the principal's. */
	public static final String CONVERSATION_ENDED = "conversationEnded";
	/**
	 * The code of an action or delete the view asks the user to confirm, called without {@code confirmed: true}, with
	 * {@value #ACTION_KEY} and {@value #CONFIRM_KEY} in the detail.
	 */
	public static final String CONFIRMATION_REQUIRED = "confirmationRequired";
	/** The code of a change the person, not the agent, must confirm. */
	public static final String HUMAN_CONFIRMATION_REQUIRED = AgentAnswer.HUMAN_CONFIRMATION_REQUIRED;
	/**
	 * The code of a confirmation that is unknown, used, expired, not the principal's, or for another operation: another
	 * tool, other arguments, or a conversation changed since the person was asked; and of an answer to a question that
	 * is not the conversation's pending one, in the same ways.
	 */
	public static final String CONFIRMATION_EXPIRED = "confirmationExpired";
	/** The code of a save, ok or delete called while zoomed in below the record: zoom out first. */
	public static final String ZOOMED_IN = "zoomedIn";
	/** The code of a zoom out called at the record itself, with nothing zoomed in. */
	public static final String NOT_ZOOMED_IN = "notZoomedIn";
	/** The code of an action whose agent policy is {@code never}: no agent may run it, confirmed or not. */
	public static final String NOT_FOR_AGENTS = "notForAgents";
	/**
	 * The code of a file too large to take or give: an {@code attach} over its upload category's limit, or a
	 * {@code download} over {@link AgentContent#DOWNLOAD_MAXIMUM_BYTES}.
	 */
	public static final String TOO_LARGE = "tooLarge";
	/**
	 * The code of a call that asked a question, which waits for its answer, and of a call that would change the
	 * conversation while a question waits: {@value #PENDING_QUESTION_KEY} and {@value #ASKED_KEY} in the detail.
	 */
	public static final String QUESTION_PENDING = AgentAnswer.QUESTION_PENDING;

	/** The detail key of {@value #INVALID}'s messages, as plain text. */
	public static final String MESSAGES_KEY = "messages";
	/** The detail key of {@value #CONFIRMATION_REQUIRED}'s action name. */
	public static final String ACTION_KEY = "action";
	/** The detail key of {@value #CONFIRMATION_REQUIRED}'s confirmation text, as plain text. */
	public static final String CONFIRM_KEY = "confirm";
	/** The detail key of {@value #QUESTION_PENDING}'s question, as the observation shows it. */
	public static final String PENDING_QUESTION_KEY = "pendingQuestion";
	/**
	 * The detail key of whether the call refused {@value #QUESTION_PENDING} asked the question itself ({@code true}),
	 * or was refused because an earlier call's question waits ({@code false}).
	 */
	public static final String ASKED_KEY = "asked";

	/** The reason code, one of the constants of this class. */
	private final @Nonnull String code;
	/** The refusal's structured extra, or {@code null} for none; not serialised, as a refusal is answered, not kept. */
	private final transient @Nullable Map<String, Object> detail;
	/** What the person must confirm, or {@code null} for none; not serialised, as a refusal is answered, not kept. */
	private final transient @Nullable AgentConfirmation confirmation;
	/** The question the call asked, or {@code null} for none; not serialised, as a refusal is answered, not kept. */
	private final transient @Nullable AgentQuestion question;

	/**
	 * Creates a refusal with no detail.
	 *
	 * @param code the reason code, one of the constants of this class; never {@code null}
	 * @param message what was refused and why, in plain text, for the caller only; never {@code null}
	 */
	public AgentRefusal(@Nonnull String code, @Nonnull String message) {
		this(code, message, null);
	}

	/**
	 * Creates a refusal with a detail.
	 *
	 * @param code the reason code, one of the constants of this class; never {@code null}
	 * @param message what was refused and why, in plain text, for the caller only; never {@code null}
	 * @param detail the refusal's structured extra, as maps, lists and scalars, which is not changed afterwards, or
	 * 			{@code null} for none
	 */
	public AgentRefusal(@Nonnull String code, @Nonnull String message, @Nullable Map<String, Object> detail) {
		super(message, null, false, false);
		this.code = code;
		this.detail = detail;
		this.confirmation = null;
		this.question = null;
	}

	/**
	 * Creates the refusal of a change the person must confirm, {@value #HUMAN_CONFIRMATION_REQUIRED}.
	 *
	 * @param message what was refused and why, in plain text, for the caller only; never {@code null}
	 * @param confirmation what the person must confirm; never {@code null}
	 */
	public AgentRefusal(@Nonnull String message, @Nonnull AgentConfirmation confirmation) {
		super(message, null, false, false);
		this.code = HUMAN_CONFIRMATION_REQUIRED;
		this.detail = null;
		this.confirmation = confirmation;
		this.question = null;
	}

	/**
	 * Creates the refusal of a call that asked a question, {@value #QUESTION_PENDING}.
	 *
	 * @param message what was refused and why, in plain text, for the caller only; never {@code null}
	 * @param detail the question as the observation shows it, and {@value #ASKED_KEY}; never {@code null}
	 * @param question the question the call asked; never {@code null}
	 */
	public AgentRefusal(@Nonnull String message, @Nonnull Map<String, Object> detail, @Nonnull AgentQuestion question) {
		super(message, null, false, false);
		this.code = QUESTION_PENDING;
		this.detail = detail;
		this.confirmation = null;
		this.question = question;
	}

	/**
	 * Returns the reason code.
	 *
	 * @return the code, one of the constants of this class; never {@code null}
	 */
	public @Nonnull String getCode() {
		return code;
	}

	/**
	 * Returns the refusal's structured extra.
	 *
	 * @return the detail, or {@code null} for none
	 */
	public @Nullable Map<String, Object> getDetail() {
		return detail;
	}

	/**
	 * Returns what the person must confirm.
	 *
	 * @return the confirmation, or {@code null} for none
	 */
	public @Nullable AgentConfirmation getConfirmation() {
		return confirmation;
	}

	/**
	 * Returns the question the call asked.
	 *
	 * @return the question, or {@code null} for none
	 */
	public @Nullable AgentQuestion getQuestion() {
		return question;
	}
}
