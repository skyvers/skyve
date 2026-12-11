package org.skyve.metadata.task;

import java.util.Map;

import org.skyve.domain.messages.DomainException;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A refusal of one step of a task: the engine's code, message and detail, as the refused call answered them.
 * Unchecked, so that a Java task that does not handle a refusal fails the run with it ({@code taskFailed}, the
 * refusal inside its detail).
 *
 * <p>Threading: immutable once thrown; the detail is not copied, and is not changed after the exception is made.
 */
@SuppressWarnings("java:S110") // the depth is Skyve's exception hierarchy, which a step's refusal is part of
public class TaskStepException extends DomainException {
	private static final long serialVersionUID = 4532911466705826413L;

	/** The refusal's code, such as {@code notOnView}. */
	private final @Nonnull String code;

	/** The refusal's structured extra, or {@code null}; not serialised. */
	private final transient @Nullable Map<String, Object> detail;

	/**
	 * Creates the exception for a refused step.
	 *
	 * @param code the refusal's code; never {@code null}
	 * @param message the refusal's message, plain text, which is not looked up as an i18n key; never {@code null}
	 * @param detail the refusal's structured extra, as maps, lists and scalars, or {@code null} for none
	 */
	public TaskStepException(@Nonnull String code, @Nonnull String message, @Nullable Map<String, Object> detail) {
		super(message, false);
		this.code = code;
		this.detail = detail;
	}

	/**
	 * Returns the refusal's code.
	 *
	 * @return the code, such as {@code notOnView}; never {@code null}
	 */
	public @Nonnull String getCode() {
		return code;
	}

	/**
	 * Returns the refusal's structured extra.
	 *
	 * @return the detail, or {@code null} for none (or after deserialisation)
	 */
	public @Nullable Map<String, Object> getDetail() {
		return detail;
	}
}
