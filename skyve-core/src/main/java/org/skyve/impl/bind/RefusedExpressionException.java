package org.skyve.impl.bind;

import java.util.Objects;

import org.skyve.domain.messages.DomainException;
import org.skyve.util.OWASP;

import jakarta.annotation.Nonnull;

/**
 * Signals that an expression whose text comes from data uses a form that the data mode refuses,
 * such as a method call on a bean, a static member or an assignment, or that an expression of an agent's task uses a
 * form that the task mode refuses ({@link #inTask(String, String)}).
 *
 * <p>The message names the expression and the refused member or form, and is not looked up as an
 * i18n key, as it quotes text that a user of the application wrote. That text is escaped in the message,
 * as an error message is shown as markup. {@link #getReason()} gives it unescaped, for a validation error
 * that its caller escapes.
 * It is a {@link DomainException}, so the reason reaches the person who sent or ran the template.
 *
 * @see org.skyve.util.ExpressionEvaluator#formatData(String, org.skyve.domain.Bean)
 */
@SuppressWarnings("java:S110") // the depth is Skyve's exception hierarchy, which a refusal must be part of
public final class RefusedExpressionException extends DomainException {
	private static final long serialVersionUID = -4170153707283606870L;

	/** The reason, unescaped. */
	private final String reason;

	/**
	 * Creates the exception for a refused expression.
	 *
	 * @param expression	the expression as written, without its prefix or braces
	 * @param refused	what was refused, such as {@code "the method getClass on java.lang.String"}
	 */
	RefusedExpressionException(@Nonnull String expression, @Nonnull String refused) {
		this(message(expression, refused));
	}

	/**
	 * Creates the exception for an expression of an agent's task that the task mode refuses.
	 *
	 * @param expression	the expression as written, without its prefix or braces
	 * @param refused	what was refused, such as {@code "the method getClass on java.lang.String"}
	 * @return	the exception, whose message says the expression is refused in a task expression
	 */
	static @Nonnull RefusedExpressionException inTask(@Nonnull String expression, @Nonnull String refused) {
		return new RefusedExpressionException("Expression " + expression + " is refused in a task expression: it uses " + refused);
	}

	/**
	 * Creates the exception with its reason, escaped as the message.
	 *
	 * @param reason	the unescaped reason
	 */
	private RefusedExpressionException(@Nonnull String reason) {
		super(Objects.requireNonNull(OWASP.escapeHtml(reason)), false);
		this.reason = reason;
	}

	/**
	 * Returns the reason, unescaped, for a validation error that its caller escapes.
	 *
	 * @return	the message naming the expression and what it uses that is refused
	 */
	public @Nonnull String getReason() {
		return reason;
	}

	/**
	 * Builds the refusal reason, which validation reports without throwing.
	 *
	 * @param expression	the expression as written, without its prefix or braces
	 * @param refused	what was refused
	 * @return	the message naming the expression and what it uses that is refused
	 */
	static @Nonnull String message(@Nonnull String expression, @Nonnull String refused) {
		return "Expression " + expression + " is refused in text from data: it uses " + refused;
	}
}
