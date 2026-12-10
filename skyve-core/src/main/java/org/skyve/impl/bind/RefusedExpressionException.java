package org.skyve.impl.bind;

import org.skyve.domain.messages.DomainException;

import jakarta.annotation.Nonnull;

/**
 * Signals that an expression whose text comes from data uses a form that the data mode refuses,
 * such as a method call on a bean, a static member or an assignment.
 *
 * <p>The message names the expression and the refused member or form, and is not looked up as an
 * i18n key, as it quotes text that a user of the application wrote.
 * It is a {@link DomainException}, so the reason reaches the person who sent or ran the template.
 *
 * @see org.skyve.util.ExpressionEvaluator#formatData(String, org.skyve.domain.Bean)
 */
@SuppressWarnings("java:S110") // the depth is Skyve's exception hierarchy, which a refusal must be part of
final class RefusedExpressionException extends DomainException {
	private static final long serialVersionUID = -4170153707283606870L;

	/**
	 * Creates the exception for a refused expression.
	 *
	 * @param expression	the expression as written, without its prefix or braces
	 * @param refused	what was refused, such as {@code "the method getClass on java.lang.String"}
	 */
	RefusedExpressionException(@Nonnull String expression, @Nonnull String refused) {
		super(message(expression, refused), false);
	}

	/**
	 * Builds the refusal message, which validation reports without throwing.
	 *
	 * @param expression	the expression as written, without its prefix or braces
	 * @param refused	what was refused
	 * @return	the message naming the expression and what it uses that is refused
	 */
	static @Nonnull String message(@Nonnull String expression, @Nonnull String refused) {
		return "Expression " + expression + " is refused in text from data: it uses " + refused;
	}
}
