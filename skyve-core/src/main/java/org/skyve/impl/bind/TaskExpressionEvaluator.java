package org.skyve.impl.bind;

import java.util.Map;

import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Evaluates and types the expressions of an agent's task in the task mode: skyve-core's restricted data mode with the
 * task rules on top (P5, P23). Identifiers are the task's inputs and variables, {@code bean} (the current view's
 * visible fields) and the fixed Skyve functions; method calls, static classes, constructors (but the {@code Decimal}
 * types'), assignment, {@code ;}, lambdas, {@code user} and {@code stash} are refused. The task validator types
 * expressions by {@link #typeOf}, and the runner evaluates them by {@link #evaluate}; neither ever uses the full EL.
 *
 * <p>Stub until stream S2 ({@code 3a-expr}): a literal without braces is the text itself ({@link String}),
 * {@code {el:<name>}} of a defined variable is its value (its type), and anything else throws
 * {@link UnsupportedOperationException}.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
public final class TaskExpressionEvaluator {
	/** The prefix of the one EL form the stub knows. */
	private static final String EL_PREFIX = "{el:";
	/** The suffix of the one EL form the stub knows. */
	private static final String EL_SUFFIX = "}";

	/**
	 * Prevents construction: the evaluator is static.
	 */
	private TaskExpressionEvaluator() {
		// static
	}

	/**
	 * Evaluates a task expression at run time.
	 *
	 * <p>Stub until stream S2: a literal without braces is the text itself, {@code {el:<name>}} of a defined variable
	 * is its value, and anything else throws {@link UnsupportedOperationException}.
	 *
	 * @param expression the expression, such as {@code {el:amount * 2}} or a literal; never {@code null}
	 * @param variables the task's inputs and variables by name, already typed for expressions (a Skyve {@code Decimal}
	 * 			as {@link java.math.BigDecimal}); never {@code null}
	 * @param bean the current view's visible fields as a flat map keyed by binding as the observation lists them
	 * 			({@code "contact.name"}), so that {@code bean.contact.name} and {@code {contact.name}} both read that
	 * 			key; never {@code null}
	 * @return the value, which may be {@code null}
	 * @throws RefusedExpressionException if the expression uses a form the task mode refuses
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be evaluated for any other reason
	 */
	public static @Nullable Object evaluate(@Nonnull String expression,
												@Nonnull Map<String, Object> variables,
												@Nonnull Map<String, Object> bean) {
		if (expression.indexOf('{') < 0) {
			return expression;
		}
		String name = variableName(expression);
		if ((name != null) && variables.containsKey(name)) {
			return variables.get(name);
		}
		throw new UnsupportedOperationException("stub until stream S2");
	}

	/**
	 * Types a task expression for validation, against typed placeholders inside the task mode, with {@code bean}
	 * typed from the current document's attributes.
	 *
	 * <p>Stub until stream S2: a literal without braces is {@link String}, {@code {el:<name>}} of a defined variable
	 * is its type, and anything else throws {@link UnsupportedOperationException}.
	 *
	 * @param expression the expression; never {@code null}
	 * @param variables the types of the task's inputs and variables by name; never {@code null}
	 * @param customer the customer whose metadata types {@code bean}; never {@code null}
	 * @param document the current document, whose attributes type {@code bean}, or {@code null} when no record is open
	 * @return the expression's type; never {@code null}
	 * @throws RefusedExpressionException if the expression uses a form the task mode refuses
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be typed for any other reason
	 */
	public static @Nonnull Class<?> typeOf(@Nonnull String expression,
											@Nonnull Map<String, Class<?>> variables,
											@Nonnull Customer customer,
											@Nullable Document document) {
		if (expression.indexOf('{') < 0) {
			return String.class;
		}
		String name = variableName(expression);
		if (name != null) {
			Class<?> result = variables.get(name);
			if (result != null) {
				return result;
			}
		}
		throw new UnsupportedOperationException("stub until stream S2");
	}

	/**
	 * Returns the name of {@code {el:<name>}}, the one EL form the stub knows.
	 *
	 * @param expression the expression; never {@code null}
	 * @return the name between the prefix and the suffix, or {@code null} when the expression is not of that form
	 */
	private static @Nullable String variableName(@Nonnull String expression) {
		if (expression.startsWith(EL_PREFIX) && expression.endsWith(EL_SUFFIX)) {
			String result = expression.substring(EL_PREFIX.length(), expression.length() - EL_SUFFIX.length()).trim();
			if ((! result.isEmpty()) && result.chars().allMatch(Character::isJavaIdentifierPart)) {
				return result;
			}
		}
		return null;
	}
}
