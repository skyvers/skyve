package org.skyve.impl.bind;

import org.skyve.impl.bind.gate.GateProblem;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The body of an {@code el} or {@code rtel} part of a message, such as <code>{el:bean.total|Decimal2}</code>, as
 * {@code ExpressionEvaluator} gives it to EL: the format suffix from the last {@code |}, the braces and the prefix taken
 * off, and trimmed. It is what the EL gate checks, so a problem's position is in the body, and {@link #offset()} places
 * it in the part.
 *
 * <p>Threading: immutable.
 *
 * @param body the body, trimmed
 * @param offset where the body starts in the part, counting the opening brace
 */
public record ElPart(@Nonnull String body, int offset) {
	/**
	 * Returns the body of a part when it is an {@code el} or {@code rtel} one.
	 *
	 * <p>Complexity: linear in the part's length.
	 *
	 * @param part the part, with its braces
	 * @return the body and where it starts, or {@code null} for a part with another prefix or none
	 */
	public static @Nullable ElPart of(@Nonnull String part) {
		int pipe = part.lastIndexOf('|');
		int end = (pipe > -1) ? pipe : part.length() - 1;
		int colon = part.indexOf(':');
		if ((colon < 1) || (colon >= end)) {
			return null;
		}
		String prefix = part.substring(1, colon).trim();
		if (! (ELExpressionEvaluator.EL_PREFIX.equals(prefix) || ELExpressionEvaluator.RTEL_PREFIX.equals(prefix))) {
			return null;
		}
		// trimmed as String.trim trims, so that the offset is where the trimmed body starts
		int start = colon + 1;
		while ((start < end) && (part.charAt(start) <= ' ')) {
			start++;
		}
		return new ElPart(part.substring(start, end).trim(), start);
	}

	/**
	 * Returns the text of an expression that a problem's span covers, clipped to the expression, as a replacement
	 * replaces it.
	 *
	 * @param expression the expression the gate checked
	 * @param problem the problem
	 * @return the text; empty when the span is past the expression's end
	 */
	public static @Nonnull String span(@Nonnull String expression, @Nonnull GateProblem problem) {
		int length = expression.length();
		int start = Math.min(problem.offset(), length);
		int end = Math.min(start + problem.length(), length);
		return expression.substring(start, end);
	}
}
