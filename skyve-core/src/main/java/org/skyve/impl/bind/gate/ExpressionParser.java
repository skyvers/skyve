package org.skyve.impl.bind.gate;

import jakarta.annotation.Nonnull;

/**
 * Parses an expression into a {@link Node} tree, accepting only the syntax of the gate's subset of EL. Every form in
 * the subset parses to the same tree shape as in Expressly; every other form is refused.
 */
public final class ExpressionParser {
	private ExpressionParser() {
		// static methods only
	}

	/**
	 * Parses an expression.
	 *
	 * <p>Seam stub: throws {@link UnsupportedOperationException}. The syntax stream replaces it.
	 *
	 * @param text the expression without its prefix or braces, as EL would get it between <code>${</code> and
	 * 			<code>}</code>
	 * @return the tree
	 * @throws GateSyntaxException when the text uses a form outside the subset, or does not parse; it carries the
	 * 			first problem found
	 */
	public static @Nonnull Node parse(@Nonnull String text) {
		throw new UnsupportedOperationException("ExpressionParser.parse(" + text.length() + " characters) is a seam stub");
	}
}
