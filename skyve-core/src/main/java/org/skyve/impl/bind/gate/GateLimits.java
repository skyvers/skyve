package org.skyve.impl.bind.gate;

/**
 * The bounds the EL gate puts on an expression, for those who describe them, such as the expression guide, so that
 * what they say is what the gate does.
 *
 * <p>Threading: constants only.
 */
public final class GateLimits {
	/** The most characters an expression has. */
	public static final int MAX_LENGTH = ExpressionTokenizer.MAX_LENGTH;
	/** The most levels of nesting an expression has: brackets, parentheses, a call's arguments and the like. */
	public static final int MAX_DEPTH = ExpressionParser.MAX_DEPTH;
	/** The most nodes a path from an expression's root to a leaf holds, which bounds a chain of operators. */
	public static final int MAX_HEIGHT = ExpressionParser.MAX_HEIGHT;
	/** The most characters a pattern of {@code format} has. */
	public static final int MAX_FORMAT_PATTERN = GateCalls.MAX_PATTERN;

	/**
	 * Prevents construction: the class holds constants.
	 */
	private GateLimits() {
	}
}
