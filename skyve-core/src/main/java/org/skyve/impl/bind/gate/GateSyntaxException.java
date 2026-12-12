package org.skyve.impl.bind.gate;

import jakarta.annotation.Nonnull;

/**
 * Thrown by {@link ExpressionParser} for text outside the gate's subset of EL, or that does not parse.
 */
public final class GateSyntaxException extends RuntimeException {
	private static final long serialVersionUID = 1L;

	/** What {@link GateProblem#found()} says when the text ends where more was expected. */
	static final String END = "the end of the expression";

	/** The problem. */
	private final transient GateProblem problem;

	/**
	 * Creates the exception.
	 *
	 * @param problem the first problem found
	 */
	public GateSyntaxException(@Nonnull GateProblem problem) {
		super(problem.message());
		this.problem = problem;
	}

	/**
	 * Returns the problem.
	 *
	 * @return the first problem found
	 */
	public @Nonnull GateProblem getProblem() {
		return problem;
	}

	/**
	 * Makes the problem for a syntax rule, with its line, column and message. The message is
	 * <code>At line L, column C: reason</code>. Code in the message is quoted with backticks.
	 *
	 * @param text the expression text
	 * @param offset the offset of the span the problem is about
	 * @param length the length of the span
	 * @param rule the rule's code, from {@link GateRules}
	 * @param found what was found, such as {@code ;}, or {@link #END}
	 * @param expected what was expected, such as {@code one expression}
	 * @param reason what was found, why it is refused and what to write instead, as one or more sentences with code
	 * 			quoted with backticks
	 * @return the problem, with no replacement
	 */
	static @Nonnull GateProblem problem(@Nonnull String text,
										int offset,
										int length,
										@Nonnull String rule,
										@Nonnull String found,
										@Nonnull String expected,
										@Nonnull String reason) {
		int line = GateProblem.line(text, offset);
		int column = GateProblem.column(text, offset);
		String message = "At line " + line + ", column " + column + ": " + reason;
		return new GateProblem(offset, length, line, column, rule, found, expected, null, message);
	}

	/**
	 * Gives a problem a replacement for its span, and adds the whole expression as it should be written to its message:
	 * <code>Write `corrected expression`.</code>
	 *
	 * @param text the expression text
	 * @param problem the problem, with no replacement
	 * @param replacement the text that replaces the problem's span
	 * @return the problem with the replacement
	 */
	static @Nonnull GateProblem replace(@Nonnull String text, @Nonnull GateProblem problem, @Nonnull String replacement) {
		int offset = problem.offset();
		int length = problem.length();
		String corrected = text.substring(0, offset) + replacement + text.substring(offset + length);
		return new GateProblem(offset,
								length,
								problem.line(),
								problem.column(),
								problem.rule(),
								problem.found(),
								problem.expected(),
								replacement,
								problem.message() + " Write `" + corrected + "`.");
	}
}
