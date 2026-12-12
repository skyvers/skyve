package org.skyve.impl.bind.gate;

import jakarta.annotation.Nonnull;

/**
 * Thrown by {@link ExpressionParser} for text outside the gate's subset of EL, or that does not parse.
 *
 * <p>It is a refusal, not a fault: it carries no stack trace, because nobody reads one and capturing it at the bottom
 * of a deep parse costs more than the parse.
 */
public final class GateSyntaxException extends RuntimeException {
	private static final long serialVersionUID = 1L;

	/** What {@link GateProblem#found()} says when the text ends where more was expected. */
	static final String END = "the end of the expression";

	/** The most characters of found text a message or {@link GateProblem#found()} shows; longer text is cut. */
	static final int MAX_SHOWN = 40;

	/**
	 * The problem. It is {@code transient} because {@link GateProblem} is a record of the seam that is not
	 * {@link java.io.Serializable}. The exception is never serialised: the gate turns it into a result in the same call
	 * that parses.
	 */
	private final transient GateProblem problem;

	/**
	 * Creates the exception.
	 *
	 * @param problem the first problem found
	 */
	public GateSyntaxException(@Nonnull GateProblem problem) {
		super(problem.message(), null, false, false);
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
	 * @param found what was found, such as {@code ;}, or {@link #END}, as it stands in the text; the problem holds it as
	 * 			{@link #shown(String)} gives it
	 * @param expected what was expected, such as {@code one expression}
	 * @param reason what was found, why it is refused and what to write instead, as one or more sentences with code
	 * 			quoted with backticks, and text from the expression passed through {@link #shown(String)}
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
		return new GateProblem(offset, length, line, column, rule, shown(found), expected, null, message);
	}

	/**
	 * Gives a problem a replacement for its span, and adds the whole expression as it should be written to its message:
	 * <code>Write `corrected expression`.</code>
	 *
	 * @param problem the problem, with no replacement
	 * @param replacement the text that replaces the problem's span
	 * @param corrected the whole expression with the replacement made, which the gate accepts
	 * @return the problem with the replacement
	 */
	static @Nonnull GateProblem replace(@Nonnull GateProblem problem, @Nonnull String replacement, @Nonnull String corrected) {
		return new GateProblem(problem.offset(),
								problem.length(),
								problem.line(),
								problem.column(),
								problem.rule(),
								problem.found(),
								problem.expected(),
								replacement,
								problem.message() + " Write `" + escaped(corrected) + "`.");
	}

	/**
	 * Returns text from an expression as a message shows it: {@link #escaped(String) escaped}, and cut after
	 * {@link #MAX_SHOWN} characters with an ellipsis, so that a message cannot be flooded or spoofed by what it echoes.
	 *
	 * @param found the text
	 * @return the text to show
	 */
	static @Nonnull String shown(@Nonnull String found) {
		if (found.length() <= MAX_SHOWN) {
			return escaped(found);
		}
		int end = MAX_SHOWN;
		if (Character.isHighSurrogate(found.charAt(end - 1))) {
			end--; // keep a pair whole
		}
		return escaped(found.substring(0, end)) + '\u2026';
	}

	/**
	 * Returns text with every control, format, line or paragraph separator and lone surrogate character written as
	 * <code>&lt;U+XXXX&gt;</code>, so that it cannot break a message or a log line, or reorder the text around it.
	 *
	 * @param text the text
	 * @return the text with those characters written out
	 */
	static @Nonnull String escaped(@Nonnull String text) {
		StringBuilder result = null;
		int length = text.length();
		int i = 0;
		while (i < length) {
			int codePoint = text.codePointAt(i);
			int count = Character.charCount(codePoint);
			if (hidden(codePoint)) {
				if (result == null) {
					result = new StringBuilder(length + 16).append(text, 0, i);
				}
				result.append(String.format("<U+%04X>", Integer.valueOf(codePoint)));
			}
			else if (result != null) {
				result.append(text, i, i + count);
			}
			i += count;
		}
		return (result == null) ? text : result.toString();
	}

	/**
	 * Tests whether a character is one {@link #escaped(String)} writes out.
	 *
	 * @param codePoint the character
	 * @return {@code true} for a control, format, line or paragraph separator, or lone surrogate character
	 */
	private static boolean hidden(int codePoint) {
		if (Character.isISOControl(codePoint)) {
			return true;
		}
		int type = Character.getType(codePoint);
		return (type == Character.FORMAT) ||
				(type == Character.LINE_SEPARATOR) ||
				(type == Character.PARAGRAPH_SEPARATOR) ||
				(type == Character.SURROGATE);
	}
}
