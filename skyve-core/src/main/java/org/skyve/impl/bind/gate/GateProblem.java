package org.skyve.impl.bind.gate;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * One thing the gate refuses in an expression, or warns about in metadata. Positions are within the text given to
 * {@link ExpressionGate#check}; a caller that checks one part of a longer template says where the part is.
 *
 * @param offset the offset of the span the problem is about, from 0
 * @param length the length of that span
 * @param line the line of the token, from 1
 * @param column the column of the token, from 1
 * @param rule the rule's code, stable across releases, so that warnings can be counted per rule (such as
 * 			{@code decimalOperator})
 * @param found what was found, such as <code>* with a decimal2 side</code>
 * @param expected what was expected, such as <code>a Decimal method</code>
 * @param replacement the text that replaces the span (<code>text[offset, offset + length)</code>), or {@code null}
 * 			when there is none
 * @param message the whole message for a person, in plain text: where, what was found, what was expected, and the
 * 			whole expression as it should be written when one fix applies
 */
public record GateProblem(int offset,
							int length,
							int line,
							int column,
							@Nonnull String rule,
							@Nonnull String found,
							@Nonnull String expected,
							@Nullable String replacement,
							@Nonnull String message) {
	/**
	 * Returns the line, from 1, of an offset in an expression text. A line ends at {@code \n}, {@code \r} or
	 * {@code \r\n}.
	 *
	 * @param text the expression text
	 * @param offset the offset, from 0
	 * @return the line
	 */
	public static int line(@Nonnull String text, int offset) {
		int result = 1;
		int end = Math.min(offset, text.length());
		for (int i = 0; i < end; i++) {
			char c = text.charAt(i);
			if ((c == '\n') || ((c == '\r') && ((i + 1 >= text.length()) || (text.charAt(i + 1) != '\n')))) {
				result++;
			}
		}
		return result;
	}

	/**
	 * Returns the column, from 1, of an offset in an expression text: the characters since the start of its line,
	 * plus one.
	 *
	 * @param text the expression text
	 * @param offset the offset, from 0
	 * @return the column
	 */
	public static int column(@Nonnull String text, int offset) {
		int end = Math.min(offset, text.length());
		int start = end;
		while ((start > 0) && (text.charAt(start - 1) != '\n') && (text.charAt(start - 1) != '\r')) {
			start--;
		}
		return end - start + 1;
	}
}
