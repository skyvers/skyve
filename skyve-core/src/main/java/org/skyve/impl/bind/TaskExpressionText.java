package org.skyve.impl.bind;

import java.math.BigDecimal;
import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The lexical side of the task mode: what an agent task's EL expression may not hold, refused before it is parsed, and
 * the rewrite of its dotted bindings after {@code bean} into the keys of the view's map.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
final class TaskExpressionText {
	/** The most characters an expression may have. */
	static final int MAX_LENGTH = 4096;
	/** The most levels of <code>(</code>, <code>[</code> and <code>{</code> an expression may nest. */
	static final int MAX_DEPTH = 64;
	/** The most places after the point of a decimal of a task: those of {@code Decimal10}. */
	static final int MAX_SCALE = 10;
	/** What a binary fraction is refused as, and how to write the expression instead. */
	static final String BINARY_FRACTION = "a binary fraction (a double, or a decimal of more than " + MAX_SCALE + " places), " +
											"which a division of whole numbers, a remainder of a decimal or arithmetic on text gives: " +
											"make an operand of a division a decimal, such as Decimal2(count) / 3, " +
											"and round an operand of a product of more than " + MAX_SCALE + " places, such as Decimal5(rate) * amount";

	/** The EL operator of a lambda expression. */
	private static final String LAMBDA_OPERATOR = "->";
	/** The start of a nested deferred and of a nested immediate expression. */
	private static final String DOLLAR_BRACE = "${";
	private static final String HASH_BRACE = "#{";

	private TaskExpressionText() {
		// no instances
	}

	/**
	 * Refuses, in one scan before parsing, the text the task mode cannot bound, outside string literals: more than
	 * {@link #MAX_LENGTH} characters or {@link #MAX_DEPTH} levels of nesting (EL parses and evaluates by recursion); a
	 * {@code ;} (EL evaluates statements in the syntax tree, where no resolver sees them); a lambda ({@code ->}); a
	 * nested <code>${</code> or <code>#{</code>, or a <code>}</code> that closes more braces than it opened, either of
	 * which would leave the <code>${...}</code> that wraps the expression; and a decimal literal, which EL reads as a
	 * binary {@code double}.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @throws RefusedExpressionException when the text is refused
	 */
	static void refuse(@Nonnull String expression) {
		int length = expression.length();
		if (length > MAX_LENGTH) {
			throw RefusedExpressionException.inTask(expression, "more than " + MAX_LENGTH + " characters");
		}
		int depth = 0; // the brackets opened outside literals and not yet closed
		int braces = 0; // the braces among them
		int i = 0;
		while (i < length) {
			char c = expression.charAt(i);
			if ((c == '\'') || (c == '"')) {
				i = ELExpressionEvaluator.endOfStringLiteral(expression, i);
			}
			else {
				refuseToken(expression, i);
				depth = nest(expression, c, depth);
				braces = brace(expression, c, braces);
				i++;
			}
		}
	}

	/**
	 * Counts a bracket outside string literals into the nesting.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param c the character
	 * @param depth the brackets open before it
	 * @return the brackets open after it
	 * @throws RefusedExpressionException when it opens more than {@link #MAX_DEPTH}
	 */
	private static int nest(@Nonnull String expression, char c, int depth) {
		if ((c == '(') || (c == '[') || (c == '{')) {
			if (depth == MAX_DEPTH) {
				throw RefusedExpressionException.inTask(expression, "more than " + MAX_DEPTH + " levels of nesting");
			}
			return depth + 1;
		}
		if ((c == ')') || (c == ']') || (c == '}')) {
			return Math.max(0, depth - 1);
		}
		return depth;
	}

	/**
	 * Counts a brace outside string literals.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param c the character
	 * @param braces the braces open before it
	 * @return the braces open after it
	 * @throws RefusedExpressionException when it closes a brace that the expression did not open, which would end the
	 * 			<code>${...}</code> that wraps it
	 */
	private static int brace(@Nonnull String expression, char c, int braces) {
		if (c == '{') {
			return braces + 1;
		}
		if (c == '}') {
			if (braces == 0) {
				throw RefusedExpressionException.inTask(expression, "a } that ends the expression");
			}
			return braces - 1;
		}
		return braces;
	}

	/**
	 * Refuses the token that starts at an index outside string literals, if it is one the task mode refuses: a
	 * {@code ;}, a lambda, a nested <code>${</code> or <code>#{</code>, or a decimal literal.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param i the index
	 * @throws RefusedExpressionException when the token is refused
	 */
	private static void refuseToken(@Nonnull String expression, int i) {
		String refused = null;
		if (expression.charAt(i) == ';') {
			refused = "a ;";
		}
		else if (expression.startsWith(LAMBDA_OPERATOR, i)) {
			refused = "a lambda expression";
		}
		else if (expression.startsWith(DOLLAR_BRACE, i) || expression.startsWith(HASH_BRACE, i)) {
			refused = "a nested " + expression.substring(i, i + 2);
		}
		else if (isDecimalLiteral(expression, i)) {
			refused = "a decimal literal, which EL reads as a binary double: write a decimal as a string, such as Decimal2('0.1')";
		}
		if (refused != null) {
			throw RefusedExpressionException.inTask(expression, refused);
		}
	}

	/**
	 * Determines whether a decimal literal starts at an index: a number at the start of a token (not after a name
	 * character or a dot) followed by a dot ({@code 1.5}, {@code 1.}, and {@code 1.eq}, which EL reads as {@code 1.}
	 * and {@code eq}) or an exponent ({@code 1e3}, {@code 1E+3}); or a dot and a digit at the start of a token
	 * ({@code .5}). EL's literals are ASCII.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param i the index
	 * @return {@code true} if it does
	 */
	private static boolean isDecimalLiteral(@Nonnull String expression, int i) {
		char previous = (i > 0) ? expression.charAt(i - 1) : ' ';
		if (Character.isJavaIdentifierPart(previous) || (previous == '.')) {
			return false;
		}
		int length = expression.length();
		char c = expression.charAt(i);
		if (c == '.') {
			return (previous != ')') && (previous != ']') && (i + 1 < length) && isDigit(expression.charAt(i + 1));
		}
		if (! isDigit(c)) {
			return false;
		}
		int end = i + 1;
		while ((end < length) && isDigit(expression.charAt(end))) {
			end++;
		}
		return ((end < length) && (expression.charAt(end) == '.')) || isExponent(expression, end);
	}

	/**
	 * Determines whether an exponent starts at an index: {@code e} or {@code E}, an optional sign, and a digit.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param i the index
	 * @return {@code true} if it does
	 */
	private static boolean isExponent(@Nonnull String expression, int i) {
		int length = expression.length();
		if ((i >= length) || (Character.toLowerCase(expression.charAt(i)) != 'e')) {
			return false;
		}
		int digit = i + 1;
		if (digit < length) {
			char sign = expression.charAt(digit);
			if ((sign == '+') || (sign == '-')) {
				digit++;
			}
		}
		return (digit < length) && isDigit(expression.charAt(digit));
	}

	/**
	 * Determines whether a character is an ASCII digit, the only digits of an EL number.
	 *
	 * @param c the character
	 * @return {@code true} if it is
	 */
	private static boolean isDigit(char c) {
		return (c >= '0') && (c <= '9');
	}

	/**
	 * Rewrites each chain of dotted names after the {@code bean} variable as the bracketed binding the view shows, so
	 * that a map keyed by binding gives {@code bean.contact.name} the key {@code "contact.name"}: the longest leading
	 * part of the chain that is a binding of the map is bracketed, and what follows it reads that value when the value
	 * is a map; with none, or when the value is not a map (the view shows {@code contact} as one value), the whole
	 * chain is bracketed, so that reading it fails as a field the view does not show. A name followed by {@code (} is
	 * a method, which ends the chain. String literals are left alone.
	 *
	 * <p>Complexity: one pass, O(n * k) time, where n is the length of the expression and k the length of the longest
	 * binding, as a chain is compared with the bindings only while it is no longer than that.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param fields the map that {@code bean} is, of the view's values by binding
	 * @return the rewritten expression
	 */
	static @Nonnull String bracketBeanBindings(@Nonnull String expression, @Nonnull Map<?, ?> fields) {
		int longest = 0;
		for (Object binding : fields.keySet()) {
			longest = Math.max(longest, String.valueOf(binding).length());
		}
		int length = expression.length();
		StringBuilder result = new StringBuilder(length + 16);
		int i = 0;
		while (i < length) {
			char c = expression.charAt(i);
			if ((c == '\'') || (c == '"')) {
				int end = ELExpressionEvaluator.endOfStringLiteral(expression, i);
				result.append(expression, i, end);
				i = end;
			}
			else if (Character.isJavaIdentifierPart(c)) {
				int start = i;
				i = identifierEnd(expression, start);
				result.append(expression, start, i);
				if (ELExpressionEvaluator.isBeanReference(expression, start, i)) {
					i = bracketBeanBinding(expression, i, fields, longest, result);
				}
			}
			else {
				result.append(c);
				i++;
			}
		}
		return result.toString();
	}

	/**
	 * Appends the bracketed binding of the chain of dotted names that follows a reference to {@code bean} (see
	 * {@link #bracketBeanBindings(String, Map)}).
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param end the index after the {@code bean} reference
	 * @param fields the map that {@code bean} is
	 * @param longest the length of the longest binding
	 * @param result the rewritten expression so far, to append to
	 * @return the index after the bracketed binding, or {@code end} when no dotted name follows
	 */
	private static int bracketBeanBinding(@Nonnull String expression,
											int end,
											@Nonnull Map<?, ?> fields,
											int longest,
											@Nonnull StringBuilder result) {
		StringBuilder chain = new StringBuilder();
		String binding = null;
		int bindingEnd = end;
		int i = end;
		int start = segmentStart(expression, i);
		while (start >= 0) {
			int stop = identifierEnd(expression, start);
			if (! chain.isEmpty()) {
				chain.append('.');
			}
			chain.append(expression, start, stop);
			if (chain.length() <= longest) {
				String candidate = chain.toString();
				if (fields.containsKey(candidate)) {
					binding = candidate;
					bindingEnd = stop;
				}
			}
			i = stop;
			start = segmentStart(expression, i);
		}
		if (chain.isEmpty()) {
			return end;
		}
		if ((binding == null) || ((bindingEnd < i) && (! (fields.get(binding) instanceof Map<?, ?>)))) {
			binding = chain.toString();
			bindingEnd = i;
		}
		result.append("['").append(binding).append("']");
		return bindingEnd;
	}

	/**
	 * Finds the next name of a dotted chain: a <code>.</code> and a name, with any whitespace around the dot, where
	 * the name is not a method (followed by <code>(</code>, which is refused as a call).
	 *
	 * @param expression the expression being scanned
	 * @param from the index after the chain so far
	 * @return the index of the name's first character, or -1 when no such name follows
	 */
	private static int segmentStart(@Nonnull String expression, int from) {
		int length = expression.length();
		int dot = skipWhitespace(expression, from);
		if ((dot >= length) || (expression.charAt(dot) != '.')) {
			return -1;
		}
		int start = skipWhitespace(expression, dot + 1);
		if ((start >= length) || (! Character.isJavaIdentifierStart(expression.charAt(start)))) {
			return -1;
		}
		int next = skipWhitespace(expression, identifierEnd(expression, start));
		return ((next < length) && (expression.charAt(next) == '(')) ? -1 : start;
	}

	/**
	 * Finds the end of a name.
	 *
	 * @param expression the expression being scanned
	 * @param start the index of the name's first character
	 * @return the index after the name's last character
	 */
	private static int identifierEnd(@Nonnull String expression, int start) {
		int length = expression.length();
		int result = start + 1;
		while ((result < length) && Character.isJavaIdentifierPart(expression.charAt(result))) {
			result++;
		}
		return result;
	}

	/**
	 * Skips whitespace.
	 *
	 * @param expression the expression being scanned
	 * @param start the index to start at
	 * @return the index of the first character at or after {@code start} that is not whitespace, or the length
	 */
	private static int skipWhitespace(@Nonnull String expression, int start) {
		int i = start;
		int length = expression.length();
		while ((i < length) && Character.isWhitespace(expression.charAt(i))) {
			i++;
		}
		return i;
	}

	/**
	 * Determines whether a value is a binary fraction, which no task value is, nor the argument of a {@code Decimal}
	 * constructor, which would round it out of sight. EL gives a binary {@code double} for a division of whole numbers
	 * ({@code count / 2} is {@code 1.5}), a remainder of a decimal ({@code amount mod 3}) and arithmetic on a string
	 * with a point ({@code '0.1' + 0}); with a decimal operand, it multiplies, adds or subtracts that double's exact
	 * binary expansion ({@code count / 10 * amount} is {@code 2.2000000000000001221...} for 1 and 22.00). A task
	 * decimal has at most {@link #MAX_SCALE} places, so a decimal with more is refused as such an expansion. This is a
	 * check of the value only: a comparison over a binary fraction gives a boolean, which it cannot see, and the
	 * expansion of a large quotient may have {@link #MAX_SCALE} places or fewer.
	 *
	 * @param value a value or, when typing, its placeholder
	 * @return {@code true} if it is a {@link Double}, a {@link Float} or a {@link BigDecimal} of more than
	 * 			{@link #MAX_SCALE} places
	 */
	static boolean isBinaryFraction(@Nullable Object value) {
		return (value instanceof Double) || (value instanceof Float) || ((value instanceof BigDecimal decimal) && (decimal.scale() > MAX_SCALE));
	}
}
