package org.skyve.impl.bind.gate;

import java.util.Set;

/**
 * The codes of the gate's rules ({@link GateProblem#rule()}), stable across releases. Each stream that adds a rule adds
 * its code here, and every code has a test that refuses an expression for it, with a red.
 */
public final class GateRules {
	/** An arithmetic or comparison operator, {@code ==} and {@code !=} included, with a Skyve decimal side. */
	public static final String DECIMAL_OPERATOR = "decimalOperator";

	/** A decimal or exponent literal, which EL reads as a binary {@code Double}. */
	public static final String DECIMAL_LITERAL = "decimalLiteral";

	/** {@code /} or {@code div} of two whole numbers, which EL divides as {@code Double}s. */
	public static final String WHOLE_DIVISION = "wholeDivision";

	/** An enumeration compared with a string that is not one of its constants' names. */
	public static final String ENUM_STRING = "enumString";

	/** A decimal method whose argument has a larger scale than its receiver, which rounds the argument silently. */
	public static final String NARROWING_SCALE = "narrowingScale";

	/**
	 * The rules that find a wrong answer EL would give, the only ones reported, as warnings, in
	 * {@link GateContext.Mode#METADATA} (decision 144, E2). In that mode a text the gate cannot parse, or one outside its
	 * subset, is not reported: full EL stays for metadata.
	 */
	public static final Set<String> WRONG_ANSWER = Set.of(DECIMAL_OPERATOR, DECIMAL_LITERAL, WHOLE_DIVISION, ENUM_STRING,
															NARROWING_SCALE);

	// The syntax rules: the parser's (ExpressionParser). They are refusals in the task and data modes; in the metadata
	// mode a text that breaks one is not reported, since full EL stays for metadata.

	/** A token where the grammar of the subset expects something else, such as a missing operand or {@code )}. */
	public static final String SYNTAX = "syntax";

	/** Text after a whole expression, such as <code>a b</code>. */
	public static final String TRAILING_TEXT = "trailingText";

	/** A character EL does not accept where it stands, such as a lone {@code &}, {@code @} or a no-break space. */
	public static final String ILLEGAL_CHARACTER = "illegalCharacter";

	/** A backslash in a string literal before anything but a backslash or the string's own quote. */
	public static final String STRING_ESCAPE = "stringEscape";

	/** A string literal with no closing quote. */
	public static final String UNTERMINATED_STRING = "unterminatedString";

	/** A whole literal above {@link Long#MAX_VALUE}, which EL parses and fails on only when it runs. */
	public static final String WHOLE_LITERAL_RANGE = "wholeLiteralRange";

	/** A reserved word, such as {@code empty}, after a dot; EL reads the property only as <code>bean['empty']</code>. */
	public static final String RESERVED_WORD = "reservedWord";

	/** {@code instanceof}, which EL reserves and gives no meaning. */
	public static final String INSTANCEOF = "instanceof";

	/** {@code ;}, which separates statements in EL. */
	public static final String SEMICOLON = "semicolon";

	/** {@code =}, which assigns in EL. */
	public static final String ASSIGNMENT = "assignment";

	/** {@code ->}, which makes a lambda expression. */
	public static final String LAMBDA = "lambda";

	/** A set, list or map literal: <code>{...}</code> or <code>[...]</code> where a value starts. */
	public static final String COLLECTION_LITERAL = "collectionLiteral";

	/**
	 * A function from a namespace, <code>ns:f(x)</code>, including the one EL reads in <code>a ? b : c(1)</code>
	 * (written <code>a ? (b) : c(1)</code>).
	 */
	public static final String NAMESPACED_FUNCTION = "namespacedFunction";

	/** A second argument list after a call, such as <code>f(1)(2)</code>. */
	public static final String REPEATED_CALL = "repeatedCall";

	/** An argument list after brackets, such as <code>a['b'](c)</code>, which calls the method the brackets name. */
	public static final String BRACKET_CALL = "bracketCall";

	/** <code>${</code> or <code>#{</code> inside an expression. */
	public static final String NESTED_EXPRESSION = "nestedExpression";

	/** A <code>}</code> outside a string, which would end the expression early. */
	public static final String STRAY_BRACE = "strayBrace";

	/** An expression longer than 4096 characters. */
	public static final String TOO_LONG = "tooLong";

	/** An expression nested more than 64 levels deep. */
	public static final String TOO_DEEP = "tooDeep";

	private GateRules() {
		// constants only
	}
}
