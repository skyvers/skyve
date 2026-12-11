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

	private GateRules() {
		// constants only
	}
}
