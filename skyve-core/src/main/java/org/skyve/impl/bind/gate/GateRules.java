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
	 * A name the context does not have: not {@code bean}, {@code user}, {@code stash}, a task's input or variable, a
	 * {@code Decimal} class or an enumeration; a class name; {@code user} and {@code stash} in a task.
	 */
	public static final String UNKNOWN_NAME = "unknownName";

	/**
	 * An attribute, implicit attribute or condition the document does not have, a field the view does not show, or a
	 * property of {@code user} other than its identity; with "did you mean".
	 */
	public static final String UNKNOWN_ATTRIBUTE = "unknownAttribute";

	/** An attribute only a subtype of the declared document has: values are typed by the declared document. */
	public static final String SUBTYPE_ATTRIBUTE = "subtypeAttribute";

	/**
	 * A property of a value (text, a number, a date): EL would call a getter, which the gate writes as a method of the
	 * value's list.
	 */
	public static final String VALUE_PROPERTY = "valueProperty";

	/**
	 * A method that is not on the receiver type's allow-list (with "did you mean"), or a call on a value that has no
	 * methods.
	 */
	public static final String UNKNOWN_METHOD = "unknownMethod";

	/**
	 * A method full EL would run that the gate refuses for a reason: {@code repeat}, {@code pow}, {@code
	 * approximately}, {@code bigDecimalValue}.
	 */
	public static final String REFUSED_METHOD = "refusedMethod";

	/** A method that changes its receiver: the {@code Date} setters and the JTS mutators. */
	public static final String MUTATOR = "mutator";

	/** A call on a bean, a list of beans, or the task mode's fields or rows. */
	public static final String BEAN_METHOD = "beanMethod";

	/** A call on an enumeration value (safe-el, FOR-MIKE answer (a)). */
	public static final String ENUM_METHOD = "enumMethod";

	/** A function that is not on the gate's list. */
	public static final String UNKNOWN_FUNCTION = "unknownFunction";

	/** A method or function given the wrong number or types of arguments, or a null argument, which throws. */
	public static final String ARGUMENT_TYPE = "argumentType";

	/**
	 * An argument that must be a string literal the gate can check and is not, or that is not what it must be: a {@code
	 * format} pattern, the {@code 'attr'} of {@code sum}, {@code min} and {@code max}, the {@code 'condition'} of
	 * {@code count}, a {@code Decimal2('...')} number.
	 */
	public static final String FUNCTION_LITERAL = "functionLiteral";

	/** {@code count}, {@code sum}, {@code min} or {@code max} inside the condition or attribute of one of them. */
	public static final String NESTED_AGGREGATE = "nestedAggregate";

	/**
	 * A class's static member other than the {@code Decimal} constants, a static method, a bare enumeration or {@code
	 * Decimal} class name, or an enumeration name that is ambiguous.
	 */
	public static final String STATIC_ACCESS = "staticAccess";

	/** A constant an enumeration does not have, such as {@code Status.opne}; with "did you mean". */
	public static final String ENUM_CONSTANT = "enumConstant";

	/**
	 * An untyped value ({@code stash}, the user's attributes) used other than compared with null, tested with {@code
	 * empty} or joined as text: convert it first.
	 */
	public static final String UNTYPED_VALUE = "untypedValue";

	/** Arithmetic on text: {@code +=} joins text. */
	public static final String TEXT_ARITHMETIC = "textArithmetic";

	/** Arithmetic on a boolean: {@code and}, {@code or} and {@code not} instead. */
	public static final String BOOLEAN_ARITHMETIC = "booleanArithmetic";

	/**
	 * Arithmetic on a temporal value, or a comparison of temporal values of two types: the temporal methods and
	 * functions instead.
	 */
	public static final String TEMPORAL_OPERATOR = "temporalOperator";

	/** An operator on a bean, {@code ==} between beans included: compare the {@code bizId}s. */
	public static final String BEAN_OPERATOR = "beanOperator";

	/**
	 * An operator on, or a property of, a list of beans or a task's rows: {@code size}, {@code sum}, {@code min},
	 * {@code max}, {@code count} or {@code [n]} instead.
	 */
	public static final String COLLECTION_OPERATOR = "collectionOperator";

	/** An index that is not a whole number, or an index on a value that is not a list. */
	public static final String INDEX_TYPE = "indexType";

	/**
	 * An operator on content, a method of it, or joining it as text: a content id is only tested with {@code empty}.
	 */
	public static final String CONTENT_OPERATOR = "contentOperator";

	/** An operator on a geometry, {@code ==} included: the geometry methods, such as {@code equalsTopo}, instead. */
	public static final String GEOMETRY_OPERATOR = "geometryOperator";

	/**
	 * A geometry's measure (a binary double) used other than in a comparison or as the argument of {@code
	 * newDecimal2/5/10}.
	 */
	public static final String MEASURE_OPERATOR = "measureOperator";

	/**
	 * An operator on values of types that do not go together, such as text compared with a whole number, or an
	 * enumeration ordered.
	 */
	public static final String OPERAND_TYPE = "operandType";

	/**
	 * A value that is not a boolean where one is needed: an operand of {@code and}, {@code or} or {@code not}, or the
	 * condition of {@code ?:}.
	 */
	public static final String CONDITION_TYPE = "conditionType";

	/** The two branches of a {@code ?:} whose value is used, not displayed, give values of two types. */
	public static final String BRANCH_TYPES = "branchTypes";

	/** An expression whose result the target does not take, such as a decimal where a condition's boolean is needed. */
	public static final String RESULT_TYPE = "resultType";

	/** A {@code Decimal} constructor's literal with more places than the type keeps, which it would round. */
	public static final String LITERAL_SCALE = "literalScale";

	/** An expression that nests more deeply than the typer can follow. */
	public static final String STACK_OVERFLOW = "stackOverflow";

	/**
	 * The rules that find a wrong answer EL would give, the only ones reported, as warnings, in
	 * {@link GateContext.Mode#METADATA} (decision 144, E2). In that mode a text the gate cannot parse, or one outside its
	 * subset, is not reported: full EL stays for metadata. The one exception is a {@code count} condition over beans or a
	 * task's rows: it runs through the gate, so every rule is reported for it (decision D17 of the types stream).
	 */
	public static final Set<String> WRONG_ANSWER = Set.of(DECIMAL_OPERATOR, DECIMAL_LITERAL, WHOLE_DIVISION, ENUM_STRING,
															NARROWING_SCALE);

	private GateRules() {
		// constants only
	}
}
