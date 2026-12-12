package org.skyve.impl.bind.gate;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

import org.skyve.impl.bind.gate.ExpressionTyper.Typed;
import org.skyve.impl.bind.gate.GateTypes.Kind;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Types the arithmetic and comparison operators by type: every operator with a Skyve decimal side
 * is refused with its {@code Decimal} method, {@code /} of two whole numbers with a decimal division, an enumeration
 * compared with a string that is not one of its constants with the constant meant, and every other operator on a type
 * the table does not allow it on with the way the type is written instead.
 *
 * <p>Threading: not thread-safe; one instance belongs to one typer.
 */
final class GateOperators {
	/** Arithmetic operators. */
	static final Set<String> ARITHMETIC = Set.of("+", "-", "*", "/", "div", "%", "mod");
	/** The division operators, which no literal 0 may divide by. */
	private static final Set<String> DIVISIONS = Set.of("/", "div", "%", "mod");
	/** Ordering comparisons. */
	static final Set<String> ORDERING = Set.of("<", ">", "<=", ">=", "lt", "gt", "le", "ge");

	/** The {@code Decimal} method of each arithmetic operator; {@code %} and {@code mod} have none. */
	private static final Map<String, String> DECIMAL_METHODS = Map.of("+", "add", "-", "subtract", "*", "multiply", "/", "divide", "div", "divide");
	private static final String LESS_THAN = "lessThan";
	private static final String GREATER_THAN = "greaterThan";
	private static final String LESS_THAN_OR_EQUAL = "lessThanOrEqual";
	private static final String GREATER_THAN_OR_EQUAL = "greaterThanOrEqual";
	/** The {@code Decimal} method of each ordering comparison. */
	private static final Map<String, String> COMPARISON_METHODS = Map.of("<", LESS_THAN, "lt", LESS_THAN,
																			">", GREATER_THAN, "gt", GREATER_THAN,
																			"<=", LESS_THAN_OR_EQUAL, "le", LESS_THAN_OR_EQUAL,
																			">=", GREATER_THAN_OR_EQUAL, "ge", GREATER_THAN_OR_EQUAL);
	/** The comparison method that compares the other way round. */
	private static final Map<String, String> FLIPPED = Map.of(LESS_THAN, GREATER_THAN, GREATER_THAN, LESS_THAN,
																LESS_THAN_OR_EQUAL, GREATER_THAN_OR_EQUAL, GREATER_THAN_OR_EQUAL, LESS_THAN_OR_EQUAL);
	private static final String WITH_A = "` with a `";

	private final ExpressionTyper typer;

	/**
	 * Creates the operators of a typer.
	 *
	 * @param typer the typer
	 */
	GateOperators(@Nonnull ExpressionTyper typer) {
		this.typer = typer;
	}

	/**
	 * Types an arithmetic or comparison operation.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes, or {@code null}
	 * @return the type
	 */
	@Nonnull Typed operate(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		String operator = binary.operator();
		if (ARITHMETIC.contains(operator)) {
			return arithmetic(binary, left, right, spliced);
		}
		if (ORDERING.contains(operator)) {
			return ordering(binary, left, right, spliced);
		}
		return equality(binary, left, right, spliced);
	}

	/**
	 * Types an arithmetic operation: allowed on whole numbers only.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the type
	 */
	private @Nonnull Typed arithmetic(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		String operator = binary.operator();
		if (DIVISIONS.contains(operator) && GateTypes.zeroLiteral(binary.right()) && divisionByZero(binary, operator, left)) {
			return new Typed(GateType.UNKNOWN, spliced, true);
		}
		return operandArithmetic(binary, operator, left, right, spliced);
	}

	/**
	 * Types an arithmetic operation by its operands' kinds, once a division by 0 is ruled out.
	 *
	 * @param binary the operation
	 * @param operator its operator
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the type
	 */
	private @Nonnull Typed operandArithmetic(@Nonnull Node.Binary binary, @Nonnull String operator, @Nonnull Typed left, @Nonnull Typed right,
												@Nullable String spliced) {
		GateType leftType = left.type();
		GateType rightType = right.type();
		Kind leftKind = GateTypes.kind(leftType);
		Kind rightKind = GateTypes.kind(rightType);
		if ((leftKind == Kind.UNTYPED) || (rightKind == Kind.UNTYPED)) {
			return typer.untypedOperand(binary, (leftKind == Kind.UNTYPED) ? binary.left() : binary.right(), spliced, GateType.UNKNOWN);
		}
		if ((leftKind == Kind.DECIMAL) || (rightKind == Kind.DECIMAL)) {
			return decimalArithmetic(binary, left, right, spliced);
		}
		boolean leftWhole = (leftKind == Kind.WHOLE) || (leftKind == Kind.UNKNOWN);
		boolean rightWhole = (rightKind == Kind.WHOLE) || (rightKind == Kind.UNKNOWN);
		if (leftWhole && rightWhole) {
			return wholeArithmetic(binary, left, right, spliced, (leftKind == Kind.WHOLE) && (rightKind == Kind.WHOLE));
		}
		if (((leftKind == Kind.MEASURE) || leftWhole) && ((rightKind == Kind.MEASURE) || rightWhole)) {
			String fix = decimalForm(binary, left, right, 2);
			return typer.operandRefusal(binary, operator, Kind.MEASURE, GateType.of(Double.class), fix, spliced, decimalOrUnknown(fix));
		}
		return otherArithmetic(binary, left, right, spliced, leftWhole);
	}

	/**
	 * Refuses a division by a literal 0, which has no answer: EL's {@code /} gives infinity and a decimal's
	 * {@code divide} throws; {@code mod} throws when EL takes both sides as whole numbers, and gives NaN when it takes them
	 * as doubles, as it does when either is a decimal literal or a double. A decimal literal too small for a double,
	 * such as {@code 1e-400}, is 0 to EL too, and the message says so. The refusal has no fix, as only the writer knows
	 * what was meant.
	 *
	 * @param binary the division
	 * @param operator its operator
	 * @param left the dividend's type
	 * @return {@code true} when the mode reports it, so that the division is typed no further
	 */
	private boolean divisionByZero(@Nonnull Node.Binary binary, @Nonnull String operator, @Nonnull Typed left) {
		Node divisor = binary.right();
		String answer;
		if ("/".equals(operator) || "div".equals(operator)) {
			answer = "EL gives infinity, and a decimal throws";
		}
		else {
			Boolean doubled = GateTypes.decimalLiteral(divisor) ? Boolean.TRUE : doubled(binary.left(), left.type());
			if (doubled == null) {
				answer = "it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double";
			}
			else if (doubled.booleanValue()) {
				answer = "EL takes the sides as doubles and gives NaN";
			}
			else {
				answer = "it throws when it runs";
			}
		}
		String underflow = GateTypes.underflowText(divisor);
		String read = (underflow == null) ? "" : " (EL reads " + underflow + " as 0, as it is too small for a double)";
		String what = "`" + operator + "` by 0 has no answer" + read + ": " + answer;
		return typer.report(new ExpressionTyper.Pending(binary.start(), binary.end(), binary.offset(), GateRules.OPERAND_TYPE,
														"`" + operator + "` by 0", "a divisor other than 0", null, what));
	}

	/**
	 * Tells whether EL takes a dividend as a double for {@code mod}, following what EL computes: a decimal literal is a
	 * double; {@code /} and {@code div} always give a double (or a {@code BigDecimal}, which {@code mod} takes as one);
	 * {@code +}, {@code -}, {@code *}, {@code %} and {@code mod} give one when either side is one; a comparison or logic
	 * gives a Boolean, which throws as a whole number does, and {@code +=} text, which cannot be told; a negation and
	 * parentheses pass through; a conditional is one when both branches are, and cannot be told when they differ or
	 * either cannot be told; a whole literal and {@code null} are not one; and a value read is one when it is a
	 * {@code Double}, {@code Float}, {@code BigDecimal} or a geometry's measure. A Skyve decimal and a whole number are
	 * taken as whole numbers.
	 *
	 * @param node the dividend
	 * @param type its type as typed, used for a value read
	 * @return {@code true} for a double, {@code false} for a whole number, or {@code null} when it cannot be told
	 */
	private @Nullable Boolean doubled(@Nonnull Node node, @Nonnull GateType type) {
		if (GateTypes.decimalLiteral(node)) {
			return Boolean.TRUE;
		}
		if (GateTypes.wholeNumberLiteral(node)) {
			return Boolean.FALSE;
		}
		if (node instanceof Node.Binary binary) {
			return doubledOperation(binary);
		}
		if (node instanceof Node.Conditional conditional) {
			Node whenTrueNode = conditional.whenTrue();
			Node whenFalseNode = conditional.whenFalse();
			Boolean whenTrue = doubled(whenTrueNode, typer.operandType(whenTrueNode));
			// branches that differ leave it to the condition when it runs
			return ((whenTrue != null) && whenTrue.equals(doubled(whenFalseNode, typer.operandType(whenFalseNode)))) ? whenTrue : null;
		}
		if ((node instanceof Node.Unary unary) && "-".equals(unary.operator())) {
			Node operand = unary.operand();
			return doubled(operand, typer.operandType(operand));
		}
		return doubledValue(type);
	}

	/**
	 * Tells whether EL computes a binary operation as a double (see {@link #doubled(Node, GateType)}).
	 *
	 * @param binary the operation
	 * @return {@code true} for a double, {@code false} for a whole number, or {@code null} when it cannot be told
	 */
	private @Nullable Boolean doubledOperation(@Nonnull Node.Binary binary) {
		String operator = binary.operator();
		if ("/".equals(operator) || "div".equals(operator)) {
			return Boolean.TRUE;
		}
		if ("+=".equals(operator)) {
			// text, which EL reads as a whole number, a double or neither by what it holds
			return null;
		}
		if (! ARITHMETIC.contains(operator)) {
			// a comparison or logic gives a Boolean, which EL cannot take as a number, so it throws
			return Boolean.FALSE;
		}
		Node leftNode = binary.left();
		Node rightNode = binary.right();
		Boolean left = doubled(leftNode, typer.operandType(leftNode));
		Boolean right = doubled(rightNode, typer.operandType(rightNode));
		if (Boolean.TRUE.equals(left) || Boolean.TRUE.equals(right)) {
			return Boolean.TRUE;
		}
		// neither side is a double: a whole number when both are known
		return ((left == null) || (right == null)) ? null : Boolean.FALSE;
	}

	/**
	 * Tells whether EL takes a value read as a double for arithmetic.
	 *
	 * @param type the value's type
	 * @return {@code true} for a {@code Double}, {@code Float}, {@code BigDecimal} or a measure, {@code false} for a
	 * 			whole number, a Skyve decimal or null, and {@code null} otherwise
	 */
	private static @Nullable Boolean doubledValue(@Nonnull GateType type) {
		if ((type instanceof GateType.Java java) && BigDecimal.class.equals(java.type())) {
			return Boolean.TRUE;
		}
		Kind kind = GateTypes.kind(type);
		if (kind == Kind.MEASURE) {
			return Boolean.TRUE;
		}
		return ((kind == Kind.WHOLE) || (kind == Kind.DECIMAL) || (kind == Kind.NULL)) ? Boolean.FALSE : null;
	}

	/**
	 * Types arithmetic of whole numbers (or values of unknown type): a division of two whole numbers is refused.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @param both {@code true} when both operands are known to be whole numbers
	 * @return the type
	 */
	private @Nonnull Typed wholeArithmetic(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced, boolean both) {
		String operator = binary.operator();
		if (both && ("/".equals(operator) || "div".equals(operator))) {
			String dividend = ExpressionTyper.toDecimal(2, Kind.WHOLE, text(binary.left(), left));
			String fix = dividend + ".divide(" + ExpressionTyper.toDecimal(2, Kind.WHOLE, text(binary.right(), right)) + ')';
			return typer.refuse(binary, binary.offset(), GateRules.WHOLE_DIVISION, "`" + operator + "` of two whole numbers", "a decimal division",
								"`" + operator + "` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder",
								fix, false, ExpressionTyper.decimalType(2), GateType.of(Double.class), spliced);
		}
		return new Typed(both ? GateType.LONG : GateType.UNKNOWN, spliced, true);
	}

	/**
	 * Returns the type a fix to a decimal of scale 2 gives.
	 *
	 * @param fix the fix, or {@code null}
	 * @return {@code decimal2}, or unknown with no fix
	 */
	private static @Nonnull GateType decimalOrUnknown(@Nullable String fix) {
		return (fix == null) ? GateType.UNKNOWN : ExpressionTyper.decimalType(2);
	}

	/**
	 * Refuses arithmetic on a value that has none (text, temporal values, booleans and the rest), with the way of
	 * joining text or of date arithmetic.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @param leftWhole {@code true} when the left operand is a whole number, so the right one is refused
	 * @return the type
	 */
	private @Nonnull Typed otherArithmetic(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced, boolean leftWhole) {
		String operator = binary.operator();
		GateType leftType = left.type();
		GateType rightType = right.type();
		Kind leftKind = GateTypes.kind(leftType);
		Kind rightKind = GateTypes.kind(rightType);
		Kind kind = leftWhole ? rightKind : leftKind;
		GateType type = leftWhole ? rightType : leftType;
		String fix = null;
		GateType fixed = GateType.UNKNOWN;
		if ((kind == Kind.TEXT) && "+".equals(operator)) {
			fix = typer.receiver(binary.left(), left) + " += " + typer.receiver(binary.right(), right);
			fixed = GateType.STRING;
		}
		else if (kind == Kind.TEMPORAL) {
			fix = temporalFix(binary, left, right);
			if (fix != null) {
				fixed = fix.startsWith("daysBetween") ? GateType.LONG : GateType.of(LocalDate.class);
			}
		}
		return typer.operandRefusal(binary, operator, kind, type, fix, spliced, fixed);
	}

	/**
	 * Writes date arithmetic with the temporal methods: a date plus or minus whole days, or the days between two dates
	 * (or date-times or timestamps) of one type.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @return the fix, or {@code null} when there is none
	 */
	private @Nullable String temporalFix(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right) {
		String operator = binary.operator();
		GateType leftType = left.type();
		GateType rightType = right.type();
		AttributeType leftTemporal = GateTypes.temporal(leftType);
		Kind rightKind = GateTypes.kind(rightType);
		boolean sum = "+".equals(operator);
		Node leftNode = binary.left();
		Node rightNode = binary.right();
		if ((leftTemporal == AttributeType.date) && (rightKind == Kind.WHOLE) && (sum || "-".equals(operator))) {
			return typer.receiver(leftNode, left) + ".toLocalDate()." + (sum ? "plusDays(" : "minusDays(") + text(rightNode, right) + ')';
		}
		if ("-".equals(operator) && (leftTemporal != null) && (leftTemporal != AttributeType.time) && (leftTemporal == GateTypes.temporal(rightType))) {
			return "daysBetween(" + text(rightNode, right) + ", " + text(leftNode, left) + ')';
		}
		return null;
	}

	/**
	 * Refuses arithmetic with a Skyve decimal side, steering to the {@code Decimal} method.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the type
	 */
	private @Nonnull Typed decimalArithmetic(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		String operator = binary.operator();
		int scale = Math.max(GateTypes.decimalScale(left.type()), GateTypes.decimalScale(right.type()));
		String fix = decimalForm(binary, left, right, scale);
		boolean division = "/".equals(operator) || "div".equals(operator);
		GateType elType = division ? GateType.of(Double.class) : GateType.LONG;
		String side = GateTypes.describe(ExpressionTyper.decimalType(scale));
		String what = "`" + operator + WITH_A + side + "` side gives a wrong answer in EL";
		if (fix != null) {
			what += ExpressionTyper.NULL_GUARD;
		}
		else if (! DECIMAL_METHODS.containsKey(operator)) {
			what += ", and a decimal has no remainder method";
		}
		return typer.refuse(binary, binary.offset(), GateRules.DECIMAL_OPERATOR, "`" + operator + WITH_A + side + "` side",
							"a Decimal method", what, fix, false, (fix == null) ? GateType.UNKNOWN : ExpressionTyper.decimalType(scale), elType, spliced);
	}

	/**
	 * Writes arithmetic as a {@code Decimal} method call at a scale: the receiver at that scale (a narrower decimal
	 * widened, a whole number or measure made a decimal), the argument a decimal.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param scale the scale
	 * @return the call, or {@code null} when the operator has no method or an operand cannot be made a decimal
	 */
	private @Nullable String decimalForm(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, int scale) {
		String method = DECIMAL_METHODS.get(binary.operator());
		String receiver = decimal(binary.left(), left, scale, true);
		String argument = decimal(binary.right(), right, scale, false);
		if ((method == null) || (receiver == null) || (argument == null)) {
			return null;
		}
		return receiver + '.' + method + '(' + argument + ')';
	}

	/**
	 * Writes an operand as a decimal of a scale.
	 *
	 * @param node the operand
	 * @param typed its type
	 * @param scale the scale
	 * @param receiver {@code true} for the receiver, which a narrower decimal is widened for, so that no argument is
	 * 			narrowed
	 * @return the text, or {@code null} when the operand cannot be made a decimal (as a decimal literal too large or
	 * 			too small to write in plain notation cannot)
	 */
	private @Nullable String decimal(@Nonnull Node node, @Nonnull Typed typed, int scale, boolean receiver) {
		if (unfixedLiteral(node, typed)) {
			return null;
		}
		GateType type = typed.type();
		Kind kind = GateTypes.kind(type);
		String text = text(node, typed);
		switch (kind) {
			case DECIMAL:
				if (receiver && (GateTypes.decimalScale(type) < scale)) {
					return ExpressionTyper.toDecimal(scale, kind, text);
				}
				return receiver ? typer.receiver(node, typed) : text;
			case WHOLE, MEASURE:
				return ExpressionTyper.toDecimal(scale, kind, text);
			case UNKNOWN:
				return receiver ? typer.receiver(node, typed) : text;
			default:
				return null;
		}
	}

	/**
	 * Tells whether an operand is a decimal literal, or a negated one, that has no fix, as one too large or too small to
	 * write in plain notation has none: it is not spliced into an operator's fix.
	 *
	 * @param node the operand
	 * @param typed its type
	 * @return {@code true} for a decimal literal with no fix
	 */
	private static boolean unfixedLiteral(@Nonnull Node node, @Nonnull Typed typed) {
		boolean literal = (node instanceof Node.DecimalLiteral) ||
							((node instanceof Node.Unary unary) && "-".equals(unary.operator()) && (unary.operand() instanceof Node.DecimalLiteral));
		return literal && (typed.fix() == null);
	}

	/**
	 * Types an ordering comparison: of whole numbers, measures, text, or temporal values of one type.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the boolean type
	 */
	private @Nonnull Typed ordering(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		GateType leftType = left.type();
		GateType rightType = right.type();
		Kind leftKind = GateTypes.kind(leftType);
		Kind rightKind = GateTypes.kind(rightType);
		if ((leftKind == Kind.UNTYPED) || (rightKind == Kind.UNTYPED)) {
			return typer.untypedOperand(binary, (leftKind == Kind.UNTYPED) ? binary.left() : binary.right(), spliced, GateType.BOOLEAN);
		}
		if ((leftKind == Kind.DECIMAL) || (rightKind == Kind.DECIMAL)) {
			return decimalComparison(binary, left, right, spliced);
		}
		if ((leftKind == Kind.UNKNOWN) || (rightKind == Kind.UNKNOWN)) {
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		boolean numbers = ((leftKind == Kind.WHOLE) || (leftKind == Kind.MEASURE)) && ((rightKind == Kind.WHOLE) || (rightKind == Kind.MEASURE));
		boolean same = (leftKind == rightKind) && GateTypes.same(leftType, rightType) &&
						((leftKind == Kind.TEXT) || (leftKind == Kind.TEMPORAL) || (leftKind == Kind.JAVA_TIME));
		if (numbers || same) {
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		return comparisonRefusal(binary, left, right, spliced);
	}

	/**
	 * Types an equality comparison.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the boolean type
	 */
	private @Nonnull Typed equality(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		GateType leftType = left.type();
		GateType rightType = right.type();
		Kind leftKind = GateTypes.kind(leftType);
		Kind rightKind = GateTypes.kind(rightType);
		if ((leftKind == Kind.NULL) || (rightKind == Kind.NULL) || (leftKind == Kind.UNKNOWN) || (rightKind == Kind.UNKNOWN)) {
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		Node leftNode = binary.left();
		Node rightNode = binary.right();
		if ((leftKind == Kind.UNTYPED) || (rightKind == Kind.UNTYPED)) {
			return typer.untypedOperand(binary, (leftKind == Kind.UNTYPED) ? leftNode : rightNode, spliced, GateType.BOOLEAN);
		}
		if ((leftKind == Kind.DECIMAL) || (rightKind == Kind.DECIMAL)) {
			return decimalComparison(binary, left, right, spliced);
		}
		if ((leftKind == Kind.ENUM) && (rightKind == Kind.TEXT)) {
			return enumString(binary, leftType, rightNode, spliced);
		}
		if ((rightKind == Kind.ENUM) && (leftKind == Kind.TEXT)) {
			return enumString(binary, rightType, leftNode, spliced);
		}
		if (equatable(leftKind, rightKind, (leftKind == rightKind) && GateTypes.same(leftType, rightType))) {
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		return comparisonRefusal(binary, left, right, spliced);
	}

	/**
	 * Tells whether values of two kinds may be compared for equality.
	 *
	 * @param leftKind the left operand's kind
	 * @param rightKind the right operand's kind
	 * @param same {@code true} when the operands are of the same type
	 * @return {@code true} when they may
	 */
	private static boolean equatable(@Nonnull Kind leftKind, @Nonnull Kind rightKind, boolean same) {
		return switch (leftKind) {
			case WHOLE, MEASURE -> (rightKind == Kind.WHOLE) || (rightKind == Kind.MEASURE);
			case TEXT, CONTENT -> (rightKind == Kind.TEXT) || (rightKind == Kind.CONTENT);
			case BOOL, ENUM, TEMPORAL, JAVA_TIME -> same;
			default -> false;
		};
	}

	/**
	 * Refuses a comparison of values that do not compare, with the way of comparing beans and geometries.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the boolean type
	 */
	private @Nonnull Typed comparisonRefusal(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		String operator = binary.operator();
		GateType leftType = left.type();
		GateType rightType = right.type();
		Kind leftKind = GateTypes.kind(leftType);
		Kind rightKind = GateTypes.kind(rightType);
		if ((leftKind == Kind.BEAN) || (rightKind == Kind.BEAN)) {
			return beanComparison(binary, left, right, spliced);
		}
		for (Kind kind : new Kind[] {leftKind, rightKind}) {
			if (incomparable(kind)) {
				return typer.operandRefusal(binary, operator, kind, (kind == leftKind) ? leftType : rightType, null, spliced, GateType.BOOLEAN);
			}
		}
		if ((leftKind == Kind.GEOMETRY) || (rightKind == Kind.GEOMETRY)) {
			return geometryComparison(binary, left, right, spliced);
		}
		String leftName = GateTypes.describe(leftType);
		String rightName = GateTypes.describe(rightType);
		boolean equality = ! ORDERING.contains(operator);
		String what = "`" + operator + "` cannot compare " + leftName + " with " + rightName;
		if ((! equality) && ((leftKind == Kind.ENUM) || (rightKind == Kind.ENUM))) {
			what = "an enumeration has no order in an expression: compare it with `==` or `!=`";
		}
		else if ((! equality) && (leftKind == Kind.BOOL) && (rightKind == Kind.BOOL)) {
			what = "a boolean has no order in an expression: compare it with `==` or `!=`";
		}
		return typer.refuse(binary, binary.offset(), GateRules.OPERAND_TYPE, leftName + ' ' + operator + ' ' + rightName, "values that compare",
							what, null, false, GateType.BOOLEAN, GateType.BOOLEAN, spliced);
	}

	/**
	 * Tells whether a kind of value cannot be compared at all: lists, rows, content, and the temporal values (which
	 * compare only with their own type, so reach here only when the other side is of another).
	 *
	 * @param kind the kind
	 * @return {@code true} when it cannot
	 */
	private static boolean incomparable(@Nonnull Kind kind) {
		return (kind == Kind.BEANS) || (kind == Kind.ROWS) || (kind == Kind.ROW) || (kind == Kind.CONTENT) || (kind == Kind.TEMPORAL) ||
				(kind == Kind.JAVA_TIME);
	}

	/**
	 * Refuses a comparison with a bean side, with the comparison of the beans' ids for equality.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the boolean type
	 */
	private @Nonnull Typed beanComparison(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		String operator = binary.operator();
		GateType leftType = left.type();
		Kind leftKind = GateTypes.kind(leftType);
		GateType rightType = right.type();
		Kind rightKind = GateTypes.kind(rightType);
		String fix = null;
		if ((! ORDERING.contains(operator)) && (leftKind == Kind.BEAN) && ((rightKind == Kind.BEAN) || (rightKind == Kind.TEXT))) {
			Node rightNode = binary.right();
			fix = bizId(binary.left(), left) + ' ' + operator + ' ' + ((rightKind == Kind.BEAN) ? bizId(rightNode, right) : text(rightNode, right));
		}
		return typer.operandRefusal(binary, operator, Kind.BEAN, (leftKind == Kind.BEAN) ? leftType : rightType, fix, spliced, GateType.BOOLEAN);
	}

	/**
	 * Refuses a comparison with a geometry side, with {@code equalsTopo} for the equality of two geometries.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the boolean type
	 */
	private @Nonnull Typed geometryComparison(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		String operator = binary.operator();
		GateType leftType = left.type();
		GateType rightType = right.type();
		Kind leftKind = GateTypes.kind(leftType);
		String fix = null;
		if ((! ORDERING.contains(operator)) && (leftKind == Kind.GEOMETRY) && (GateTypes.kind(rightType) == Kind.GEOMETRY)) {
			String call = typer.receiver(binary.left(), left) + ".equalsTopo(" + text(binary.right(), right) + ')';
			fix = ("==".equals(operator) || "eq".equals(operator)) ? call : "not " + call;
		}
		return typer.operandRefusal(binary, operator, Kind.GEOMETRY, (leftKind == Kind.GEOMETRY) ? leftType : rightType, fix, spliced, GateType.BOOLEAN);
	}

	/**
	 * Returns a bean's text followed by {@code .bizId}.
	 *
	 * @param node the bean
	 * @param typed its type
	 * @return the text
	 */
	private @Nonnull String bizId(@Nonnull Node node, @Nonnull Typed typed) {
		return typer.receiver(node, typed) + ".bizId";
	}

	/**
	 * Refuses a comparison with a Skyve decimal side, steering to the comparison methods, which compare a whole number,
	 * a decimal or a measure exactly, or to {@code compareTo} for equality.
	 *
	 * @param binary the operation
	 * @param left the left operand's type
	 * @param right the right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the boolean type
	 */
	private @Nonnull Typed decimalComparison(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		String operator = binary.operator();
		boolean leftDecimal = GateTypes.decimalScale(left.type()) > 0;
		Node leftNode = binary.left();
		Node rightNode = binary.right();
		Node receiverNode = leftDecimal ? leftNode : rightNode;
		Typed receiver = leftDecimal ? left : right;
		Node argumentNode = leftDecimal ? rightNode : leftNode;
		Typed argument = leftDecimal ? right : left;
		String side = GateTypes.describe(receiver.type());
		String method = COMPARISON_METHODS.get(operator);
		String fix = null;
		if (comparable(receiverNode, receiver, argumentNode, argument)) {
			String called = typer.receiver(receiverNode, receiver);
			String compared = text(argumentNode, argument);
			if (method == null) {
				fix = called + ".compareTo(" + compared + ") " + operator + " 0";
			}
			else {
				fix = called + '.' + (leftDecimal ? method : FLIPPED.get(method)) + '(' + compared + ')';
			}
		}
		boolean compound = (method == null) && (fix != null);
		String what = "`" + operator + WITH_A + side + ((method == null) ?
															"` side compares wrongly in EL, as a whole number or by scale" :
															"` side truncates in EL");
		if (fix != null) {
			what += ExpressionTyper.COMPARISON_NULL_GUARD;
		}
		return typer.refuse(binary, binary.offset(), GateRules.DECIMAL_OPERATOR, "`" + operator + WITH_A + side + "` side",
							(method == null) ? "compareTo" : method, what, fix, compound, GateType.BOOLEAN, GateType.BOOLEAN, spliced);
	}

	/**
	 * Tells whether a comparison with a decimal side can be written as a method: the other side is a number, and
	 * neither side is a decimal literal with no fix, which is not spliced into the fix.
	 *
	 * @param receiverNode the decimal side
	 * @param receiver its type
	 * @param argumentNode the other side
	 * @param argument its type
	 * @return {@code true} when the comparison has a method form
	 */
	private static boolean comparable(@Nonnull Node receiverNode, @Nonnull Typed receiver, @Nonnull Node argumentNode, @Nonnull Typed argument) {
		Kind kind = GateTypes.kind(argument.type());
		boolean number = (kind == Kind.WHOLE) || (kind == Kind.DECIMAL) || (kind == Kind.MEASURE) || (kind == Kind.UNKNOWN);
		return number && (! unfixedLiteral(receiverNode, receiver)) && (! unfixedLiteral(argumentNode, argument));
	}

	/**
	 * Checks an enumeration compared with text: a string literal must be one of its constants' names, which EL coerces
	 * it to; other text cannot be checked, and is refused.
	 *
	 * @param binary the operation
	 * @param enumType the enumeration's type
	 * @param textNode the text operand
	 * @param spliced the operation's text with its operands' fixes
	 * @return the boolean type
	 */
	private @Nonnull Typed enumString(@Nonnull Node.Binary binary, @Nonnull GateType enumType, @Nonnull Node textNode, @Nullable String spliced) {
		String described = GateTypes.describe(enumType);
		Set<String> constants = constants(enumType);
		if (! (textNode instanceof Node.StringLiteral literal)) {
			return typer.refuse(binary, binary.offset(), GateRules.OPERAND_TYPE, described + " and text", "a constant",
								"`" + binary.operator() + "` compares " + described + " with text that cannot be checked: compare it with a constant",
								null, false, GateType.BOOLEAN, GateType.BOOLEAN, spliced);
		}
		String value = literal.value();
		if (constants.contains(value) || constants.isEmpty()) {
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		Enumeration enumeration = (enumType instanceof GateType.Value enumValue) ? enumValue.enumeration() : null;
		List<String> close = ExpressionTyper.closestConstants(value, enumeration, constants);
		String fix = close.isEmpty() ? null : ExpressionTyper.quote(close.get(0), typer.source(literal).charAt(0));
		String fixed = null;
		int start = literal.start();
		int end = literal.end();
		if (fix != null) {
			fixed = (spliced == null) ? typer.source(binary) : spliced;
			int at = start - binary.start();
			fixed = fixed.substring(0, at) + fix + fixed.substring(at + end - start);
		}
		typer.report(new ExpressionTyper.Pending(start, end, literal.offset(), GateRules.ENUM_STRING,
													"'" + value + '\'', "a constant of " + described, fix,
													"'" + value + "' is no constant of " + described + ", and EL compares an enumeration with its constants' names" +
														ExpressionTyper.didYouMean(close)));
		return new Typed(GateType.BOOLEAN, fixed, true);
	}

	/**
	 * Lists the constants of an enumeration type: an enumeration's, or a Java enum's.
	 *
	 * @param type the type
	 * @return the names
	 */
	private static @Nonnull Set<String> constants(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			Enumeration enumeration = value.enumeration();
			return (enumeration == null) ? Set.of() : ExpressionTyper.constantNames(new GateType.Statics("", null, enumeration));
		}
		Set<String> result = new TreeSet<>();
		Object[] values = ((GateType.Java) type).type().getEnumConstants();
		for (Object value : values) {
			result.add(((Enum<?>) value).name());
		}
		return result;
	}

	/**
	 * Returns an operand's corrected text.
	 *
	 * @param node the operand
	 * @param typed its type
	 * @return the text
	 */
	private @Nonnull String text(@Nonnull Node node, @Nonnull Typed typed) {
		return typer.text(node, typed);
	}
}
