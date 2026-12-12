package org.skyve.impl.bind.gate;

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
 * Types the arithmetic and comparison operators by the plan's per-type table: every operator with a Skyve decimal side
 * is refused with its {@code Decimal} method, {@code /} of two whole numbers with a decimal division, an enumeration
 * compared with a string that is not one of its constants with the constant meant, and every other operator on a type
 * the table does not allow it on with the way the type is written instead.
 *
 * <p>Threading: not thread-safe; one instance belongs to one typer.
 */
final class GateOperators {
	/** Arithmetic operators. */
	static final Set<String> ARITHMETIC = Set.of("+", "-", "*", "/", "div", "%", "mod");
	/** Ordering comparisons. */
	static final Set<String> ORDERING = Set.of("<", ">", "<=", ">=", "lt", "gt", "le", "ge");

	/** The {@code Decimal} method of each arithmetic operator; {@code %} and {@code mod} have none. */
	private static final Map<String, String> DECIMAL_METHODS = Map.of("+", "add", "-", "subtract", "*", "multiply", "/", "divide", "div", "divide");
	/** The {@code Decimal} method of each ordering comparison. */
	private static final Map<String, String> COMPARISON_METHODS = Map.of("<", "lessThan", "lt", "lessThan",
																			">", "greaterThan", "gt", "greaterThan",
																			"<=", "lessThanOrEqual", "le", "lessThanOrEqual",
																			">=", "greaterThanOrEqual", "ge", "greaterThanOrEqual");
	/** The comparison method that compares the other way round. */
	private static final Map<String, String> FLIPPED = Map.of("lessThan", "greaterThan", "greaterThan", "lessThan",
																"lessThanOrEqual", "greaterThanOrEqual", "greaterThanOrEqual", "lessThanOrEqual");
	private static final String NEW_DECIMAL = "newDecimal";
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
			boolean both = (leftKind == Kind.WHOLE) && (rightKind == Kind.WHOLE);
			if (both && ("/".equals(operator) || "div".equals(operator))) {
				String fix = NEW_DECIMAL + "2(" + text(binary.left(), left) + ").divide(" + NEW_DECIMAL + "2(" + text(binary.right(), right) + "))";
				return typer.refuse(binary, binary.offset(), GateRules.WHOLE_DIVISION, "`" + operator + "` of two whole numbers", "a decimal division",
									"`" + operator + "` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder",
									fix, false, ExpressionTyper.decimalType(2), GateType.of(Double.class), spliced);
			}
			return new Typed(both ? GateType.LONG : GateType.UNKNOWN, spliced, true);
		}
		if (((leftKind == Kind.MEASURE) || leftWhole) && ((rightKind == Kind.MEASURE) || rightWhole)) {
			String fix = decimalForm(binary, left, right, 2);
			return typer.operandRefusal(binary, operator, Kind.MEASURE, GateType.of(Double.class), fix, spliced,
										(fix == null) ? GateType.UNKNOWN : ExpressionTyper.decimalType(2));
		}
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
		if ((leftTemporal == AttributeType.date) && (rightKind == Kind.WHOLE) && (sum || "-".equals(operator))) {
			return typer.receiver(binary.left(), left) + ".toLocalDate()." + (sum ? "plusDays(" : "minusDays(") + text(binary.right(), right) + ')';
		}
		if ("-".equals(operator) && (leftTemporal != null) && (leftTemporal != AttributeType.time) && (leftTemporal == GateTypes.temporal(rightType))) {
			return "daysBetween(" + text(binary.right(), right) + ", " + text(binary.left(), left) + ')';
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
		if (fix == null) {
			what += DECIMAL_METHODS.containsKey(operator) ? "" : ", and a decimal has no remainder method";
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
	 * @return the text, or {@code null} when the operand cannot be made a decimal
	 */
	private @Nullable String decimal(@Nonnull Node node, @Nonnull Typed typed, int scale, boolean receiver) {
		Kind kind = GateTypes.kind(typed.type());
		String text = text(node, typed);
		switch (kind) {
			case DECIMAL:
				if (receiver && (GateTypes.decimalScale(typed.type()) < scale)) {
					return NEW_DECIMAL + scale + "FromDecimal(" + text + ')';
				}
				return receiver ? typer.receiver(node, typed) : text;
			case WHOLE, MEASURE:
				return NEW_DECIMAL + scale + '(' + text + ')';
			case UNKNOWN:
				return receiver ? typer.receiver(node, typed) : text;
			default:
				return null;
		}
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
		if ((leftKind == Kind.UNTYPED) || (rightKind == Kind.UNTYPED)) {
			return typer.untypedOperand(binary, (leftKind == Kind.UNTYPED) ? binary.left() : binary.right(), spliced, GateType.BOOLEAN);
		}
		if ((leftKind == Kind.DECIMAL) || (rightKind == Kind.DECIMAL)) {
			return decimalComparison(binary, left, right, spliced);
		}
		if ((leftKind == Kind.ENUM) && (rightKind == Kind.TEXT)) {
			return enumString(binary, leftType, binary.right(), spliced);
		}
		if ((rightKind == Kind.ENUM) && (leftKind == Kind.TEXT)) {
			return enumString(binary, rightType, binary.left(), spliced);
		}
		boolean same = (leftKind == rightKind) && GateTypes.same(leftType, rightType);
		boolean allowed = switch (leftKind) {
			case WHOLE, MEASURE -> (rightKind == Kind.WHOLE) || (rightKind == Kind.MEASURE);
			case TEXT -> (rightKind == Kind.TEXT) || (rightKind == Kind.CONTENT);
			case CONTENT -> (rightKind == Kind.TEXT) || (rightKind == Kind.CONTENT);
			case BOOL, ENUM, TEMPORAL, JAVA_TIME -> same;
			default -> false;
		};
		if (allowed) {
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		return comparisonRefusal(binary, left, right, spliced);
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
		boolean equality = ! ORDERING.contains(operator);
		GateType leftType = left.type();
		GateType rightType = right.type();
		Kind leftKind = GateTypes.kind(leftType);
		Kind rightKind = GateTypes.kind(rightType);
		Node leftNode = binary.left();
		Node rightNode = binary.right();
		if ((leftKind == Kind.BEAN) || (rightKind == Kind.BEAN)) {
			String fix = null;
			if (equality && (leftKind == Kind.BEAN) && ((rightKind == Kind.BEAN) || (rightKind == Kind.TEXT))) {
				fix = bizId(leftNode, left) + ' ' + operator + ' ' + ((rightKind == Kind.BEAN) ? bizId(rightNode, right) : text(rightNode, right));
			}
			return typer.operandRefusal(binary, operator, Kind.BEAN, (leftKind == Kind.BEAN) ? leftType : rightType, fix, spliced, GateType.BOOLEAN);
		}
		for (Kind kind : new Kind[] {leftKind, rightKind}) {
			if ((kind == Kind.BEANS) || (kind == Kind.ROWS) || (kind == Kind.ROW) || (kind == Kind.CONTENT) || (kind == Kind.TEMPORAL) || (kind == Kind.JAVA_TIME)) {
				return typer.operandRefusal(binary, operator, kind, (kind == leftKind) ? leftType : rightType, null, spliced, GateType.BOOLEAN);
			}
		}
		if ((leftKind == Kind.GEOMETRY) || (rightKind == Kind.GEOMETRY)) {
			String fix = null;
			if (equality && (leftKind == Kind.GEOMETRY) && (rightKind == Kind.GEOMETRY)) {
				String call = typer.receiver(leftNode, left) + ".equalsTopo(" + text(rightNode, right) + ')';
				fix = ("==".equals(operator) || "eq".equals(operator)) ? call : "not " + call;
			}
			return typer.operandRefusal(binary, operator, Kind.GEOMETRY, (leftKind == Kind.GEOMETRY) ? leftType : rightType, fix, spliced, GateType.BOOLEAN);
		}
		String leftName = GateTypes.describe(leftType);
		String rightName = GateTypes.describe(rightType);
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
	 * a decimal or a measure exactly (decisions 141 and 152), or to {@code compareTo} for equality.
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
		Node receiverNode = leftDecimal ? binary.left() : binary.right();
		Typed receiver = leftDecimal ? left : right;
		Node argumentNode = leftDecimal ? binary.right() : binary.left();
		Typed argument = leftDecimal ? right : left;
		Kind argumentKind = GateTypes.kind(argument.type());
		boolean number = (argumentKind == Kind.WHOLE) || (argumentKind == Kind.DECIMAL) || (argumentKind == Kind.MEASURE) || (argumentKind == Kind.UNKNOWN);
		String side = GateTypes.describe(receiver.type());
		String fix = null;
		boolean compound = false;
		String what;
		String method = COMPARISON_METHODS.get(operator);
		if (method != null) {
			if (number) {
				fix = typer.receiver(receiverNode, receiver) + '.' + (leftDecimal ? method : FLIPPED.get(method)) + '(' + text(argumentNode, argument) + ')';
			}
			what = "`" + operator + WITH_A + side + "` side truncates in EL";
		}
		else {
			if (number) {
				fix = typer.receiver(receiverNode, receiver) + ".compareTo(" + text(argumentNode, argument) + ") " + operator + " 0";
				compound = true;
			}
			what = "`" + operator + WITH_A + side + "` side compares wrongly in EL, as a whole number or by scale";
		}
		return typer.refuse(binary, binary.offset(), GateRules.DECIMAL_OPERATOR, "`" + operator + WITH_A + side + "` side",
							(method == null) ? "compareTo" : method, what, fix, compound, GateType.BOOLEAN, GateType.BOOLEAN, spliced);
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
		if (fix != null) {
			fixed = (spliced == null) ? typer.source(binary) : spliced;
			int at = literal.start() - binary.start();
			fixed = fixed.substring(0, at) + fix + fixed.substring(at + literal.end() - literal.start());
		}
		typer.report(new ExpressionTyper.Pending(literal.start(), literal.end(), literal.offset(), GateRules.ENUM_STRING,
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
