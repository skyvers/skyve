package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.problems;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.time.DayOfWeek;
import java.time.Duration;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.impl.bind.gate.GateFixture.OrderBean;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * Method calls against {@link MethodAllowList} in the data mode: each receiver type's methods and results, refused
 * methods, mutators, unknown methods with "did you mean", the number and types of arguments, decimal literals meeting
 * the receiver's scale, and properties of values steered to their methods.
 */
class MethodsTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);

	/**
	 * Registers the two bean methods {@link #lossyArguments()} calls, as {@code RegisteredMethodsTest} does, so this
	 * class passes when it runs alone. The registry is global to the JVM, and registering a name twice is harmless.
	 */
	@BeforeAll
	static void register() {
		AllowedMethods.allow(OrderBean.class, "sized");
		AllowedMethods.allow(OrderBean.class, "whole");
	}

	/** The text methods and their results. */
	@Test
	void textMethods() {
		assertAll(accepted("bean.name.trim().toLowerCase()", data, GateType.STRING),
					accepted("bean.name.length()", data, GateType.of(Integer.class)),
					accepted("bean.name.substring(1)", data, GateType.STRING),
					accepted("bean.name.substring(1, 2)", data, GateType.STRING),
					accepted("bean.name.startsWith('a')", data, GateType.BOOLEAN),
					accepted("bean.name.replace('a', 'b')", data, GateType.STRING),
					refused("bean.name.repeat(2)", data, GateRules.REFUSED_METHOD,
							"At line 1, column 11: `repeat` is refused: it can exhaust memory."),
					refused("bean.name.substring(1, 2, 3)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 11: `substring` takes 1 or 2 arguments, not 3."),
					refused("bean.name.substring('a')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 21: `substring` takes a whole number from 0 within an int, not text."),
					refused("bean.name.toUppercase()", data, GateRules.UNKNOWN_METHOD,
							"At line 1, column 11: `toUppercase` is not on the list of methods of text; did you mean `toUpperCase`?"));
	}

	/**
	 * Any whole-number expression reaches an {@code int} parameter or an index, such as a {@code long} attribute,
	 * {@code Long} arithmetic or {@code size(...)}, as the evaluator refuses a value beyond the range when it runs;
	 * only a literal beyond the range is lossy, as is a decimal for any whole parameter. A
	 * {@code long} parameter takes any whole number.
	 */
	@Test
	void lossyArguments() {
		assertAll(accepted("bean.name.substring(bean.quantity)", data, GateType.STRING),
					accepted("bean.name.substring(2147483647)", data, GateType.STRING),
					accepted("bean.name.substring(0, bean.quantity)", data, GateType.STRING),
					accepted("bean.name.substring(bean.total)", data, GateType.STRING),
					accepted("bean.name.substring(bean.quantity + 1)", data, GateType.STRING),
					accepted("bean.lines[bean.quantity]", data, null),
					accepted("bean.lines[bean.total]", data, null),
					accepted("bean.lines[size(bean.lines) - 1]", data, null),
					accepted("bean.lines[2147483647]", data, null),
					refused("bean.lines[-1]", data, GateRules.INDEX_TYPE,
							"At line 1, column 12: an index is never negative, and EL reads nothing at one."),
					refused("bean.lines[- 2147483648]", data, GateRules.INDEX_TYPE,
							"At line 1, column 12: an index is never negative, and EL reads nothing at one."),
					accepted("bean.lines[-(-1)]", data, null),
					accepted("bean.name.substring(0)", data, GateType.STRING),
					refused("bean.name.substring(-1)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 21: `substring` takes a position in the text, and throws for a negative one."),
					refused("bean.name.substring(0, -2)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 24: `substring` takes a position in the text, and throws for a negative one."),
					accepted("bean.due.toLocalDate().withYear(-5)", data, GateType.of(LocalDate.class)),
					accepted("bean.due.toLocalDate().plusDays(bean.total)", data, GateType.of(LocalDate.class)),
					accepted("bean.due.toLocalDate().withMonth(bean.total)", data, GateType.of(LocalDate.class)),
					accepted("bean.sized(bean.quantity)", data, GateType.STRING),
					accepted("bean.sized(bean.total)", data, GateType.STRING),
					accepted("bean.whole(bean.total)", data, GateType.LONG),
					refused("bean.name.substring(2147483648)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 21: `substring` takes an int, and EL wraps a literal beyond its range silently: write one within it."),
					refused("bean.name.substring(0, -2147483649)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 24: `substring` takes an int, and EL wraps a literal beyond its range silently: write one within it."),
					refused("bean.name.substring(bean.amount)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 26: `substring` takes a whole number, and EL drops a decimal's places silently."),
					refused("bean.due.toLocalDate().withMonth(2147483648)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 34: `withMonth` takes an int, and EL wraps a literal beyond its range silently: write one within it."),
					refused("bean.due.toLocalDate().plusDays(bean.amount)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 38: `plusDays` takes a whole number, and EL drops a decimal's places silently."),
					refused("bean.lines[-2147483649]", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 12: an index is an int, and EL wraps a literal beyond its range silently: write one within it."),
					refused("bean.sized(3000000000)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 12: `sized` takes an int, and EL wraps a literal beyond its range silently: write one within it."));
	}

	/** The decimal methods keep the receiver's type; arguments are checked and converted. */
	@Test
	void decimalMethods() {
		assertAll(accepted("bean.amount.subtract(bean.amount).divide(Decimal2.ONE)", data, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.factor.multiply(bean.rate)", data, GateFixture.value(AttributeType.decimal10)),
					accepted("bean.amount.lessThanOrEqual(bean.shape.getArea())", data, GateType.BOOLEAN),
					accepted("bean.amount.signum()", data, GateType.of(Integer.class)),
					refused("bean.amount.add(1)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 17: `add` takes a decimal, not whole number. Write `bean.amount.add(newDecimal2(1))`."),
					refused("bean.amount.add('1.5')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 17: `add` takes a decimal, not text. Write `bean.amount.add(newDecimal2FromString('1.5'))`."),
					refused("bean.amount.add(bean.paid)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 22: `add` takes a decimal, not bool."),
					problems("bean.amount.add(0.123)", data,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `bean.amount.add(newDecimal2FromDecimal(newDecimal5FromString('0.123')))`.",
								GateRules.NARROWING_SCALE,
								"At line 1, column 17: `add` on a decimal2 rounds its decimal5 argument to 2 places silently: narrow it explicitly. Write `bean.amount.add(newDecimal2FromDecimal(newDecimal5FromString('0.123')))`."),
					refused("bean.amount.add(0.5)", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `bean.amount.add(newDecimal2FromString('0.5'))`."),
					refused("bean.factor.add(0.5)", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `bean.factor.add(newDecimal10FromString('0.5'))`."),
					refused("bean.amount.pow(2)", data, GateRules.REFUSED_METHOD,
							"At line 1, column 13: `pow` is refused: a large exponent can exhaust memory: multiply instead."),
					refused("bean.amount.approximately(1)", data, GateRules.REFUSED_METHOD,
							"At line 1, column 13: `approximately` is refused: its tolerance is a binary double: compare with compareTo instead."),
					refused("bean.amount.bigDecimalValue()", data, GateRules.REFUSED_METHOD,
							"At line 1, column 13: `bigDecimalValue` is refused: a BigDecimal leaves the decimal methods for EL's operators, which compare scale and round to the dividend: keep to the decimal methods."),
					refused("bean.amount.ad(bean.amount)", data, GateRules.UNKNOWN_METHOD,
							"At line 1, column 13: `ad` is not on the list of methods of decimal2; did you mean `add`?"));
	}

	/** The temporal methods, Skyve's and {@code java.time}'s. */
	@Test
	void temporalMethods() {
		assertAll(accepted("bean.due.toLocalDate()", data, GateType.of(LocalDate.class)),
					accepted("bean.at.toLocalDateTime().getDayOfWeek()", data, GateType.of(DayOfWeek.class)),
					accepted("bean.startTime.toLocalTime().plusHours(1)", data, GateType.of(LocalTime.class)),
					accepted("bean.stamp.toLocalDateTime().toLocalDate().isLeapYear()", data, GateType.BOOLEAN),
					accepted("bean.due.toLocalDate().atStartOfDay()", data, GateType.of(LocalDateTime.class)),
					accepted("bean.due.after(today())", data, GateType.BOOLEAN),
					refused("bean.due.toLocalTime()", data, GateRules.UNKNOWN_METHOD,
							"At line 1, column 10: `toLocalTime` is not on the list of methods of date."),
					refused("bean.due.before(bean.at)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 22: `before` takes date, not dateTime."),
					refused("bean.due.setYear(1)", data, GateRules.MUTATOR,
							"At line 1, column 10: `setYear` changes the value, and an expression changes nothing."));
	}

	/** The geometry methods: relations, measures and constructive operations. */
	@Test
	void geometryMethods() {
		assertAll(accepted("bean.shape.contains(bean.shape.getCentroid())", data, GateType.BOOLEAN),
					accepted("bean.shape.union(bean.shape).convexHull()", data, GateFixture.value(AttributeType.geometry)),
					accepted("bean.shape.getGeometryType()", data, GateType.STRING),
					refused("bean.shape.buffer('x')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 19: `buffer` takes a distance, not text."),
					refused("bean.shape.normalize()", data, GateRules.MUTATOR,
							"At line 1, column 12: `normalize` changes the value, and an expression changes nothing."));
	}

	/** A property of a value is a getter call in EL: refused, steered to the method of its list. */
	@Test
	void valueProperties() {
		assertAll(refused("bean.name.length", data, GateRules.VALUE_PROPERTY,
							"At line 1, column 11: text has no properties in an expression; did you mean `length()`? Write `bean.name.length()`."),
					problems("bean.shape.area", data,
								GateRules.VALUE_PROPERTY,
								"At line 1, column 12: geometry has no properties in an expression; did you mean `getArea()`? Write `newDecimal2(bean.shape.getArea())`.",
								GateRules.MEASURE_OPERATOR,
								"At line 1, column 12: a geometry's measure is a binary double: convert it with `newDecimal2(...)`. Write `newDecimal2(bean.shape.getArea())`."),
					refused("bean.due.time", data, GateRules.VALUE_PROPERTY,
							"At line 1, column 10: date has no properties in an expression; did you mean `getTime()`? Write `bean.due.getTime()`."),
					refused("bean.quantity.x", data, GateRules.VALUE_PROPERTY,
							"At line 1, column 15: integer has no properties in an expression."));
	}

	/** Methods on a type with none: whole numbers, booleans and Java values off the lists. */
	@Test
	void typesWithNoMethods() {
		assertAll(refused("bean.quantity.intValue()", data, GateRules.UNKNOWN_METHOD,
							"At line 1, column 15: integer has no methods in an expression."),
					refused("bean.paid.booleanValue()", data, GateRules.UNKNOWN_METHOD,
							"At line 1, column 11: bool has no methods in an expression."),
					refused("bean.lines.get(0)", data, GateRules.BEAN_METHOD,
							"At line 1, column 12: an expression calls no method on a list of test.Line: read its attributes."));
	}

	/**
	 * The {@code Decimal} constructors take a string literal in plain notation, as {@code new BigDecimal(String)} reads it
	 * and untrimmed, no wider than the type keeps: no more places, and no more digits before the point than its
	 * significant digits leave beside its places. {@code newDecimalNFromString} takes the same digits.
	 */
	@Test
	void decimalConstructors() {
		assertAll(accepted("Decimal2('1.50')", data, GateFixture.value(AttributeType.decimal2)),
					accepted("Decimal2('123456789012345678.12')", data, GateFixture.value(AttributeType.decimal2)),
					refused("Decimal2('0.12345678901')", data, GateRules.LITERAL_SCALE,
							"At line 1, column 1: `Decimal2` keeps 2 places, so '0.12345678901' would be rounded, and no decimal keeps 11."),
					refused("Decimal2('12345678901234567890.12')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 10: `Decimal2` holds 20 significant digits, 2 of them places, as its column does, so '12345678901234567890.12' has too many digits before the point to fit."),
					refused("Decimal2('1234567890123456789')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 10: `Decimal2` holds 20 significant digits, 2 of them places, as its column does, so '1234567890123456789' has too many digits before the point to fit."),
					refused("Decimal10('1234567890123456789.0123456789')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 11: `Decimal10` holds 28 significant digits, 10 of them places, as its column does, so '1234567890123456789.0123456789' has too many digits before the point to fit."),
					accepted("newDecimal10FromString('123456789012345678.0123456789')", data, GateFixture.value(AttributeType.decimal10)),
					refused("newDecimal2FromString('12345678901234567890.12')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: `newDecimal2FromString` holds 20 significant digits, 2 of them places, as its column does, so '12345678901234567890.12' has too many digits before the point to fit."),
					refused("newDecimal5FromString('1234567890123456789.12345')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: `newDecimal5FromString` holds 23 significant digits, 5 of them places, as its column does, so '1234567890123456789.12345' has too many digits before the point to fit."),
					refused("newDecimal2FromString('123456789012345678901234')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: `newDecimal2FromString` holds 20 significant digits, 2 of them places, as its column does, so '123456789012345678901234' has too many digits before the point to fit."),
					refused("Decimal2('1234567890123456789.505')", data, GateRules.LITERAL_SCALE,
							"At line 1, column 1: `Decimal2` keeps 2 places, so '1234567890123456789.505' would be rounded, and a decimal5 keeps too few digits for it."),
					problems("12345678901234567890.12 + bean.amount", data,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 1: a decimal literal is a binary fraction in EL, and this one has more digits than a decimal2 keeps.",
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 25: `+` with a `decimal2` side gives a wrong answer in EL."),
					accepted("Decimal10('-0.1234567890')", data, GateFixture.value(AttributeType.decimal10)),
					refused("Decimal2('1.505')", data, GateRules.LITERAL_SCALE,
							"At line 1, column 1: `Decimal2` keeps 2 places, so '1.505' would be rounded. Write `newDecimal5FromString('1.505')`."),
					refused("Decimal2(1)", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 10: `Decimal2` takes a string literal, such as Decimal2('1.50'). Write `newDecimal2FromString('1')`."),
					refused("Decimal5(bean.quantity)", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 15: `Decimal5` takes a string literal, such as Decimal5('1.50'). Write `newDecimal5(bean.quantity)`."),
					refused("Decimal2(bean.name)", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 15: `Decimal2` takes a string literal, such as Decimal2('1.50'). Write `newDecimal2FromString(bean.name)`."),
					refused("Decimal2(bean.rate)", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 15: `Decimal2` takes a string literal, such as Decimal2('1.50'). Write `newDecimal2FromDecimal(bean.rate)`."),
					refused("Decimal2('1e3')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 10: `Decimal2` needs a decimal in plain notation, such as '1.50'."),
					refused("Decimal2(' 1.5')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 10: `Decimal2` needs a decimal in plain notation, such as '1.50'."),
					refused("Decimal2('1.5 ')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 10: `Decimal2` needs a decimal in plain notation, such as '1.50'."),
					refused("newDecimal2FromString(' 1.5')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: `newDecimal2FromString` needs a decimal in plain notation with at most 64 digits before and after the point, such as '1.50'."),
					accepted("Decimal2('+1.5')", data, GateFixture.value(AttributeType.decimal2)),
					accepted("Decimal2('.5')", data, GateFixture.value(AttributeType.decimal2)),
					accepted("Decimal2('1.')", data, GateFixture.value(AttributeType.decimal2)),
					accepted("newDecimal2FromString('-.5')", data, GateFixture.value(AttributeType.decimal2)),
					refused("Decimal2('1', '2')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 1: `Decimal2` takes one string literal, such as Decimal2('1.50')."),
					refused("Decimal2('" + "1".repeat(65) + "')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 10: `Decimal2` takes at most 64 digits before and after the point."));
	}

	/**
	 * A decimal literal whose exponent puts it beyond 64 digits before or after the point is refused with no fix,
	 * decided from its unscaled form: expanding {@code 1e999999999} to plain notation would take minutes and the heap.
	 * Each is typed in well under 50 ms, once the typer's classes are loaded; the limit is enforced from another thread, so
	 * that a typer that expands the literal fails rather than hangs.
	 */
	@Test
	void exponentBombs() {
		GateContext metadata = fixture.metadata(null);
		Typing.check("1e3", data);
		String message = "At line 1, column 1: a decimal literal is a binary fraction in EL, and this one has more than 64 digits " +
							"before or after the point, which no decimal takes.";
		List<Executable> checks = new ArrayList<>();
		for (String bomb : List.of("1e999999999", "1e-999999999", "1e2147483647", "1E-2147483647", "1e64", "1e-65")) {
			for (GateContext context : List.of(data, metadata)) {
				checks.add(() -> assertTimeoutPreemptively(Duration.ofMillis(50), refused(bomb, context, GateRules.DECIMAL_LITERAL, message), bomb));
			}
		}
		checks.add(refused("1e63", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL, and this one has more digits than a decimal2 keeps."));
		checks.add(refused("1e17", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1" + "0".repeat(17) + "')`."));
		checks.add(refused("1e-64", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL, and this one has 64 places, more than any decimal keeps."));
		assertAll(checks);
	}

	/** A decimal literal is written with the constructor of the scale it meets, or the narrowest that holds it. */
	@Test
	void decimalLiterals() {
		GateContext decimal5 = fixture.data(GateFixture.value(AttributeType.decimal5));
		assertAll(refused("0.12345", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal5FromString('0.12345')`."),
					refused("1e3", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1000')`."),
					refused("-0.5", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 2: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('-0.5')`."),
					refused("0.5", decimal5, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal5FromString('0.5')`."),
					problems("bean.rate > 0.5", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 11: `>` with a `decimal5` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.rate.greaterThan(newDecimal5FromString('0.5'))`.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 13: a decimal literal is a binary fraction in EL. Write `bean.rate.greaterThan(newDecimal5FromString('0.5'))`."));
	}
}
