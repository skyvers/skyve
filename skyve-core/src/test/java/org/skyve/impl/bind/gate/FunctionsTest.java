package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.time.LocalDate;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * The gate's functions ({@link GateFunctions}) in the data mode: their arguments, their results, the checked
 * {@code format} pattern and {@code 'attr'} literal, unknown functions with "did you mean", and an aggregate in an
 * aggregate's attribute or condition.
 */
class FunctionsTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);

	/** {@code today()} and {@code now()} type as the Skyve date and date-time. */
	@Test
	void todayAndNow() {
		assertAll(accepted("today()", data, GateFixture.value(AttributeType.date)),
					accepted("now()", data, GateFixture.value(AttributeType.dateTime)),
					refused("today(1)", data, GateRules.ARGUMENT_TYPE, "At line 1, column 1: `today` takes 0 arguments, not 1."));
	}

	/**
	 * {@code format} takes a temporal value or a number, and a pattern literal of at most 100 characters that it checks
	 * by formatting samples of the value's type: a date pattern needs a field the value has and none it lacks, and must
	 * format the years 1 and 10000 too (a pad too narrow for a five-digit year fails); a number pattern needs a digit,
	 * and its other letters are printed as they are.
	 */
	@Test
	void format() {
		assertAll(accepted("format(bean.due, 'yyyy-MM-dd')", data, GateType.STRING),
					accepted("format(bean.at, 'yyyy-MM-dd HH:mm:ss.SSS')", data, GateType.STRING),
					accepted("format(bean.stamp, 'HH:mm')", data, GateType.STRING),
					accepted("format(bean.startTime, 'h:mm a')", data, GateType.STRING),
					accepted("format(bean.amount, '0.00 \\'units\\'')", data, GateType.STRING),
					accepted("format(bean.factor, '0.###E0')", data, GateType.STRING),
					accepted("format(bean.due, 'yyyy" + "-".repeat(96) + "')", data, GateType.STRING),
					refused("format(bean.due, 'yyyy" + "-".repeat(97) + "')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 18: a pattern of `format` has at most 100 characters, not 101."),
					refused("format(bean.due, 'yyyy-MM-dd HH:mm')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 18: 'yyyy-MM-dd HH:mm' is not a pattern for date: Unsupported field: HourOfDay."),
					refused("format(bean.startTime, 'yyyy')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 24: 'yyyy' is not a pattern for time: Unsupported field: YearOfEra."),
					refused("format(bean.due.toLocalDate(), 'HH')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 32: 'HH' is not a pattern for LocalDate: Unsupported field: HourOfDay."),
					refused("format(bean.due, '0.00')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 18: '0.00' is not a pattern for date: it has no date or time field."),
					refused("format(bean.amount, 'yyyy')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 21: 'yyyy' is not a pattern for decimal2: it has no digit."),
					refused("format(bean.quantity, 'dd/MM/yyyy')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: 'dd/MM/yyyy' is not a pattern for integer: it has no digit."),
					accepted("format(bean.amount, '#,##0.00 kg')", data, GateType.STRING),
					accepted("format(bean.amount, 'Total: 0.00')", data, GateType.STRING),
					accepted("format(bean.amount, '0.00 h')", data, GateType.STRING),
					refused("format(bean.due, 'ppppyyyy')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 18: 'ppppyyyy' is not a pattern for date: Cannot print as output of 6 characters exceeds pad width of 4."),
					accepted("format(bean.due, 'ppppppyyyy')", data, GateType.STRING),
					accepted("format(bean.at, 'yy-MM-dd HH:mm')", data, GateType.STRING),
					refused("format(bean.quantity, '%')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: '%' is not a pattern for integer: it has no digit."),
					accepted("format(bean.due.toLocalDate(), 'd MMM')", data, GateType.STRING),
					accepted("format(bean.amount, '#,##0.00')", data, GateType.STRING),
					accepted("format(bean.quantity, '0')", data, GateType.STRING),
					refused("format(bean.due, 'yyyy-MM-dd qqqqqq')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 18: 'yyyy-MM-dd qqqqqq' is not a pattern for date: Too many pattern letters: q."),
					refused("format(bean.amount, '#.#.#')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 21: '#.#.#' is not a pattern for decimal2: Multiple decimal separators in pattern \"#.#.#\"."),
					refused("format(bean.due, bean.name)", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: the pattern of `format` must be a string literal, so that the gate can check it."),
					refused("format(bean.name, 'x')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 13: `format` takes a temporal value or a number, not text."));
	}

	/** The time functions take two values of one temporal type, with a unit the type has. */
	@Test
	void timeBetween() {
		assertAll(accepted("daysBetween(bean.due, today())", data, GateType.LONG),
					accepted("monthsBetween(bean.at, now())", data, GateType.LONG),
					accepted("yearsBetween(bean.due.toLocalDate(), bean.due.toLocalDate())", data, GateType.LONG),
					accepted("minutesBetween(bean.startTime, bean.startTime)", data, GateType.LONG),
					accepted("hoursBetween(bean.stamp, bean.stamp)", data, GateType.LONG),
					refused("hoursBetween(bean.due, bean.due)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 1: `hoursBetween` does not take date values."),
					refused("weeksBetween(bean.startTime, bean.startTime)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 1: `weeksBetween` does not take time values."),
					refused("daysBetween(bean.due, bean.at)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 1: `daysBetween` takes two dates, date-times or timestamps of one type, not date and dateTime."),
					refused("daysBetween(bean.name, bean.name)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 1: `daysBetween` takes two dates, date-times or timestamps of one type, not text and text."));
	}

	/** {@code size}, {@code sum}, {@code min} and {@code max} take a list and an attribute literal of its element. */
	@Test
	void listFunctions() {
		assertAll(accepted("size(bean.lines)", data, GateType.LONG),
					accepted("sum(bean.lines, 'amount')", data, GateFixture.value(AttributeType.decimal2)),
					accepted("sum(bean.lines, 'quantity')", data, GateType.LONG),
					accepted("max(bean.lines, 'price')", data, GateFixture.value(AttributeType.decimal5)),
					accepted("min(bean.lines, 'shipped')", data, GateFixture.value(AttributeType.date)),
					refused("size(bean.name)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 11: `size` takes a list (a collection), not text."),
					refused("sum(bean.lines, 'amont')", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 17: in the sum argument, at its column 1: test.Line has no attribute `amont`; did you mean `amount`? Write `sum(bean.lines, 'amount')`."),
					refused("sum(bean.lines, 'description')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 17: `sum` takes a number attribute, not text."),
					refused("sum(bean.lines, bean.name)", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 22: the attribute of `sum` must be a string literal, so that the gate can check it."),
					refused("sum(bean.lines, '')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 17: `sum` needs the name of an attribute of the list's elements."),
					refused("count(bean.lines, bean.name)", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 24: the condition of `count` must be a string literal, so that the gate can check it."));
	}

	/** An unknown function, with "did you mean". */
	@Test
	void unknownFunctions() {
		assertAll(refused("dayBetween(bean.due, bean.due)", data, GateRules.UNKNOWN_FUNCTION,
							"At line 1, column 1: `dayBetween` is not one of the functions an expression may call; did you mean `daysBetween`?"),
					refused("newDateOnlyFromMillis(1)", data, GateRules.UNKNOWN_FUNCTION,
							"At line 1, column 1: `newDateOnlyFromMillis` is not one of the functions an expression may call."),
					accepted("newDecimal5FromString(bean.name)", data, GateFixture.value(AttributeType.decimal5)),
					accepted("newDecimal2FromString('-1.25')", data, GateFixture.value(AttributeType.decimal2)),
					refused("newDecimal2FromString('1e999999')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 23: `newDecimal2FromString` needs a decimal in plain notation with at most 64 digits before and after the point, such as '1.50'."),
					accepted("newDateOnlyFromLocalDate(bean.due.toLocalDate())", data, GateFixture.value(AttributeType.date)));
	}

	/** An aggregate inside the attribute or condition of an aggregate is refused. */
	@Test
	void nestedAggregate() {
		String text = "sum(bean.lines, 'amount')";
		ExpressionTyper.Nested nested = ExpressionTyper.nested(text, ExpressionParser.parse(text), fixture.data(GateType.BOOLEAN));
		assertEquals(List.of(GateRules.NESTED_AGGREGATE + ": At line 1, column 1: a list function's condition or attribute may not call `sum`."),
						Typing.messages(nested.result()));
	}

	/** The function list. */
	@Test
	void functionNames() {
		assertAll(() -> assertEquals(GateFunctions.names(), ExpressionGate.get().functions()),
					accepted("newDateTimeFromLocalDateTime(bean.due.toLocalDate().atStartOfDay())", data, GateFixture.value(AttributeType.dateTime)),
					accepted("bean.due.toLocalDate().plusDays(1)", data, GateType.of(LocalDate.class)));
	}

	/**
	 * A {@code count} condition is checked as the gate checks it at run time (data mode for beans, task mode for rows);
	 * its problems are put at the literal, with the inner column, and its fix (a parser's replacement included) is quoted
	 * back into the literal.
	 */
	@Test
	void countConditions() {
		Map<String, GateType> fields = new LinkedHashMap<>();
		fields.put("name", GateType.STRING);
		fields.put("amount", GateFixture.value(AttributeType.decimal2));
		GateContext task = fixture.task(Map.of("rows", new GateType.Fields(fields, fixture.order, true)), null);
		GateFixture reserved = new GateFixture();
		org.skyve.impl.metadata.model.document.field.Boolean empty = new org.skyve.impl.metadata.model.document.field.Boolean();
		empty.setName("empty");
		reserved.line.putAttribute(empty);
		assertAll(accepted("count(bean.lines, 'bean.quantity > 5')", data, null),
					refused("count(bean.lines, 'bean.empty')", reserved.data(null), GateRules.RESERVED_WORD,
							"At line 1, column 19: in the count argument, at its column 5: `empty` is a reserved word in EL, so it cannot follow a dot; brackets read the property. Write `count(bean.lines, 'bean[\\'empty\\']')`."),
					refused("count(bean.lines, 'bean.amount > 0')", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 19: in the count argument, at its column 13: `>` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `count(bean.lines, 'bean.amount.greaterThan(0)')`."),
					refused("count(bean.lines, 'bean.qty > 5')", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 19: in the count argument, at its column 6: test.Line has no attribute `qty`."),
					refused("count(bean.lines, 'bean.quantity')", data, GateRules.RESULT_TYPE,
							"At line 1, column 19: in the count argument, at its column 6: the expression gives integer, where boolean is needed."),
					refused("count(bean.lines, '')", data, GateRules.FUNCTION_LITERAL,
							"At line 1, column 19: `count` needs a condition."),
					refused("count(bean.lines, 'bean.quantity >')", data, GateRules.SYNTAX,
							"At line 1, column 19: in the count argument, at its column 16: the expression ends where a value was expected."),
					refused("count(bean.lines, 'bean.description == \\'x\\' and bean.amount > 0')", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 19: in the count argument, at its column 41: `>` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `count(bean.lines, 'bean.description == \\'x\\' and bean.amount.greaterThan(0)')`."),
					refused("count(rows, 'bean.amount > 0')", task, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: in the count argument, at its column 13: `>` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `count(rows, 'bean.amount.greaterThan(0)')`."),
					refused("count(rows, 'bean.nme == null')", task, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 13: in the count argument, at its column 6: test.Order has no attribute `nme`; did you mean `name`? Write `count(rows, 'bean.name == null')`."));
	}
}
