package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.problems;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.math.BigDecimal;
import java.time.DayOfWeek;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.logging.Level;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * The typer's less common paths, by area: each case pins its rule and whole message, and every whole corrected
 * expression is checked again ({@link Typing#assertFixAccepted}).
 */
class EdgeCasesTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);
	private final GateContext metadata = fixture.metadata(null);
	private final GateContext condition = fixture.data(GateType.BOOLEAN);
	private final GateContext task;

	EdgeCasesTest() {
		Map<String, GateType> fields = new LinkedHashMap<>();
		fields.put("name", GateType.STRING);
		fields.put("amount", GateFixture.value(AttributeType.decimal2));
		Map<String, GateType> names = new LinkedHashMap<>();
		names.put("bean", new GateType.Fields(fields, fixture.order, false));
		names.put("rows", new GateType.Fields(fields, fixture.order, true));
		names.put("level", GateType.of(Level.class));
		names.put("mode", GateType.of(DayOfWeek.class));
		names.put("day", GateType.of(LocalDate.class));
		names.put("moment", GateType.of(LocalDateTime.class));
		names.put("clock", GateType.of(LocalTime.class));
		task = fixture.task(names, null);
	}

	/** The decimal constructors refuse the wrong kind of argument, with the constructor that takes it. */
	@Test
	void decimalConstructors() {
		assertAll(refused("newDecimal2(bean.name)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 18: `newDecimal2` takes a whole number, or a geometry's measure, not text. Write `newDecimal2FromString(bean.name)`."),
					refused("newDecimal2FromString(bean.amount)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 28: `newDecimal2FromString` takes text in plain decimal notation, not decimal2. Write `newDecimal2FromDecimal(bean.amount)`."),
					refused("newDecimal2FromDecimal(bean.quantity)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 29: `newDecimal2FromDecimal` takes a decimal, not integer. Write `newDecimal2(bean.quantity)`."),
					refused("newDecimal2FromDecimal(bean.name)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 29: `newDecimal2FromDecimal` takes a decimal, not text. Write `newDecimal2FromString(bean.name)`."),
					refused("newDecimal2(stash['x'])", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 18: `newDecimal2` takes a whole number, or a geometry's measure, not an untyped value. Write `newDecimal2FromString(stash['x'])`."),
					refused("newDecimal2FromDecimal(stash['x'])", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 29: `newDecimal2FromDecimal` takes a decimal, not an untyped value. Write `newDecimal2FromString(stash['x'])`."),
					refused("newDecimal2(bean.paid)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 18: `newDecimal2` takes a whole number, or a geometry's measure, not bool."),
					refused("newDecimal5(1.5)", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 13: a decimal literal is a binary fraction in EL. Write `newDecimal5FromString('1.5')`."));
	}

	/** The {@code java.time} constructors of the Skyve temporal types take only their own {@code java.time} type. */
	@Test
	void temporalConstructors() {
		assertAll(refused("newTimeOnlyFromLocalTime(bean.due)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 31: `newTimeOnlyFromLocalTime` takes a LocalTime, not date."),
					accepted("newTimeOnlyFromLocalTime(bean.startTime.toLocalTime())", data, null),
					refused("newDateOnlyFromLocalDate(bean.name)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 31: `newDateOnlyFromLocalDate` takes a LocalDate, not text."));
	}

	/**
	 * The functions refuse untyped and unsuitable arguments; an unknown or null value is left to the name's own
	 * refusal.
	 */
	@Test
	void functionArguments() {
		assertAll(refused("format(stash['x'], '#')", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 13: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					refused("format(bean.contact, '#')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 13: `format` takes a temporal value or a number, not a test.Contact."),
					refused("format(bean.name, 'HH:mm')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 13: `format` takes a temporal value or a number, not text."),
					accepted("format(null, 'HH:mm')", data, null),
					refused("format(bean.foo, 'xx[')", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 13: test.Order has no attribute `foo`."),
					refused("size(stash['x'])", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 11: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					refused("size(bean.name)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 11: `size` takes a list (a collection), not text."),
					accepted("size(rows)", task, null),
					accepted("sum(rows, 'amount')", task, null),
					refused("daysBetween(bean.foo, bean.due)", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 18: test.Order has no attribute `foo`."));
	}

	/** Comparisons of content, enumerations, booleans, beans, geometry, temporal values and Java enumerations. */
	@Test
	void comparisons() {
		assertAll(accepted("bean.photo == 'x'", data, null),
					accepted("bean.file == bean.name", data, null),
					accepted("bean.file == bean.photo", data, null),
					refused("bean.status == stash['x']", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 13: `==` on an untyped value: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					refused("stash['x'] == bean.status", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 12: `==` on an untyped value: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					refused("bean.status < bean.status", data, GateRules.OPERAND_TYPE,
							"At line 1, column 13: an enumeration has no order in an expression: compare it with `==` or `!=`."),
					refused("bean.status == bean.name", data, GateRules.OPERAND_TYPE,
							"At line 1, column 13: `==` compares enumeration Status with text that cannot be checked: compare it with a constant."),
					refused("bean.name == bean.status", data, GateRules.OPERAND_TYPE,
							"At line 1, column 11: `==` compares enumeration Status with text that cannot be checked: compare it with a constant."),
					refused("level == 'INFO'", task, GateRules.OPERAND_TYPE,
							"At line 1, column 7: `==` cannot compare Level with text."),
					accepted("mode == 'MONDAY'", task, null),
					accepted("'MONDAY' == mode", task, null),
					refused("mode == 'MONDY'", task, GateRules.ENUM_STRING,
							"At line 1, column 9: 'MONDY' is no constant of DayOfWeek, and EL compares an enumeration with its constants' names; did you mean `MONDAY`? Write `mode == 'MONDAY'`."),
					refused("bean.paid < true", data, GateRules.OPERAND_TYPE,
							"At line 1, column 11: a boolean has no order in an expression: compare it with `==` or `!=`."),
					refused("bean.contact == bean.contact", data, GateRules.BEAN_OPERATOR,
							"At line 1, column 14: `==` on a test.Contact: a bean is not a value: compare its `bizId`, or test it with `empty`. Write `bean.contact.bizId == bean.contact.bizId`."),
					refused("bean.contact == bean.name", data, GateRules.BEAN_OPERATOR,
							"At line 1, column 14: `==` on a test.Contact: a bean is not a value: compare its `bizId`, or test it with `empty`. Write `bean.contact.bizId == bean.name`."),
					refused("bean.shape == bean.shape", data, GateRules.GEOMETRY_OPERATOR,
							"At line 1, column 12: `==` on geometry: use the geometry methods, such as `equalsTopo`, `intersects` and `distance`. Write `bean.shape.equalsTopo(bean.shape)`."),
					refused("bean.shape < bean.shape", data, GateRules.GEOMETRY_OPERATOR,
							"At line 1, column 12: `<` on geometry: use the geometry methods, such as `equalsTopo`, `intersects` and `distance`."),
					refused("bean.at < bean.due", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 9: `<` on dateTime: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type."),
					refused("bean.at == bean.due", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 9: `==` on dateTime: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type."));
	}

	/** Arithmetic on each kind of operand, with the fix where one is sure. */
	@Test
	void arithmetic() {
		assertAll(refused("-stash['x']", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 1: `-` on an untyped value: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					refused("-bean.name", data, GateRules.TEXT_ARITHMETIC,
							"At line 1, column 1: `-` on text: text has no arithmetic: `+=` joins text, and the text methods change it."),
					refused("-bean.paid", data, GateRules.BOOLEAN_ARITHMETIC,
							"At line 1, column 1: `-` on bool: a boolean has no arithmetic: use `and`, `or` and `not`."),
					problems("bean.amount + 1.5", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 13: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.add(newDecimal2FromString('1.5'))`.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 15: a decimal literal is a binary fraction in EL. Write `bean.amount.add(newDecimal2FromString('1.5'))`."),
					problems("1.5 + bean.amount", data,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5').add(bean.amount)`.",
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 5: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal2FromString('1.5').add(bean.amount)`."),
					refused("bean.amount + bean.rate", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `+` with a `decimal5` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal5FromDecimal(bean.amount).add(bean.rate)`."),
					refused("bean.quantity + bean.amount", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 15: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal2(bean.quantity).add(bean.amount)`."),
					refused("bean.shape.getArea() + 1", data, GateRules.MEASURE_OPERATOR,
							"At line 1, column 22: `+` on double: a geometry's measure is a binary double, allowed only in comparisons: convert it with `newDecimal2(...)`. Write `newDecimal2(bean.shape.getArea()).add(newDecimal2(1))`."),
					refused("bean.due + bean.due", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 10: `+` on date: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type."),
					refused("bean.due - 1", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 10: `-` on date: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type. Write `bean.due.toLocalDate().minusDays(1)`."),
					refused("bean.due + 'x'", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 10: `+` on date: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type."),
					refused("bean.stamp - bean.at", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 12: `-` on timestamp: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type."),
					refused("bean.contact + 1", data, GateRules.BEAN_OPERATOR,
							"At line 1, column 14: `+` on a test.Contact: a bean is not a value: compare its `bizId`, or test it with `empty`."),
					refused("bean.lines + 1", data, GateRules.COLLECTION_OPERATOR,
							"At line 1, column 12: `+` on a list of test.Line: a list is not a value: use `size`, `sum`, `min`, `max`, `count` or `[n]`."),
					refused("bean.photo + 1", data, GateRules.CONTENT_OPERATOR,
							"At line 1, column 12: `+` on image: content is an id: test it with `empty`."),
					refused("bean.lines[0].amount + 1", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 22: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.lines[0].amount.add(newDecimal2(1))`."),
					refused("bean.contact.name.length() / 2", data, GateRules.WHOLE_DIVISION,
							"At line 1, column 28: `/` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder. Write `newDecimal2(bean.contact.name.length()).divide(newDecimal2(2))`."),
					refused("bean.total / bean.quantity", data, GateRules.WHOLE_DIVISION,
							"At line 1, column 12: `/` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder. Write `newDecimal2(bean.total).divide(newDecimal2(bean.quantity))`."),
					accepted("bean.quantity mod 2", data, null));
	}

	/**
	 * Conditionals and condition targets: decimal literals meet the other branch, and a condition must be a boolean.
	 */
	@Test
	void conditionals() {
		assertAll(refused("bean.paid ? 1.5 : bean.amount", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 13: a decimal literal is a binary fraction in EL. Write `bean.paid ? newDecimal2FromString('1.5') : bean.amount`."),
					refused("bean.paid ? bean.amount : 1.5", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 27: a decimal literal is a binary fraction in EL. Write `bean.paid ? bean.amount : newDecimal2FromString('1.5')`."),
					accepted("bean.paid ? stash['x'] : 1", data, null),
					refused("bean.name", condition, GateRules.RESULT_TYPE,
							"At line 1, column 6: the expression gives text, where boolean is needed."),
					refused("bean.amount", condition, GateRules.RESULT_TYPE,
							"At line 1, column 6: the expression gives decimal2, where boolean is needed."),
					refused("stash['x']", condition, GateRules.RESULT_TYPE,
							"At line 1, column 6: the expression gives an untyped value, where boolean is needed."),
					refused("empty bean.name ? bean.paid : bean.name", condition, GateRules.BRANCH_TYPES,
							"At line 1, column 17: the branches of `?` give bool and text: make them one type."),
					accepted("empty bean.lines", data, null),
					refused("not bean.name", data, GateRules.CONDITION_TYPE,
							"At line 1, column 10: `not` needs a boolean, not text."));
	}

	/**
	 * Names after a list, an untyped value, a bean without a parent, an enumeration, a {@code Decimal} class and the
	 * user.
	 */
	@Test
	void names() {
		assertAll(refused("bean.lines[bean.name]", data, GateRules.INDEX_TYPE,
							"At line 1, column 11: an index must be a whole number."),
					refused("bean.lines['x']", data, GateRules.COLLECTION_OPERATOR,
							"At line 1, column 11: a list has no `x`: read one element, as in `list[0].x`, or use `sum`, `min`, `max` or `count`."),
					accepted("stash.x", data, null),
					accepted("user.attributes.x", data, null),
					refused("bean.contact.parent", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 14: test.Contact has no attribute `parent`."),
					refused("Status.opne", data, GateRules.ENUM_CONSTANT,
							"At line 1, column 8: the enumeration Status has no constant `opne`; did you mean `open`? Write `Status.open`."),
					refused("Decimal2.ZER", data, GateRules.STATIC_ACCESS,
							"At line 1, column 10: the class Decimal2 has no constant `ZER`; did you mean `ZERO`? Write `Decimal2.ZERO`."),
					refused("Status", data, GateRules.STATIC_ACCESS,
							"At line 1, column 1: `Status` names the enumeration Status, not a value: name one of its constants, such as `Status.closed`."),
					refused("user.nmae", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: the user has no `nmae` an expression may read; did you mean `name`? Write `user.name`."),
					refused("user.attribute", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: the user has no `attribute` an expression may read; did you mean `attributes`? Write `user.attributes`."),
					accepted("bean.lines[0]", data, null));
	}

	/**
	 * Method arguments: untyped values, text, decimal literals (meeting the receiver's scale), null and the wrong
	 * temporal type.
	 */
	@Test
	void methodArguments() {
		assertAll(refused("bean.amount.scal()", data, GateRules.UNKNOWN_METHOD,
							"At line 1, column 13: `scal` is not on the list of methods of decimal2; did you mean `scale`?"),
					refused("bean.amount.add(stash['x'])", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 22: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`. Write `bean.amount.add(newDecimal2FromString(stash['x']))`."),
					refused("bean.amount.add('1.5')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 17: `add` takes a decimal, not text. Write `bean.amount.add(newDecimal2FromString('1.5'))`."),
					refused("bean.amount.add(bean.name)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 22: `add` takes a decimal, not text. Write `bean.amount.add(newDecimal2FromString(bean.name))`."),
					refused("bean.amount.add(1.5)", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `bean.amount.add(newDecimal2FromString('1.5'))`."),
					problems("bean.amount.add(1.123)", data,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `bean.amount.add(newDecimal2FromDecimal(newDecimal5FromString('1.123')))`.",
								GateRules.NARROWING_SCALE,
								"At line 1, column 17: `add` on a decimal2 rounds its decimal5 argument to 2 places silently: narrow it explicitly. Write `bean.amount.add(newDecimal2FromDecimal(newDecimal5FromString('1.123')))`."),
					problems("bean.name.substring(1.5)", data,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 21: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')` there.",
								GateRules.LOSSY_ARGUMENT,
								"At line 1, column 21: `substring` takes a whole number, and EL drops a decimal's places silently."),
					refused("bean.name.substring(stash['x'])", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 26: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					refused("bean.amount.add(null)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 17: `add` throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`."),
					refused("bean.due.toLocalDate().isBefore(bean.due)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 38: `isBefore` takes LocalDate, not date."));
	}

	/** The {@code java.time} values a task names: their methods and their enumeration results. */
	@Test
	void javaTime() {
		assertAll(accepted("day.plusDays(1)", task, null),
					accepted("day.getDayOfWeek() == 'MONDAY'", task, null),
					accepted("moment.getHour()", task, null),
					accepted("clock.getHour() + 1", task, null),
					accepted("clock.plusHours(1)", task, null));
	}

	/** A fix keeps the text's quoting and escapes as written. */
	@Test
	void quotes() {
		assertAll(refused("'a\\'b' + 1", data, GateRules.TEXT_ARITHMETIC,
							"At line 1, column 8: `+` on text: text has no arithmetic: `+=` joins text, and the text methods change it. Write `'a\\'b' += 1`."),
					refused("\"a\\\"b\" + 1", data, GateRules.TEXT_ARITHMETIC,
							"At line 1, column 8: `+` on text: text has no arithmetic: `+=` joins text, and the text methods change it. Write `\"a\\\"b\" += 1`."),
					refused("bean.name + 'it\\'s'", data, GateRules.TEXT_ARITHMETIC,
							"At line 1, column 11: `+` on text: text has no arithmetic: `+=` joins text, and the text methods change it. Write `bean.name += 'it\\'s'`."));
	}

	/**
	 * In the metadata mode the whole corrected expression comes from a second pass that goes on with each fix's type,
	 * so it is complete: it is accepted when checked again.
	 */
	@Test
	void metadataFixes() {
		assertAll(problems("0.1 + 0.2 + bean.amount", metadata,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('0.1').add(newDecimal2FromString('0.2')).add(bean.amount)`.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 7: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('0.1').add(newDecimal2FromString('0.2')).add(bean.amount)`.",
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 11: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal2FromString('0.1').add(newDecimal2FromString('0.2')).add(bean.amount)`."),
					problems("bean.amount > 0.5", metadata,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 13: `>` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.greaterThan(newDecimal2FromString('0.5'))`.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 15: a decimal literal is a binary fraction in EL. Write `bean.amount.greaterThan(newDecimal2FromString('0.5'))`."),
					refused("bean.amount.add(0.5)", metadata, GateRules.DECIMAL_LITERAL,
							"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `bean.amount.add(newDecimal2FromString('0.5'))`."),
					refused("bean.amount * 2 > 1", metadata, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `*` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.multiply(newDecimal2(2)).greaterThan(1)`."));
	}

	/**
	 * Untyped and unknown values read, indexed, branched on and compared: no false refusal, and an operator fix is
	 * given only where it is sure.
	 */
	@Test
	void untypedAndUnknown() {
		assertAll(accepted("stash['x'].y", data, null),
					accepted("stash['x'][0]", data, null),
					refused("bean.zzz[0]", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: test.Order has no attribute `zzz`."),
					refused("bean.paid ? bean.zzz : 1", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 18: test.Order has no attribute `zzz`."),
					problems("bean.amount + bean.zzz", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 13: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.add(bean.zzz)` there.",
								GateRules.UNKNOWN_ATTRIBUTE,
								"At line 1, column 20: test.Order has no attribute `zzz`."),
					refused("bean.zzz < 1", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: test.Order has no attribute `zzz`."),
					refused("stash['x'] < 1", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 12: `<` on an untyped value: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					accepted("foo(1)", metadata, null));
	}

	/** Operators on kinds that have none, and a property of a {@code java.time} value. */
	@Test
	void operandKinds() {
		assertAll(refused("bean.status + 1", data, GateRules.OPERAND_TYPE,
							"At line 1, column 13: `+` on enumeration Status: the values are of types that do not go together."),
					refused("level + 1", task, GateRules.OPERAND_TYPE,
							"At line 1, column 7: `+` on Level: the values are of types that do not go together."),
					refused("bean.amount + bean.paid", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `+` with a `decimal2` side gives a wrong answer in EL."),
					refused("bean.due.toLocalDate().year", data, GateRules.VALUE_PROPERTY,
							"At line 1, column 24: LocalDate has no properties in an expression; did you mean `getYear()`? Write `bean.due.toLocalDate().getYear()`."));
	}

	/**
	 * A division by a literal 0, whole or decimal, has no answer, and is refused with no fix, whatever a decimal zero's
	 * exponent (one beyond an int too), and so is one by a decimal literal too small for a double, which EL reads as 0.
	 * {@code mod} by 0 throws on whole numbers and Skyve decimals, and gives NaN when EL takes a side as a double, as it
	 * does for a quotient or a sum with a decimal literal, however deep, or a negated double; a {@code null} branch
	 * throws, as a comparison does; where that cannot be told, as with branches that differ or text, the message says
	 * both. A division by anything else, a decimal with an exponent included, is typed as before.
	 */
	@Test
	void divisionByZero() {
		GateContext doubles = fixture.task(Map.of("price", GateType.of(Double.class)), null);
		assertAll(refused("bean.quantity mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 15: `mod` by 0 has no answer: it throws when it runs."),
					refused("bean.quantity % 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 15: `%` by 0 has no answer: it throws when it runs."),
					refused("7 / 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 3: `/` by 0 has no answer: EL gives infinity, and a decimal throws."),
					problems("bean.amount div 0.0", data,
								GateRules.OPERAND_TYPE,
								"At line 1, column 13: `div` by 0 has no answer: EL gives infinity, and a decimal throws.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('0.0')` there."),
					refused("bean.quantity mod -0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 15: `mod` by 0 has no answer: it throws when it runs."),
					problems("7 / 0e99999999999", data,
								GateRules.OPERAND_TYPE, "At line 1, column 3: `/` by 0 has no answer: EL gives infinity, and a decimal throws.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 5: a decimal literal is a binary fraction in EL, and this one has an exponent no decimal takes."),
					problems("7 / 0.00E-3", data,
								GateRules.OPERAND_TYPE, "At line 1, column 3: `/` by 0 has no answer: EL gives infinity, and a decimal throws.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 5: a decimal literal is a binary fraction in EL. Write `newDecimal5FromString('0.00000')` there."),
					problems("7 / 0.05e1", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 3: `/` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal2(7).divide(newDecimal2FromString('0.5'))`.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 5: a decimal literal is a binary fraction in EL. Write `newDecimal2(7).divide(newDecimal2FromString('0.5'))`."),
					problems("bean.quantity / 1e-400", data,
								GateRules.OPERAND_TYPE,
								"At line 1, column 15: `/` by 0 has no answer (EL reads 1e-400 as 0, as it is too small for a double): EL gives infinity, and a decimal throws.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 17: a decimal literal is a binary fraction in EL, and this one has more than 64 digits before or after the point, which no decimal takes."),
					problems("bean.quantity mod -1.0e-99999999999", data,
								GateRules.OPERAND_TYPE,
								"At line 1, column 15: `mod` by 0 has no answer (EL reads 1.0e-99999999999 as 0, as it is too small for a double): EL takes the sides as doubles and gives NaN.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 20: a decimal literal is a binary fraction in EL, and this one has an exponent no decimal takes."),
					problems("bean.quantity % 0.0", data,
								GateRules.OPERAND_TYPE, "At line 1, column 15: `%` by 0 has no answer: EL takes the sides as doubles and gives NaN.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 17: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('0.0')` there."),
					problems("bean.quantity mod 0e99999999999", data,
								GateRules.OPERAND_TYPE, "At line 1, column 15: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN.",
								GateRules.DECIMAL_LITERAL, "At line 1, column 19: a decimal literal is a binary fraction in EL, and this one has an exponent no decimal takes."),
					refused("bean.amount mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 13: `mod` by 0 has no answer: it throws when it runs."),
					problems("1.5 mod 0", data,
								GateRules.DECIMAL_LITERAL, "At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 5: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					refused("bean.shape.getArea() mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 22: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					refused("big mod 0", fixture.task(Map.of("big", GateType.of(BigDecimal.class)), null), GateRules.OPERAND_TYPE,
							"At line 1, column 5: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					problems("bean.quantity / 2 mod 0", data,
								GateRules.WHOLE_DIVISION,
								"At line 1, column 15: `/` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder. Write `newDecimal2(bean.quantity).divide(newDecimal2(2))` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 19: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					problems("bean.quantity * 1.5 mod 0", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 15: `*` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal2(bean.quantity).multiply(newDecimal2FromString('1.5'))` there.",
								GateRules.DECIMAL_LITERAL, "At line 1, column 17: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 21: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					problems("(bean.quantity + 0.5) mod 0", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 16: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal2(bean.quantity).add(newDecimal2FromString('0.5'))` there.",
								GateRules.DECIMAL_LITERAL, "At line 1, column 18: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('0.5')` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 23: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					problems("bean.amount / 2 mod 0", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 13: `/` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.divide(newDecimal2(2))` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 17: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					problems("-(bean.quantity / 2) mod 0", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 1: `-` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `newDecimal2(bean.quantity).divide(newDecimal2(2)).negate()` there.",
								GateRules.WHOLE_DIVISION,
								"At line 1, column 17: `/` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder. Write `newDecimal2(bean.quantity).divide(newDecimal2(2))` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 22: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					refused("-(bean.quantity * 2) mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 22: `mod` by 0 has no answer: it throws when it runs."),
					refused("(bean.quantity > 1 ? bean.quantity : 2) mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 41: `mod` by 0 has no answer: it throws when it runs."),
					problems("(bean.quantity > 1 ? 1.5 : 2) mod 0", data,
								GateRules.BRANCH_TYPES,
								"At line 1, column 20: the branches of `?` give decimal2 and whole number: make them one type. Write `bean.quantity > 1 ? newDecimal2FromString('1.5') : newDecimal2(2)` there.",
								GateRules.DECIMAL_LITERAL, "At line 1, column 22: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')` there.",
								GateRules.OPERAND_TYPE,
								"At line 1, column 31: `mod` by 0 has no answer: it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double."),
					problems("(bean.quantity > 1 ? bean.quantity : 1.5) mod 0", data,
								GateRules.BRANCH_TYPES,
								"At line 1, column 20: the branches of `?` give integer and decimal2: make them one type. Write `bean.quantity > 1 ? newDecimal2(bean.quantity) : newDecimal2FromString('1.5')` there.",
								GateRules.DECIMAL_LITERAL, "At line 1, column 38: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 43: `mod` by 0 has no answer: it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double."),
					problems("(bean.quantity > 1 ? bean.amount : 1.5) mod 0", data,
								GateRules.DECIMAL_LITERAL, "At line 1, column 36: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 41: `mod` by 0 has no answer: it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double."),
					problems("(bean.quantity > 1 ? null : 1.5) mod 0", data,
								GateRules.DECIMAL_LITERAL, "At line 1, column 29: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')` there.",
								GateRules.OPERAND_TYPE, "At line 1, column 34: `mod` by 0 has no answer: it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double."),
					refused("(price > 1 ? null : price) mod 0", doubles, GateRules.OPERAND_TYPE, "At line 1, column 28: `mod` by 0 has no answer: it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double."),
					refused("(bean.quantity > 1 ? null : bean.quantity) mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 44: `mod` by 0 has no answer: it throws when it runs."),
					problems("-price mod 0", doubles,
								GateRules.MEASURE_OPERATOR,
								"At line 1, column 1: `-` on double: a geometry's measure is a binary double, allowed only in comparisons: convert it with `newDecimal2(...)`.",
								GateRules.OPERAND_TYPE, "At line 1, column 8: `mod` by 0 has no answer: EL takes the sides as doubles and gives NaN."),
					refused("-bean.quantity mod 0", data, GateRules.OPERAND_TYPE, "At line 1, column 16: `mod` by 0 has no answer: it throws when it runs."),
					refused("(bean.quantity > 1) mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 21: `mod` by 0 has no answer: it throws when it runs."),
					refused("(bean.name += '1') mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 20: `mod` by 0 has no answer: it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double."),
					refused("stash['x'] mod 0", data, GateRules.OPERAND_TYPE,
							"At line 1, column 12: `mod` by 0 has no answer: it throws when it runs on whole numbers, and gives NaN when EL takes a side as a double."),
					refused("1.5e-2147483647", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL, and this one has an exponent no decimal takes."),
					accepted("bean.quantity mod 2", data, GateType.LONG),
					accepted("bean.quantity mod (1 - 1)", data, GateType.LONG));
	}

	/**
	 * A decimal literal too large or too small to write plainly has no fix, and is not spliced into an operator's fix,
	 * arithmetic or comparison; a pattern is checked whatever the value's type.
	 */
	@Test
	void literalsAndPatterns() {
		assertAll(refused("1e99999999999", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL, and this one has an exponent no decimal takes."),
					problems("1e-70 + bean.amount", data,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 1: a decimal literal is a binary fraction in EL, and this one has more than 64 digits before or after the point, which no decimal takes.",
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 7: `+` with a `decimal2` side gives a wrong answer in EL."),
					problems("bean.amount > 1e-999999999", data,
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 13: `>` with a `decimal2` side truncates in EL.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 15: a decimal literal is a binary fraction in EL, and this one has more than 64 digits before or after the point, which no decimal takes."),
					problems("-1e999999999 == bean.amount", data,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 2: a decimal literal is a binary fraction in EL, and this one has more than 64 digits before or after the point, which no decimal takes.",
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 14: `==` with a `decimal2` side compares wrongly in EL, as a whole number or by scale."),
					accepted("format(null, 'd MMM yyyy')", data, null),
					problems("format(bean.zzz, 'd.M.y.H')", data,
								GateRules.UNKNOWN_ATTRIBUTE,
								"At line 1, column 13: test.Order has no attribute `zzz`."),
					problems("format(bean.zzz, '#.#.#')", data,
								GateRules.UNKNOWN_ATTRIBUTE,
								"At line 1, column 13: test.Order has no attribute `zzz`.",
								GateRules.FUNCTION_LITERAL,
								"At line 1, column 18: '#.#.#' is not a pattern: Pattern includes reserved character: '#'."));
	}

	/**
	 * A misspelt attribute and an enumeration string fixed together; with no suggestion for the string, only the name's
	 * fix is given.
	 */
	@Test
	void enumerationFixes() {
		assertAll(problems("bean.statsu == 'Open'", data,
								GateRules.UNKNOWN_ATTRIBUTE,
								"At line 1, column 6: test.Order has no attribute `statsu`; did you mean `status`? Write `bean.status == 'open'`.",
								GateRules.ENUM_STRING,
								"At line 1, column 16: 'Open' is no constant of enumeration Status, and EL compares an enumeration with its constants' names; did you mean `open`? Write `bean.status == 'open'`."),
					problems("'Opne' == bean.statsu", data,
								GateRules.ENUM_STRING,
								"At line 1, column 1: 'Opne' is no constant of enumeration Status, and EL compares an enumeration with its constants' names.",
								GateRules.UNKNOWN_ATTRIBUTE,
								"At line 1, column 16: test.Order has no attribute `statsu`; did you mean `status`? Write `status` there."));
	}

	/**
	 * An enumeration name two related documents declare, a property of a Java value with no special handling, a listed
	 * method on an attribute that does not exist, and a control character in what a message echoes, escaped.
	 */
	@Test
	void otherPaths() {
		GateFixture ambiguous = new GateFixture();
		for (DocumentImpl document : List.of(ambiguous.contact, ambiguous.line)) {
			Enumeration kind = new Enumeration();
			kind.setName("kind");
			kind.setOwningDocument(document);
			document.putAttribute(kind);
		}
		assertAll(refused("Kind", ambiguous.data(null), GateRules.STATIC_ACCESS,
							"At line 1, column 1: Enumeration Kind is ambiguous for document test.Order as it is declared by both test.Contact and test.Line, which are equally closely related to it."),
					refused("level.name", task, GateRules.VALUE_PROPERTY,
							"At line 1, column 7: Level has no properties in an expression."),
					refused("bean.zzz.trim()", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: test.Order has no attribute `zzz`."),
					refused("bean.status == 'Op\ten'", data, GateRules.ENUM_STRING,
							"At line 1, column 16: 'Op<U+0009>en' is no constant of enumeration Status, and EL compares an enumeration with its constants' names; did you mean `open`? Write `bean.status == 'open'`."));
	}
}
