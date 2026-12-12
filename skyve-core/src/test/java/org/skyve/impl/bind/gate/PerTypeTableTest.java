package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.time.LocalDate;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * One test per row of the EL gate plan's per-type table: what each Skyve type refuses, with its message, and what it
 * is steered to, accepted. Data mode on {@link GateFixture}'s {@code test.Order}.
 */
class PerTypeTableTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);

	/** Text, memo, markup, colour, id: arithmetic refused; {@code +=} joins; the text methods. */
	@Test
	void text() {
		assertAll(refused("bean.name + 1", data, GateRules.TEXT_ARITHMETIC,
							"At line 1, column 11: `+` on text: text has no arithmetic: `+=` joins text, and the text methods change it. Write `bean.name += 1`."),
					refused("bean.notes * 2", data, GateRules.TEXT_ARITHMETIC,
							"At line 1, column 12: `*` on memo: text has no arithmetic: `+=` joins text, and the text methods change it."),
					refused("bean.colour - bean.bizId", data, GateRules.TEXT_ARITHMETIC,
							"At line 1, column 13: `-` on colour: text has no arithmetic: `+=` joins text, and the text methods change it."),
					accepted("bean.name += ' ' += bean.notes", data, GateType.STRING),
					refused("'a' += null", data, GateRules.OPERAND_TYPE,
							"At line 1, column 8: `+=` throws for a null operand in EL: leave the null out."),
					refused("null += bean.name", data, GateRules.OPERAND_TYPE,
							"At line 1, column 1: `+=` throws for a null operand in EL: leave the null out."),
					accepted("'a' += null", fixture.metadata(null), GateType.STRING),
					accepted("bean.name.toUpperCase()", data, GateType.STRING),
					accepted("bean.name == 'x'", data, GateType.BOOLEAN),
					accepted("bean.name < bean.notes", data, GateType.BOOLEAN));
	}

	/** Integer, longInteger: {@code /} and {@code div} of two whole numbers refused; {@code mod} is exact. */
	@Test
	void wholeNumbers() {
		assertAll(refused("bean.quantity / 3", data, GateRules.WHOLE_DIVISION,
							"At line 1, column 15: `/` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder. Write `newDecimal2(bean.quantity).divide(newDecimal2(3))`."),
					refused("bean.total div bean.quantity", data, GateRules.WHOLE_DIVISION,
							"At line 1, column 12: `div` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder. Write `newDecimal2(bean.total).divide(newDecimal2(bean.quantity))`."),
					accepted("bean.quantity mod 2", data, GateType.LONG),
					accepted("bean.quantity + bean.total * 2", data, GateType.LONG),
					accepted("bean.quantity > 2", data, GateType.BOOLEAN),
					accepted("bean.quantity == bean.total", data, GateType.BOOLEAN));
	}

	/** Decimal2, decimal5, decimal10: every operator with a decimal side, decimal literals and narrowing refused. */
	@Test
	void decimals() {
		assertAll(refused("bean.amount + bean.amount", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.add(bean.amount)`."),
					refused("bean.amount * 3", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `*` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.multiply(newDecimal2(3))`."),
					refused("bean.rate - bean.amount", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 11: `-` with a `decimal5` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.rate.subtract(bean.amount)`."),
					refused("bean.amount / 2", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `/` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.divide(newDecimal2(2))`."),
					refused("bean.amount mod 2", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `mod` with a `decimal2` side gives a wrong answer in EL, and a decimal has no remainder method."),
					refused("-bean.factor", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 1: `-` with a `decimal10` side gives a wrong answer in EL, and the method gives null for a null decimal, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.factor.negate()`."),
					refused("bean.amount > 0", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `>` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.greaterThan(0)`."),
					refused("0 lt bean.amount", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 3: `lt` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.greaterThan(0)`."),
					refused("bean.amount == 1", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `==` with a `decimal2` side compares wrongly in EL, as a whole number or by scale, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.compareTo(1) == 0`."),
					refused("bean.amount != bean.rate", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `!=` with a `decimal2` side compares wrongly in EL, as a whole number or by scale, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.compareTo(bean.rate) != 0`."),
					refused("bean.amount.add(bean.rate)", data, GateRules.NARROWING_SCALE,
							"At line 1, column 22: `add` on a decimal2 rounds its decimal5 argument to 2 places silently: narrow it explicitly. Write `bean.amount.add(newDecimal2FromDecimal(bean.rate))`."),
					refused("1.5", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')`."),
					accepted("bean.amount.add(bean.amount).multiply(Decimal2('1.10'))", data, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.rate.add(bean.amount)", data, GateFixture.value(AttributeType.decimal5)),
					accepted("bean.amount.greaterThan(0)", data, GateType.BOOLEAN),
					accepted("bean.amount.compareTo(bean.amount) == 0", data, GateType.BOOLEAN),
					accepted("bean.amount.add(newDecimal2FromDecimal(bean.rate))", data, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.amount.multiply(newDecimal2(bean.quantity))", data, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.amount.negate().abs().min(bean.amount).max(Decimal2.ZERO)", data, GateFixture.value(AttributeType.decimal2)),
					accepted("empty bean.amount ? Decimal2.ZERO : bean.amount", data, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.amount == null", data, GateType.BOOLEAN));
	}

	/** Bool: arithmetic refused; {@code and}, {@code or}, {@code not}. */
	@Test
	void booleans() {
		assertAll(refused("bean.paid + 1", data, GateRules.BOOLEAN_ARITHMETIC,
							"At line 1, column 11: `+` on bool: a boolean has no arithmetic: use `and`, `or` and `not`."),
					refused("bean.paid > false", data, GateRules.OPERAND_TYPE,
							"At line 1, column 11: a boolean has no order in an expression: compare it with `==` or `!=`."),
					accepted("bean.paid and not bean.overdue or true", data, GateType.BOOLEAN),
					accepted("bean.paid == false", data, GateType.BOOLEAN));
	}

	/** Enum: a string that is not a constant name refused, with "did you mean"; enum methods refused. */
	@Test
	void enumerations() {
		assertAll(refused("bean.status == 'Open'", data, GateRules.ENUM_STRING,
							"At line 1, column 16: 'Open' is no constant of enumeration Status, and EL compares an enumeration with its constants' names; did you mean `open`? Write `bean.status == 'open'`."),
					refused("bean.status.name()", data, GateRules.ENUM_METHOD,
							"At line 1, column 13: an enumeration has no methods in an expression: compare it with a constant."),
					refused("bean.status < Status.open", data, GateRules.OPERAND_TYPE,
							"At line 1, column 13: an enumeration has no order in an expression: compare it with `==` or `!=`."),
					accepted("bean.status == 'open'", data, GateType.BOOLEAN),
					accepted("bean.status != Status.closed", data, GateType.BOOLEAN));
	}

	/** Date, time, dateTime, timestamp: arithmetic, {@code ==} across two temporal types and mutators refused. */
	@Test
	void temporals() {
		assertAll(refused("bean.due + 1", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 10: `+` on date: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type. Write `bean.due.toLocalDate().plusDays(1)`."),
					refused("bean.due - bean.due", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 10: `-` on date: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type. Write `daysBetween(bean.due, bean.due)`."),
					refused("bean.due == bean.at", data, GateRules.TEMPORAL_OPERATOR,
							"At line 1, column 10: `==` on date: use the temporal methods, `daysBetween` and the other time functions, and compare values of one type."),
					refused("bean.due.setTime(1)", data, GateRules.MUTATOR,
							"At line 1, column 10: `setTime` changes the value, and an expression changes nothing."),
					refused("bean.stamp.setHours(1)", data, GateRules.MUTATOR,
							"At line 1, column 12: `setHours` changes the value, and an expression changes nothing."),
					accepted("bean.due < today()", data, GateType.BOOLEAN),
					accepted("bean.at.before(now())", data, GateType.BOOLEAN),
					accepted("bean.due.toLocalDate().plusDays(1)", data, GateType.of(LocalDate.class)),
					accepted("daysBetween(bean.due, today())", data, GateType.LONG),
					accepted("format(bean.startTime, 'HH:mm')", data, GateType.STRING));
	}

	/** Association, inverseOne: {@code ==} between beans and method calls refused. */
	@Test
	void beans() {
		assertAll(refused("bean.contact == bean.contact", data, GateRules.BEAN_OPERATOR,
							"At line 1, column 14: `==` on a test.Contact: a bean is not a value: compare its `bizId`, or test it with `empty`. Write `bean.contact.bizId == bean.contact.bizId`."),
					refused("bean.contact.getName()", data, GateRules.BEAN_METHOD,
							"At line 1, column 14: an expression calls no method on a test.Contact: read its attributes."),
					accepted("bean.contact.name", data, GateFixture.value(AttributeType.text)),
					accepted("empty bean.contact", data, GateType.BOOLEAN),
					accepted("bean.contact.bizId == 'x'", data, GateType.BOOLEAN));
	}

	/** Collection, inverseMany: arithmetic and an index that is not a whole number refused. */
	@Test
	void collections() {
		assertAll(refused("bean.lines + 1", data, GateRules.COLLECTION_OPERATOR,
							"At line 1, column 12: `+` on a list of test.Line: a list is not a value: use `size`, `sum`, `min`, `max`, `count` or `[n]`."),
					refused("bean.lines.size", data, GateRules.COLLECTION_OPERATOR,
							"At line 1, column 12: a list has no `size`: read one element, as in `list[0].size`, or use `sum`, `min`, `max` or `count`."),
					refused("bean.lines[bean.name]", data, GateRules.INDEX_TYPE,
							"At line 1, column 11: an index must be a whole number."),
					refused("bean.name[0]", data, GateRules.INDEX_TYPE,
							"At line 1, column 10: only a list has elements."),
					accepted("bean.lines[0].amount", data, GateFixture.value(AttributeType.decimal2)),
					accepted("empty bean.lines", data, GateType.BOOLEAN),
					accepted("size(bean.lines)", data, GateType.LONG));
	}

	/** Content, image: methods and joining text refused; {@code empty}. */
	@Test
	void content() {
		assertAll(refused("bean.file.length()", data, GateRules.CONTENT_OPERATOR,
							"At line 1, column 11: content is an id with no methods: test it with `empty`."),
					refused("bean.photo += 'x'", data, GateRules.CONTENT_OPERATOR,
							"At line 1, column 12: content is an id: joining it gives no text a person can read."),
					refused("bean.file + 'x'", data, GateRules.CONTENT_OPERATOR,
							"At line 1, column 11: `+` on content: content is an id: test it with `empty`."),
					accepted("empty bean.photo", data, GateType.BOOLEAN));
	}

	/** Geometry: arithmetic, {@code ==} and mutators refused; measures only in comparisons and {@code newDecimal}. */
	@Test
	void geometry() {
		assertAll(refused("bean.shape == bean.shape", data, GateRules.GEOMETRY_OPERATOR,
							"At line 1, column 12: `==` on geometry: use the geometry methods, such as `equalsTopo`, `intersects` and `distance`. Write `bean.shape.equalsTopo(bean.shape)`."),
					refused("bean.shape != bean.shape", data, GateRules.GEOMETRY_OPERATOR,
							"At line 1, column 12: `!=` on geometry: use the geometry methods, such as `equalsTopo`, `intersects` and `distance`. Write `not bean.shape.equalsTopo(bean.shape)`."),
					refused("bean.shape + 1", data, GateRules.GEOMETRY_OPERATOR,
							"At line 1, column 12: `+` on geometry: use the geometry methods, such as `equalsTopo`, `intersects` and `distance`."),
					refused("bean.shape.setSRID(1)", data, GateRules.MUTATOR,
							"At line 1, column 12: `setSRID` changes the value, and an expression changes nothing."),
					refused("bean.shape.getArea() + 1", data, GateRules.MEASURE_OPERATOR,
							"At line 1, column 22: `+` on double: a geometry's measure is a binary double, allowed only in comparisons: convert it with `newDecimal2(...)`. Write `newDecimal2(bean.shape.getArea()).add(newDecimal2(1))`."),
					refused("bean.shape.getLength()", data, GateRules.MEASURE_OPERATOR,
							"At line 1, column 12: a geometry's measure is a binary double: convert it with `newDecimal2(...)`. Write `newDecimal2(bean.shape.getLength())`."),
					accepted("bean.shape.getArea() > 100", data, GateType.BOOLEAN),
					accepted("bean.shape.isWithinDistance(bean.shape, 5)", data, GateType.BOOLEAN),
					accepted("newDecimal2(bean.shape.distance(bean.shape))", data, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.shape.buffer(1).intersects(bean.shape)", data, GateType.BOOLEAN));
	}

	/** Untyped values (stash, the user's attributes): only compared with null, tested with {@code empty} or joined. */
	@Test
	void untyped() {
		assertAll(refused("stash['rate'] + 1", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 15: `+` on an untyped value: `stash['rate']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['rate'])`."),
					refused("user.attributes['x'] == 'y'", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 22: `==` on an untyped value: `user.attributes['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(user.attributes['x'])`."),
					refused("stash['x'].trim()", data, GateRules.UNTYPED_VALUE,
							"At line 1, column 12: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."),
					accepted("stash['x'] == null", data, GateType.BOOLEAN),
					accepted("empty stash['x']", data, GateType.BOOLEAN),
					accepted("'rate ' += stash['x']", data, GateType.STRING),
					accepted("newDecimal2FromString(stash['x'])", data, GateFixture.value(AttributeType.decimal2)));
	}

	/** Nulls: a null argument throws, so it is refused with the guard. */
	@Test
	void nulls() {
		assertAll(refused("bean.amount.add(null)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 17: `add` throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`."),
					accepted("empty bean.amount ? null : bean.amount", data, GateFixture.value(AttributeType.decimal2)));
	}
}
