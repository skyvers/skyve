package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.problems;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * The metadata mode: only the wrong-answer rules ({@link GateRules#WRONG_ANSWER}) and the
 * always-fails rule ({@link GateRules#ALWAYS_FAILS}) are reported, as warnings; typing goes on with the type EL gives; anything full EL allows but the gate's lists do not types as
 * unknown, never a false warning.
 */
class MetadataModeTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext metadata = fixture.metadata(null);

	/** The wrong-answer rules are the five that give a wrong answer silently, and the lossy argument. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void wrongAnswerRules() {
		assertEquals(GateRules.WRONG_ANSWER,
						Set.of(GateRules.DECIMAL_OPERATOR, GateRules.DECIMAL_LITERAL, GateRules.WHOLE_DIVISION, GateRules.ENUM_STRING,
								GateRules.NARROWING_SCALE, GateRules.LOSSY_ARGUMENT));
	}

	/**
	 * The always-fails rule, a {@code Decimal} constructor beside a function, warns too, whatever the constructor's
	 * argument; a constructor with no function beside it runs, and is not reported.
	 */
	@Test
	void alwaysFails() {
		assertAll(() -> assertEquals(GateRules.ALWAYS_FAILS, Set.of(GateRules.CONSTRUCTOR_WITH_FUNCTION)),
					() -> assertEquals(GateRules.METADATA_WARNINGS,
										Stream.concat(GateRules.WRONG_ANSWER.stream(), GateRules.ALWAYS_FAILS.stream()).collect(Collectors.toSet())),
					refused("Decimal2('1').add(newDecimal2(1))", metadata, GateRules.CONSTRUCTOR_WITH_FUNCTION,
							"At line 1, column 1: `Decimal2(...)` throws when it runs in an expression that also calls a function, as EL looks it up among the functions. Write `newDecimal2FromString('1').add(newDecimal2(1))`."),
					refused("Decimal2(bean.name).add(newDecimal2(1))", metadata, GateRules.CONSTRUCTOR_WITH_FUNCTION,
							"At line 1, column 1: `Decimal2(...)` throws when it runs in an expression that also calls a function, as EL looks it up among the functions. Write `newDecimal2FromString(bean.name).add(newDecimal2(1))`."),
					refused("size(bean.lines) > 0 ? Decimal2(1) : null", metadata, GateRules.CONSTRUCTOR_WITH_FUNCTION,
							"At line 1, column 24: `Decimal2(...)` throws when it runs in an expression that also calls a function, as EL looks it up among the functions. Write `size(bean.lines) > 0 ? newDecimal2FromString('1') : null`."),
					refused("Decimal2('0.125').add(newDecimal2(1))", metadata, GateRules.CONSTRUCTOR_WITH_FUNCTION,
							"At line 1, column 1: `Decimal2(...)` throws when it runs in an expression that also calls a function, as EL looks it up among the functions, and '0.125' has 3 places, more than `Decimal2` keeps, so it is written as a decimal5, which keeps them. Write `newDecimal5FromString('0.125').add(newDecimal2(1))`."),
					accepted("Decimal2('1').add(Decimal2(bean.name))", metadata, GateFixture.value(AttributeType.decimal2)));
	}

	/** Each wrong-answer rule warns, with the fix and the type EL gives. */
	@Test
	void warnings() {
		assertAll(refused("bean.amount + 1", metadata, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.add(newDecimal2(1))`."),
					refused("bean.amount == bean.amount", metadata, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `==` with a `decimal2` side compares wrongly in EL, as a whole number or by scale, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.compareTo(bean.amount) == 0`."),
					refused("7 / 2", metadata, GateRules.WHOLE_DIVISION,
							"At line 1, column 3: `/` of two whole numbers gives a binary double in EL: divide decimals, or use `mod` for the remainder. Write `newDecimal2(7).divide(newDecimal2(2))`."),
					refused("bean.status == 'Open'", metadata, GateRules.ENUM_STRING,
							"At line 1, column 16: 'Open' is no constant of enumeration Status, and EL compares an enumeration with its constants' names; did you mean `open`? Write `bean.status == 'open'`."),
					refused("bean.amount.add(bean.rate)", metadata, GateRules.NARROWING_SCALE,
							"At line 1, column 22: `add` on a decimal2 rounds its decimal5 argument to 2 places silently: narrow it explicitly. Write `bean.amount.add(newDecimal2FromDecimal(bean.rate))`."),
					refused("bean.name.substring(2147483648)", metadata, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 21: `substring` takes an int, and EL wraps a literal beyond its range silently: write one within it."),
					refused("bean.lines[-2147483649]", metadata, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 12: an index is an int, and EL wraps a literal beyond its range silently: write one within it."),
					refused("bean.whole(bean.amount)", metadata, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 17: `whole` takes whole number, not decimal2: EL would convert the decimal through a binary double or by dropping its places."),
					problems("0.1 + 0.2", metadata,
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('0.1').add(newDecimal2FromString('0.2'))`.",
								GateRules.DECIMAL_LITERAL,
								"At line 1, column 7: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('0.1').add(newDecimal2FromString('0.2'))`."));
	}

	/** Typing goes on with EL's type: a decimal operator gives a {@code Long}, a whole division a {@code Double}. */
	@Test
	void elTypes() {
		assertAll(() -> assertEquals(GateType.LONG, Typing.check("bean.amount + 1", metadata).type()),
					() -> assertEquals(GateType.of(Double.class), Typing.check("7 / 2", metadata).type()),
					() -> assertEquals(GateType.BOOLEAN, Typing.check("bean.amount > 0", metadata).type()));
	}

	/** The rules that are not wrong-answer rules are not reported; full EL's other forms type as unknown. */
	@Test
	void noFalseWarnings() {
		assertAll(accepted("bean.name + 1", metadata, GateType.UNKNOWN),
					accepted("bean.quantity mod 0", metadata, GateType.LONG),
					accepted("bean.amount.foo()", metadata, GateType.UNKNOWN),
					accepted("(bean.quantity + 1).intValue()", metadata, GateType.UNKNOWN),
					accepted("bean.amount.add(1)", metadata, GateFixture.value(AttributeType.decimal2)),
					accepted("foo.bar", metadata, GateType.UNKNOWN),
					accepted("bean.nmae + 1", metadata, GateType.UNKNOWN),
					accepted("bean.shape.getArea() + 1", metadata, null),
					accepted("bean.due + 1", metadata, null),
					accepted("newDateOnlyFromMillis(1)", metadata, GateFixture.value(AttributeType.date)),
					accepted("Decimal2(1)", metadata, GateFixture.value(AttributeType.decimal2)),
					accepted("empty bean.amount", metadata, GateType.BOOLEAN),
					accepted("bean.amount == null", metadata, GateType.BOOLEAN),
					accepted("'total ' += bean.amount", metadata, GateType.STRING),
					accepted("bean.paid ? bean.amount : bean.rate", metadata, null));
	}

	/** A condition target only checks wrong answers too. */
	@Test
	void conditionTarget() {
		GateContext condition = fixture.metadata(GateType.BOOLEAN);
		assertAll(accepted("bean.name", condition, null),
					refused("bean.amount > 0", condition, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 13: `>` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.greaterThan(0)`."));
	}

	/**
	 * A {@code count} condition over beans runs through the gate, so in the metadata mode every rule is reported for it;
	 * with an unknown list it stays the metadata mode, and a list function's attribute keeps to the
	 * wrong-answer rules.
	 */
	@Test
	void countConditions() {
		assertAll(refused("count(bean.lines, 'bean.amount > 0')", metadata, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 19: in the count argument, at its column 13: `>` with a `decimal2` side truncates in EL, and the method throws for a null argument: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `count(bean.lines, 'bean.amount.greaterThan(0)')`."),
					refused("count(bean.lines, 'bean.qty > 5')", metadata, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 19: in the count argument, at its column 6: test.Line has no attribute `qty`."),
					refused("count(bean.lines, 'bean.quantity >')", metadata, GateRules.SYNTAX,
							"At line 1, column 19: in the count argument, at its column 16: the expression ends where a value was expected."),
					accepted("count(bean.zzz, 'bean.qty > 5')", metadata, null),
					accepted("sum(bean.lines, 'qty')", metadata, null));
	}
}
