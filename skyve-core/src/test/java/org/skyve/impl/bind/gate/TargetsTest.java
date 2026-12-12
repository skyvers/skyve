package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * Conditions, conditionals and the result checked against the context's target.
 */
class TargetsTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);
	private final GateContext condition = fixture.data(GateType.BOOLEAN);

	/** A condition must be a boolean; {@code and}, {@code or}, {@code not} and {@code ?} need booleans. */
	@Test
	void conditions() {
		assertAll(accepted("bean.paid and bean.amount.greaterThan(0)", condition, GateType.BOOLEAN),
					refused("bean.amount", condition, GateRules.RESULT_TYPE,
							"At line 1, column 6: the expression gives decimal2, where boolean is needed."),
					refused("bean.name && bean.paid", condition, GateRules.CONDITION_TYPE,
							"At line 1, column 6: `&&` needs a boolean, not text."),
					refused("not bean.name", condition, GateRules.CONDITION_TYPE,
							"At line 1, column 10: `not` needs a boolean, not text."),
					refused("bean.name ? 1 : 2", data, GateRules.CONDITION_TYPE,
							"At line 1, column 6: `?` needs a boolean, not text."),
					refused("stash['x'] and true", condition, GateRules.UNTYPED_VALUE,
							"At line 1, column 6: `stash['x']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['x'])`."));
	}

	/** A conditional's branches may differ in type only when its value is displayed. */
	@Test
	void conditionals() {
		GateContext decimal2 = fixture.data(GateFixture.value(AttributeType.decimal2));
		assertAll(accepted("bean.paid ? 1 : 'x'", data, GateType.UNKNOWN),
					accepted("bean.paid ? bean.name : null", data, GateFixture.value(AttributeType.text)),
					accepted("bean.paid ? 1 : bean.quantity", data, GateType.LONG),
					refused("bean.paid ? 1 : 'x'", condition, GateRules.BRANCH_TYPES,
							"At line 1, column 11: the branches of `?` give whole number and text: make them one type."),
					refused("bean.paid ? bean.amount : bean.quantity", decimal2, GateRules.BRANCH_TYPES,
							"At line 1, column 11: the branches of `?` give decimal2 and integer: make them one type. Write `bean.paid ? bean.amount : newDecimal2(bean.quantity)`."),
					refused("bean.paid ? bean.rate : bean.amount", decimal2, GateRules.BRANCH_TYPES,
							"At line 1, column 11: the branches of `?` give decimal5 and decimal2: make them one type. Write `bean.paid ? bean.rate : newDecimal5FromDecimal(bean.amount)`."),
					refused("(bean.paid ? 1 : 'x') == 'y'", data, GateRules.BRANCH_TYPES,
							"At line 1, column 12: the branches of `?` give whole number and text: make them one type."));
	}

	/**
	 * A task's {@code set} target takes its attribute's type and the task conversions. Text into a decimal target gets
	 * a fix only when it is a decimal in plain notation the decimal keeps whole: text that is no number, or one in
	 * exponent notation, which {@code newDecimalNFromString} refuses, gets none.
	 */
	@Test
	void setTargets() {
		GateContext decimal2 = fixture.data(GateFixture.value(AttributeType.decimal2));
		GateContext text = fixture.data(GateType.STRING);
		GateContext date = fixture.data(GateFixture.value(AttributeType.date));
		GateContext status = fixture.data(new GateType.Value(AttributeType.enumeration, fixture.status));
		GateContext contact = fixture.data(new GateType.Beans(fixture.contact, false));
		GateContext content = fixture.data(GateFixture.value(AttributeType.content));
		assertAll(accepted("bean.quantity", decimal2, null),
					accepted("bean.rate", decimal2, null),
					accepted("bean.status", text, null),
					accepted("stash['x']", text, null),
					accepted("'open'", status, null),
					accepted("bean.status", status, null),
					accepted("bean.due.toLocalDate()", date, null),
					accepted("'x'", contact, null),
					accepted("bean.contact", text, null),
					refused("bean.lines[0]", contact, GateRules.RESULT_TYPE,
							"At line 1, column 11: the expression gives a test.Line, where a test.Contact is needed."),
					accepted("'id'", content, null),
					refused("bean.name", decimal2, GateRules.RESULT_TYPE,
							"At line 1, column 6: the expression gives text, where decimal2 is needed."),
					refused("'1.50'", decimal2, GateRules.RESULT_TYPE,
							"At line 1, column 1: the expression gives text, where decimal2 is needed. Write `newDecimal2FromString('1.50')`."),
					refused("'12345678901234567890'", decimal2, GateRules.RESULT_TYPE,
							"At line 1, column 1: the expression gives text, where decimal2 is needed."),
					refused("'abc'", decimal2, GateRules.RESULT_TYPE,
							"At line 1, column 1: the expression gives text, where decimal2 is needed."),
					refused("'1e2'", decimal2, GateRules.RESULT_TYPE,
							"At line 1, column 1: the expression gives text, where decimal2 is needed."),
					refused("'1e400'", decimal2, GateRules.RESULT_TYPE,
							"At line 1, column 1: the expression gives text, where decimal2 is needed."),
					refused("'1E-30'", decimal2, GateRules.RESULT_TYPE,
							"At line 1, column 1: the expression gives text, where decimal2 is needed."),
					refused("bean.at", date, GateRules.RESULT_TYPE,
							"At line 1, column 6: the expression gives dateTime, where date is needed."),
					refused("bean.shape.getArea()", decimal2, GateRules.MEASURE_OPERATOR,
							"At line 1, column 12: a geometry's measure is a binary double: convert it with `newDecimal2(...)`. Write `newDecimal2(bean.shape.getArea())`."));
	}

	/**
	 * The target table directly, for the types an expression cannot give in the fixture: among them a reference target
	 * that is no Java type, which takes nothing.
	 */
	@Test
	void targetTable() {
		GateType decimal5 = GateFixture.value(AttributeType.decimal5);
		GateType date = GateFixture.value(AttributeType.date);
		GateType dateTime = GateFixture.value(AttributeType.dateTime);
		assertAll(() -> assertTrue(GateTargets.accepts(decimal5, GateType.LONG)),
					() -> assertTrue(GateTargets.accepts(date, GateType.of(LocalDate.class))),
					() -> assertTrue(GateTargets.accepts(dateTime, GateType.of(LocalDateTime.class))),
					() -> assertTrue(GateTargets.accepts(GateType.STRING, GateType.UNKNOWN)),
					() -> assertTrue(GateTargets.accepts(GateFixture.value(AttributeType.content), GateType.of(Map.class))),
					() -> assertFalse(GateTargets.accepts(GateFixture.value(AttributeType.time), GateType.of(LocalDate.class))),
					() -> assertFalse(GateTargets.accepts(GateType.BOOLEAN, GateType.STRING)),
					() -> assertFalse(GateTargets.accepts(new GateType.Beans(fixture.contact, false), new GateType.Beans(fixture.order, false))),
					() -> assertTrue(GateTargets.accepts(GateType.of(Map.class), GateType.of(java.util.HashMap.class))),
					() -> assertFalse(GateTargets.accepts(GateFixture.value(AttributeType.association), GateType.of(Map.class))));
	}
}
