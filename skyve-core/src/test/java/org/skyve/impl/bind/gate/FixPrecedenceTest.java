package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.skyve.impl.bind.gate.Typing.fixed;

import org.junit.jupiter.api.Test;

/**
 * A fix spliced into its parent keeps the parent's meaning: an operand's span leaves out its parentheses, so a fix
 * that binds more loosely than its place is put in parentheses, and every whole corrected expression is accepted when
 * it is checked again ({@link Typing#assertFixAccepted}, which every refusal test runs too).
 */
class FixPrecedenceTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);

	/** Fixes as receivers, as operands of tighter and looser operators, and inside parentheses. */
	@Test
	void fixesKeepPrecedence() {
		assertAll(fixed("bean.name + 'x' + 'y'", data, "(bean.name += 'x') += 'y'"),
					fixed("bean.name + 'x' == 'y'", data, "bean.name += 'x' == 'y'"),
					fixed("(bean.amount + 1) * 2", data, "bean.amount.add(newDecimal2(1)).multiply(newDecimal2(2))"),
					fixed("-(bean.amount + 1)", data, "bean.amount.add(newDecimal2(1)).negate()"),
					fixed("bean.amount + 1 > 0 and bean.paid", data, "bean.amount.add(newDecimal2(1)).greaterThan(0) and bean.paid"),
					fixed("not (bean.amount == bean.rate)", data, "not (bean.amount.compareTo(bean.rate) == 0)"),
					fixed("(bean.amount == bean.rate) == bean.paid", data, "(bean.amount.compareTo(bean.rate) == 0) == bean.paid"),
					fixed("bean.paid ? bean.amount + 1 : bean.amount", data, "bean.paid ? bean.amount.add(newDecimal2(1)) : bean.amount"),
					fixed("(bean.paid ? bean.amount : bean.amount) + 1", data, "(bean.paid ? bean.amount : bean.amount).add(newDecimal2(1))"),
					fixed("7 / 2 + 1", data, "newDecimal2(7).divide(newDecimal2(2)).add(newDecimal2(1))"));
	}
}
