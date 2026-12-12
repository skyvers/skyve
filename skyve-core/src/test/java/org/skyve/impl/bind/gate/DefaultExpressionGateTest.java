package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * The gate end to end: the parser, then the typer, and a fix offered only when the corrected text is accepted again.
 */
class DefaultExpressionGateTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);
	private final GateContext metadata = fixture.metadata(null);
	private final ExpressionGate gate = ExpressionGate.get();

	/** Text that parses is typed; a syntax error is refused, but accepted as unknown in the metadata mode. */
	@Test
	void parseThenType() {
		GateResult accepted = gate.check("bean.amount.add(bean.amount)", data);
		GateResult syntax = gate.check("bean.amount +", data);
		GateResult metadataSyntax = gate.check("bean.amount +", metadata);
		assertAll(() -> assertTrue(accepted.accepted()),
					() -> assertEquals(GateFixture.value(AttributeType.decimal2), accepted.type()),
					() -> assertEquals(List.of(GateRules.SYNTAX), rules(syntax)),
					() -> assertTrue(metadataSyntax.accepted()),
					() -> assertEquals(GateType.UNKNOWN, metadataSyntax.type()));
	}

	/** A whole corrected expression that the gate accepts is offered, with each problem's replacement. */
	@Test
	void fixOffered() {
		GateResult result = gate.check("bean.amount + 1", data);
		GateProblem problem = result.problems().get(0);
		assertAll(() -> assertEquals("bean.amount.add(newDecimal2(1))", problem.replacement()),
					() -> assertEquals("At line 1, column 13: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.amount.add(newDecimal2(1))`.",
										problem.message()));
	}

	/**
	 * A whole corrected expression that the gate would refuse is not offered: here 125 decimal literals added, which
	 * parse (125 levels high), but whose fix is longer (4,244 characters) than the parser allows. The problems are given
	 * with no replacement and no fix in their messages.
	 */
	@Test
	void wholeFixWithheld() {
		StringBuilder text = new StringBuilder("0.5");
		for (int i = 1; i < 125; i++) {
			text.append(" + 0.5");
		}
		GateResult result = gate.check(text.toString(), data);
		List<GateProblem> problems = result.problems();
		assertAll(() -> assertEquals(GateRules.DECIMAL_LITERAL, problems.get(0).rule()),
					() -> assertTrue(problems.stream().allMatch(p -> p.replacement() == null)),
					() -> assertTrue(problems.stream().noneMatch(p -> p.message().contains("Write")), problems.get(0).message()));
	}

	/**
	 * When not every problem has a fix, a replacement that would not parse in the text (here, one that makes it longer
	 * than the parser allows) is not offered either.
	 */
	@Test
	void partialFixWithheld() {
		String text = "bean.zzz == 0.5" + " ".repeat(4096 - 15 - 4);
		GateResult result = gate.check(text, data);
		List<GateProblem> problems = result.problems();
		assertAll(() -> assertEquals(List.of(GateRules.UNKNOWN_ATTRIBUTE, GateRules.DECIMAL_LITERAL), rules(result)),
					() -> assertNull(problems.get(1).replacement()),
					() -> assertFalse(problems.get(1).message().contains("Write"), problems.get(1).message()));
	}

	/** The same text short enough keeps the literal's own replacement, as the problem's fix there. */
	@Test
	void partialFixOffered() {
		GateResult result = gate.check("bean.zzz == 0.5", data);
		GateProblem literal = result.problems().get(1);
		assertAll(() -> assertEquals("newDecimal2FromString('0.5')", literal.replacement()),
					() -> assertTrue(literal.message().endsWith("Write `newDecimal2FromString('0.5')` there."), literal.message()));
	}

	/** Completion and the function names come from the typer and the function table. */
	@Test
	void membersAndFunctions() {
		assertAll(() -> assertTrue(gate.members(new GateType.Beans(fixture.order, false), data).contains("amount")),
					() -> assertTrue(gate.functions().contains("count")));
	}

	/**
	 * Lists a result's rules in order.
	 *
	 * @param result the result
	 * @return the rules
	 */
	private static List<String> rules(GateResult result) {
		return result.problems().stream().map(GateProblem::rule).toList();
	}
}
