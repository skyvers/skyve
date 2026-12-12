package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

import org.junit.jupiter.api.Test;
import org.skyve.impl.bind.gate.GateProblem;

/**
 * Tests {@link ElPart}: the body of an {@code el} or {@code rtel} part and where it starts, and a problem's span.
 */
class ElPartTest {
	@Test
	@SuppressWarnings("static-method") // JUnit calls instance methods
	void aPartsBodyIsTrimmedWithoutItsPrefixAndSuffixAndKnowsWhereItStarts() {
		assertAll(() -> assertEquals(new ElPart("bean.total > 0", 4), ElPart.of("{el:bean.total > 0}"), "el"),
					() -> assertEquals(new ElPart("bean.total > 0", 7), ElPart.of("{rtel: bean.total > 0 }"), "rtel, spaced"),
					() -> assertEquals(new ElPart("bean.total", 6), ElPart.of("{ el :bean.total|Decimal2}"), "a format suffix"),
					() -> assertEquals(new ElPart("a ? 'b:c' : d", 4), ElPart.of("{el:a ? 'b:c' : d}"), "colons in the body"),
					() -> assertEquals(new ElPart("a|b", 4), ElPart.of("{el:a|b|c}"), "the last pipe starts the suffix"),
					() -> assertEquals(new ElPart("", 4), ElPart.of("{el:}"), "an empty body"),
					() -> assertNull(ElPart.of("{bean.total}"), "a binding"),
					() -> assertNull(ElPart.of("{i18n:some.key}"), "another prefix"),
					() -> assertNull(ElPart.of("{bean.total|a:b}"), "a colon only in the suffix"),
					() -> assertNull(ElPart.of("{:x}"), "no prefix"));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit calls instance methods
	void aSpanIsClippedToTheExpression() {
		assertAll(() -> assertEquals("total", ElPart.span("bean.total", problem(5, 5))),
					() -> assertEquals("tal", ElPart.span("bean.total", problem(7, 10)), "past the end"),
					() -> assertEquals("", ElPart.span("bean", problem(9, 2)), "starting past the end"));
	}

	/**
	 * Returns a problem with a span.
	 *
	 * @param offset where the span starts
	 * @param length its length
	 * @return the problem
	 */
	private static GateProblem problem(int offset, int length) {
		return new GateProblem(offset, length, 1, offset + 1, "rule", "found", "expected", "replacement", "message");
	}
}
