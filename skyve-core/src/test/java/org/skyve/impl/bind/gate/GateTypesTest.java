package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;
import org.locationtech.jts.geom.Point;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.impl.bind.gate.GateTypes.Kind;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * The type helpers for the types an expression meets only through a context's names or a seam caller:
 * {@link GateType#of(Class)} keeps a Skyve decimal, temporal or geometry class as a Java type, which the typer's own
 * {@link GateTypes#of(Class)} turns into an attribute type.
 */
class GateTypesTest {
	/** Java classes of Skyve values have the kinds and names of the attribute types they stand for. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void javaClasses() {
		assertAll(() -> assertEquals(Kind.DECIMAL, GateTypes.kind(GateType.of(Decimal2.class))),
					() -> assertEquals(Kind.TEMPORAL, GateTypes.kind(GateType.of(TimeOnly.class))),
					() -> assertEquals(Kind.GEOMETRY, GateTypes.kind(GateType.of(Point.class))),
					() -> assertEquals("decimal5", GateTypes.describe(GateType.of(Decimal5.class))),
					() -> assertEquals("time", GateTypes.describe(GateType.of(TimeOnly.class))),
					() -> assertEquals("dateTime", GateTypes.describe(GateType.of(DateTime.class))),
					() -> assertEquals("geometry", GateTypes.describe(GateType.of(Point.class))),
					() -> assertEquals(new GateType.Value(AttributeType.geometry, null), GateTypes.of(Point.class)));
	}

	/** A reference held as a value (which the typer never makes) and an enumeration name of no enumeration. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void fallbacks() {
		assertAll(() -> assertEquals(Kind.OTHER, GateTypes.kind(new GateType.Value(AttributeType.association, null))),
					() -> assertEquals("", GateTypes.enumName(GateType.UNKNOWN)));
	}

	/** A target of another Java type takes a result its class is assignable from, and nothing else. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void javaTargets() {
		GateType number = GateType.of(Number.class);
		assertAll(() -> assertTrue(GateTargets.accepts(number, GateType.LONG)),
					() -> assertFalse(GateTargets.accepts(number, GateType.STRING)));
	}

	/** A quoted fix escapes backslashes and its own quote, never the other quote. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void quoting() {
		assertAll(() -> assertEquals("'it\\'s \\\\ \"x\"'", ExpressionTyper.quote("it's \\ \"x\"", '\'')),
					() -> assertEquals("\"it's \\\"x\\\"\"", ExpressionTyper.quote("it's \"x\"", '"')));
	}
}
