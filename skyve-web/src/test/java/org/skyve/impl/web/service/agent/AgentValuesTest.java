package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.math.BigDecimal;
import java.time.Duration;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.Month;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.Communication.ActionType;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.util.JSON;

/**
 * Tests {@link AgentValues}: each attribute type takes only its own JSON type and format, with no coercion, and
 * encodes back to the same wire form, decimals at their type's scale (decision 50).
 */
class AgentValuesTest {
	private static final String BINDING = "b";

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void unsupportedTypesAreRefusedEvenToClear() {
		AttributeType[] unsupported = { AttributeType.collection, AttributeType.inverseOne, AttributeType.inverseMany };
		for (AttributeType type : unsupported) {
			assertFalse(AgentValues.isSupported(type), type.toString());
			assertRefused(type, null, AgentRefusal.UNSUPPORTED);
		}
		assertTrue(AgentValues.isSupported(AttributeType.text));
	}

	/**
	 * Content and an image are not plain values: they take only {@code null} to clear, or the id of a file
	 * {@code attach} stored, and refuse a string, so no agent can point a field at a file it named.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void contentTakesOnlyNullOrAStoredFilesId() {
		for (AttributeType type : new AttributeType[] { AttributeType.content, AttributeType.image }) {
			assertAll(type.toString(),
						() -> assertFalse(AgentValues.isSupported(type)),
						() -> assertTrue(AgentValues.isContent(type)),
						() -> assertNull(decode(type, null)),
						() -> assertEquals("stored", decode(type, new AgentValues.ContentId("stored"))),
						() -> assertRefused(type, "someone-elses-id", AgentRefusal.UNSUPPORTED),
						() -> assertEquals("b is a " + type + " field: attach a file to it, or set it to null to clear it",
											assertThrows(AgentRefusal.class, () -> decode(type, Boolean.TRUE)).getMessage()));
		}
		assertFalse(AgentValues.isContent(AttributeType.text));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void anUnsupportedTypeIsRefusedWithPhase0sMessage() {
		AgentRefusal refusal = assertThrows(AgentRefusal.class, () -> decode(AttributeType.collection, "x"));

		assertEquals("b is a collection, which a conversation cannot set yet", refusal.getMessage());
	}

	/**
	 * A geometry is set and read as WKT, through Skyve's geometry converter, and text that is not WKT, or a JSON value
	 * that is not text, is a type mismatch.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aGeometryIsWktBothWays() {
		Object point = decode(AttributeType.geometry, "POINT (1 2)");

		assertAll(() -> assertInstanceOf(Geometry.class, point),
					() -> assertEquals("POINT (1 2)", AgentValues.encode(AttributeType.geometry, point)),
					() -> assertNull(decode(AttributeType.geometry, null)),
					() -> assertRefused(AttributeType.geometry, "POINT (1", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.geometry, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void nullClearsAnySupportedType() {
		for (AttributeType type : AttributeType.values()) {
			if (AgentValues.isSupported(type)) {
				assertNull(decode(type, null), type.toString());
				assertNull(AgentValues.encode(type, null), type.toString());
			}
		}
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void stringTypesTakeOnlyStrings() {
		AttributeType[] strings = { AttributeType.text, AttributeType.memo, AttributeType.markup, AttributeType.colour,
									AttributeType.id, AttributeType.association };
		for (AttributeType type : strings) {
			assertEquals("x", decode(type, "x"), type.toString());
			assertRefused(type, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH);
			assertRefused(type, Boolean.TRUE, AgentRefusal.TYPE_MISMATCH);
		}
		assertEquals("x", AgentValues.encode(AttributeType.text, "x"));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void integersTakeIntegersInRange() {
		assertAll(() -> assertEquals(Integer.valueOf(Integer.MAX_VALUE), decode(AttributeType.integer, Long.valueOf(Integer.MAX_VALUE))),
					() -> assertEquals(Integer.valueOf(Integer.MIN_VALUE), decode(AttributeType.integer, Long.valueOf(Integer.MIN_VALUE))),
					() -> assertRefused(AttributeType.integer, Long.valueOf(Integer.MAX_VALUE + 1L), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.integer, Long.valueOf(Integer.MIN_VALUE - 1L), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.integer, new BigDecimal("1.5"), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.integer, "1", AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals(Long.valueOf(Long.MAX_VALUE), decode(AttributeType.longInteger, Long.valueOf(Long.MAX_VALUE))),
					() -> assertRefused(AttributeType.longInteger, "1", AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals(Integer.valueOf(3), AgentValues.encode(AttributeType.integer, Integer.valueOf(3))));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void decimalsTakeNumbersAndPlainDecimalStrings() {
		assertAll(() -> assertEquals(new Decimal2("22.00"), decode(AttributeType.decimal2, new BigDecimal("22.00"))),
					() -> assertEquals(new Decimal5("5"), decode(AttributeType.decimal5, Long.valueOf(5))),
					() -> assertEquals(new Decimal10("-1.25"), decode(AttributeType.decimal10, "-1.25")),
					() -> assertEquals(new Decimal2("7"), decode(AttributeType.decimal2, "7")),
					() -> assertRefused(AttributeType.decimal2, "1,000.00", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal2, "1e3", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal5, Boolean.TRUE, AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals(new Decimal2("20.00"), AgentValues.encode(AttributeType.decimal2, new Decimal2("20.00"))));
	}

	/**
	 * A decimal encodes at its type's scale, whatever the scale or the Java type of the value it is given, and that is
	 * the text Skyve's JSON writer writes: {@code 20.00}, never {@code 20.0}, and plain notation where a
	 * {@link BigDecimal} at that scale would write an exponent.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void decimalsEncodeAtTheirTypesScaleInPlainNotation() {
		assertAll(() -> assertEncodes("20.00", AttributeType.decimal2, new Decimal2("20.00")),
					() -> assertEncodes("20.00", AttributeType.decimal2, new BigDecimal("20.0")),
					() -> assertEncodes("20.00", AttributeType.decimal2, Integer.valueOf(20)),
					() -> assertEncodes("1.50000", AttributeType.decimal5, new Decimal2("1.50")),
					() -> assertEncodes("0.0000000000", AttributeType.decimal10, new Decimal10("0")),
					() -> assertEncodes("0.0000001000", AttributeType.decimal10, new BigDecimal("0.0000001")),
					() -> assertEncodes("-123456789012345678.90", AttributeType.decimal2, new Decimal2("-123456789012345678.90")),
					() -> assertEquals("{\"v\":0E-10}", JSON.marshall(Map.of("v", BigDecimal.ZERO.setScale(10))),
										"why a BigDecimal is not what encode answers"));
	}

	/**
	 * A decimal with more places than its type keeps is never rounded to fit: it fails loudly.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aDecimalWithMorePlacesThanItsTypeFailsLoudly() {
		BigDecimal threePlaces = new BigDecimal("1.005");
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> AgentValues.encode(AttributeType.decimal2, threePlaces));
		assertEquals("A decimal2 value has more decimal places than its type keeps", e.getMessage());
	}

	/**
	 * A decimal must fit its type exactly: no more places than its scale and no more significant digits than its
	 * precision, from a number or a string alike. Nothing is rounded.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void decimalsAreNeverRounded() {
		String twentyDigits = "123456789012345678.90";
		assertAll(() -> assertRefused(AttributeType.decimal2, new BigDecimal("1.005"), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal2, "1.005", AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals(new Decimal2(twentyDigits), decode(AttributeType.decimal2, twentyDigits)),
					() -> assertRefused(AttributeType.decimal2, "1" + twentyDigits, AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals(new Decimal5("1.00001"), decode(AttributeType.decimal5, new BigDecimal("1.00001"))),
					() -> assertRefused(AttributeType.decimal5, new BigDecimal("1.000001"), AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals(new Decimal10("0.0000000001"), decode(AttributeType.decimal10, "0.0000000001")),
					() -> assertRefused(AttributeType.decimal10, "0.00000000001", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal10, new BigDecimal("1E+3"), AgentRefusal.TYPE_MISMATCH));
	}

	/**
	 * A number with a huge exponent, or a huge string of digits, is refused before it is expanded. The bound is far
	 * above the milliseconds a refusal takes, so a loaded machine does not miss it, and far below the minutes an
	 * expansion of an exponent of a hundred million takes (one of ten million takes seconds).
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void hugeDecimalsAreRefusedPromptly() {
		assertTimeoutPreemptively(Duration.ofSeconds(10),
									() -> assertAll(() -> assertRefused(AttributeType.decimal2, new BigDecimal("1e100000000"), AgentRefusal.TYPE_MISMATCH),
													() -> assertRefused(AttributeType.decimal10, new BigDecimal("1e-100000000"), AgentRefusal.TYPE_MISMATCH),
													() -> assertRefused(AttributeType.decimal5, "9".repeat(60000), AgentRefusal.TYPE_MISMATCH)));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void booleansTakeOnlyBooleans() {
		assertAll(() -> assertEquals(Boolean.TRUE, decode(AttributeType.bool, Boolean.TRUE)),
					() -> assertRefused(AttributeType.bool, "true", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.bool, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void datesAndTimesTakeStrictIsoStrings() {
		assertAll(() -> assertEquals(new DateOnly(LocalDate.of(2026, Month.DECEMBER, 13)), decode(AttributeType.date, "2026-12-13")),
					() -> assertEquals(new DateTime(LocalDateTime.of(2026, Month.DECEMBER, 13, 9, 30, 15)), decode(AttributeType.dateTime, "2026-12-13T09:30:15")),
					() -> assertEquals(new Timestamp(LocalDateTime.of(2026, Month.DECEMBER, 13, 9, 30, 15)), decode(AttributeType.timestamp, "2026-12-13T09:30:15")),
					() -> assertEquals(new TimeOnly(LocalTime.of(9, 30, 15)), decode(AttributeType.time, "09:30:15")),
					() -> assertRefused(AttributeType.date, "2026-02-30", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.date, "13/12/2026", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.date, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.dateTime, "2026-12-13", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.dateTime, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.timestamp, "2026-12-13T09:30", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.timestamp, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.time, "9:30", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.time, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aDateTooFarOffForASkyveDateIsATypeMismatch() {
		assertAll(() -> assertRefused(AttributeType.date, "+999999999-01-01", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.dateTime, "+999999999-01-01T00:00:00", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.timestamp, "-999999999-01-01T00:00:00", AgentRefusal.TYPE_MISMATCH));
	}

	/**
	 * Skyve's date-times and timestamps clear their milliseconds when made, so what is sent is the whole value, and
	 * reads back equal to it, so that an equals filter on a value read matches.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aDateTimeReadBackEqualsTheValueSent() {
		LocalDateTime moment = LocalDateTime.of(2026, Month.DECEMBER, 13, 9, 30, 15, 250_000_000);
		DateTime dateTime = new DateTime(moment);
		Timestamp timestamp = new Timestamp(moment);

		Object encodedDateTime = AgentValues.encode(AttributeType.dateTime, dateTime);
		Object encodedTimestamp = AgentValues.encode(AttributeType.timestamp, timestamp);
		assertAll(() -> assertEquals("2026-12-13T09:30:15", encodedDateTime),
					() -> assertEquals("2026-12-13T09:30:15", encodedTimestamp),
					() -> assertEquals(dateTime, decode(AttributeType.dateTime, encodedDateTime)),
					() -> assertEquals(timestamp, decode(AttributeType.timestamp, encodedTimestamp)),
					() -> assertRefused(AttributeType.dateTime, "2026-12-13T09:30:15.250", AgentRefusal.TYPE_MISMATCH));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void datesAndTimesEncodeToTheFormsTheyDecodeFrom() {
		assertAll(() -> assertEquals("2026-12-13", AgentValues.encode(AttributeType.date, new DateOnly(LocalDate.of(2026, Month.DECEMBER, 13)))),
					() -> assertEquals("2026-12-13T09:30:15", AgentValues.encode(AttributeType.dateTime, new DateTime(LocalDateTime.of(2026, Month.DECEMBER, 13, 9, 30, 15)))),
					() -> assertEquals("2026-12-13T09:30:15", AgentValues.encode(AttributeType.timestamp, new Timestamp(LocalDateTime.of(2026, Month.DECEMBER, 13, 9, 30, 15)))),
					() -> assertEquals("09:30:15", AgentValues.encode(AttributeType.time, new TimeOnly(LocalTime.of(9, 30, 15)))));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void enumerationsTakeTheirCodesExactly() {
		Attribute generated = attribute(AttributeType.enumeration, ActionType.class);
		Attribute dynamic = attribute(AttributeType.enumeration, String.class);
		Attribute plainEnum = attribute(AttributeType.enumeration, AttributeType.class);
		Attribute notEnum = attribute(AttributeType.enumeration, Integer.class);
		assertAll(() -> assertEquals(ActionType.sendImmediately, AgentValues.decode(generated, BINDING, "send")),
					() -> assertRefused(generated, "Send Immediately", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(generated, "SEND", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(generated, Long.valueOf(1), AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals("anything", AgentValues.decode(dynamic, BINDING, "anything")),
					() -> assertRefused(plainEnum, "text", AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(notEnum, "1", AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals("send", AgentValues.encode(AttributeType.enumeration, ActionType.sendImmediately)),
					() -> assertEquals("anything", AgentValues.encode(AttributeType.enumeration, "anything")));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void anAssociationEncodesToItsBizId() {
		Bean bean = mock(Bean.class);
		when(bean.getBizId()).thenReturn("id");
		assertEquals("id", AgentValues.encode(AttributeType.association, bean));
	}

	private static Object decode(AttributeType type, Object json) {
		return AgentValues.decode(attribute(type, Object.class), BINDING, json);
	}

	private static Attribute attribute(AttributeType type, Class<?> implementingType) {
		Attribute result = mock(Attribute.class);
		when(result.getAttributeType()).thenReturn(type);
		doReturn(implementingType).when(result).getImplementingType();
		return result;
	}

	private static void assertRefused(AttributeType type, Object json, String code) {
		assertRefused(attribute(type, Object.class), json, code);
	}

	private static void assertRefused(Attribute attribute, Object json, String code) {
		AgentRefusal refusal = assertThrows(AgentRefusal.class,
											() -> AgentValues.decode(attribute, BINDING, json),
											String.valueOf(json));
		assertEquals(code, refusal.getCode(), refusal.getMessage());
	}

	/**
	 * Asserts that a value encodes as a decimal of its type and that Skyve's JSON writer writes it as {@code text}.
	 */
	private static void assertEncodes(String text, AttributeType type, Number value) {
		Object encoded = AgentValues.encode(type, value);
		assertInstanceOf(Decimal.class, encoded);
		assertEquals("{\"v\":" + text + "}", JSON.marshall(Map.of("v", encoded)), type + " " + value);
	}
}
