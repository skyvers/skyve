package org.skyve.impl.web.service.conversation;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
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

import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.Communication.ActionType;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.servlet.http.HttpServletResponse;

/**
 * Tests {@link ConversationValues}: each attribute type takes only its own JSON type and format, with no coercion, and
 * encodes back to the same wire form.
 */
class ConversationValuesTest {
	private static final String BINDING = "b";

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void unsupportedTypesAreRefusedEvenToClear() {
		AttributeType[] unsupported = { AttributeType.collection, AttributeType.inverseOne, AttributeType.inverseMany,
										AttributeType.content, AttributeType.image, AttributeType.geometry };
		for (AttributeType type : unsupported) {
			assertFalse(ConversationValues.isSupported(type), type.toString());
			assertRefused(type, null, ConversationValues.UNSUPPORTED);
		}
		assertTrue(ConversationValues.isSupported(AttributeType.text));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void nullClearsAnySupportedType() {
		for (AttributeType type : AttributeType.values()) {
			if (ConversationValues.isSupported(type)) {
				assertNull(decode(type, null), type.toString());
				assertNull(ConversationValues.encode(type, null), type.toString());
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
			assertRefused(type, Long.valueOf(1), ConversationValues.TYPE_MISMATCH);
			assertRefused(type, Boolean.TRUE, ConversationValues.TYPE_MISMATCH);
		}
		assertEquals("x", ConversationValues.encode(AttributeType.text, "x"));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void integersTakeIntegersInRange() {
		assertAll(() -> assertEquals(Integer.valueOf(Integer.MAX_VALUE), decode(AttributeType.integer, Long.valueOf(Integer.MAX_VALUE))),
					() -> assertEquals(Integer.valueOf(Integer.MIN_VALUE), decode(AttributeType.integer, Long.valueOf(Integer.MIN_VALUE))),
					() -> assertRefused(AttributeType.integer, Long.valueOf(Integer.MAX_VALUE + 1L), ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.integer, Long.valueOf(Integer.MIN_VALUE - 1L), ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.integer, new BigDecimal("1.5"), ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.integer, "1", ConversationValues.TYPE_MISMATCH),
					() -> assertEquals(Long.valueOf(Long.MAX_VALUE), decode(AttributeType.longInteger, Long.valueOf(Long.MAX_VALUE))),
					() -> assertRefused(AttributeType.longInteger, "1", ConversationValues.TYPE_MISMATCH),
					() -> assertEquals(Integer.valueOf(3), ConversationValues.encode(AttributeType.integer, Integer.valueOf(3))));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void decimalsTakeNumbersAndPlainDecimalStrings() {
		assertAll(() -> assertEquals(new Decimal2("22.00"), decode(AttributeType.decimal2, new BigDecimal("22.00"))),
					() -> assertEquals(new Decimal5("5"), decode(AttributeType.decimal5, Long.valueOf(5))),
					() -> assertEquals(new Decimal10("-1.25"), decode(AttributeType.decimal10, "-1.25")),
					() -> assertEquals(new Decimal2("7"), decode(AttributeType.decimal2, "7")),
					() -> assertRefused(AttributeType.decimal2, "1,000.00", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal2, "1e3", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal5, Boolean.TRUE, ConversationValues.TYPE_MISMATCH),
					() -> assertEquals(new BigDecimal("20.00"), ConversationValues.encode(AttributeType.decimal2, new Decimal2("20.00"))));
	}

	/**
	 * A decimal must fit its type exactly: no more places than its scale and no more significant digits than its
	 * precision, from a number or a string alike. Nothing is rounded.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void decimalsAreNeverRounded() {
		String twentyDigits = "123456789012345678.90";
		assertAll(() -> assertRefused(AttributeType.decimal2, new BigDecimal("1.005"), ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal2, "1.005", ConversationValues.TYPE_MISMATCH),
					() -> assertEquals(new Decimal2(twentyDigits), decode(AttributeType.decimal2, twentyDigits)),
					() -> assertRefused(AttributeType.decimal2, "1" + twentyDigits, ConversationValues.TYPE_MISMATCH),
					() -> assertEquals(new Decimal5("1.00001"), decode(AttributeType.decimal5, new BigDecimal("1.00001"))),
					() -> assertRefused(AttributeType.decimal5, new BigDecimal("1.000001"), ConversationValues.TYPE_MISMATCH),
					() -> assertEquals(new Decimal10("0.0000000001"), decode(AttributeType.decimal10, "0.0000000001")),
					() -> assertRefused(AttributeType.decimal10, "0.00000000001", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.decimal10, new BigDecimal("1E+3"), ConversationValues.TYPE_MISMATCH));
	}

	/**
	 * A number with a huge exponent, or a huge string of digits, is refused before it is expanded.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void hugeDecimalsAreRefusedPromptly() {
		assertTimeoutPreemptively(Duration.ofSeconds(1),
									() -> assertAll(() -> assertRefused(AttributeType.decimal2, new BigDecimal("1e10000000"), ConversationValues.TYPE_MISMATCH),
													() -> assertRefused(AttributeType.decimal10, new BigDecimal("1e-10000000"), ConversationValues.TYPE_MISMATCH),
													() -> assertRefused(AttributeType.decimal5, "9".repeat(60000), ConversationValues.TYPE_MISMATCH)));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void booleansTakeOnlyBooleans() {
		assertAll(() -> assertEquals(Boolean.TRUE, decode(AttributeType.bool, Boolean.TRUE)),
					() -> assertRefused(AttributeType.bool, "true", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.bool, Long.valueOf(1), ConversationValues.TYPE_MISMATCH));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void datesAndTimesTakeStrictIsoStrings() {
		assertAll(() -> assertEquals(new DateOnly(LocalDate.of(2026, 12, 13)), decode(AttributeType.date, "2026-12-13")),
					() -> assertEquals(new DateTime(LocalDateTime.of(2026, 12, 13, 9, 30, 15)), decode(AttributeType.dateTime, "2026-12-13T09:30:15")),
					() -> assertEquals(new Timestamp(LocalDateTime.of(2026, 12, 13, 9, 30, 15)), decode(AttributeType.timestamp, "2026-12-13T09:30:15")),
					() -> assertEquals(new TimeOnly(LocalTime.of(9, 30, 15)), decode(AttributeType.time, "09:30:15")),
					() -> assertRefused(AttributeType.date, "2026-02-30", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.date, "13/12/2026", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.date, Long.valueOf(1), ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.dateTime, "2026-12-13", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.dateTime, Long.valueOf(1), ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.timestamp, "2026-12-13T09:30", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.timestamp, Long.valueOf(1), ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.time, "9:30", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(AttributeType.time, Long.valueOf(1), ConversationValues.TYPE_MISMATCH));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void datesAndTimesEncodeToTheFormsTheyDecodeFrom() {
		assertAll(() -> assertEquals("2026-12-13", ConversationValues.encode(AttributeType.date, new DateOnly(LocalDate.of(2026, 12, 13)))),
					() -> assertEquals("2026-12-13T09:30:15", ConversationValues.encode(AttributeType.dateTime, new DateTime(LocalDateTime.of(2026, 12, 13, 9, 30, 15)))),
					() -> assertEquals("2026-12-13T09:30:15", ConversationValues.encode(AttributeType.timestamp, new Timestamp(LocalDateTime.of(2026, 12, 13, 9, 30, 15)))),
					() -> assertEquals("09:30:15", ConversationValues.encode(AttributeType.time, new TimeOnly(LocalTime.of(9, 30, 15)))));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void enumerationsTakeTheirCodesExactly() {
		Attribute generated = attribute(AttributeType.enumeration, ActionType.class);
		Attribute dynamic = attribute(AttributeType.enumeration, String.class);
		Attribute plainEnum = attribute(AttributeType.enumeration, AttributeType.class);
		Attribute notEnum = attribute(AttributeType.enumeration, Integer.class);
		assertAll(() -> assertEquals(ActionType.sendImmediately, ConversationValues.decode(generated, BINDING, "send")),
					() -> assertRefused(generated, "Send Immediately", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(generated, "SEND", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(generated, Long.valueOf(1), ConversationValues.TYPE_MISMATCH),
					() -> assertEquals("anything", ConversationValues.decode(dynamic, BINDING, "anything")),
					() -> assertRefused(plainEnum, "text", ConversationValues.TYPE_MISMATCH),
					() -> assertRefused(notEnum, "1", ConversationValues.TYPE_MISMATCH),
					() -> assertEquals("send", ConversationValues.encode(AttributeType.enumeration, ActionType.sendImmediately)),
					() -> assertEquals("anything", ConversationValues.encode(AttributeType.enumeration, "anything")));
	}

	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void anAssociationEncodesToItsBizId() {
		Bean bean = mock(Bean.class);
		when(bean.getBizId()).thenReturn("id");
		assertEquals("id", ConversationValues.encode(AttributeType.association, bean));
	}

	private static Object decode(AttributeType type, Object json) {
		return ConversationValues.decode(attribute(type, Object.class), BINDING, json);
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
		ConversationRefusal refusal = assertThrows(ConversationRefusal.class,
													() -> ConversationValues.decode(attribute, BINDING, json),
													String.valueOf(json));
		assertEquals(code, refusal.getCode(), refusal.getMessage());
		assertEquals(HttpServletResponse.SC_UNPROCESSABLE_CONTENT, refusal.getStatus());
	}
}
