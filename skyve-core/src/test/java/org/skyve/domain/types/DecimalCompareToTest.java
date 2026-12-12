package org.skyve.domain.types;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

import jakarta.annotation.Nonnull;

/**
 * {@link Decimal#compareTo} and its {@code lessThan} family take whole numbers exactly, and doubles and floats as their
 * shortest decimal (decisions 141 and 152), and still refuse NaN, the infinities and every other {@link Number} type.
 * {@link Decimal#equals} and {@link Decimal#hashCode} do not change.
 */
@SuppressWarnings("static-method")
class DecimalCompareToTest {
	/** The end of the message for NaN and the infinities. */
	private static final String NO_DECIMAL = " cannot be compared with a Decimal";

	/** The end of the message for a {@link Number} of another type. */
	private static final String OTHER_TYPE = ", which needs to be a Decimal, BigDecimal, Integer, Long, Short, Byte, BigInteger, Double or Float";

	/** One more than {@link Long#MAX_VALUE}. */
	private static final BigInteger BEYOND_LONG = BigInteger.valueOf(Long.MAX_VALUE).add(BigInteger.ONE);

	/** A {@link Number} of a type {@code compareTo} does not know. */
	private static final class OtherNumber extends Number {
		private static final long serialVersionUID = 1L;

		@Override
		public int intValue() {
			return 1;
		}

		@Override
		public long longValue() {
			return 1L;
		}

		@Override
		public float floatValue() {
			return 1F;
		}

		@Override
		public double doubleValue() {
			return 1D;
		}

		@Override
		public String toString() {
			return "other 1";
		}
	}

	/**
	 * Makes a {@link Decimal2} of an exact value, beyond the precision of its string constructor.
	 *
	 * @param value the value
	 * @return the decimal
	 */
	private static @Nonnull Decimal2 exact(@Nonnull String value) {
		return new Decimal2(new BigDecimal(value));
	}

	/**
	 * Asserts what {@code compareTo} and each comparison method give for a value one hundredth below, at, and one
	 * hundredth above a number.
	 *
	 * @param at the number as a decimal string
	 * @param number the number as the type under test
	 * @param name the case's name, for the messages
	 */
	private static void assertExact(@Nonnull String at, @Nonnull Number number, @Nonnull String name) {
		BigDecimal value = new BigDecimal(at);
		Decimal2 below = new Decimal2(value.subtract(new BigDecimal("0.01")));
		Decimal2 equal = new Decimal2(value);
		Decimal2 above = new Decimal2(value.add(new BigDecimal("0.01")));
		assertAll(() -> assertTrue(below.compareTo(number) < 0, name + ": below compareTo"),
					() -> assertEquals(0, equal.compareTo(number), name + ": equal compareTo"),
					() -> assertTrue(above.compareTo(number) > 0, name + ": above compareTo"),
					() -> assertTrue(below.lessThan(number), name + ": below lessThan"),
					() -> assertFalse(equal.lessThan(number), name + ": equal lessThan"),
					() -> assertTrue(equal.lessThanOrEqual(number), name + ": equal lessThanOrEqual"),
					() -> assertFalse(above.lessThanOrEqual(number), name + ": above lessThanOrEqual"),
					() -> assertTrue(above.greaterThan(number), name + ": above greaterThan"),
					() -> assertFalse(equal.greaterThan(number), name + ": equal greaterThan"),
					() -> assertTrue(equal.greaterThanOrEqual(number), name + ": equal greaterThanOrEqual"),
					() -> assertFalse(below.greaterThanOrEqual(number), name + ": below greaterThanOrEqual"));
	}

	/**
	 * Every whole type compares exactly, at its extremes too: a {@code long} near its limits is not exact as a double, so
	 * a comparison through {@code double} would call {@code Long.MAX_VALUE - 1} equal to {@code Long.MAX_VALUE}.
	 */
	@Test
	void wholeNumbersCompareExactlyAtTheirExtremes() {
		assertAll(() -> assertExact("0", Integer.valueOf(0), "Integer 0"),
					() -> assertExact("7", Integer.valueOf(7), "Integer 7"),
					() -> assertExact(String.valueOf(Integer.MAX_VALUE), Integer.valueOf(Integer.MAX_VALUE), "Integer.MAX_VALUE"),
					() -> assertExact(String.valueOf(Integer.MIN_VALUE), Integer.valueOf(Integer.MIN_VALUE), "Integer.MIN_VALUE"),
					() -> assertExact(String.valueOf(Long.MAX_VALUE), Long.valueOf(Long.MAX_VALUE), "Long.MAX_VALUE"),
					() -> assertExact(String.valueOf(Long.MIN_VALUE), Long.valueOf(Long.MIN_VALUE), "Long.MIN_VALUE"),
					() -> assertExact(String.valueOf(Short.MAX_VALUE), Short.valueOf(Short.MAX_VALUE), "Short.MAX_VALUE"),
					() -> assertExact(String.valueOf(Short.MIN_VALUE), Short.valueOf(Short.MIN_VALUE), "Short.MIN_VALUE"),
					() -> assertExact(String.valueOf(Byte.MAX_VALUE), Byte.valueOf(Byte.MAX_VALUE), "Byte.MAX_VALUE"),
					() -> assertExact(String.valueOf(Byte.MIN_VALUE), Byte.valueOf(Byte.MIN_VALUE), "Byte.MIN_VALUE"),
					() -> assertExact(BEYOND_LONG.toString(), BEYOND_LONG, "BigInteger beyond Long"),
					() -> assertExact(BEYOND_LONG.negate().toString(), BEYOND_LONG.negate(), "BigInteger beyond -Long"),
					() -> assertTrue(exact(String.valueOf(Long.MAX_VALUE - 1)).lessThan(Long.valueOf(Long.MAX_VALUE)),
										"Long.MAX_VALUE - 1 < Long.MAX_VALUE"),
					() -> assertTrue(exact(String.valueOf(Long.MIN_VALUE + 1)).greaterThan(Long.valueOf(Long.MIN_VALUE)),
										"Long.MIN_VALUE + 1 > Long.MIN_VALUE"),
					() -> assertTrue(exact(String.valueOf(Long.MAX_VALUE)).lessThan(BEYOND_LONG), "Long.MAX_VALUE < its BigInteger successor"),
					() -> assertTrue(exact(BEYOND_LONG.add(BigInteger.ONE).toString()).greaterThan(BEYOND_LONG),
										"a BigInteger beyond Long + 1 > itself"));
	}

	/**
	 * Every Skyve decimal type compares with a whole number, at its own scale.
	 */
	@Test
	void everyDecimalTypeComparesWithAWholeNumber() {
		assertAll(() -> assertTrue(new Decimal2("0.50").greaterThan(Integer.valueOf(0)), "Decimal2 0.50 > 0"),
					() -> assertTrue(new Decimal5("0.00001").greaterThan(Long.valueOf(0)), "Decimal5 0.00001 > 0"),
					() -> assertTrue(new Decimal10("-0.0000000001").lessThan(Long.valueOf(0)), "Decimal10 -0.0000000001 < 0"),
					() -> assertEquals(0, new Decimal10("3").compareTo(Short.valueOf((short) 3)), "Decimal10 3 == 3"),
					() -> assertEquals(0, new Decimal5("-128").compareTo(Byte.valueOf(Byte.MIN_VALUE)), "Decimal5 -128 == -128"));
	}

	/**
	 * A double or a float is the decimal its {@code toString} writes: 0.10 equals {@code 0.1} and {@code 0.1f}, where
	 * the exact binary values (0.1000000000000000055... and 0.100000001490116...) would not.
	 */
	@Test
	void doublesAndFloatsCompareAsTheirShortestDecimal() {
		Decimal2 tenth = new Decimal2("0.10");
		assertAll(() -> assertEquals(0, tenth.compareTo(Double.valueOf(0.1)), "0.10 compareTo 0.1"),
					() -> assertEquals(0, tenth.compareTo(Float.valueOf(0.1F)), "0.10 compareTo 0.1f"),
					() -> assertTrue(tenth.greaterThanOrEqual(Double.valueOf(0.1)), "0.10 >= 0.1"),
					() -> assertTrue(tenth.lessThanOrEqual(Double.valueOf(0.1)), "0.10 <= 0.1"),
					() -> assertFalse(tenth.lessThan(Float.valueOf(0.1F)), "0.10 < 0.1f"),
					() -> assertFalse(tenth.greaterThan(Float.valueOf(0.1F)), "0.10 > 0.1f"),
					() -> assertEquals(0, new Decimal10("0.3333333400").compareTo(Float.valueOf(1F / 3F)), "0.3333333400 compareTo 1f/3f"),
					() -> assertEquals(0, new Decimal2("1.00").compareTo(Double.valueOf(1.0)), "1.00 compareTo 1.0"),
					() -> assertEquals(0, Decimal2.ZERO.compareTo(Double.valueOf(-0.0)), "0.00 compareTo -0.0"),
					() -> assertTrue(new Decimal2("-2.50").lessThan(Double.valueOf(-2.4)), "-2.50 < -2.4"),
					() -> assertTrue(new Decimal2("123456.79").greaterThan(Float.valueOf(123456.78F)), "123456.79 > 123456.78f"));
	}

	/**
	 * The largest and smallest doubles and floats compare exactly, with no overflow to an infinity or underflow to zero,
	 * as a path through {@code long} or {@code float} would give.
	 */
	@Test
	void doubleAndFloatExtremesCompareWithoutOverflow() {
		Decimal10 tiny = new Decimal10("0.0000000001");
		assertAll(() -> assertExact(new BigDecimal(Double.toString(Double.MAX_VALUE)).toPlainString(), Double.valueOf(Double.MAX_VALUE), "Double.MAX_VALUE"),
					() -> assertExact(new BigDecimal(Double.toString(-Double.MAX_VALUE)).toPlainString(), Double.valueOf(-Double.MAX_VALUE), "-Double.MAX_VALUE"),
					() -> assertExact(new BigDecimal("1E308").toPlainString(), Double.valueOf(1e308), "1e308"),
					() -> assertExact(new BigDecimal(Float.toString(Float.MAX_VALUE)).toPlainString(), Float.valueOf(Float.MAX_VALUE), "Float.MAX_VALUE"),
					() -> assertTrue(tiny.lessThan(Double.valueOf(Double.MAX_VALUE)), "1E-10 < Double.MAX_VALUE"),
					() -> assertTrue(Decimal2.ZERO.lessThan(Double.valueOf(Double.MIN_VALUE)), "0 < Double.MIN_VALUE"),
					() -> assertTrue(Decimal2.ZERO.greaterThan(Double.valueOf(-Double.MIN_VALUE)), "0 > -Double.MIN_VALUE"),
					() -> assertTrue(tiny.greaterThan(Double.valueOf(Double.MIN_VALUE)), "1E-10 > Double.MIN_VALUE"),
					() -> assertTrue(Decimal2.ZERO.lessThan(Float.valueOf(Float.MIN_VALUE)), "0 < Float.MIN_VALUE"),
					() -> assertTrue(Decimal2.ZERO.greaterThan(Float.valueOf(-Float.MIN_VALUE)), "0 > -Float.MIN_VALUE"),
					() -> assertTrue(tiny.greaterThan(Float.valueOf(Float.MIN_VALUE)), "1E-10 > Float.MIN_VALUE"));
	}

	/**
	 * A double from a calculation compares as itself: {@code 0.1 + 0.2} is 0.30000000000000004, above 0.30.
	 */
	@Test
	void aCalculatedDoubleComparesAsItself() {
		Double sum = Double.valueOf(0.1 + 0.2);
		assertAll(() -> assertTrue(new Decimal2("0.30").lessThan(sum), "0.30 < 0.1 + 0.2"),
					() -> assertTrue(new Decimal10("0.3000000000").lessThan(sum), "0.3000000000 < 0.1 + 0.2"),
					() -> assertEquals(0, new BigDecimal("0.30000000000000004").compareTo(BigDecimal.valueOf(sum.doubleValue())),
										"the sum's shortest decimal"),
					() -> assertTrue(new Decimal10("0.3000000001").greaterThan(sum), "0.3000000001 > 0.1 + 0.2"));
	}

	/**
	 * Decimals and big decimals compare by value as before, whatever their scales.
	 */
	@Test
	void decimalsAndBigDecimalsCompareAsBefore() {
		assertAll(() -> assertEquals(0, new Decimal2("1.00").compareTo(new Decimal5("1.00000")), "Decimal2 1.00 vs Decimal5 1"),
					() -> assertEquals(0, new Decimal2("1.00").compareTo(new BigDecimal("1")), "1.00 vs BigDecimal 1"),
					() -> assertTrue(new Decimal5("0.12345").greaterThan(new Decimal2("0.12")), "0.12345 > 0.12"),
					() -> assertTrue(new Decimal2("0.12").lessThan(new BigDecimal("0.125")), "0.12 < BigDecimal 0.125"));
	}

	/**
	 * NaN and the infinities have no decimal: each throws, naming the value, from {@code compareTo} and the comparison
	 * methods alike.
	 */
	@Test
	void nanAndTheInfinitiesThrowNamingTheValue() {
		Decimal2 one = Decimal2.ONE;
		String nan = "NaN" + NO_DECIMAL;
		String positive = "Infinity" + NO_DECIMAL;
		String negative = "-Infinity" + NO_DECIMAL;
		assertAll(() -> assertRefused(nan, () -> one.compareTo(Double.valueOf(Double.NaN)), "Double NaN"),
					() -> assertRefused(positive, () -> one.compareTo(Double.valueOf(Double.POSITIVE_INFINITY)), "Double +Infinity"),
					() -> assertRefused(negative, () -> one.compareTo(Double.valueOf(Double.NEGATIVE_INFINITY)), "Double -Infinity"),
					() -> assertRefused(nan, () -> one.compareTo(Float.valueOf(Float.NaN)), "Float NaN"),
					() -> assertRefused(positive, () -> one.compareTo(Float.valueOf(Float.POSITIVE_INFINITY)), "Float +Infinity"),
					() -> assertRefused(negative, () -> one.compareTo(Float.valueOf(Float.NEGATIVE_INFINITY)), "Float -Infinity"),
					() -> assertRefused(nan, () -> one.lessThan(Double.valueOf(Double.NaN)), "lessThan NaN"),
					() -> assertRefused(positive, () -> one.greaterThan(Double.valueOf(Double.POSITIVE_INFINITY)), "greaterThan +Infinity"),
					() -> assertRefused(negative, () -> one.lessThanOrEqual(Float.valueOf(Float.NEGATIVE_INFINITY)), "lessThanOrEqual -Infinity"),
					() -> assertRefused(nan, () -> one.greaterThanOrEqual(Float.valueOf(Float.NaN)), "greaterThanOrEqual NaN"));
	}

	/**
	 * Any other {@link Number} still throws, naming its class: a mutable one could change between being checked and being
	 * read.
	 */
	@Test
	void otherNumberTypesStillThrow() {
		Decimal2 one = Decimal2.ONE;
		assertAll(() -> assertRefused("1 is a " + AtomicInteger.class.getName() + OTHER_TYPE,
										() -> one.compareTo(new AtomicInteger(1)),
										"AtomicInteger"),
					() -> assertRefused("1 is a " + AtomicLong.class.getName() + OTHER_TYPE,
										() -> one.greaterThan(new AtomicLong(1)),
										"AtomicLong"),
					() -> assertRefused("other 1 is a " + OtherNumber.class.getName() + OTHER_TYPE,
										() -> one.lessThan(new OtherNumber()),
										"an unknown Number"));
	}

	/**
	 * {@code equals} and {@code hashCode} do not change: equal only to a decimal or big decimal of the same scale and
	 * value, never to a whole number or a double, and hashed as the big decimal.
	 */
	@Test
	@SuppressWarnings({"java:S3415", "java:S5845"}) // the Decimal is equals' receiver and compared with other types on purpose
	void equalsAndHashCodeDoNotChange() {
		Decimal2 one = new Decimal2("1.00");
		assertAll(() -> assertNotEquals(one, Integer.valueOf(1), "1.00 equals Integer 1"),
					() -> assertNotEquals(one, Long.valueOf(1), "1.00 equals Long 1"),
					() -> assertNotEquals(one, BigInteger.ONE, "1.00 equals BigInteger 1"),
					() -> assertNotEquals(one, Double.valueOf(1.0), "1.00 equals Double 1.0"),
					() -> assertNotEquals(one, Float.valueOf(1F), "1.00 equals Float 1"),
					() -> assertNotEquals(one, new BigDecimal("1"), "1.00 equals BigDecimal 1"),
					() -> assertNotEquals(one, new Decimal5("1"), "1.00 equals Decimal5 1.00000"),
					() -> assertEquals(one, new BigDecimal("1.00"), "1.00 equals BigDecimal 1.00"),
					() -> assertEquals(one, new Decimal2("1"), "1.00 equals Decimal2 1"),
					() -> assertEquals(new BigDecimal("1.00").hashCode(), one.hashCode(), "hashCode is the BigDecimal's"));
	}

	/**
	 * Asserts that a comparison throws an {@link IllegalArgumentException} with a message.
	 *
	 * @param message the message
	 * @param comparison the comparison
	 * @param name the case's name, for the messages
	 */
	private static void assertRefused(@Nonnull String message, @Nonnull Executable comparison, @Nonnull String name) {
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, comparison, name);
		assertEquals(message, e.getMessage(), name);
	}

}
