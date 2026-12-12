package org.skyve.domain.types;

import java.math.BigDecimal;
import java.math.BigInteger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Abstract base class for Skyve's fixed-scale, fixed-precision decimal numbers.
 *
 * <p>Decimal wraps a {@link java.math.BigDecimal} and enforces a fixed scale and
 * precision on every arithmetic result. The concrete subclasses are:
 * <ul>
 *   <li>{@link Decimal2} — 2 decimal places; suitable for currency (e.g. 1.23)
 *   <li>{@link Decimal5} — 5 decimal places; suitable for rates and unit quantities
 *   <li>{@link Decimal10} — 10 decimal places; suitable for scientific or financial precision
 * </ul>
 *
 * <p>All arithmetic operations ({@link #add}, {@link #subtract}, {@link #multiply},
 * {@link #divide}, {@link #abs}, {@link #pow}, {@link #negate}) return a new instance of
 * the same concrete subtype; instances are effectively immutable after construction.
 *
 * <p>Equality ({@link #equals}) is delegated to {@link BigDecimal#equals}, which requires
 * identical scale and value. Use {@link #compareTo} when comparing values across
 * different Decimal subtypes or scales. Use {@link #approximately} for fuzzy equality
 * within a tolerance.
 *
 * <p>Comparison: implements {@link Comparable}{@code <Number>}. {@link #compareTo} and the
 * {@link #lessThan} family accept a {@link Decimal} or {@link BigDecimal}; an {@link Integer},
 * {@link Long}, {@link Short}, {@link Byte} or {@link BigInteger}, compared exactly; a {@link Double},
 * compared as {@link BigDecimal#valueOf(double)}, the decimal {@link Double#toString(double)} writes for it,
 * so {@code 0.1} is 0.1: the shortest decimal on JDK 19 and later, where JDK 17 writes a longer one for a
 * few doubles beyond about 1e22, such as {@code 1.0E23}; and a {@link Float}, compared as the decimal
 * {@link Float#toString(float)} writes for it, so {@code 0.1f} is 0.1. NaN, an infinity, or any other
 * {@link Number} subtype (a mutable one such as {@code AtomicInteger} among them) throws
 * {@link IllegalArgumentException}.
 * {@link #equals} and {@link #hashCode} are unchanged by this: they still need a {@link Decimal}
 * or {@link BigDecimal} of the same scale.
 *
 * <p>Threading: instances are effectively immutable after construction and
 * may be shared across threads.
 */
public abstract class Decimal extends Number implements Comparable<Number> {
	private static final long serialVersionUID = 2036844906920454892L;

	/** The underlying fixed-scale value. Subclasses set the scale and precision on construction. */
	protected BigDecimal value;

	/**
	 * Adds {@code operand} to this value and returns the result as a new instance
	 * of the same concrete subtype with the subtype's fixed scale.
	 *
	 * @param operand the value to add; must not be {@code null}
	 * @return a new instance of the same concrete subtype
	 */
	public abstract @Nonnull Decimal add(@Nonnull Decimal operand);

	/**
	 * Divides this value by {@code operand} and returns the result as a new instance
	 * of the same concrete subtype with the subtype's fixed scale.
	 *
	 * @param operand the divisor; must not be {@code null} and must not be zero
	 * @return a new instance of the same concrete subtype
	 * @throws ArithmeticException if {@code operand} is zero
	 */
	public abstract @Nonnull Decimal divide(@Nonnull Decimal operand);

	/**
	 * Multiplies this value by {@code operand} and returns the result as a new instance
	 * of the same concrete subtype with the subtype's fixed scale.
	 *
	 * @param operand the multiplier; must not be {@code null}
	 * @return a new instance of the same concrete subtype
	 */
	public abstract @Nonnull Decimal multiply(@Nonnull Decimal operand);

	/**
	 * Subtracts {@code operand} from this value and returns the result as a new instance
	 * of the same concrete subtype with the subtype's fixed scale.
	 *
	 * @param operand the value to subtract; must not be {@code null}
	 * @return a new instance of the same concrete subtype
	 */
	public abstract @Nonnull Decimal subtract(@Nonnull Decimal operand);

	/**
	 * Returns the absolute value of this decimal as a new instance of the same
	 * concrete subtype.
	 *
	 * @return a non-negative instance of the same concrete subtype
	 */
	public abstract @Nonnull Decimal abs();

	/**
	 * Raises this value to the given integer power and returns the result as a new
	 * instance of the same concrete subtype.
	 *
	 * @param power the non-negative exponent
	 * @return a new instance of the same concrete subtype
	 * @throws ArithmeticException if {@code power} is negative
	 */
	public abstract @Nonnull Decimal pow(int power);

	/**
	 * Returns the arithmetic negation of this decimal as a new instance of the same
	 * concrete subtype.
	 *
	 * @return a new instance with the sign reversed
	 */
	public abstract @Nonnull Decimal negate();

	/**
	 * Returns the lesser of this value and {@code other}.
	 *
	 * @param other the value to compare with; must not be {@code null}
	 * @return the smaller decimal as a new instance of the same concrete subtype
	 */
	public abstract @Nonnull Decimal min(@Nonnull Decimal other);

	/**
	 * Returns the greater of this value and {@code other}.
	 *
	 * @param other the value to compare with; must not be {@code null}
	 * @return the larger decimal as a new instance of the same concrete subtype
	 */
	public abstract @Nonnull Decimal max(@Nonnull Decimal other);
	
	/**
	 * Returns the scale (number of digits to the right of the decimal point) of
	 * the underlying {@link BigDecimal}.
	 *
	 * @return the scale; always equal to the subtype's fixed scale (2, 5, or 10)
	 */
	public final int scale() {
		return value.scale();
	}
	
	/**
	 * Returns the underlying {@link BigDecimal} value.
	 *
	 * <p>Callers should treat the returned {@code BigDecimal} as read-only; mutating
	 * it via {@code setScale} or similar operations does not affect this instance.
	 *
	 * @return the underlying big decimal; never {@code null}
	 */
	public final @Nonnull BigDecimal bigDecimalValue() {
		return value;
	}

	/**
	 * 
	 */
	@Override
	public final float floatValue() {
		return value.floatValue();
	}

	/**
	 * 
	 */
	@Override
	public final double doubleValue() {
		return value.doubleValue();
	}

	/**
	 * 
	 */
	@Override
	public final int intValue() {
		return value.intValue();
	}

	/**
	 * 
	 */
	@Override
	public final long longValue() {
		return value.longValue();
	}

	/**
	 * Returns the sign of this value: {@code -1}, {@code 0}, or {@code 1}.
	 *
	 * @return negative one, zero, or one as determined by {@link BigDecimal#signum()}
	 */
	public final int signum() {
		return value.signum();
	}

	/**
	 * 
	 */
	@Override
	public final boolean equals(@Nullable Object o) {
		if (o instanceof Decimal decimal) {
			return value.equals(decimal.value);
		}
		else if (o instanceof BigDecimal) {
			return value.equals(o);
		}
		else {
			return false;
		}
	}
	
	/**
	 * Returns {@code true} if this value and {@code otherValue} differ by no more than
	 * {@code tolerance}.
	 *
	 * <p>Uses {@link #subtract} and {@link #abs} to compute the absolute difference.
	 * Also guards against very large values that cannot be represented as a
	 * {@code double} before comparing with the tolerance.
	 *
	 * @param otherValue the value to compare with; must not be {@code null}
	 * @param tolerance  the maximum permissible absolute difference as a {@code double}
	 * @return {@code true} if {@code |this - otherValue| <= tolerance}
	 */
	public boolean approximately(@Nonnull Decimal otherValue, double tolerance) {
		Decimal difference = this.subtract(otherValue).abs();
		return difference.lessThan(Decimal10.MAX_DOUBLE_VALUE) && (difference.doubleValue() <= tolerance);
	}
	
	/**
	 * 
	 */
	@Override
	public int hashCode() {
		return value.hashCode();
	}

	/**
	 * Compares this value with {@code o}, by value: the scales may differ.
	 *
	 * <p>A {@link Decimal} or {@link BigDecimal} is compared as it is; an {@link Integer}, {@link Long}, {@link Short},
	 * {@link Byte} or {@link BigInteger} exactly. A {@link Double} compares as {@link BigDecimal#valueOf(double)}, the
	 * decimal {@link Double#toString(double)} writes for it, so {@code 0.1} is 0.1: the shortest decimal on
	 * JDK 19 and later, where JDK 17 writes a longer one for a few doubles beyond about 1e22, such as {@code 1.0E23}. A
	 * double from a calculation compares as itself: {@code 0.1 + 0.2} is 0.30000000000000004. A {@link Float} compares
	 * as the decimal {@link Float#toString(float)} writes for it, so {@code 0.1f} is 0.1.
	 *
	 * @param o the value to compare with
	 * @return negative, zero, or positive as defined by {@link BigDecimal#compareTo}
	 * @throws IllegalArgumentException if {@code o} is NaN or an infinity, or a {@link Number} of any other type, such
	 * 			as a mutable {@code AtomicInteger}
	 * @throws NullPointerException if {@code o} is {@code null}, as {@link Comparable#compareTo} and
	 * 			{@link BigDecimal#compareTo} throw it
	 */
	@Override
	public int compareTo(@SuppressWarnings("null") @Nonnull Number o) {
		return value.compareTo(comparable(o));
	}

	/**
	 * Converts a number that this value can be compared with to a {@link BigDecimal}, as {@link #compareTo} says.
	 *
	 * @param o the number
	 * @return its value
	 * @throws IllegalArgumentException if {@code o} is NaN or an infinity, or a {@link Number} of another type
	 */
	private static @Nonnull BigDecimal comparable(@Nonnull Number o) {
		if (o instanceof Decimal decimal) {
			return decimal.value;
		}
		if (o instanceof BigDecimal bigDecimal) {
			return bigDecimal;
		}
		if ((o instanceof Integer) || (o instanceof Long) || (o instanceof Short) || (o instanceof Byte)) {
			return BigDecimal.valueOf(o.longValue());
		}
		if (o instanceof BigInteger bigInteger) {
			return new BigDecimal(bigInteger);
		}
		if ((o instanceof Double) || (o instanceof Float)) {
			// a float widens to a double exactly, so it is NaN or infinite when its double is
			double number = o.doubleValue();
			if (! Double.isFinite(number)) {
				throw new IllegalArgumentException(o + " cannot be compared with a Decimal");
			}
			return (o instanceof Float f) ? new BigDecimal(Float.toString(f.floatValue())) : BigDecimal.valueOf(number);
		}
		throw new IllegalArgumentException(o + " is a " + o.getClass().getName() +
											", which needs to be a Decimal, BigDecimal, Integer, Long, Short, Byte, BigInteger, Double or Float");
	}
	
	/**
	 * Returns {@code true} if this value is strictly less than {@code o}.
	 *
	 * @param o the value to compare with, of a type {@link #compareTo} accepts
	 * @return {@code true} if {@code this < o}
	 * @throws IllegalArgumentException as {@link #compareTo} throws it
	 */
	public boolean lessThan(@Nonnull Number o) {
		return (compareTo(o) < 0);
	}

	/**
	 * Returns {@code true} if this value is strictly greater than {@code o}.
	 *
	 * @param o the value to compare with, of a type {@link #compareTo} accepts
	 * @return {@code true} if {@code this > o}
	 * @throws IllegalArgumentException as {@link #compareTo} throws it
	 */
	public boolean greaterThan(@Nonnull Number o) {
		return (compareTo(o) > 0);
	}

	/**
	 * Returns {@code true} if this value is less than or equal to {@code o}.
	 *
	 * @param o the value to compare with, of a type {@link #compareTo} accepts
	 * @return {@code true} if {@code this <= o}
	 * @throws IllegalArgumentException as {@link #compareTo} throws it
	 */
	public boolean lessThanOrEqual(@Nonnull Number o) {
		return (compareTo(o) <= 0);
	}

	/**
	 * Returns {@code true} if this value is greater than or equal to {@code o}.
	 *
	 * @param o the value to compare with, of a type {@link #compareTo} accepts
	 * @return {@code true} if {@code this >= o}
	 * @throws IllegalArgumentException as {@link #compareTo} throws it
	 */
	public boolean greaterThanOrEqual(@Nonnull Number o) {
		return (compareTo(o) >= 0);
	}

	/**
	 * Returns the value in plain decimal notation with no engineering or scientific
	 * notation (e.g. {@code 12345.67} rather than {@code 1.234567E+4}).
	 *
	 * @return the plain decimal string; {@code "null"} if the internal value is {@code null}
	 */
	@Override
	public final @Nonnull String toString() {
		return (value == null) ? "null" : value.toPlainString();
	}
}