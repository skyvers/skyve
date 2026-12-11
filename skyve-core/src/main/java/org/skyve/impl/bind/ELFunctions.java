package org.skyve.impl.bind;

import java.math.BigDecimal;
import java.text.ParseException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.Collection;
import java.util.Date;

import org.locationtech.jts.geom.Geometry;
import org.locationtech.jts.io.WKTReader;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Provides static constructors exposed to Skyve EL expressions.
 *
 * <p>Function names in this type are part of the EL surface used by
 * {@link ELExpressionEvaluator}.
 */
public class ELFunctions {
	private ELFunctions() {
		// disallow instantiation
	}
	
	/**
	 * Creates a new {@link DateOnly} using the current clock.
	 *
	 * @return a new date-only value
	 */
	public static @Nonnull DateOnly newDateOnly() {
		return new DateOnly();
	}
	
	/**
	 * Creates a {@link DateOnly} from epoch milliseconds.
	 *
	 * @param value epoch milliseconds
	 * @return the converted date-only value
	 */
	public static @Nonnull DateOnly newDateOnlyFromMillis(long value) {
		return new DateOnly(value);
	}
	
	/**
	 * Creates a {@link DateOnly} from a {@link Date}.
	 *
	 * @param value the source date
	 * @return the converted date-only value
	 */
	public static @Nonnull DateOnly newDateOnlyFromDate(@Nonnull Date value) {
		return new DateOnly(value);
	}
	
	/**
	 * Creates a {@link DateOnly} from its serialized textual form.
	 *
	 * @param value the serialized value
	 * @return the parsed date-only value
	 * @throws ParseException if the input cannot be parsed
	 */
	public static @Nonnull DateOnly newDateOnlyFromSerializedForm(@Nonnull String value) throws ParseException {
		return new DateOnly(value);
	}
	
	/**
	 * Creates a {@link DateOnly} from a {@link LocalDate}.
	 *
	 * @param value the source local date
	 * @return the converted date-only value
	 */
	public static @Nonnull DateOnly newDateOnlyFromLocalDate(@Nonnull LocalDate value) {
		return new DateOnly(value);
	}

	/**
	 * Creates a {@link DateOnly} from a {@link LocalDateTime}.
	 *
	 * @param value the source local date-time
	 * @return the converted date-only value
	 */
	public static @Nonnull DateOnly newDateOnlyFromLocalDateTime(@Nonnull LocalDateTime value) {
		return new DateOnly(value);
	}

	/**
	 * Creates a new {@link DateTime} using the current clock.
	 *
	 * @return a new date-time value
	 */
	public static @Nonnull DateTime newDateTime() {
		return new DateTime();
	}
	
	/**
	 * Creates a {@link DateTime} from epoch milliseconds.
	 *
	 * @param value epoch milliseconds
	 * @return the converted date-time value
	 */
	public static @Nonnull DateTime newDateTimeFromMillis(long value) {
		return new DateTime(value);
	}
	
	/**
	 * Creates a {@link DateTime} from a {@link Date}.
	 *
	 * @param value the source date
	 * @return the converted date-time value
	 */
	public static @Nonnull DateTime newDateTimeFromDate(@Nonnull Date value) {
		return new DateTime(value);
	}
	
	/**
	 * Creates a {@link DateTime} from its serialized textual form.
	 *
	 * @param value the serialized value
	 * @return the parsed date-time value
	 * @throws ParseException if the input cannot be parsed
	 */
	public static @Nonnull DateTime newDateTimeFromSerializedForm(@Nonnull String value) throws ParseException {
		return new DateTime(value);
	}
	
	/**
	 * Creates a {@link DateTime} from a {@link LocalDate}.
	 *
	 * @param value the source local date
	 * @return the converted date-time value
	 */
	public static @Nonnull DateTime newDateTimeFromLocalDate(@Nonnull LocalDate value) {
		return new DateTime(value);
	}

	/**
	 * Creates a {@link DateTime} from a {@link LocalDateTime}.
	 *
	 * @param value the source local date-time
	 * @return the converted date-time value
	 */
	public static @Nonnull DateTime newDateTimeFromLocalDateTime(@Nonnull LocalDateTime value) {
		return new DateTime(value);
	}

	/**
	 * Creates a new {@link TimeOnly} using the current clock.
	 *
	 * @return a new time-only value
	 */
	public static @Nonnull TimeOnly newTimeOnly() {
		return new TimeOnly();
	}
	
	/**
	 * Creates a {@link TimeOnly} from epoch milliseconds.
	 *
	 * @param value epoch milliseconds
	 * @return the converted time-only value
	 */
	public static @Nonnull TimeOnly newTimeOnlyFromMillis(long value) {
		return new TimeOnly(value);
	}
	
	/**
	 * Creates a {@link TimeOnly} from a {@link Date}.
	 *
	 * @param value the source date
	 * @return the converted time-only value
	 */
	public static @Nonnull TimeOnly newTimeOnlyFromDate(@Nonnull Date value) {
		return new TimeOnly(value);
	}
	
	/**
	 * Creates a {@link TimeOnly} from hour, minute, and second values.
	 *
	 * @param hours24 hour in 24-hour form
	 * @param minutes minute component
	 * @param seconds second component
	 * @return the constructed time-only value
	 */
	public static @Nonnull TimeOnly newTimeOnlyFromComponents(int hours24, int minutes, int seconds) {
		return new TimeOnly(hours24, minutes, seconds);
	}
	
	/**
	 * Creates a {@link TimeOnly} from its serialized textual form.
	 *
	 * @param value the serialized value
	 * @return the parsed time-only value
	 * @throws ParseException if the input cannot be parsed
	 */
	public static @Nonnull TimeOnly newTimeOnlyFromSerializedForm(@Nonnull String value) throws ParseException {
		return new TimeOnly(value);
	}
	
	/**
	 * Creates a {@link TimeOnly} from a {@link LocalTime}.
	 *
	 * @param value the source local time
	 * @return the converted time-only value
	 */
	public static @Nonnull TimeOnly newTimeOnlyFromLocalTime(@Nonnull LocalTime value) {
		return new TimeOnly(value);
	}

	/**
	 * Creates a {@link TimeOnly} from a {@link LocalDateTime}.
	 *
	 * @param value the source local date-time
	 * @return the converted time-only value
	 */
	public static @Nonnull TimeOnly newTimeOnlyFromLocalDateTime(@Nonnull LocalDateTime value) {
		return new TimeOnly(value);
	}
	
	/**
	 * Creates a new {@link Timestamp} using the current clock.
	 *
	 * @return a new timestamp value
	 */
	public static @Nonnull Timestamp newTimestamp() {
		return new Timestamp();
	}
	
	/**
	 * Creates a {@link Timestamp} from epoch milliseconds.
	 *
	 * @param value epoch milliseconds
	 * @return the converted timestamp value
	 */
	public static @Nonnull Timestamp newTimestampFromMillis(long value) {
		return new Timestamp(value);
	}
	
	/**
	 * Creates a {@link Timestamp} from a {@link Date}.
	 *
	 * @param value the source date
	 * @return the converted timestamp value
	 */
	public static @Nonnull Timestamp newTimestampFromDate(@Nonnull Date value) {
		return new Timestamp(value);
	}
	
	/**
	 * Creates a {@link Timestamp} from its serialized textual form.
	 *
	 * @param value the serialized value
	 * @return the parsed timestamp value
	 * @throws ParseException if the input cannot be parsed
	 */
	public static @Nonnull Timestamp newTimestampFromSerializedForm(@Nonnull String value) throws ParseException {
		return new Timestamp(value);
	}
	
	/**
	 * Creates a {@link Timestamp} from a {@link LocalDate}.
	 *
	 * @param value the source local date
	 * @return the converted timestamp value
	 */
	public static @Nonnull Timestamp newTimestampFromLocalDate(@Nonnull LocalDate value) {
		return new Timestamp(value);
	}

	/**
	 * Creates a {@link Timestamp} from a {@link LocalDateTime}.
	 *
	 * @param value the source local date-time
	 * @return the converted timestamp value
	 */
	public static @Nonnull Timestamp newTimestampFromLocalDateTime(@Nonnull LocalDateTime value) {
		return new Timestamp(value);
	}

	/**
	 * Creates a {@link Decimal2} from a primitive double.
	 *
	 * @param value the source numeric value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal2 newDecimal2(double value) {
		return new Decimal2(value);
	}
	
	/**
	 * Creates a {@link Decimal2} from a {@link BigDecimal}.
	 *
	 * @param value the source decimal value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal2 newDecimal2FromBigDecimal(@Nonnull BigDecimal value) {
		return new Decimal2(value);
	}

	/**
	 * Creates a {@link Decimal2} from a generic {@link Decimal}.
	 *
	 * @param value the source decimal value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal2 newDecimal2FromDecimal(@Nonnull Decimal value) {
		return new Decimal2(value);
	}

	/**
	 * Creates a {@link Decimal2} from textual form.
	 *
	 * @param value the source text value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal2 newDecimal2FromString(@Nonnull String value) {
		return new Decimal2(value);
	}

	/**
	 * Creates a {@link Decimal5} from a primitive double.
	 *
	 * @param value the source numeric value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal5 newDecimal5(double value) {
		return new Decimal5(value);
	}
	
	/**
	 * Creates a {@link Decimal5} from a {@link BigDecimal}.
	 *
	 * @param value the source decimal value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal5 newDecimal5FromBigDecimal(@Nonnull BigDecimal value) {
		return new Decimal5(value);
	}

	/**
	 * Creates a {@link Decimal5} from a generic {@link Decimal}.
	 *
	 * @param value the source decimal value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal5 newDecimal5FromDecimal(@Nonnull Decimal value) {
		return new Decimal5(value);
	}

	/**
	 * Creates a {@link Decimal5} from textual form.
	 *
	 * @param value the source text value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal5 newDecimal5FromString(@Nonnull String value) {
		return new Decimal5(value);
	}
	
	/**
	 * Creates a {@link Decimal10} from a primitive double.
	 *
	 * @param value the source numeric value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal10 newDecimal10(double value) {
		return new Decimal10(value);
	}
	
	/**
	 * Creates a {@link Decimal10} from a {@link BigDecimal}.
	 *
	 * @param value the source decimal value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal10 newDecimal10FromBigDecimal(@Nonnull BigDecimal value) {
		return new Decimal10(value);
	}

	/**
	 * Creates a {@link Decimal10} from a generic {@link Decimal}.
	 *
	 * @param value the source decimal value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal10 newDecimal10FromDecimal(@Nonnull Decimal value) {
		return new Decimal10(value);
	}

	/**
	 * Creates a {@link Decimal10} from textual form.
	 *
	 * @param value the source text value
	 * @return the converted decimal value
	 */
	public static @Nonnull Decimal10 newDecimal10FromString(@Nonnull String value) {
		return new Decimal10(value);
	}
	
	/**
	 * Creates an {@link OptimisticLock} from username and timestamp components.
	 *
	 * @param username the user component
	 * @param timestamp the timestamp component
	 * @return the constructed optimistic lock value
	 */
	public static @Nonnull OptimisticLock newOptimisticLock(@Nonnull String username, @Nonnull Date timestamp) {
		return new OptimisticLock(username, timestamp);
	}

	/**
	 * Creates an {@link OptimisticLock} from its serialized textual form.
	 *
	 * @param value the serialized value
	 * @return the parsed optimistic lock value
	 */
	public static @Nonnull OptimisticLock newOptimisticLockFromString(@Nonnull String value) {
		return new OptimisticLock(value);
	}
	
	/**
	 * Parses WKT text into a geometry instance.
	 *
	 * @param wkt the well-known text representation
	 * @return the parsed geometry
	 * @throws org.locationtech.jts.io.ParseException if WKT is invalid
	 */
	public static @Nonnull Geometry newGeometry(@Nonnull String wkt) throws org.locationtech.jts.io.ParseException {
		return new WKTReader().read(wkt);
	}

	/**
	 * Returns today's date.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @return today
	 */
	public static @Nonnull DateOnly today() {
		throw stub("today");
	}

	/**
	 * Returns the date and time now.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @return now
	 */
	public static @Nonnull DateTime now() {
		throw stub("now");
	}

	/**
	 * Formats a value with a pattern.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param value the value
	 * @param pattern the pattern
	 * @return the text
	 */
	public static @Nonnull String format(@Nullable Object value, @Nonnull String pattern) {
		throw stub("format", value, pattern);
	}

	/**
	 * Returns the whole days from one temporal value to another of the same type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the days, negative when {@code to} is before {@code from}
	 */
	public static long daysBetween(@Nonnull Object from, @Nonnull Object to) {
		throw stub("daysBetween", from, to);
	}

	/**
	 * Returns the whole weeks from one temporal value to another of the same type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the weeks, negative when {@code to} is before {@code from}
	 */
	public static long weeksBetween(@Nonnull Object from, @Nonnull Object to) {
		throw stub("weeksBetween", from, to);
	}

	/**
	 * Returns the whole months from one temporal value to another of the same type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the months, negative when {@code to} is before {@code from}
	 */
	public static long monthsBetween(@Nonnull Object from, @Nonnull Object to) {
		throw stub("monthsBetween", from, to);
	}

	/**
	 * Returns the whole years from one temporal value to another of the same type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the years, negative when {@code to} is before {@code from}
	 */
	public static long yearsBetween(@Nonnull Object from, @Nonnull Object to) {
		throw stub("yearsBetween", from, to);
	}

	/**
	 * Returns the whole hours from one temporal value to another of the same type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the hours, negative when {@code to} is before {@code from}
	 */
	public static long hoursBetween(@Nonnull Object from, @Nonnull Object to) {
		throw stub("hoursBetween", from, to);
	}

	/**
	 * Returns the whole minutes from one temporal value to another of the same type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the minutes, negative when {@code to} is before {@code from}
	 */
	public static long minutesBetween(@Nonnull Object from, @Nonnull Object to) {
		throw stub("minutesBetween", from, to);
	}

	/**
	 * Returns the number of elements of a list.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param values the list
	 * @return its size
	 */
	public static long size(@Nullable Collection<?> values) {
		throw stub("size", values);
	}

	/**
	 * Returns the sum of an attribute over a list of beans, in the attribute's own type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param values the beans
	 * @param attribute the attribute's name, a string literal
	 * @return the sum
	 */
	public static @Nullable Object sum(@Nullable Collection<?> values, @Nonnull String attribute) {
		throw stub("sum", values, attribute);
	}

	/**
	 * Returns the least value of an attribute over a list of beans, in the attribute's own type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param values the beans
	 * @param attribute the attribute's name, a string literal
	 * @return the least value
	 */
	public static @Nullable Object min(@Nullable Collection<?> values, @Nonnull String attribute) {
		throw stub("min", values, attribute);
	}

	/**
	 * Returns the greatest value of an attribute over a list of beans, in the attribute's own type.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param values the beans
	 * @param attribute the attribute's name, a string literal
	 * @return the greatest value
	 */
	public static @Nullable Object max(@Nullable Collection<?> values, @Nonnull String attribute) {
		throw stub("max", values, attribute);
	}

	/**
	 * Returns the number of beans of a list for which a condition holds, the condition evaluated in the data mode with
	 * {@code bean} as the element.
	 *
	 * <p>Seam stub: throws until the EL gate's typer stream fills it.
	 *
	 * @param values the beans
	 * @param condition the condition, a string literal
	 * @return the count
	 */
	public static long count(@Nullable Collection<?> values, @Nonnull String condition) {
		throw stub("count", values, condition);
	}

	/**
	 * Returns the exception a seam stub throws.
	 *
	 * @param name the function's name
	 * @param arguments its arguments
	 * @return the exception
	 */
	private static @Nonnull UnsupportedOperationException stub(@Nonnull String name, @Nullable Object... arguments) {
		return new UnsupportedOperationException(name + " with " + ((arguments == null) ? 0 : arguments.length) + " arguments is an EL gate seam stub");
	}
}
