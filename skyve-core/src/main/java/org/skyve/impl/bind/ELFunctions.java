package org.skyve.impl.bind;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.RoundingMode;
import java.text.DecimalFormat;
import java.text.DecimalFormatSymbols;
import java.text.ParseException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.format.DateTimeFormatter;
import java.time.temporal.ChronoUnit;
import java.time.temporal.Temporal;
import java.time.temporal.TemporalAccessor;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Date;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import org.locationtech.jts.geom.Geometry;
import org.locationtech.jts.io.WKTReader;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Provides static constructors exposed to Skyve EL expressions.
 *
 * <p>Function names in this type are part of the EL surface used by
 * {@link ELExpressionEvaluator}.
 */
public class ELFunctions {
	/** The name of the element in a condition of {@link #count(Collection, String)}. */
	private static final String BEAN = "bean";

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
	 * Returns today's date, as {@link #newDateOnly()} does.
	 *
	 * @return today
	 */
	public static @Nonnull DateOnly today() {
		return new DateOnly();
	}

	/**
	 * Returns the date and time now, as {@link #newDateTime()} does.
	 *
	 * @return now
	 */
	public static @Nonnull DateTime now() {
		return new DateTime();
	}

	/**
	 * Formats a value with a pattern, in the user's locale ({@code CORE.getUser()}'s, else the default locale).
	 *
	 * <p>A Skyve temporal value ({@code DateOnly}, {@code DateTime}, {@code TimeOnly}, {@code Timestamp}) or a
	 * {@code java.time} value is formatted by a {@link DateTimeFormatter} pattern, through its {@code java.time} form; a
	 * whole number, a Skyve decimal or a {@code BigDecimal} by a {@link DecimalFormat} pattern, rounding half up.
	 *
	 * @param value the value, or {@code null}
	 * @param pattern the pattern
	 * @return the text; the empty string for a null value
	 * @throws IllegalArgumentException when the value is of another type, or the pattern is not one for its type
	 * @throws java.time.DateTimeException when a temporal pattern asks for a field the value has not, such as hours of
	 * 			a date
	 */
	public static @Nonnull String format(@Nullable Object value, @Nonnull String pattern) {
		if (value == null) {
			return "";
		}
		Locale locale = locale();
		Object local = local(value);
		if (local instanceof TemporalAccessor temporal) {
			return DateTimeFormatter.ofPattern(pattern, locale).format(temporal);
		}
		BigDecimal number = decimal(value);
		if (number == null) {
			throw new IllegalArgumentException("format takes a temporal value or a number, not a " + value.getClass().getName());
		}
		DecimalFormat format = new DecimalFormat(pattern, DecimalFormatSymbols.getInstance(locale));
		format.setRoundingMode(RoundingMode.HALF_UP);
		return format.format(number);
	}

	/**
	 * Returns the whole days from one date or date-time to another of the same type.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the days, negative when {@code to} is before {@code from}
	 * @throws IllegalArgumentException when a value is null, the values are of two types, or the type has no days
	 */
	public static long daysBetween(@Nullable Object from, @Nullable Object to) {
		return between("daysBetween", ChronoUnit.DAYS, from, to);
	}

	/**
	 * Returns the whole weeks from one date or date-time to another of the same type.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the weeks, negative when {@code to} is before {@code from}
	 * @throws IllegalArgumentException when a value is null, the values are of two types, or the type has no weeks
	 */
	public static long weeksBetween(@Nullable Object from, @Nullable Object to) {
		return between("weeksBetween", ChronoUnit.WEEKS, from, to);
	}

	/**
	 * Returns the whole months from one date or date-time to another of the same type.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the months, negative when {@code to} is before {@code from}
	 * @throws IllegalArgumentException when a value is null, the values are of two types, or the type has no months
	 */
	public static long monthsBetween(@Nullable Object from, @Nullable Object to) {
		return between("monthsBetween", ChronoUnit.MONTHS, from, to);
	}

	/**
	 * Returns the whole years from one date or date-time to another of the same type.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the years, negative when {@code to} is before {@code from}
	 * @throws IllegalArgumentException when a value is null, the values are of two types, or the type has no years
	 */
	public static long yearsBetween(@Nullable Object from, @Nullable Object to) {
		return between("yearsBetween", ChronoUnit.YEARS, from, to);
	}

	/**
	 * Returns the whole hours from one date-time or time to another of the same type.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the hours, negative when {@code to} is before {@code from}
	 * @throws IllegalArgumentException when a value is null, the values are of two types, or the type has no hours
	 * 			(a date)
	 */
	public static long hoursBetween(@Nullable Object from, @Nullable Object to) {
		return between("hoursBetween", ChronoUnit.HOURS, from, to);
	}

	/**
	 * Returns the whole minutes from one date-time or time to another of the same type.
	 *
	 * @param from the first value
	 * @param to the second value
	 * @return the minutes, negative when {@code to} is before {@code from}
	 * @throws IllegalArgumentException when a value is null, the values are of two types, or the type has no minutes
	 * 			(a date)
	 */
	public static long minutesBetween(@Nullable Object from, @Nullable Object to) {
		return between("minutesBetween", ChronoUnit.MINUTES, from, to);
	}

	/**
	 * Returns the number of elements of a list of beans or task rows.
	 *
	 * @param values the list, or {@code null}
	 * @return its size; 0 for {@code null}
	 */
	public static long size(@Nullable Collection<?> values) {
		return (values == null) ? 0 : values.size();
	}

	/**
	 * Returns the sum of an attribute over a list of beans or task rows, null values skipped: Skyve decimals summed with
	 * {@link Decimal#add(Decimal)} in the first value's type, whole numbers as a {@code Long}, {@code BigDecimal}s with
	 * {@link BigDecimal#add(BigDecimal)}.
	 *
	 * @param values the beans or rows, or {@code null}
	 * @param attribute the attribute's binding, a string literal
	 * @return the sum, or {@code null} for no list, an empty list, or one whose values are all null
	 * @throws IllegalArgumentException when the attribute is empty, a row lacks it, or a value is no number
	 * @throws ArithmeticException when a sum of whole numbers overflows a {@code Long}
	 */
	public static @Nullable Object sum(@Nullable Collection<?> values, @Nonnull String attribute) {
		Object result = null;
		for (Object value : values("sum", values, attribute)) {
			if (result == null) {
				result = start(value);
			}
			else if ((result instanceof Decimal total) && (value instanceof Decimal decimal)) {
				result = total.add(decimal);
			}
			else if ((result instanceof Long total) && isWhole(value)) {
				result = Long.valueOf(Math.addExact(total.longValue(), ((Number) value).longValue()));
			}
			else if ((result instanceof BigDecimal total) && (value instanceof BigDecimal decimal)) {
				result = total.add(decimal);
			}
			else {
				throw new IllegalArgumentException("sum of '" + attribute + "' cannot add a " + value.getClass().getName() + " to a " + result.getClass().getName());
			}
		}
		return result;
	}

	/**
	 * Returns the least value of an attribute over a list of beans or task rows, null values skipped, in the
	 * attribute's own type.
	 *
	 * @param values the beans or rows, or {@code null}
	 * @param attribute the attribute's binding, a string literal
	 * @return the least value, or {@code null} for no list, an empty list, or one whose values are all null
	 * @throws IllegalArgumentException when the attribute is empty, a row lacks it, or a value is not comparable
	 */
	public static @Nullable Object min(@Nullable Collection<?> values, @Nonnull String attribute) {
		return extreme("min", values, attribute, -1);
	}

	/**
	 * Returns the greatest value of an attribute over a list of beans or task rows, null values skipped, in the
	 * attribute's own type.
	 *
	 * @param values the beans or rows, or {@code null}
	 * @param attribute the attribute's binding, a string literal
	 * @return the greatest value, or {@code null} for no list, an empty list, or one whose values are all null
	 * @throws IllegalArgumentException when the attribute is empty, a row lacks it, or a value is not comparable
	 */
	public static @Nullable Object max(@Nullable Collection<?> values, @Nonnull String attribute) {
		return extreme("max", values, attribute, 1);
	}

	/**
	 * Returns the number of elements of a list for which a condition holds: for a bean, the condition evaluated in the
	 * data mode with {@code bean} as the element; for a task row (a {@code Map}), in the task mode with {@code bean} as
	 * the row. Never full EL. Null elements are not counted.
	 *
	 * @param values the beans or rows, or {@code null}
	 * @param condition the condition, a string literal: an EL body with no braces and no prefix
	 * @return the count; 0 for no list
	 * @throws IllegalArgumentException when the condition is empty, an element is neither a bean nor a row, or the
	 * 			condition gives a value that is not a boolean
	 */
	public static long count(@Nullable Collection<?> values, @Nonnull String condition) {
		if (condition.isBlank()) {
			throw new IllegalArgumentException("count needs a condition, such as 'bean.amount > 0'");
		}
		if (values == null) {
			return 0;
		}
		long result = 0;
		ELExpressionEvaluator data = null;
		for (Object element : values) {
			Object holds;
			if (element == null) {
				holds = null;
			}
			else if (element instanceof Bean bean) {
				if (data == null) {
					data = new ELExpressionEvaluator(true);
				}
				holds = data.evaluateDataWithoutPrefixOrSuffix(condition, bean);
			}
			else if (element instanceof Map<?, ?> row) {
				holds = ELExpressionEvaluator.evaluateTask(condition, Map.of(BEAN, row));
			}
			else {
				throw new IllegalArgumentException("count takes beans or task rows, not a " + element.getClass().getName());
			}
			if (holds(holds, condition)) {
				result++;
			}
		}
		return result;
	}

	/**
	 * Tells whether a {@code count} condition's value holds.
	 *
	 * @param value the condition's value
	 * @param condition the condition, for the message
	 * @return {@code true} for {@code true}; {@code false} for {@code false} or null
	 * @throws IllegalArgumentException when the value is not a boolean
	 */
	private static boolean holds(@Nullable Object value, @Nonnull String condition) {
		if ((value == null) || (value instanceof Boolean)) {
			return Boolean.TRUE.equals(value);
		}
		throw new IllegalArgumentException("count's condition '" + condition + "' gave a " + value.getClass().getName() + ", not a boolean");
	}

	/**
	 * Returns the least or greatest value of an attribute.
	 *
	 * @param name the function's name
	 * @param values the beans or rows
	 * @param attribute the attribute's binding
	 * @param sign -1 for the least, 1 for the greatest
	 * @return the value, or {@code null}
	 */
	@SuppressWarnings("unchecked")
	private static @Nullable Object extreme(@Nonnull String name, @Nullable Collection<?> values, @Nonnull String attribute, int sign) {
		Object result = null;
		for (Object value : values(name, values, attribute)) {
			if (! (value instanceof Comparable<?>)) {
				throw new IllegalArgumentException(name + " of '" + attribute + "' cannot compare a " + value.getClass().getName());
			}
			if ((result == null) || (Integer.signum(((Comparable<Object>) value).compareTo(result)) == sign)) {
				result = value;
			}
		}
		return result;
	}

	/**
	 * Reads an attribute of each element of a list, null values skipped.
	 *
	 * @param name the function's name
	 * @param values the beans or rows, or {@code null}
	 * @param attribute the attribute's binding
	 * @return the values that are not null
	 */
	private static @Nonnull List<Object> values(@Nonnull String name, @Nullable Collection<?> values, @Nonnull String attribute) {
		if (attribute.isBlank()) {
			throw new IllegalArgumentException(name + " needs an attribute, such as 'amount'");
		}
		List<Object> result = new ArrayList<>();
		if (values == null) {
			return result;
		}
		for (Object element : values) {
			Object value;
			if (element == null) {
				value = null;
			}
			else if (element instanceof Map<?, ?> row) {
				if (! row.containsKey(attribute)) {
					throw new IllegalArgumentException(name + " of '" + attribute + "': a row has no field '" + attribute + "'");
				}
				value = row.get(attribute);
			}
			else {
				value = BindUtil.get(element, attribute);
			}
			if (value != null) {
				result.add(value);
			}
		}
		return result;
	}

	/**
	 * Returns the first value of a sum, a whole number as a {@code Long}.
	 *
	 * @param value the value
	 * @return the start of the sum
	 * @throws IllegalArgumentException when the value is no number a sum takes
	 */
	private static @Nonnull Object start(@Nonnull Object value) {
		if (isWhole(value)) {
			return Long.valueOf(((Number) value).longValue());
		}
		if ((value instanceof Decimal) || (value instanceof BigDecimal)) {
			return value;
		}
		throw new IllegalArgumentException("sum takes whole numbers or decimals, not a " + value.getClass().getName());
	}

	/**
	 * Tells whether a value is a whole number a sum adds as a {@code Long}.
	 *
	 * @param value the value
	 * @return {@code true} for an {@code Integer}, {@code Long}, {@code Short} or {@code Byte}
	 */
	private static boolean isWhole(@Nonnull Object value) {
		return (value instanceof Integer) || (value instanceof Long) || (value instanceof Short) || (value instanceof Byte);
	}

	/**
	 * Returns the time between two temporal values of the same type in a unit.
	 *
	 * @param name the function's name
	 * @param unit the unit
	 * @param from the first value
	 * @param to the second value
	 * @return the whole units, negative when {@code to} is before {@code from}
	 */
	private static long between(@Nonnull String name, @Nonnull ChronoUnit unit, @Nullable Object from, @Nullable Object to) {
		if ((from == null) || (to == null)) {
			throw new IllegalArgumentException(name + " takes two values, not null: guard them with `empty`");
		}
		Class<?> fromClass = from.getClass();
		Class<?> toClass = to.getClass();
		String fromName = fromClass.getName();
		if (! fromClass.equals(toClass)) {
			throw new IllegalArgumentException(name + " takes two values of one type, not a " + fromName + " and a " + toClass.getName());
		}
		Object a = local(from);
		Object b = local(to);
		boolean dated = (a instanceof LocalDate) || (a instanceof LocalDateTime);
		boolean timed = (a instanceof LocalDateTime) || (a instanceof LocalTime);
		boolean fits = unit.isDateBased() ? dated : timed;
		if ((! fits) || (! (a instanceof Temporal start)) || (! (b instanceof Temporal end))) {
			throw new IllegalArgumentException(name + " does not take a " + fromName);
		}
		return unit.between(start, end);
	}

	/**
	 * Returns the {@code java.time} form of a Skyve temporal value.
	 *
	 * @param value the value
	 * @return a {@code LocalDate} for a {@code DateOnly}, a {@code LocalTime} for a {@code TimeOnly}, a
	 * 			{@code LocalDateTime} for a {@code DateTime} or {@code Timestamp}, otherwise the value
	 */
	private static @Nonnull Object local(@Nonnull Object value) {
		if (value instanceof DateOnly date) {
			return date.toLocalDate();
		}
		if (value instanceof TimeOnly time) {
			return time.toLocalTime();
		}
		if (value instanceof DateTime dateTime) {
			return dateTime.toLocalDateTime();
		}
		if (value instanceof Timestamp timestamp) {
			return timestamp.toLocalDateTime();
		}
		return value;
	}

	/**
	 * Returns a number {@code format} takes as a {@code BigDecimal}.
	 *
	 * @param value the value
	 * @return the number, or {@code null} when it is no whole number or decimal
	 */
	private static @Nullable BigDecimal decimal(@Nonnull Object value) {
		if (value instanceof Decimal decimal) {
			return decimal.bigDecimalValue();
		}
		if (value instanceof BigDecimal decimal) {
			return decimal;
		}
		if (value instanceof BigInteger whole) {
			return new BigDecimal(whole);
		}
		return isWhole(value) ? BigDecimal.valueOf(((Number) value).longValue()) : null;
	}

	/**
	 * Returns the locale {@code format} uses.
	 *
	 * @return the thread's user's locale, or the default locale when there is no user or it has none
	 */
	private static @Nonnull Locale locale() {
		User user = AbstractPersistence.threadUser();
		Locale result = (user == null) ? null : user.getLocale();
		return (result == null) ? Locale.getDefault() : result;
	}
}
