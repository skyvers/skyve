package org.skyve.impl.metadata.repository.task;

import java.math.BigDecimal;
import java.time.DateTimeException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.format.DateTimeFormatter;
import java.time.format.ResolverStyle;
import java.util.regex.Pattern;

import org.skyve.domain.messages.ConversionException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.domain.types.converters.geometry.GeometryConverter;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reads a value written as text for the attribute types that the agent wire carries as a string and converts by the
 * attribute: decimals in plain notation, dates, times, date-times, timestamps, and geometries as Well-Known Text. The
 * runner's converter ({@code AgentValues} in skyve-web) and the task validator read such text with the same rules, so
 * that a task's plain literal (D-D) or input default that validates is one a run accepts, and the other way round.
 *
 * <p>The rules: a decimal is {@code -?digits(.digits)?} with no more places than the type keeps and no more significant
 * digits than it holds, never rounded; a date is {@code uuuu-MM-dd}, a time {@code HH:mm:ss}, a date-time and a
 * timestamp {@code uuuu-MM-dd'T'HH:mm:ss}, read strictly, and a date that a Skyve date cannot hold (its milliseconds
 * overflow a {@code long}) is refused; a geometry is text that {@link GeometryConverter} reads.
 *
 * <p>Threading: thread-safe; stateless.
 */
public final class TaskLiterals {
	/** How each type's text is written, for a problem's message. */
	public static final String FORMATS = "dates as 2026-12-31, times as 13:45:00, date-times as 2026-12-31T13:45:00, " +
											"decimals as 12.50 with no more places than the type keeps, " +
											"geometries as Well-Known Text such as POINT (1 2)";
	/** Plain decimal notation: an optional minus, digits and an optional fraction. */
	public static final Pattern PLAIN_DECIMAL = Pattern.compile("-?\\d+(\\.\\d+)?");
	/** Dates, strictly. */
	public static final DateTimeFormatter DATE = DateTimeFormatter.ofPattern("uuuu-MM-dd").withResolverStyle(ResolverStyle.STRICT);
	/** Times, strictly. */
	public static final DateTimeFormatter TIME = DateTimeFormatter.ofPattern("HH:mm:ss").withResolverStyle(ResolverStyle.STRICT);
	/** Date-times and timestamps, strictly. */
	public static final DateTimeFormatter DATE_TIME = DateTimeFormatter.ofPattern("uuuu-MM-dd'T'HH:mm:ss").withResolverStyle(ResolverStyle.STRICT);
	/** Geometries, as Well-Known Text. */
	private static final GeometryConverter GEOMETRY = new GeometryConverter();

	/**
	 * Prevents construction: the readers are static.
	 */
	private TaskLiterals() {
		// static
	}

	/**
	 * Returns whether a type's values are written as text that {@link #decode(AttributeType, String)} reads.
	 *
	 * @param type the attribute type; never {@code null}
	 * @return {@code true} for decimal2, decimal5, decimal10, date, time, dateTime, timestamp and geometry
	 */
	public static boolean converts(@Nonnull AttributeType type) {
		return switch (type) {
			case decimal2, decimal5, decimal10, date, time, dateTime, timestamp, geometry -> true;
			default -> false;
		};
	}

	/**
	 * Reads a value of a type from its text.
	 *
	 * @param type the attribute type; never {@code null}
	 * @param text the text; never {@code null}
	 * @return a {@link Decimal2}, {@link Decimal5}, {@link Decimal10}, {@link DateOnly}, {@link TimeOnly},
	 * 			{@link DateTime}, {@link Timestamp} or geometry; or {@code null} if the text is not one of the type, or
	 * 			the type is not one {@link #converts(AttributeType)}
	 */
	public static @Nullable Object decode(@Nonnull AttributeType type, @Nonnull String text) {
		try {
			return switch (type) {
				case decimal2, decimal5, decimal10 -> decimal(type, text);
				case date -> new DateOnly(LocalDate.parse(text, DATE));
				case time -> new TimeOnly(LocalTime.parse(text, TIME));
				case dateTime -> new DateTime(LocalDateTime.parse(text, DATE_TIME));
				case timestamp -> new Timestamp(LocalDateTime.parse(text, DATE_TIME));
				case geometry -> GEOMETRY.fromDisplayValue(text);
				default -> null;
			};
		}
		catch (@SuppressWarnings("unused") DateTimeException | ArithmeticException | ConversionException e) {
			return null;
		}
	}

	/**
	 * Returns the decimal places a decimal type keeps, as its Skyve type keeps them.
	 *
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @return the scale: 2, 5 or 10
	 * @throws IllegalArgumentException if the type is not a decimal type
	 */
	public static int scale(@Nonnull AttributeType type) {
		return switch (type) {
			case decimal2 -> Decimal2.ZERO.scale();
			case decimal5 -> Decimal5.ZERO.scale();
			case decimal10 -> Decimal10.ZERO.scale();
			default -> throw new IllegalArgumentException(type + " is not a decimal type");
		};
	}

	/**
	 * Returns the significant digits a decimal type holds, as its Skyve type holds them.
	 *
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @return the precision: 20, 23 or 28
	 * @throws IllegalArgumentException if the type is not a decimal type
	 */
	public static int precision(@Nonnull AttributeType type) {
		return switch (type) {
			case decimal2 -> Decimal2.PRECISION;
			case decimal5 -> Decimal5.PRECISION;
			case decimal10 -> Decimal10.PRECISION;
			default -> throw new IllegalArgumentException(type + " is not a decimal type");
		};
	}

	/**
	 * Returns whether a decimal fits a decimal type without rounding.
	 *
	 * @param value the decimal; never {@code null}
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @return {@code true} if the value's scale is from 0 to the type's and its precision at most the type's
	 */
	public static boolean fits(@Nonnull BigDecimal value, @Nonnull AttributeType type) {
		int valueScale = value.scale();
		return (valueScale >= 0) && (valueScale <= scale(type)) && (value.precision() <= precision(type));
	}

	/**
	 * Reads a decimal of a decimal type from plain notation, exactly.
	 *
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @param text the text; never {@code null}
	 * @return the decimal at the type's scale, or {@code null} if the text is not plain notation or does not fit
	 */
	private static @Nullable Object decimal(@Nonnull AttributeType type, @Nonnull String text) {
		if (! PLAIN_DECIMAL.matcher(text).matches()) {
			return null;
		}
		BigDecimal value = new BigDecimal(text);
		if (! fits(value, type)) {
			return null;
		}
		return switch (type) {
			case decimal2 -> new Decimal2(value);
			case decimal5 -> new Decimal5(value);
			default -> new Decimal10(value);
		};
	}
}
