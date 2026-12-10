package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.time.DateTimeException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.format.DateTimeFormatter;
import java.time.format.ResolverStyle;
import java.util.regex.Pattern;

import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.ConversionException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.Enumeration;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.domain.types.converters.geometry.GeometryConverter;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Converts attribute values between their Java types and the typed JSON values of the agent service's tools and the
 * conversation endpoint, with no coercion from display text.
 *
 * <p>By attribute type: text, memo, markup, colour and id are JSON strings; integer and long integer are JSON integers;
 * decimal2, decimal5 and decimal10 are JSON numbers written at the type's scale in plain notation ({@code 20.00} for a
 * decimal2), or on input also strings in plain decimal notation, with no more decimal places or significant digits than
 * the type holds (never rounded); boolean is a JSON boolean; date is {@code yyyy-MM-dd}, date-time and timestamp
 * {@code yyyy-MM-ddTHH:mm:ss} (Skyve's date-times and timestamps hold whole seconds: they clear the milliseconds when
 * made), and time {@code HH:mm:ss}, as strings; an enumeration is its code; an association is the related bean's
 * bizId; a geometry is its Well-Known Text, as Skyve's {@link GeometryConverter} reads and writes it. JSON {@code null}
 * clears any of them. Collections and inverses are not supported here (a membership widget's collection is set by the
 * engine with a list of bizIds). Content and images are not set from JSON: JSON {@code null} clears them, and only the
 * engine's {@code attach} sets one, to the {@link ContentId} of the file it stored.
 *
 * <p>Threading: thread-safe; stateless.
 */
public final class AgentValues {
	/** Plain decimal notation: an optional minus, digits and an optional fraction. */
	private static final Pattern PLAIN_DECIMAL = Pattern.compile("-?\\d+(\\.\\d+)?");
	/** Date-times and timestamps on the wire, strictly. */
	private static final DateTimeFormatter DATE_TIME = DateTimeFormatter.ofPattern("uuuu-MM-dd'T'HH:mm:ss")
																	.withResolverStyle(ResolverStyle.STRICT);
	/** Dates on the wire, strictly. */
	private static final DateTimeFormatter DATE = DateTimeFormatter.ofPattern("uuuu-MM-dd")
																	.withResolverStyle(ResolverStyle.STRICT);
	/** Geometries on the wire, as Well-Known Text. */
	private static final GeometryConverter GEOMETRY = new GeometryConverter();
	/** Times on the wire, strictly. */
	private static final DateTimeFormatter TIME = DateTimeFormatter.ofPattern("HH:mm:ss")
																	.withResolverStyle(ResolverStyle.STRICT);

	/**
	 * The id of a file the engine's {@code attach} has stored, as the value it sets a content or image field to. JSON
	 * never decodes to one, so that only {@code attach} sets such a field to anything but {@code null}.
	 *
	 * @param id the stored content's id; never {@code null}
	 */
	record ContentId(@Nonnull String id) {
		// a value only
	}

	/**
	 * Prevents instances: the conversions are static.
	 */
	private AgentValues() {
	}

	/**
	 * Indicates whether an attribute type holds a file, by its content id: content or image.
	 *
	 * @param type the attribute type; must not be {@code null}
	 * @return {@code true} for content and image
	 */
	public static boolean isContent(@Nonnull AttributeType type) {
		return (type == AttributeType.content) || (type == AttributeType.image);
	}

	/**
	 * Indicates whether values of an attribute type can be set and read.
	 *
	 * @param type the attribute type; must not be {@code null}
	 * @return {@code true} unless the type is a collection, inverse, content or image
	 */
	public static boolean isSupported(@Nonnull AttributeType type) {
		return switch (type) {
			case collection, inverseOne, inverseMany, content, image -> false;
			default -> true;
		};
	}

	/**
	 * Converts a JSON value to the attribute's Java type; for an association, to the bizId to resolve.
	 *
	 * @param attribute the attribute the binding resolves to; must not be {@code null}
	 * @param binding the binding, for the refusal's message; must not be {@code null}
	 * @param json the JSON value as read: a {@link String}, {@link Long}, {@link BigDecimal}, {@link Boolean} or
	 * 			{@code null}; or for content or an image, the {@link ContentId} of a file {@code attach} stored
	 * @return the typed value, a bizId {@link String} for an association, a content id {@link String} for content or
	 * 			an image, or {@code null} to clear
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} for an unsupported type, or for content or an image set to
	 * 			anything but {@code null} or a stored file's id, or
	 * 			{@value AgentRefusal#TYPE_MISMATCH} for a value of the wrong JSON type or format, or a decimal with more
	 * 			places or significant digits than its type holds; its message quotes the value
	 */
	public static @Nullable Object decode(@Nonnull Attribute attribute, @Nonnull String binding, @Nullable Object json) {
		AttributeType type = attribute.getAttributeType();
		if (isContent(type)) {
			if (json instanceof ContentId contentId) {
				return contentId.id();
			}
			if (json == null) {
				return null;
			}
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED,
									binding + " is a " + type + " field: attach a file to it, or set it to null to clear it");
		}
		if (! isSupported(type)) {
			// phase 0's conversation endpoint answered this message, which its clients may match
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is a " + type + ", which a conversation cannot set yet");
		}
		if (json == null) {
			return null;
		}
		Object result = switch (type) {
			case text, memo, markup, colour, id, association -> (json instanceof String) ? json : null;
			case integer -> integer(json);
			case longInteger -> (json instanceof Long) ? json : null;
			case decimal2, decimal5, decimal10 -> decimal(type, json);
			case bool -> (json instanceof Boolean) ? json : null;
			case date, dateTime, timestamp, time -> temporal(type, json);
			case enumeration -> (json instanceof String code) ? enumeration(attribute.getImplementingType(), code) : null;
			case geometry -> (json instanceof String wkt) ? geometry(wkt) : null;
			default -> null;
		};
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH, binding + " is a " + type + " and cannot take " + json);
		}
		return result;
	}

	/**
	 * Reads an integer from a JSON integer in the range of an {@code int}.
	 *
	 * @param json the JSON value; must not be {@code null}
	 * @return the integer, or {@code null} if the value is not such an integer
	 */
	private static @Nullable Integer integer(@Nonnull Object json) {
		if (json instanceof Long number) {
			long value = number.longValue();
			if ((value >= Integer.MIN_VALUE) && (value <= Integer.MAX_VALUE)) {
				return Integer.valueOf((int) value);
			}
		}
		return null;
	}

	/**
	 * Returns the decimal places a decimal type keeps, as its Skyve type keeps them.
	 *
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @return the scale: 2, 5 or 10
	 * @throws IllegalArgumentException if the type is not a decimal type
	 */
	static int scale(@Nonnull AttributeType type) {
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
	private static int precision(@Nonnull AttributeType type) {
		return switch (type) {
			case decimal2 -> Decimal2.PRECISION;
			case decimal5 -> Decimal5.PRECISION;
			case decimal10 -> Decimal10.PRECISION;
			default -> throw new IllegalArgumentException(type + " is not a decimal type");
		};
	}

	/**
	 * Reads a decimal of a decimal type exactly, never rounding: from a JSON number or a string in plain decimal
	 * notation, with no more decimal places than the type keeps ({@link #scale(AttributeType)}) and no more significant
	 * digits than it holds. A number with an exponent that leaves a negative scale is refused before it is expanded.
	 *
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @param json the JSON value; must not be {@code null}
	 * @return the decimal, or {@code null} if the value is not such a decimal
	 */
	private static @Nullable Decimal decimal(@Nonnull AttributeType type, @Nonnull Object json) {
		BigDecimal value = bigDecimal(json);
		return ((value != null) && fits(value, scale(type), precision(type))) ? decimal(type, value) : null;
	}

	/**
	 * Makes a decimal of a decimal type, at the type's scale.
	 *
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @param value the value, with no more places than the type keeps; must not be {@code null}
	 * @return a {@link Decimal2}, {@link Decimal5} or {@link Decimal10}; never {@code null}
	 */
	private static @Nonnull Decimal decimal(@Nonnull AttributeType type, @Nonnull BigDecimal value) {
		return switch (type) {
			case decimal2 -> new Decimal2(value);
			case decimal5 -> new Decimal5(value);
			default -> new Decimal10(value);
		};
	}

	/**
	 * Indicates whether a decimal fits a decimal type without rounding.
	 *
	 * @param value the decimal; must not be {@code null}
	 * @param scale the most decimal places the type keeps
	 * @param precision the most significant digits the type holds
	 * @return {@code true} if the value's scale is from 0 to {@code scale} and its precision at most {@code precision}
	 */
	private static boolean fits(@Nonnull BigDecimal value, int scale, int precision) {
		int valueScale = value.scale();
		return (valueScale >= 0) && (valueScale <= scale) && (value.precision() <= precision);
	}

	/**
	 * Reads a date, date-time, timestamp or time from its string on the wire, strictly.
	 *
	 * @param type the temporal type; must be {@code date}, {@code dateTime}, {@code timestamp} or {@code time}
	 * @param json the JSON value; must not be {@code null}
	 * @return the value, or {@code null} if the value is not a string in the type's format, or is a date that a Skyve
	 * 			date cannot hold (a year so far off that its milliseconds overflow a {@code long})
	 */
	private static @Nullable Object temporal(@Nonnull AttributeType type, @Nonnull Object json) {
		if (! (json instanceof String string)) {
			return null;
		}
		try {
			return switch (type) {
				case date -> new DateOnly(LocalDate.parse(string, DATE));
				case dateTime -> new DateTime(LocalDateTime.parse(string, DATE_TIME));
				case timestamp -> new Timestamp(LocalDateTime.parse(string, DATE_TIME));
				default -> new TimeOnly(LocalTime.parse(string, TIME));
			};
		}
		catch (@SuppressWarnings("unused") DateTimeException | ArithmeticException e) {
			return null;
		}
	}

	/**
	 * Converts an attribute's Java value to its JSON value.
	 *
	 * <p>A decimal is answered as a {@link Decimal} of its type, whose text (and so what
	 * {@link org.skyve.util.JSON#marshall(Object)} writes) is the number at the type's scale in plain notation:
	 * {@code 20.00} for a decimal2, {@code 0.0000000000} for a decimal10 zero, where a {@link BigDecimal} would write
	 * {@code 0E-10}.
	 *
	 * @param type the attribute's type; must be supported (see {@link #isSupported(AttributeType)})
	 * @param value the value, or {@code null}; a decimal may be any {@link Number}
	 * @return the JSON value: a {@link String}, {@link Number} or {@link Boolean}, or {@code null}
	 * @throws IllegalStateException if a decimal has more places than its type keeps, which it would lose
	 */
	public static @Nullable Object encode(@Nonnull AttributeType type, @Nullable Object value) {
		if (value == null) {
			return null;
		}
		return switch (type) {
			case decimal2, decimal5, decimal10 -> atScale(type, (Number) value);
			case date -> ((DateOnly) value).toLocalDate().format(DATE);
			case dateTime -> ((DateTime) value).toLocalDateTime().format(DATE_TIME);
			case timestamp -> ((Timestamp) value).toLocalDateTime().format(DATE_TIME);
			case time -> ((TimeOnly) value).toLocalTime().format(TIME);
			case enumeration -> code(value);
			case association -> ((Bean) value).getBizId();
			case geometry -> GEOMETRY.toDisplayValue((Geometry) value);
			default -> value;
		};
	}

	/**
	 * Reads a geometry from its Well-Known Text, as Skyve's {@link GeometryConverter} reads it.
	 *
	 * @param wkt the text; must not be {@code null}
	 * @return the geometry, or {@code null} if the text is not WKT
	 */
	private static @Nullable Geometry geometry(@Nonnull String wkt) {
		try {
			return GEOMETRY.fromDisplayValue(wkt);
		}
		catch (@SuppressWarnings("unused") ConversionException e) {
			return null;
		}
	}

	/**
	 * Returns a decimal at its type's scale, exactly.
	 *
	 * @param type the decimal type; must be {@code decimal2}, {@code decimal5} or {@code decimal10}
	 * @param value the value; must not be {@code null}
	 * @return the value as a {@link Decimal2}, {@link Decimal5} or {@link Decimal10}; never {@code null}
	 * @throws IllegalStateException if the value has more places than the type keeps
	 */
	private static @Nonnull Decimal atScale(@Nonnull AttributeType type, @Nonnull Number value) {
		BigDecimal decimal = (value instanceof Decimal skyveDecimal) ? skyveDecimal.bigDecimalValue() : new BigDecimal(value.toString());
		BigDecimal scaled;
		try {
			scaled = decimal.setScale(scale(type));
		}
		catch (ArithmeticException e) {
			throw new IllegalStateException("A " + type + " value has more decimal places than its type keeps", e);
		}
		return decimal(type, scaled);
	}

	/**
	 * Converts a value whose attribute is not known (a list's expression column, or an implicit attribute) to its JSON
	 * value by its Java type, as {@link #encode(AttributeType, Object)} converts an attribute of the matching type; a
	 * value of any other type (such as a JDBC date an expression computes) is its {@code toString()}.
	 *
	 * @param value the value, or {@code null}
	 * @return the JSON value: a {@link String}, {@link Number} or {@link Boolean}, or {@code null}
	 */
	public static @Nullable Object encodeByJavaType(@Nullable Object value) {
		if ((value == null) || (value instanceof String) || (value instanceof Number) || (value instanceof Boolean)) {
			return value;
		}
		AttributeType type = null;
		if (value instanceof DateOnly) {
			type = AttributeType.date;
		}
		else if (value instanceof DateTime) {
			type = AttributeType.dateTime;
		}
		else if (value instanceof Timestamp) {
			type = AttributeType.timestamp;
		}
		else if (value instanceof TimeOnly) {
			type = AttributeType.time;
		}
		else if (value instanceof Enumeration) {
			type = AttributeType.enumeration;
		}
		else if (value instanceof Bean) {
			type = AttributeType.association;
		}
		return (type == null) ? value.toString() : encode(type, value);
	}

	/**
	 * Returns the code a value has on the wire and in a domain: an enumeration's code, else the value's text.
	 *
	 * @param value the value; must not be {@code null}
	 * @return the code; never {@code null}
	 */
	public static @Nonnull String code(@Nonnull Object value) {
		return (value instanceof Enumeration enumeration) ? enumeration.toCode() : value.toString();
	}

	/**
	 * Reads a decimal from a JSON number or a string in plain decimal notation.
	 *
	 * @param json the JSON value; must not be {@code null}
	 * @return the decimal, or {@code null} if the value is neither
	 */
	private static @Nullable BigDecimal bigDecimal(@Nonnull Object json) {
		if (json instanceof BigDecimal decimal) {
			return decimal;
		}
		if (json instanceof Long number) {
			return BigDecimal.valueOf(number.longValue());
		}
		if ((json instanceof String string) && PLAIN_DECIMAL.matcher(string).matches()) {
			return new BigDecimal(string);
		}
		return null;
	}

	/**
	 * Finds the enumeration value with a code, exactly.
	 *
	 * <p>Complexity: O(v) time, where v is the number of values of the enumeration.
	 *
	 * @param type the enumeration's implementing type; must not be {@code null}
	 * @param code the code; must not be {@code null}
	 * @return the value, the code itself for an enumeration with no generated type, or {@code null} if no value has
	 * 			the code
	 */
	private static @Nullable Object enumeration(@Nonnull Class<?> type, @Nonnull String code) {
		Object[] values = type.getEnumConstants();
		if (values == null) {
			return (String.class.equals(type)) ? code : null;
		}
		for (Object value : values) {
			if ((value instanceof Enumeration enumeration) && code.equals(enumeration.toCode())) {
				return value;
			}
		}
		return null;
	}
}
