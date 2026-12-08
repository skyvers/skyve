package org.skyve.impl.web.service.conversation;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;
import java.util.regex.Pattern;

import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.Enumeration;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Converts attribute values between their Java types and the typed JSON values of the conversation endpoint, with no
 * coercion from display text.
 *
 * <p>By attribute type: text, memo, markup, colour and id are JSON strings; integer and long integer are JSON integers;
 * decimal2, decimal5 and decimal10 are JSON numbers, or on input also strings in plain decimal notation; boolean is a
 * JSON boolean; date is {@code yyyy-MM-dd}, date-time and timestamp {@code yyyy-MM-ddTHH:mm:ss}, and time
 * {@code HH:mm:ss}, as strings; an enumeration is its code; an association is the related bean's bizId. JSON
 * {@code null} clears any of them. Collections, inverses, content, images and geometry are not supported.
 *
 * <p>Threading: thread-safe; stateless.
 */
final class ConversationValues {
	/** The reason code of a value of the wrong JSON type or format. */
	static final String TYPE_MISMATCH = "typeMismatch";
	/** The reason code of an attribute type the engine does not support. */
	static final String UNSUPPORTED = "unsupported";

	/** Plain decimal notation: an optional minus, digits and an optional fraction. */
	private static final Pattern PLAIN_DECIMAL = Pattern.compile("-?\\d+(\\.\\d+)?");
	/** Date-times and timestamps on the wire, strictly. */
	private static final DateTimeFormatter DATE_TIME = DateTimeFormatter.ofPattern("uuuu-MM-dd'T'HH:mm:ss")
																	.withResolverStyle(ResolverStyle.STRICT);
	/** Dates on the wire, strictly. */
	private static final DateTimeFormatter DATE = DateTimeFormatter.ofPattern("uuuu-MM-dd")
																	.withResolverStyle(ResolverStyle.STRICT);
	/** Times on the wire, strictly. */
	private static final DateTimeFormatter TIME = DateTimeFormatter.ofPattern("HH:mm:ss")
																	.withResolverStyle(ResolverStyle.STRICT);

	private ConversationValues() {
		// static only
	}

	/**
	 * Indicates whether values of an attribute type can be set and read.
	 *
	 * @param type the attribute type; must not be {@code null}
	 * @return {@code true} unless the type is a collection, inverse, content, image or geometry
	 */
	static boolean isSupported(@Nonnull AttributeType type) {
		return switch (type) {
			case collection, inverseOne, inverseMany, content, image, geometry -> false;
			default -> true;
		};
	}

	/**
	 * Converts a JSON value to the attribute's Java type; for an association, to the bizId to resolve.
	 *
	 * @param attribute the attribute the binding resolves to; must not be {@code null}
	 * @param binding the binding, for the refusal's message; must not be {@code null}
	 * @param json the JSON value as read: a {@link String}, {@link Long}, {@link BigDecimal}, {@link Boolean} or
	 * 			{@code null}
	 * @return the typed value, a bizId {@link String} for an association, or {@code null} to clear
	 * @throws ConversationRefusal {@value #UNSUPPORTED} for an unsupported type, or {@value #TYPE_MISMATCH} for a value
	 * 			of the wrong JSON type or format
	 */
	@SuppressWarnings("java:S3776") // one arm per attribute type
	static @Nullable Object decode(@Nonnull Attribute attribute, @Nonnull String binding, @Nullable Object json) {
		AttributeType type = attribute.getAttributeType();
		if (! isSupported(type)) {
			throw ConversationRefusal.unprocessable(UNSUPPORTED, binding + " is a " + type + ", which a conversation cannot set yet");
		}
		if (json == null) {
			return null;
		}
		try {
			switch (type) {
				case text, memo, markup, colour, id, association:
					if (json instanceof String string) {
						return string;
					}
					break;
				case integer:
					if ((json instanceof Long number) && (number.longValue() >= Integer.MIN_VALUE) && (number.longValue() <= Integer.MAX_VALUE)) {
						return Integer.valueOf(number.intValue());
					}
					break;
				case longInteger:
					if (json instanceof Long number) {
						return number;
					}
					break;
				case decimal2, decimal5, decimal10:
					BigDecimal decimal = decimal(json);
					if (decimal != null) {
						if (type == AttributeType.decimal2) {
							return new Decimal2(decimal);
						}
						return (type == AttributeType.decimal5) ? new Decimal5(decimal) : new Decimal10(decimal);
					}
					break;
				case bool:
					if (json instanceof Boolean bool) {
						return bool;
					}
					break;
				case date:
					if (json instanceof String string) {
						return new DateOnly(LocalDate.parse(string, DATE));
					}
					break;
				case dateTime:
					if (json instanceof String string) {
						return new DateTime(LocalDateTime.parse(string, DATE_TIME));
					}
					break;
				case timestamp:
					if (json instanceof String string) {
						return new Timestamp(LocalDateTime.parse(string, DATE_TIME));
					}
					break;
				case time:
					if (json instanceof String string) {
						return new TimeOnly(LocalTime.parse(string, TIME));
					}
					break;
				case enumeration:
					if (json instanceof String code) {
						Object result = enumeration(attribute.getImplementingType(), code);
						if (result != null) {
							return result;
						}
					}
					break;
				default:
					break;
			}
		}
		catch (@SuppressWarnings("unused") DateTimeParseException e) {
			// refused below
		}
		throw ConversationRefusal.unprocessable(TYPE_MISMATCH, binding + " is a " + type + " and cannot take " + json);
	}

	/**
	 * Converts an attribute's Java value to its JSON value.
	 *
	 * @param type the attribute's type; must be supported (see {@link #isSupported(AttributeType)})
	 * @param value the value, or {@code null}
	 * @return the JSON value: a {@link String}, {@link Number} or {@link Boolean}, or {@code null}
	 */
	static @Nullable Object encode(@Nonnull AttributeType type, @Nullable Object value) {
		if (value == null) {
			return null;
		}
		return switch (type) {
			case decimal2, decimal5, decimal10 -> ((Decimal) value).bigDecimalValue();
			case date -> ((DateOnly) value).toLocalDate().format(DATE);
			case dateTime -> ((DateTime) value).toLocalDateTime().format(DATE_TIME);
			case timestamp -> ((Timestamp) value).toLocalDateTime().format(DATE_TIME);
			case time -> ((TimeOnly) value).toLocalTime().format(TIME);
			case enumeration -> (value instanceof Enumeration enumeration) ? enumeration.toCode() : value.toString();
			case association -> ((Bean) value).getBizId();
			default -> value;
		};
	}

	/**
	 * Reads a decimal from a JSON number or a string in plain decimal notation.
	 *
	 * @param json the JSON value; must not be {@code null}
	 * @return the decimal, or {@code null} if the value is neither
	 */
	private static @Nullable BigDecimal decimal(@Nonnull Object json) {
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
