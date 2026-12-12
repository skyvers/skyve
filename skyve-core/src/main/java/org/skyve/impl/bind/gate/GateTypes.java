package org.skyve.impl.bind.gate;

import java.math.BigInteger;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;

import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Sorts the gate's types into the kinds its rules are written for, treating a {@link GateType.Value} and the
 * {@link GateType.Java} type EL gives it as one kind, and names types for messages.
 *
 * <p>Threading: thread-safe; stateless.
 */
final class GateTypes {
	/**
	 * The kinds the gate's type rules are written for.
	 */
	enum Kind {
		/** Text, memo, markup, colour, id, and {@code String}. */
		TEXT,
		/** A content or image attribute: a content id. */
		CONTENT,
		/** Integer, long integer, and Java's whole-number types. */
		WHOLE,
		/** A Skyve decimal: decimal2, decimal5 or decimal10. */
		DECIMAL,
		/** A binary {@code Double} or {@code Float}: a geometry's measure. */
		MEASURE,
		/** A boolean. */
		BOOL,
		/** An enumeration, or a Java enum such as {@code DayOfWeek}. */
		ENUM,
		/** A Skyve date, time, date-time or timestamp. */
		TEMPORAL,
		/** A {@code LocalDate}, {@code LocalDateTime} or {@code LocalTime}. */
		JAVA_TIME,
		/** A geometry. */
		GEOMETRY,
		/** A bean of a document (an association or an inverse one). */
		BEAN,
		/** A list of beans (a collection or an inverse many). */
		BEANS,
		/** The task mode's {@code bean}, or one row of a task collection. */
		ROW,
		/** A task collection's rows. */
		ROWS,
		/** An enumeration's or a {@code Decimal} class's name. */
		STATICS,
		/** See {@link GateType#UNTYPED}. */
		UNTYPED,
		/** See {@link GateType#UNKNOWN}. */
		UNKNOWN,
		/** See {@link GateType#NULL}. */
		NULL,
		/** Any other Java type, such as the user, a map or an optimistic lock. */
		OTHER
	}

	/**
	 * Disallows instances: the type helpers are static.
	 */
	private GateTypes() {
	}

	/**
	 * Returns a type's kind.
	 *
	 * @param type the type
	 * @return the kind
	 */
	static @Nonnull Kind kind(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			return kind(value.type());
		}
		if (type instanceof GateType.Java java) {
			return kind(java.type());
		}
		if (type instanceof GateType.Beans beans) {
			return beans.many() ? Kind.BEANS : Kind.BEAN;
		}
		if (type instanceof GateType.Fields fields) {
			return fields.many() ? Kind.ROWS : Kind.ROW;
		}
		if (type instanceof GateType.Statics) {
			return Kind.STATICS;
		}
		if (type instanceof GateType.Untyped) {
			return Kind.UNTYPED;
		}
		return (type instanceof GateType.Unknown) ? Kind.UNKNOWN : Kind.NULL;
	}

	/**
	 * Returns the kind of an attribute type's value.
	 *
	 * @param type the attribute type
	 * @return the kind; {@link Kind#OTHER} for a reference, which is never a {@link GateType.Value}
	 */
	private static @Nonnull Kind kind(@Nonnull AttributeType type) {
		return switch (type) {
			case text, memo, markup, colour, id -> Kind.TEXT;
			case content, image -> Kind.CONTENT;
			case integer, longInteger -> Kind.WHOLE;
			case decimal2, decimal5, decimal10 -> Kind.DECIMAL;
			case bool -> Kind.BOOL;
			case enumeration -> Kind.ENUM;
			case date, time, dateTime, timestamp -> Kind.TEMPORAL;
			case geometry -> Kind.GEOMETRY;
			case association, inverseOne, collection, inverseMany -> Kind.OTHER;
		};
	}

	/**
	 * Returns the kind of a Java type.
	 *
	 * @param type the class, never a primitive
	 * @return the kind
	 */
	private static @Nonnull Kind kind(@Nonnull Class<?> type) {
		Kind result = Kind.OTHER;
		if (String.class.equals(type)) {
			result = Kind.TEXT;
		}
		else if (Integer.class.equals(type) || Long.class.equals(type) || Short.class.equals(type) ||
					Byte.class.equals(type) || BigInteger.class.equals(type)) {
			result = Kind.WHOLE;
		}
		else if (decimalScale(type) > 0) {
			result = Kind.DECIMAL;
		}
		else if (Double.class.equals(type) || Float.class.equals(type)) {
			result = Kind.MEASURE;
		}
		else if (Boolean.class.equals(type)) {
			result = Kind.BOOL;
		}
		else if (temporal(type) != null) {
			result = Kind.TEMPORAL;
		}
		else if (LocalDate.class.equals(type) || LocalDateTime.class.equals(type) || LocalTime.class.equals(type)) {
			result = Kind.JAVA_TIME;
		}
		else if (Geometry.class.isAssignableFrom(type)) {
			result = Kind.GEOMETRY;
		}
		else if (type.isEnum()) {
			result = Kind.ENUM;
		}
		return result;
	}

	/**
	 * Returns the scale of a Skyve decimal type.
	 *
	 * @param type the type
	 * @return 2, 5 or 10, or 0 when the type is no Skyve decimal
	 */
	static int decimalScale(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			return switch (value.type()) {
				case decimal2 -> 2;
				case decimal5 -> 5;
				case decimal10 -> 10;
				default -> 0;
			};
		}
		return (type instanceof GateType.Java java) ? decimalScale(java.type()) : 0;
	}

	/**
	 * Returns the scale of a Skyve decimal class.
	 *
	 * @param type the class
	 * @return 2, 5 or 10, or 0 when it is no Skyve decimal
	 */
	static int decimalScale(@Nonnull Class<?> type) {
		if (Decimal2.class.equals(type)) {
			return 2;
		}
		if (Decimal5.class.equals(type)) {
			return 5;
		}
		return Decimal10.class.equals(type) ? 10 : 0;
	}

	/**
	 * Returns the Skyve decimal type of a scale, as an attribute type.
	 *
	 * @param scale 2, 5 or 10
	 * @return {@code decimal2}, {@code decimal5} or {@code decimal10}
	 */
	static @Nonnull AttributeType decimalType(int scale) {
		if (scale <= 2) {
			return AttributeType.decimal2;
		}
		return (scale <= 5) ? AttributeType.decimal5 : AttributeType.decimal10;
	}

	/**
	 * Returns the attribute type of a Skyve temporal type.
	 *
	 * @param type the type
	 * @return {@code date}, {@code time}, {@code dateTime} or {@code timestamp}, or {@code null} when the type is no Skyve
	 * 			temporal type
	 */
	static @Nullable AttributeType temporal(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			AttributeType result = value.type();
			return (kind(result) == Kind.TEMPORAL) ? result : null;
		}
		return (type instanceof GateType.Java java) ? temporal(java.type()) : null;
	}

	/**
	 * Returns the attribute type of a Skyve temporal class.
	 *
	 * @param type the class
	 * @return the attribute type, or {@code null} when the class is no Skyve temporal type
	 */
	private static @Nullable AttributeType temporal(@Nonnull Class<?> type) {
		if (DateOnly.class.equals(type)) {
			return AttributeType.date;
		}
		if (TimeOnly.class.equals(type)) {
			return AttributeType.time;
		}
		if (DateTime.class.equals(type)) {
			return AttributeType.dateTime;
		}
		return Timestamp.class.equals(type) ? AttributeType.timestamp : null;
	}

	/**
	 * Returns the gate's type of a Java class that a method or function gives: a Skyve decimal, temporal or geometry as
	 * the {@link GateType.Value} of its attribute type, a {@code String}, a whole number or a boolean as its
	 * {@link GateType.Java} type, and any other class as its {@code Java} type.
	 *
	 * @param type the class, a primitive as its wrapper
	 * @return the type
	 */
	static @Nonnull GateType of(@Nonnull Class<?> type) {
		GateType java = GateType.of(type);
		Class<?> wrapped = ((GateType.Java) java).type();
		int scale = decimalScale(wrapped);
		if (scale > 0) {
			return new GateType.Value(decimalType(scale), null);
		}
		AttributeType temporal = temporal(wrapped);
		if (temporal != null) {
			return new GateType.Value(temporal, null);
		}
		if (Geometry.class.isAssignableFrom(wrapped)) {
			return new GateType.Value(AttributeType.geometry, null);
		}
		return java;
	}

	/**
	 * Returns the Java class of a {@code java.time} type.
	 *
	 * @param type the type
	 * @return {@code LocalDate}, {@code LocalDateTime} or {@code LocalTime}, or {@code null} when it is none of them
	 */
	static @Nullable Class<?> javaTime(@Nonnull GateType type) {
		return ((type instanceof GateType.Java java) && (kind(type) == Kind.JAVA_TIME)) ? java.type() : null;
	}

	/**
	 * Tells whether two values of a kind are of the same type, so that they compare and join: the same Skyve decimal
	 * scale, the same temporal type, the same enumeration, the same document.
	 *
	 * @param a one type
	 * @param b the other, of the same kind
	 * @return {@code true} when they are the same type
	 */
	static boolean same(@Nonnull GateType a, @Nonnull GateType b) {
		return switch (kind(a)) {
			case DECIMAL -> decimalScale(a) == decimalScale(b);
			case TEMPORAL -> temporal(a) == temporal(b);
			case JAVA_TIME -> javaTime(a) == javaTime(b);
			case ENUM -> enumName(a).equals(enumName(b));
			case BEAN, BEANS -> ((GateType.Beans) a).document() == ((GateType.Beans) b).document();
			default -> true;
		};
	}

	/**
	 * Returns the name of an enumeration type: its enumeration's Java name, or its Java enum's simple name.
	 *
	 * @param type an enumeration type
	 * @return the name
	 */
	static @Nonnull String enumName(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			Enumeration enumeration = value.enumeration();
			return (enumeration == null) ? "" : enumeration.toJavaIdentifier();
		}
		return (type instanceof GateType.Java java) ? java.type().getSimpleName() : "";
	}

	/**
	 * Names a type for a message, such as {@code decimal2}, {@code text}, {@code LocalDate}, {@code a list of
	 * admin.Contact} or {@code an untyped value}.
	 *
	 * @param type the type
	 * @return the name
	 */
	static @Nonnull String describe(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			return describeValue(value);
		}
		if (type instanceof GateType.Java java) {
			return describe(java.type());
		}
		if (type instanceof GateType.Beans beans) {
			Document document = beans.document();
			String name = document.getOwningModuleName() + '.' + document.getName();
			return beans.many() ? "a list of " + name : "a " + name;
		}
		if (type instanceof GateType.Fields fields) {
			return fields.many() ? "a list of rows" : "the view's fields";
		}
		if (type instanceof GateType.Statics statics) {
			String name = statics.name();
			return (statics.enumeration() == null) ? "the class " + name : "the enumeration " + name;
		}
		if (type instanceof GateType.Untyped) {
			return "an untyped value";
		}
		return (type instanceof GateType.Unknown) ? "an unknown value" : "null";
	}

	/**
	 * Names an attribute value's type for a message, such as {@code decimal2} or {@code enumeration Status}.
	 *
	 * @param value the type
	 * @return the name
	 */
	private static @Nonnull String describeValue(@Nonnull GateType.Value value) {
		AttributeType attributeType = value.type();
		if (attributeType == AttributeType.enumeration) {
			String name = enumName(value);
			return name.isEmpty() ? "enumeration" : "enumeration " + name;
		}
		return attributeType.name();
	}

	/**
	 * Names a Java type for a message.
	 *
	 * @param type the class
	 * @return {@code text} for a {@code String}, {@code whole number} for {@code Long} and {@code Integer},
	 * 			{@code boolean} for a {@code Boolean}, {@code double} for a binary measure, and otherwise the simple name
	 */
	private static @Nonnull String describe(@Nonnull Class<?> type) {
		int scale = decimalScale(type);
		if (scale > 0) {
			return "decimal" + scale;
		}
		AttributeType temporal = temporal(type);
		if (temporal != null) {
			return temporal.name();
		}
		return switch (kind(type)) {
			case TEXT -> "text";
			case WHOLE -> "whole number";
			case BOOL -> "boolean";
			case MEASURE -> "double";
			case GEOMETRY -> "geometry";
			default -> type.getSimpleName();
		};
	}

	/**
	 * Tells whether a whole-number argument reaches a whole parameter without wrapping, as EL narrows a whole number by
	 * dropping its high bits. Only a literal, or a negated one, is checked: it must be within the parameter's range. Any
	 * other whole number is accepted, such as a {@code long} attribute, {@code Long} arithmetic or {@code size(...)}, as
	 * the evaluator refuses a value beyond the parameter's range when it runs, before EL narrows it.
	 *
	 * @param parameter the parameter's class, boxed: {@code Byte}, {@code Short}, {@code Integer}, {@code Long} or
	 * 			{@code BigInteger}
	 * @param node the argument
	 * @return {@code false} for a literal beyond the parameter's range
	 */
	static boolean wholeFits(@Nonnull Class<?> parameter, @Nonnull Node node) {
		BigInteger literal = wholeLiteral(node);
		return (literal == null) || (literal.bitLength() < bits(parameter));
	}

	/**
	 * Tells whether a node is a whole literal below zero, written negated.
	 *
	 * @param node the node
	 * @return {@code true} for a negative whole literal
	 */
	static boolean negativeLiteral(@Nonnull Node node) {
		BigInteger literal = wholeLiteral(node);
		return (literal != null) && (literal.signum() < 0);
	}

	/**
	 * Tells whether a node is a number literal EL reads as zero, whole or decimal, negated or not: one written as zero,
	 * whatever its exponent, or a decimal too small for a double, such as {@code 1e-400}, which EL reads as 0.0.
	 *
	 * @param node the node
	 * @return {@code true} for a literal zero
	 */
	static boolean zeroLiteral(@Nonnull Node node) {
		Node literal = unnegated(node);
		if (literal instanceof Node.WholeLiteral whole) {
			return new BigInteger(whole.text()).signum() == 0;
		}
		// EL reads a decimal literal as a Double, so one beyond an int's exponent, such as 0e9999999999, is read too
		return (literal instanceof Node.DecimalLiteral decimal) && (Double.parseDouble(decimal.text()) == 0.0);
	}

	/**
	 * Returns the text of a decimal literal, negated or not, that is not written as zero but EL reads as zero, as it is
	 * too small for a double, such as {@code 1e-400}.
	 *
	 * @param node the node
	 * @return the literal's text, without a sign, or {@code null} when the node is no such literal
	 */
	static @Nullable String underflowText(@Nonnull Node node) {
		if ((! (unnegated(node) instanceof Node.DecimalLiteral decimal)) || (! zeroLiteral(decimal))) {
			return null;
		}
		String text = decimal.text();
		int exponent = Math.max(text.indexOf('e'), text.indexOf('E'));
		String digits = (exponent < 0) ? text : text.substring(0, exponent);
		return digits.chars().anyMatch(c -> (c != '0') && (c != '.')) ? text : null;
	}

	/**
	 * Tells whether a node is a decimal literal, negated or not, which EL reads as a {@code Double}.
	 *
	 * @param node the node
	 * @return {@code true} for a decimal literal
	 */
	static boolean decimalLiteral(@Nonnull Node node) {
		return unnegated(node) instanceof Node.DecimalLiteral;
	}

	/**
	 * Tells whether a node is a whole literal, negated or not, which EL reads as a {@code Long}.
	 *
	 * @param node the node
	 * @return {@code true} for a whole literal
	 */
	static boolean wholeNumberLiteral(@Nonnull Node node) {
		return unnegated(node) instanceof Node.WholeLiteral;
	}

	/**
	 * Returns what a negation negates, or the node itself.
	 *
	 * @param node the node
	 * @return the operand of a {@code -}, else the node
	 */
	private static @Nonnull Node unnegated(@Nonnull Node node) {
		return ((node instanceof Node.Unary unary) && "-".equals(unary.operator())) ? unary.operand() : node;
	}

	/**
	 * Reads a whole literal, or a negated one.
	 *
	 * @param node the node
	 * @return its value, or {@code null} when it is not one
	 */
	private static @Nullable BigInteger wholeLiteral(@Nonnull Node node) {
		if (node instanceof Node.WholeLiteral whole) {
			return new BigInteger(whole.text());
		}
		if ((node instanceof Node.Unary unary) && "-".equals(unary.operator()) && (unary.operand() instanceof Node.WholeLiteral negated)) {
			return new BigInteger(negated.text()).negate();
		}
		return null;
	}

	/**
	 * Returns how many bits a whole class holds, its sign included.
	 *
	 * @param type the class, boxed or primitive
	 * @return the bits, unbounded for {@code long}, {@code BigInteger} and any other class, as the parser keeps a whole
	 * 			literal within a {@code long}
	 */
	private static int bits(@Nonnull Class<?> type) {
		if (Byte.class.equals(type) || byte.class.equals(type)) {
			return Byte.SIZE;
		}
		if (Short.class.equals(type) || short.class.equals(type)) {
			return Short.SIZE;
		}
		if (Integer.class.equals(type) || int.class.equals(type)) {
			return Integer.SIZE;
		}
		return Integer.MAX_VALUE;
	}
}
