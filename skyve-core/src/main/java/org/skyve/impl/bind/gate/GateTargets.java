package org.skyve.impl.bind.gate;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.Map;
import java.util.Set;

import org.skyve.impl.bind.gate.GateTypes.Kind;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;

/**
 * What a target type takes, as the gate checks an expression's result, with the task conversions:
 * <table>
 * <caption>The result types each target takes</caption>
 * <tr><th>Target</th><th>Takes</th></tr>
 * <tr><td>boolean (a condition)</td><td>a boolean</td></tr>
 * <tr><td>decimal2, decimal5, decimal10</td><td>a whole number or a decimal of any scale, through the type's
 * 		constructor (rounded half up to the target's scale)</td></tr>
 * <tr><td>integer, longInteger</td><td>a whole number</td></tr>
 * <tr><td>text</td><td>text, an untyped value, an enumeration (its code) or a bean (its bizId)</td></tr>
 * <tr><td>enumeration</td><td>the same enumeration, or text (a code)</td></tr>
 * <tr><td>a bean</td><td>a bean of the same document, or text (a bizId)</td></tr>
 * <tr><td>date</td><td>a date, a {@code LocalDate} or a {@code LocalDateTime}</td></tr>
 * <tr><td>dateTime, timestamp</td><td>the same type, a {@code LocalDate} or a {@code LocalDateTime}</td></tr>
 * <tr><td>time</td><td>a time, a {@code LocalTime} or a {@code LocalDateTime}</td></tr>
 * <tr><td>content, image</td><td>a content id (text) or a content input's file (a map)</td></tr>
 * <tr><td>any other type</td><td>a value of the same type</td></tr>
 * </table>
 * A {@code null}, and a value of unknown type, go to any target.
 *
 * <p>Threading: thread-safe; stateless.
 */
final class GateTargets {
	/** The {@code java.time} types each Skyve temporal type takes. */
	private static final Map<AttributeType, Set<Class<?>>> JAVA_TIMES =
			Map.of(AttributeType.date, Set.of(LocalDate.class, LocalDateTime.class),
					AttributeType.dateTime, Set.of(LocalDate.class, LocalDateTime.class),
					AttributeType.timestamp, Set.of(LocalDate.class, LocalDateTime.class),
					AttributeType.time, Set.of(LocalTime.class, LocalDateTime.class));

	/**
	 * Disallows instances: the target checks are static.
	 */
	private GateTargets() {
	}

	/**
	 * Tells whether a target takes a result.
	 *
	 * @param target the target type
	 * @param result the result's type
	 * @return {@code true} when it does
	 */
	static boolean accepts(@Nonnull GateType target, @Nonnull GateType result) {
		Kind targetKind = GateTypes.kind(target);
		Kind resultKind = GateTypes.kind(result);
		if ((resultKind == Kind.UNKNOWN) || (resultKind == Kind.NULL) || (targetKind == Kind.UNKNOWN) || (targetKind == Kind.UNTYPED)) {
			return true;
		}
		return switch (targetKind) {
			case DECIMAL -> (resultKind == Kind.WHOLE) || (resultKind == Kind.DECIMAL);
			case TEXT -> (resultKind == Kind.TEXT) || (resultKind == Kind.UNTYPED) || (resultKind == Kind.ENUM) || (resultKind == Kind.BEAN);
			case ENUM, BEAN -> (resultKind == Kind.TEXT) || ((resultKind == targetKind) && GateTypes.same(target, result));
			case TEMPORAL -> temporal(target, result, resultKind);
			case CONTENT -> (resultKind == Kind.TEXT) || (resultKind == Kind.CONTENT) ||
								((result instanceof GateType.Java map) && Map.class.isAssignableFrom(map.type()));
			case OTHER -> (target instanceof GateType.Java javaTarget) && (result instanceof GateType.Java java) &&
								javaTarget.type().isAssignableFrom(java.type());
			default -> (resultKind == targetKind) && GateTypes.same(target, result);
		};
	}

	/**
	 * Tells whether a Skyve temporal target takes a result: one of its own type, or a {@code java.time} value it
	 * converts.
	 *
	 * @param target the target
	 * @param result the result
	 * @param resultKind the result's kind
	 * @return {@code true} when it does
	 */
	private static boolean temporal(@Nonnull GateType target, @Nonnull GateType result, @Nonnull Kind resultKind) {
		AttributeType type = GateTypes.temporal(target);
		if (resultKind == Kind.TEMPORAL) {
			return type == GateTypes.temporal(result);
		}
		Class<?> javaTime = GateTypes.javaTime(result);
		return (type != null) && (javaTime != null) && JAVA_TIMES.get(type).contains(javaTime);
	}
}
