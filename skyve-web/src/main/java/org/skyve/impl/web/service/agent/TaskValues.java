package org.skyve.impl.web.service.agent;

import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Turns what the conversation engine answers into what a task expression sees: the current view's visible fields as a
 * flat map keyed by binding, and each value as an expression reads it.
 *
 * <p>Stub until stream S2 ({@code 3a-expr}): {@link #viewMap(Map)} answers an empty map, and
 * {@link #forExpression(Object)} answers its argument.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
final class TaskValues {
	/**
	 * Prevents construction: the class is static.
	 */
	private TaskValues() {
		// static
	}

	/**
	 * Returns the current view's visible fields from an observation, as the {@code bean} of a task expression: a flat
	 * map keyed by binding as the observation lists them ({@code "contact.name"}), each value as
	 * {@link #forExpression(Object)} gives it.
	 *
	 * <p>Stub until stream S2: answers an empty map.
	 *
	 * @param observation a conversation call's result ({@link org.skyve.agent.AgentAnswer#result()}); never
	 * 			{@code null}
	 * @return the fields by binding; never {@code null}
	 */
	static @Nonnull Map<String, Object> viewMap(@Nonnull Map<String, Object> observation) {
		return Map.of();
	}

	/**
	 * Returns a value as a task expression sees it: a Skyve {@code Decimal} as a {@link java.math.BigDecimal}, so that
	 * EL keeps its precision and scale.
	 *
	 * <p>Stub until stream S2: answers its argument.
	 *
	 * @param value the value, as the engine or the caller's inputs give it, or {@code null}
	 * @return the value for an expression, or {@code null}
	 */
	static @Nullable Object forExpression(@Nullable Object value) {
		return value;
	}
}
