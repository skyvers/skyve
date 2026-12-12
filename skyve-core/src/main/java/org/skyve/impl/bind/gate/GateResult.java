package org.skyve.impl.bind.gate;

import java.util.List;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What the gate found in an expression.
 *
 * @param type the result's type: never {@code null} when the result is {@link #accepted()}; {@code null} only with
 * 			problems, when the expression could not be typed
 * @param problems the refusals (in the task and data modes) or warnings (in the metadata mode), in the order of their
 * 			position; empty when the expression is accepted
 */
public record GateResult(@Nullable GateType type, @Nonnull List<GateProblem> problems) {
	/**
	 * Copies the problems into an unmodifiable list, as {@code CachedExpressionGate} hands the one result to every
	 * thread that checks the same expression.
	 */
	public GateResult {
		problems = List.copyOf(problems);
	}

	/**
	 * Creates the result of an accepted expression.
	 *
	 * @param type the result's type
	 * @return the result, with no problems
	 */
	public static @Nonnull GateResult accept(@Nonnull GateType type) {
		return new GateResult(type, List.of());
	}

	/**
	 * Creates the result of a refused expression, or of one with warnings that could not be typed.
	 *
	 * @param problems the problems, at least one
	 * @return the result, with no type
	 */
	public static @Nonnull GateResult refuse(@Nonnull List<GateProblem> problems) {
		return new GateResult(null, problems);
	}

	/**
	 * Tells whether the expression is accepted.
	 *
	 * @return {@code true} when there are no problems
	 */
	public boolean accepted() {
		return problems.isEmpty();
	}
}
