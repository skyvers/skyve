package org.skyve.impl.bind.gate;

import jakarta.annotation.Nonnull;

/**
 * Thrown by {@link ExpressionParser} for text outside the gate's subset of EL, or that does not parse.
 */
public final class GateSyntaxException extends RuntimeException {
	private static final long serialVersionUID = 1L;

	/** The problem. */
	private final transient GateProblem problem;

	/**
	 * Creates the exception.
	 *
	 * @param problem the first problem found
	 */
	public GateSyntaxException(@Nonnull GateProblem problem) {
		super(problem.message());
		this.problem = problem;
	}

	/**
	 * Returns the problem.
	 *
	 * @return the first problem found
	 */
	public @Nonnull GateProblem getProblem() {
		return problem;
	}
}
