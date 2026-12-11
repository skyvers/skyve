package org.skyve.impl.metadata.repository.task;

import jakarta.annotation.Nonnull;

/**
 * One problem the task validator found in a task.
 *
 * <p>Threading: immutable.
 *
 * @param path where in the task the problem is, such as {@code steps[3].set} or {@code inputs[0]}; never {@code null}
 * @param code what kind of problem it is, as a stable word a test or a client can match; never {@code null}
 * @param message the problem, in plain text for the task's author; never {@code null}
 */
public record TaskProblem(@Nonnull String path, @Nonnull String code, @Nonnull String message) {
	// a value
}
