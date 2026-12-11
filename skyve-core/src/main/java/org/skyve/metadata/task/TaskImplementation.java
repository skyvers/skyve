package org.skyve.metadata.task;

import java.util.Map;

import jakarta.annotation.Nonnull;

/**
 * A task implemented in Java: the class a task file's {@code <java className>} names, in place of {@code <steps>}
 * (decision 22). It reaches data only through {@link TaskContext#call(String, Map)}, as the caller and through the
 * view guard, as declared steps do. Only a file task may name one.
 *
 * <p>A Java task runs to its end in one exchange: any hold or bizlet question met inside it fails the run
 * ({@code taskFailed}), because no scan can show a person what a Java task will reach, so the runner never confirms
 * one for it.
 *
 * <p>Threading: the runner makes a new instance for each run, on the request's thread.
 */
public interface TaskImplementation {
	/**
	 * Runs the task.
	 *
	 * @param context the run's access to the engine and its user; never {@code null}
	 * @param inputs the caller's inputs by name, decoded as the contract's types; never {@code null}
	 * @return the outputs by name; never {@code null}
	 * @throws TaskStepException when a call of the engine is refused and the task does not handle it, which fails the
	 * 			run with the refusal inside {@code taskFailed}
	 */
	@Nonnull Map<String, Object> run(@Nonnull TaskContext context, @Nonnull Map<String, Object> inputs);
}
