package org.skyve.impl.web.service.agent;

import java.util.Map;

import org.skyve.impl.bind.TaskExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Evaluates a task expression for the runner, against the task's inputs and variables and the current view as the
 * last observation shows it, through skyve-core's task mode ({@link TaskExpressionEvaluator}).
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
final class TaskExpressions {
	/**
	 * Prevents construction: the class is static.
	 */
	private TaskExpressions() {
		// static
	}

	/**
	 * Evaluates a task expression.
	 *
	 * @param expression the expression; never {@code null}
	 * @param variables the task's inputs and variables by name, already typed for expressions; never {@code null}
	 * @param observation the last conversation call's result, whose visible fields are {@code bean}
	 * 			({@link TaskValues#viewMap(Map)}); never {@code null}
	 * @return the value, which may be {@code null}
	 * @throws org.skyve.impl.bind.RefusedExpressionException if the expression uses a form the task mode refuses
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be evaluated for any other reason
	 */
	static @Nullable Object evaluate(@Nonnull String expression,
										@Nonnull Map<String, Object> variables,
										@Nonnull Map<String, Object> observation) {
		return TaskExpressionEvaluator.evaluate(expression, variables, TaskValues.viewMap(observation));
	}
}
