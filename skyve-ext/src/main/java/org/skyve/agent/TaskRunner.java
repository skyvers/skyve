package org.skyve.agent;

import java.util.Map;

import jakarta.annotation.Nonnull;

/**
 * Runs an agent's task on the conversation engine as its caller, through the view guard: each statement is a call of
 * the agent service with the caller's principal, carrying the run in {@link AgentPrincipal#taskRun()} so that every
 * audit row of the run names it.
 *
 * <p>In 3a a run goes straight through: only a task with {@code confirm="none"} runs (any other answers
 * {@code unsupported}), and a hold or a bizlet question met inside a run fails it ({@code taskFailed}) with the inner
 * refusal in its detail and no confirmation or question attached. 3b adds {@code end}, {@code confirm} and
 * {@code answer} with its own seam.
 *
 * <p>Threading: thread-safe; a run belongs to the caller's request thread.
 */
public interface TaskRunner {
	/**
	 * Runs a task for the caller.
	 *
	 * <p>Side effects: whatever the task's statements do, as the caller; earlier saves stay when a later step fails
	 * (decisions 21 and 28).
	 *
	 * @param principal the caller; never {@code null}
	 * @param task the task's key, such as {@code kitchensink.ClaimTask}; never {@code null}
	 * @param inputs the caller's inputs by name, as wire values; never {@code null}
	 * @return the run's outputs and saved records, or a refusal: {@code notFound} (an unknown task, or one the caller
	 * 			may not see), {@code taskInvalid}, {@code taskFailed}, {@code taskExpression}, {@code taskLimit} or
	 * 			{@code unsupported}; never {@code null}
	 */
	@Nonnull AgentAnswer run(@Nonnull AgentPrincipal principal,
							@Nonnull String task,
							@Nonnull Map<String, Object> inputs);
}
