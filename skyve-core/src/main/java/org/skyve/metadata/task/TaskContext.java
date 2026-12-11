package org.skyve.metadata.task;

import java.util.Map;

import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;

/**
 * A Java task's access to the agent's conversation engine, as the caller of the run.
 *
 * <p>Threading: thread-confined to the run's request.
 */
public interface TaskContext {
	/**
	 * Makes one engine call as the caller, through the view guard: a conversation or read tool of the agent service
	 * and its arguments, as an agent would send them. {@code runTask}, {@code endTask}, {@code draftTask},
	 * {@code answer} and the catalogue tools are refused, so that a Java task cannot re-enter the runner or answer
	 * for a person.
	 *
	 * <p>Side effects: whatever the tool does, as the caller; it counts against the run's budget.
	 *
	 * @param tool the tool's name; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws TaskStepException when the call is refused, with the engine's code, message and detail
	 */
	@Nonnull Map<String, Object> call(@Nonnull String tool, @Nonnull Map<String, Object> arguments);

	/**
	 * Returns the user the run acts for: the caller.
	 *
	 * @return the user; never {@code null}
	 */
	@Nonnull User getUser();
}
