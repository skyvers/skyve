package org.skyve.agent;

import java.util.List;

import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Finds agent tasks for a user: file tasks in 3a; 3b adds saved tasks and administrators' overrides behind the same
 * interface. A task is the user's to see only when they hold one of its roles (when it names any) and can open the
 * document of its first {@code <new>} or {@code <open>}.
 *
 * <p>Threading: thread-safe.
 */
public interface TaskCatalogue {
	/**
	 * Lists the tasks a user may see that match the filters.
	 *
	 * @param user the user; never {@code null}
	 * @param text words to match in the task's title and description, or {@code null} for any
	 * @param module the module the task must be in, or {@code null} for any
	 * @param effect the strongest effect the task may declare, or {@code null} for any
	 * @return the matching tasks, file tasks first; never {@code null}
	 */
	@Nonnull List<TaskEntry> search(@Nonnull User user,
										@Nullable String text,
										@Nullable String module,
										@Nullable TaskEffect effect);

	/**
	 * Finds a task by its key.
	 *
	 * @param user the user; never {@code null}
	 * @param key the task's key, such as {@code kitchensink.ClaimTask}; never {@code null}
	 * @return the task, or {@code null} when there is none of that key, or it is not the user's to see
	 */
	@Nullable TaskEntry find(@Nonnull User user, @Nonnull String key);
}
