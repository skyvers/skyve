package org.skyve.agent;

import java.util.List;

import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The database half of the agent task catalogue: tasks kept as rows of {@code admin.Task} (a saved task, or an
 * administrator's {@code system} override of a file task), read with the user's customer scope and one sharing
 * predicate, never the document's scope alone.
 *
 * <p>The whole catalogue ({@link TaskCatalogue}) resolves a key {@code <module>.<Name>} to the customer's enabled
 * {@code system} override ({@link #override}) when there is one, valid or not, and only else to the file task (the
 * customer's file, then the module's); and a key starting {@value #SAVED_PREFIX} to a saved task ({@link #find}),
 * which never masks a file task (decision 43). The whole catalogue applies the same task-level visibility to every
 * store (the task's roles, and the documents it opens and binds), on top of what this half lets the user see: of the
 * saved tasks, their own and those shared with them (P16), an {@code admin.AgentAdministrator} included, who sees
 * every row in the Tasks list but whose agent sees only these (FOR-MIKE-3b 5); and the customer's overrides. An
 * enabled override the user cannot see (its roles, say, restrict the file task it replaces) makes the key no task for
 * that user ({@code notFound}): the file task is never used in its place (P17).
 *
 * <p>An entry's task is the row's definition, parsed; a row whose definition cannot be parsed is listed with a task
 * that the run-time check refuses ({@code taskInvalid}), never skipped. An entry's store is
 * {@link org.skyve.impl.metadata.repository.task.TaskStore#saved} or
 * {@link org.skyve.impl.metadata.repository.task.TaskStore#system}, so that the validator applies the stored rules
 * (P18) at every run.
 *
 * <p>Threading: thread-safe; reads through the thread's persistence, as its user.
 */
public interface StoredTaskCatalogue {
	/** The start of a saved task's key: {@code saved:<module>.<Name>@<owner bizId>}. */
	String SAVED_PREFIX = TaskStore.SAVED_PREFIX;

	/**
	 * Lists the saved tasks the user may see that match the filters (never the {@code system} overrides, which
	 * {@link #override} gives in a file task's place).
	 *
	 * @param user the user; never {@code null}
	 * @param text words to match in the task's title and description, or {@code null} for any
	 * @param module the module the task must be in, or {@code null} for any
	 * @param effect the strongest effect the task may declare, or {@code null} for any
	 * @return the matching saved tasks, each keyed {@value #SAVED_PREFIX}{@code <module>.<Name>@<owner bizId>} with its
	 * 			owner's name; never {@code null}
	 */
	@Nonnull List<TaskEntry> search(@Nonnull User user,
										@Nullable String text,
										@Nullable String module,
										@Nullable TaskEffect effect);

	/**
	 * Finds a saved task by its key.
	 *
	 * @param user the user; never {@code null}
	 * @param key the task's key, starting {@value #SAVED_PREFIX}; never {@code null}
	 * @return the task, or {@code null} when there is none of that key, or it is not the user's to see
	 */
	@Nullable TaskEntry find(@Nonnull User user, @Nonnull String key);

	/**
	 * Finds the enabled {@code system} override of a file task for the user's customer, whoever owns it.
	 *
	 * @param user the user; never {@code null}
	 * @param module the file task's module; never {@code null}
	 * @param name the file task's name; never {@code null}
	 * @return the override, keyed {@code <module>.<Name>} as the file task is, or {@code null} when the customer has no
	 * 			enabled override of it
	 */
	@Nullable TaskEntry override(@Nonnull User user, @Nonnull String module, @Nonnull String name);
}
