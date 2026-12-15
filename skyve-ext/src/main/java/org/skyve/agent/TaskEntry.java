package org.skyve.agent;

import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskStore;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A task as the catalogue lists it, with the task itself for {@code describeTask} and the runner.
 *
 * <p>Threading: immutable as a record; the task is the repository's (or a saved row's) and is not changed.
 *
 * @param key the task's key: {@code <module>.<Name>} for a file task and its {@code system} override,
 * 			{@code saved:<module>.<Name>@<owner bizId>} for a saved task ({@link StoredTaskCatalogue#SAVED_PREFIX});
 * 			never {@code null}
 * @param module the task's module; never {@code null}
 * @param name the task's name; never {@code null}
 * @param title the task's title for display; never {@code null}
 * @param summary a short description for a listing; never {@code null}
 * @param store where the task is kept; never {@code null}
 * @param effect the task's declared effect; never {@code null}
 * @param confirm how a run is confirmed; never {@code null}
 * @param task the task; never {@code null}
 * @param owner the user name of a saved task's owner, for display beside its key and title, or {@code null} for a
 * 			file task and a {@code system} override
 */
public record TaskEntry(@Nonnull String key,
						@Nonnull String module,
						@Nonnull String name,
						@Nonnull String title,
						@Nonnull String summary,
						@Nonnull TaskStore store,
						@Nonnull TaskEffect effect,
						@Nonnull TaskConfirm confirm,
						@Nonnull TaskMetaData task,
						@Nullable String owner) {
	// a value
}
