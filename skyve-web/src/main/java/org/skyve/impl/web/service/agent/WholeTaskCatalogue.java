package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.agent.TaskCatalogue;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.UnreadableTask;
import org.skyve.impl.agent.DatabaseTaskCatalogue;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The whole agent task catalogue, which the catalogue tools and the runner read: the file tasks
 * ({@link FileTaskCatalogue}) and the tasks kept in the database ({@link DatabaseTaskCatalogue}), resolved as decision
 * 43 and P17 say.
 *
 * <ul>
 * <li>A key {@code <module>.<Name>} is the customer's enabled override ({@code system} row) of the task when there is
 * one, valid or not, and only else the file task (the customer's file, then the module's). An override the user
 * cannot see makes the key no task for them: the file task is never used in its place.</li>
 * <li>A key {@value StoredTaskCatalogue#SAVED_PREFIX}{@code <module>.<Name>@<owner bizId>} is a saved task, which
 * never masks a file task, as its key is never a file task's.</li>
 * <li>Every store passes the same task-level visibility ({@link FileTaskCatalogue#isVisible}: the task's roles, and
 * the documents it opens and binds), on top of the sharing predicate of the database half. A stored task that a
 * deployment broke stays the task of those it is shared with, so that every run refuses it {@code taskInvalid} with
 * its problem (P17): one whose module is gone is the database half's stand-in, and one whose first document is gone is
 * seen, which the validator then reports.</li>
 * </ul>
 *
 * <p>A search lists the file tasks first, each replaced by its override, then the overrides of no file task, then the
 * saved tasks, each with its owner.
 *
 * <p>Threading: thread-safe; it keeps no state of its own.
 */
final class WholeTaskCatalogue implements TaskCatalogue {
	/** The database half. */
	private final DatabaseTaskCatalogue stored = new DatabaseTaskCatalogue();
	/** The file half, for its key lookup. */
	private final FileTaskCatalogue files = new FileTaskCatalogue();

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Complexity: the file tasks', O(t), one query for the overrides, and the database half's search.
	 */
	@Override
	public @Nonnull List<TaskEntry> search(@Nonnull User user,
											@Nullable String text,
											@Nullable String module,
											@Nullable TaskEffect effect) {
		return search(user, text, module, effect, Integer.MAX_VALUE);
	}

	/**
	 * Lists the tasks a user may see that match the filters, in the catalogue's order, stopping once it has a number
	 * of them: so that {@value AgentToolNames#DESCRIBE_SYSTEM}'s few tasks do not read the saved tasks when the file
	 * tasks are enough.
	 *
	 * @param user the user; never {@code null}
	 * @param text words to match in the task's title and description, or {@code null} for any
	 * @param module the module the task must be in, or {@code null} for any
	 * @param effect the strongest effect the task may declare, or {@code null} for any
	 * @param limit the most tasks wanted
	 * @return the tasks, at most {@code limit} unless the file tasks and overrides alone are more; never {@code null}
	 */
	@Nonnull List<TaskEntry> search(@Nonnull User user,
										@Nullable String text,
										@Nullable String module,
										@Nullable TaskEffect effect,
										int limit) {
		String lowerText = (text == null) ? null : text.toLowerCase(Locale.ROOT);
		Map<String, TaskEntry> overrides = DatabaseTaskCatalogue.overrides(user, module);
		List<TaskEntry> result = new ArrayList<>();
		for (TaskEntry file : FileTaskCatalogue.entries(user, module)) {
			TaskEntry override = overrides.remove(file.key());
			addListed(user, (override == null) ? file : override, lowerText, effect, result);
		}
		for (TaskEntry override : overrides.values()) {
			addListed(user, override, lowerText, effect, result);
		}
		int wanted = limit - result.size();
		if (wanted > 0) {
			// the database half filters by text and effect, and stops once it has as many as wanted
			result.addAll(stored.search(user, text, module, effect, saved -> isListed(user, saved, null), wanted));
		}
		return result;
	}

	/**
	 * Adds a task that a search lists: its effect is at most the one asked for, its title or description has the text,
	 * and the user may see it.
	 *
	 * @param user the user; never {@code null}
	 * @param entry the task; never {@code null}
	 * @param lowerText the text, in lower case, or {@code null} for any
	 * @param effect the most effect asked for, or {@code null} for any
	 * @param result the list to add to; never {@code null}
	 */
	private static void addListed(@Nonnull User user,
									@Nonnull TaskEntry entry,
									@Nullable String lowerText,
									@Nullable TaskEffect effect,
									@Nonnull List<TaskEntry> result) {
		if (isListed(user, entry, effect) && ((lowerText == null) || FileTaskCatalogue.matches(entry, lowerText))) {
			result.add(entry);
		}
	}

	/**
	 * Indicates whether a search lists a task to a user: its effect is at most the one asked for and the user may see
	 * it ({@link #isSeen}).
	 *
	 * @param user the user; never {@code null}
	 * @param entry the task; never {@code null}
	 * @param effect the most effect asked for, or {@code null} for any
	 * @return {@code true} if it is listed
	 */
	private static boolean isListed(@Nonnull User user, @Nonnull TaskEntry entry, @Nullable TaskEffect effect) {
		return ((effect == null) || (entry.effect().compareTo(effect) <= 0)) && isSeen(user, entry);
	}

	/**
	 * Indicates whether a user may see a task ({@link FileTaskCatalogue#isVisible}); a stored task whose module is gone
	 * (the database half's stand-in) is seen, as the sharing predicate let it through, and so is one whose first
	 * document is gone, so that it is refused with its problem rather than hidden.
	 *
	 * @param user the user; never {@code null}
	 * @param entry the task; never {@code null}
	 * @return {@code true} if they may
	 */
	private static boolean isSeen(@Nonnull User user, @Nonnull TaskEntry entry) {
		boolean stored = (entry.store() != TaskStore.file);
		TaskMetaData task = entry.task();
		Module module = StoredTasks.findModule(user.getCustomer(), entry.module());
		if (module == null) {
			return stored && (task instanceof UnreadableTask);
		}
		return FileTaskCatalogue.isVisible(user, module, task, stored);
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote A saved key goes to the database half; any other key is the override of its module and name when the
	 * 			customer has an enabled one, else the file task. A key that is neither form is no task.
	 */
	@Override
	public @Nullable TaskEntry find(@Nonnull User user, @Nonnull String key) {
		if (key.startsWith(StoredTaskCatalogue.SAVED_PREFIX)) {
			return visible(user, stored.find(user, key));
		}
		int dot = key.indexOf('.');
		if ((dot <= 0) || (dot == key.length() - 1) || (key.indexOf('.', dot + 1) >= 0)) {
			return null;
		}
		TaskEntry override = stored.override(user, key.substring(0, dot), key.substring(dot + 1));
		if (override != null) {
			// valid or not, and seen or not, an override replaces the file task: never fall back to the file (P17)
			return visible(user, override);
		}
		return files.find(user, key);
	}

	/**
	 * Returns a stored task when the user may see it as a task ({@link #isSeen}).
	 *
	 * @param user the user; never {@code null}
	 * @param entry the task, or {@code null}
	 * @return the task, or {@code null} when there is none or the user may not see it
	 */
	private static @Nullable TaskEntry visible(@Nonnull User user, @Nullable TaskEntry entry) {
		return ((entry != null) && isSeen(user, entry)) ? entry : null;
	}
}
