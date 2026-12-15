package org.skyve.impl.agent;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.UnreadableTask;
import org.skyve.impl.agent.StoredDefinitionStore.StoredRow;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.user.User;
import org.skyve.util.Binder;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The database half of the agent task catalogue, over the rows of {@code admin.Task} read through
 * {@link StoredDefinitionStore} with the user's customer and the sharing predicate (P16). A saved task is keyed
 * {@value StoredTaskCatalogue#SAVED_PREFIX}{@code <module>.<Name>@<owner bizId>}, so that a user's rename does not
 * change it, and carries its owner's user name for display; an override is keyed {@code <module>.<Name>}, as the file
 * task it replaces.
 *
 * <p>A row's XML is parsed (against {@code task.xsd}) once per text: the parsed tasks are kept by their text, at most
 * {@value #MAX_PARSED}, so that a search parses only what changed. A row whose XML cannot be parsed is listed with an
 * {@link UnreadableTask}, logged at WARN with its bizId (never its XML), and a run refuses it {@code taskInvalid}. A
 * customer whose admin module does not list {@code admin.Task} (its own copy of {@code admin.xml}) has no stored tasks.
 *
 * <p>Visibility past the sharing predicate (the task's roles, and the documents it opens and binds) is the whole
 * catalogue's, which applies it to every store alike.
 *
 * <p>Threading: thread-safe; the parsed tasks are kept in a concurrent map and never changed.
 */
public final class DatabaseTaskCatalogue implements StoredTaskCatalogue {
	/** The most characters of a task's summary, before {@code ...}. */
	public static final int MAX_SUMMARY = 200;
	/** The most parsed tasks kept; past it the map is emptied and fills again. */
	static final int MAX_PARSED = 1000;

	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DatabaseTaskCatalogue.class);

	/** The tasks parsed so far, by their XML. */
	private static final Map<String, TaskMetaData> PARSED = new ConcurrentHashMap<>();

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Complexity: two queries (the user's groups and the rows) and one for the owners' names, then O(r) in
	 * 			the rows the user may see, each parsed once per text.
	 */
	@Override
	public @Nonnull List<TaskEntry> search(@Nonnull User user,
											@Nullable String text,
											@Nullable String module,
											@Nullable TaskEffect effect) {
		if (! StoredTasks.hasDocument(user.getCustomer(), StoredTasks.TASK_DOCUMENT_NAME)) {
			return List.of();
		}
		List<StoredRow> rows = StoredDefinitionStore.visibleSaved(user, StoredTasks.TASK_DOCUMENT_NAME, module);
		Set<String> ownerIds = new HashSet<>();
		for (StoredRow row : rows) {
			ownerIds.add(row.ownerId());
		}
		Map<String, String> ownerNames = StoredDefinitionStore.userNames(ownerIds);
		String lowerText = (text == null) ? null : text.toLowerCase(Locale.ROOT);
		List<TaskEntry> result = new ArrayList<>(rows.size());
		for (StoredRow row : rows) {
			TaskEntry entry = entry(row, TaskStore.saved, ownerNames.get(row.ownerId()));
			if (((effect == null) || (entry.effect().compareTo(effect) <= 0)) &&
					((lowerText == null) || matches(entry, lowerText))) {
				result.add(entry);
			}
		}
		return result;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote A key that is not {@value StoredTaskCatalogue#SAVED_PREFIX}{@code <module>.<Name>@<owner bizId>} is no
	 * 			task.
	 */
	@Override
	public @Nullable TaskEntry find(@Nonnull User user, @Nonnull String key) {
		if ((! key.startsWith(SAVED_PREFIX)) || (! StoredTasks.hasDocument(user.getCustomer(), StoredTasks.TASK_DOCUMENT_NAME))) {
			return null;
		}
		String rest = key.substring(SAVED_PREFIX.length());
		int dot = rest.indexOf('.');
		int at = rest.lastIndexOf('@');
		if ((dot <= 0) || (at <= dot + 1) || (at == rest.length() - 1)) {
			return null;
		}
		String ownerId = rest.substring(at + 1);
		StoredRow row = StoredDefinitionStore.saved(user,
														StoredTasks.TASK_DOCUMENT_NAME,
														rest.substring(0, dot),
														rest.substring(dot + 1, at),
														ownerId);
		if (row == null) {
			return null;
		}
		return entry(row, TaskStore.saved, StoredDefinitionStore.userNames(Set.of(ownerId)).get(ownerId));
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote One query; the override's owner is not shown, as an override is the customer's, not its author's.
	 */
	@Override
	public @Nullable TaskEntry override(@Nonnull User user, @Nonnull String module, @Nonnull String name) {
		if (! StoredTasks.hasDocument(user.getCustomer(), StoredTasks.TASK_DOCUMENT_NAME)) {
			return null;
		}
		StoredRow row = StoredDefinitionStore.system(StoredTasks.TASK_DOCUMENT_NAME, module, name);
		return (row == null) ? null : entry(row, TaskStore.system, null);
	}

	/**
	 * Returns the customer's enabled overrides, of a module or of any, each keyed {@code <module>.<Name>}, so that the
	 * whole catalogue's search reads them in one query rather than one for each file task.
	 *
	 * @param user the user; never {@code null}
	 * @param module the module the overrides must be in, or {@code null} for any
	 * @return a new map of the entries by key, in the order of their module and name; never {@code null}
	 */
	public static @Nonnull Map<String, TaskEntry> overrides(@Nonnull User user, @Nullable String module) {
		Map<String, TaskEntry> result = new LinkedHashMap<>();
		if (StoredTasks.hasDocument(user.getCustomer(), StoredTasks.TASK_DOCUMENT_NAME)) {
			for (StoredRow row : StoredDefinitionStore.systems(StoredTasks.TASK_DOCUMENT_NAME, module)) {
				TaskEntry entry = entry(row, TaskStore.system, null);
				result.put(entry.key(), entry);
			}
		}
		return result;
	}

	/**
	 * Makes the catalogue's entry of a row.
	 *
	 * @param row the row; never {@code null}
	 * @param store {@link TaskStore#saved} or {@link TaskStore#system}; never {@code null}
	 * @param ownerName the owner's user name, for a saved task, or {@code null}
	 * @return the entry; never {@code null}
	 */
	private static @Nonnull TaskEntry entry(@Nonnull StoredRow row, @Nonnull TaskStore store, @Nullable String ownerName) {
		String module = row.module();
		String name = row.name();
		TaskMetaData task = parsed(row);
		String key = (store == TaskStore.saved) ? SAVED_PREFIX + module + '.' + name + '@' + row.ownerId() : module + '.' + name;
		return new TaskEntry(key,
								module,
								name,
								Binder.toTitleCase(name),
								summary(task.getDescription()),
								store,
								task.getEffect(),
								task.getConfirm(),
								task,
								(store == TaskStore.saved) ? ownerName : null);
	}

	/**
	 * Returns a row's task, parsed once per text, or an {@link UnreadableTask} for XML that cannot be parsed, logged
	 * at WARN with the row's bizId.
	 *
	 * @param row the row; never {@code null}
	 * @return the task; never {@code null}
	 */
	private static @Nonnull TaskMetaData parsed(@Nonnull StoredRow row) {
		String xml = row.xml();
		TaskMetaData result = PARSED.get(xml);
		if (result == null) {
			try {
				result = StoredTasks.parse(xml);
			}
			catch (MetaDataException e) {
				LOGGER.warn("Stored agent task {} ({}.{}) cannot be read: {}", row.bizId(), row.module(), row.name(), StoredTasks.parseProblem(e, xml));
				return new UnreadableTask(row.name());
			}
			if (PARSED.size() >= MAX_PARSED) {
				PARSED.clear();
			}
			PARSED.put(xml, result);
		}
		return result;
	}

	/**
	 * Indicates whether a task's title or description contains some text, ignoring case.
	 *
	 * @param entry the task; never {@code null}
	 * @param lowerText the text, in lower case; never {@code null}
	 * @return {@code true} if it does
	 */
	private static boolean matches(@Nonnull TaskEntry entry, @Nonnull String lowerText) {
		return entry.title().toLowerCase(Locale.ROOT).contains(lowerText) ||
				entry.task().getDescription().toLowerCase(Locale.ROOT).contains(lowerText);
	}

	/**
	 * Returns the summary of a task's description, for a listing of either store: its first sentence (up to the first
	 * full stop followed by white space, or all of it), its white space collapsed, and at most {@value #MAX_SUMMARY}
	 * characters.
	 *
	 * @param description the task's description; never {@code null}
	 * @return the summary; never {@code null}
	 */
	public static @Nonnull String summary(@Nonnull String description) {
		String text = description.strip().replaceAll("\\s+", " ");
		int end = text.indexOf(". ");
		String result = (end < 0) ? text : text.substring(0, end + 1);
		return (result.length() > MAX_SUMMARY) ? result.substring(0, MAX_SUMMARY) + "..." : result;
	}
}
