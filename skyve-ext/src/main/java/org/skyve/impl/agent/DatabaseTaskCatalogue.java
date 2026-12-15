package org.skyve.impl.agent;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Predicate;

import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.agent.TaskEntry;
import org.skyve.agent.UnreadableTask;
import org.skyve.impl.agent.StoredDefinitionStore.StoredHead;
import org.skyve.impl.agent.StoredDefinitionStore.StoredRow;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;
import org.skyve.util.Binder;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The database half of the agent task catalogue, over the rows of {@code admin.Task} read through
 * {@link StoredDefinitionStore} with the user's customer and the sharing predicate (P16), which holds an
 * {@code admin.AgentAdministrator}'s agent too. A saved task is keyed
 * {@value StoredTaskCatalogue#SAVED_PREFIX}{@code <module>.<Name>@<owner bizId>}, so that a user's rename does not
 * change it, and carries its owner's user name for display; an override is keyed {@code <module>.<Name>}, as the file
 * task it replaces.
 *
 * <p>A listing filters by module, text and effect in the query, reading no XML ({@link #heads}); it then reads the XML
 * of a page of rows at a time, only of the rows it has not parsed ({@link #entries}), and stops once it has as many
 * tasks as asked for. A row's task is
 * parsed (against {@code task.xsd}) once per save: the parsed tasks are kept by the row's bizId and optimistic lock
 * version, the {@value #MAX_PARSED} used last, so that a search parses only what changed. (A write past Skyve that
 * changes a row's XML without its version is not seen until the row leaves the cache.)
 *
 * <p>A row that cannot be used as it is stays listed with an {@link UnreadableTask} stand-in carrying its problem, and
 * a run refuses it {@code taskInvalid}: XML that cannot be parsed or is refused before parsing (logged at WARN once
 * per version, with its bizId, never its XML), a required column with no value, a module the customer no longer has
 * (P17: a deployment that removed it), and two enabled rows of one key (a write past Skyve, as a save refuses a
 * second). A customer whose admin module does not list {@code admin.Task} (its own copy of {@code admin.xml}) has no
 * stored tasks.
 *
 * <p>Visibility past the sharing predicate (the task's roles, and the documents it opens and binds) is the whole
 * catalogue's, which applies it to every store alike.
 *
 * <p>Threading: thread-safe; the parsed tasks are kept in a synchronised map and never changed.
 */
public final class DatabaseTaskCatalogue implements StoredTaskCatalogue {
	/** The most characters of a task's summary, before {@code ...}. */
	public static final int MAX_SUMMARY = 200;
	/** The most parsed tasks kept; past it the one used least recently goes. */
	static final int MAX_PARSED = 1000;
	/** The most rows whose XML one query reads. */
	static final int PAGE = 50;

	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DatabaseTaskCatalogue.class);

	/** The tasks parsed so far (stand-ins of XML that cannot be parsed included), by row bizId and version. */
	private static final Map<String, TaskMetaData> PARSED = Collections.synchronizedMap(new LeastRecentlyUsed(MAX_PARSED));

	/**
	 * A map that keeps at most a number of entries, dropping the one used least recently. Two such maps are equal when
	 * their entries are, as any two maps are: the capacity bounds the map and is no part of its value.
	 */
	@SuppressWarnings("java:S2160") // a map's equality is its entries'; the capacity is not part of it
	static final class LeastRecentlyUsed extends LinkedHashMap<String, TaskMetaData> {
		/** For serialisation, as a map is serialisable. */
		private static final long serialVersionUID = -4170431829152618839L;
		/** The most entries kept. */
		private final int capacity;

		/**
		 * Makes the map.
		 *
		 * @param capacity the most entries kept
		 */
		LeastRecentlyUsed(int capacity) {
			super(16, 0.75f, true);
			this.capacity = capacity;
		}

		/**
		 * Drops the entry used least recently once there are more than the capacity.
		 *
		 * @param eldest the entry used least recently
		 * @return {@code true} to drop it
		 */
		@Override
		protected boolean removeEldestEntry(Map.Entry<String, TaskMetaData> eldest) {
			return size() > capacity;
		}
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Complexity: as {@link #search(User, String, String, TaskEffect, Predicate, int)} with no limit.
	 */
	@Override
	public @Nonnull List<TaskEntry> search(@Nonnull User user,
											@Nullable String text,
											@Nullable String module,
											@Nullable TaskEffect effect) {
		return search(user, text, module, effect, entry -> true, Integer.MAX_VALUE);
	}

	/**
	 * Lists the saved tasks the user may see that match the filters and a caller's own test, in the catalogue's order,
	 * stopping once there are as many as asked for.
	 *
	 * <p>Complexity: two queries (the user's groups and the rows, no XML), then, a page of {@value #PAGE} rows at a
	 * time until the limit, one for the owners' names and one for the XML of the rows not parsed yet, each parsed once.
	 *
	 * @param user the user; never {@code null}
	 * @param text words to match in the task's title and description (the description its last save derived), or
	 * 			{@code null} for any
	 * @param module the module the task must be in, or {@code null} for any
	 * @param effect the strongest effect the task may declare, or {@code null} for any
	 * @param listed the caller's test of a task that passed the filters; never {@code null}
	 * @param limit the most tasks wanted
	 * @return the tasks; never {@code null}
	 */
	public static @Nonnull List<TaskEntry> search(@Nonnull User user,
													@Nullable String text,
													@Nullable String module,
													@Nullable TaskEffect effect,
													@Nonnull Predicate<TaskEntry> listed,
													int limit) {
		List<StoredHead> heads = heads(user, text, module, effect);
		Customer customer = user.getCustomer();
		List<TaskEntry> result = new ArrayList<>();
		int found = 0;
		int size = heads.size();
		for (int from = 0; (from < size) && (found < limit); from += PAGE) {
			for (TaskEntry entry : entries(customer, heads.subList(from, Math.min(from + PAGE, size)))) {
				if ((found < limit) && listed.test(entry)) {
					result.add(entry);
					found++;
				}
			}
		}
		return result;
	}

	/**
	 * Lists what a listing needs of the enabled saved rows the user may see that match the filters, in the catalogue's
	 * order, reading no XML: so that a page of a listing counts every row and reads the XML of its own rows only
	 * ({@link #entries}). The filters run in the query
	 * ({@link StoredDefinitionStore#visibleSavedHeads}); a customer whose admin module does not list {@code admin.Task}
	 * has none.
	 *
	 * <p>Complexity: two queries, the user's groups and the rows.
	 *
	 * @param user the user; never {@code null}
	 * @param text words to match in the task's title and description (the description its last save derived), or
	 * 			{@code null} for any
	 * @param module the module the task must be in, or {@code null} for any
	 * @param effect the strongest effect the task may declare, or {@code null} for any
	 * @return the rows; never {@code null}
	 */
	public static @Nonnull List<StoredHead> heads(@Nonnull User user,
													@Nullable String text,
													@Nullable String module,
													@Nullable TaskEffect effect) {
		if (! StoredTasks.hasDocument(user.getCustomer(), StoredTasks.TASK_DOCUMENT_NAME)) {
			return List.of();
		}
		return StoredDefinitionStore.visibleSavedHeads(user, StoredTasks.TASK_DOCUMENT_NAME, module, text, effectCodes(effect));
	}

	/**
	 * Makes the catalogue's entries of some saved rows a listing read ({@link #heads}), with their owners' names, each
	 * row's task parsed once per save ({@link #MAX_PARSED} kept).
	 *
	 * <p>Complexity: one query for the owners' names and one for the XML of the rows not parsed yet, so the rows are
	 * best a page of a listing.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param heads the rows; never {@code null}
	 * @return the entries, in the rows' order; never {@code null}
	 */
	public static @Nonnull List<TaskEntry> entries(@Nonnull Customer customer, @Nonnull List<StoredHead> heads) {
		Map<String, String> ownerNames = StoredDefinitionStore.userNames(ownerIds(heads));
		Map<String, TaskMetaData> tasks = parsed(heads);
		List<TaskEntry> result = new ArrayList<>(heads.size());
		for (StoredHead head : heads) {
			String ownerId = head.ownerId();
			result.add(entry(customer, head.module(), head.name(), ownerId, tasks.get(head.bizId()), TaskStore.saved, ownerNames.get(ownerId)));
		}
		return result;
	}

	/**
	 * Returns the owners of some rows.
	 *
	 * @param heads the rows; never {@code null}
	 * @return their owners' bizIds; never {@code null}
	 */
	private static @Nonnull Set<String> ownerIds(@Nonnull List<StoredHead> heads) {
		Set<String> result = new HashSet<>();
		for (StoredHead head : heads) {
			result.add(head.ownerId());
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
		Customer customer = user.getCustomer();
		if ((! key.startsWith(SAVED_PREFIX)) || (! StoredTasks.hasDocument(customer, StoredTasks.TASK_DOCUMENT_NAME))) {
			return null;
		}
		String rest = key.substring(SAVED_PREFIX.length());
		int dot = rest.indexOf('.');
		int at = rest.lastIndexOf('@');
		if ((dot <= 0) || (at <= dot + 1) || (at == rest.length() - 1)) {
			return null;
		}
		String module = rest.substring(0, dot);
		String name = rest.substring(dot + 1, at);
		String ownerId = rest.substring(at + 1);
		List<StoredRow> rows = StoredDefinitionStore.saved(user, StoredTasks.TASK_DOCUMENT_NAME, module, name, ownerId);
		if (rows.isEmpty()) {
			return null;
		}
		return entry(customer, module, name, ownerId, one(rows), TaskStore.saved, StoredDefinitionStore.userNames(Set.of(ownerId)).get(ownerId));
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote One query; the override's owner is not shown, as an override is the customer's, not its author's.
	 */
	@Override
	public @Nullable TaskEntry override(@Nonnull User user, @Nonnull String module, @Nonnull String name) {
		Customer customer = user.getCustomer();
		if (! StoredTasks.hasDocument(customer, StoredTasks.TASK_DOCUMENT_NAME)) {
			return null;
		}
		List<StoredRow> rows = StoredDefinitionStore.system(StoredTasks.TASK_DOCUMENT_NAME, module, name);
		return rows.isEmpty() ? null : entry(customer, module, name, "", one(rows), TaskStore.system, null);
	}

	/**
	 * Returns the customer's enabled overrides, of a module or of any, each keyed {@code <module>.<Name>}, so that the
	 * whole catalogue's search reads them in one query (and the XML of those not parsed yet) rather than one for each
	 * file task.
	 *
	 * @param user the user; never {@code null}
	 * @param module the module the overrides must be in, or {@code null} for any
	 * @return a new map of the entries by key, in the order of their module and name; never {@code null}
	 */
	public static @Nonnull Map<String, TaskEntry> overrides(@Nonnull User user, @Nullable String module) {
		Map<String, TaskEntry> result = new LinkedHashMap<>();
		Customer customer = user.getCustomer();
		if (! StoredTasks.hasDocument(customer, StoredTasks.TASK_DOCUMENT_NAME)) {
			return result;
		}
		List<StoredHead> heads = StoredDefinitionStore.systemHeads(StoredTasks.TASK_DOCUMENT_NAME, module);
		int size = heads.size();
		for (int from = 0; from < size; from += PAGE) {
			List<StoredHead> page = heads.subList(from, Math.min(from + PAGE, size));
			Map<String, TaskMetaData> tasks = parsed(page);
			for (StoredHead head : page) {
				String headModule = head.module();
				String name = head.name();
				String key = headModule + '.' + name;
				TaskMetaData task = result.containsKey(key) ? duplicate(name) : tasks.get(head.bizId());
				result.put(key, entry(customer, headModule, name, "", task, TaskStore.system, null));
			}
		}
		return result;
	}

	/**
	 * Returns the codes of the effects up to one, as {@value StoredTasks#EFFECT} holds them.
	 *
	 * @param effect the strongest effect, or {@code null} for any
	 * @return the codes, or {@code null} for any effect
	 */
	private static @Nullable List<String> effectCodes(@Nullable TaskEffect effect) {
		if (effect == null) {
			return null;
		}
		List<String> result = new ArrayList<>();
		for (TaskEffect value : TaskEffect.values()) {
			if (value.compareTo(effect) <= 0) {
				result.add(value.name());
			}
		}
		return result;
	}

	/**
	 * Returns the task of the one row of a key, or a stand-in when a write past Skyve made several.
	 *
	 * @param rows the rows, at least one; never {@code null}
	 * @return the task; never {@code null}
	 */
	private static @Nonnull TaskMetaData one(@Nonnull List<StoredRow> rows) {
		StoredRow row = rows.get(0);
		return (rows.size() > 1) ? duplicate(row.name()) : parsed(row);
	}

	/**
	 * Returns the stand-in of a key that has several enabled rows.
	 *
	 * @param name the task's name; never {@code null}
	 * @return the stand-in; never {@code null}
	 */
	private static @Nonnull TaskMetaData duplicate(@Nonnull String name) {
		return new UnreadableTask(name,
									"The task has more than one enabled definition.",
									TaskProblem.DUPLICATE,
									"The task has more than one enabled definition; an agent administrator must disable or delete all but one");
	}

	/**
	 * Makes the catalogue's entry of a row, whose task is a stand-in when its module is gone.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param module the row's module; never {@code null}
	 * @param name the row's name; never {@code null}
	 * @param ownerId the owner's bizId, for a saved task's key; never {@code null}
	 * @param parsed the row's task, or {@code null} when the row is gone since it was listed
	 * @param store {@link TaskStore#saved} or {@link TaskStore#system}; never {@code null}
	 * @param ownerName the owner's user name, for a saved task, or {@code null}
	 * @return the entry; never {@code null}
	 */
	private static @Nonnull TaskEntry entry(@Nonnull Customer customer,
											@Nonnull String module,
											@Nonnull String name,
											@Nonnull String ownerId,
											@Nullable TaskMetaData parsed,
											@Nonnull TaskStore store,
											@Nullable String ownerName) {
		TaskMetaData task = (parsed == null) ? new UnreadableTask(name) : parsed;
		String description = task.getDescription();
		if ((! (task instanceof UnreadableTask)) && (StoredTasks.findModule(customer, module) == null)) {
			// the stand-in keeps the task's description, so the summary is the same
			task = new UnreadableTask(name, description, TaskProblem.MODULE, "Customer " + customer.getName() + " has no module " + module);
		}
		String key = (store == TaskStore.saved) ? SAVED_PREFIX + module + '.' + name + '@' + ownerId : module + '.' + name;
		return new TaskEntry(key,
								module,
								name,
								// a row with no name (a write past Skyve) has no title
								name.isEmpty() ? name : Binder.toTitleCase(name),
								summary(description),
								store,
								task.getEffect(),
								task.getConfirm(),
								task,
								(store == TaskStore.saved) ? ownerName : null);
	}

	/**
	 * Returns the tasks of a page of rows by bizId: from the parsed tasks kept, and the others parsed from their XML,
	 * read in one query; a row with a problem of its own, or whose XML cannot be used, a stand-in.
	 *
	 * @param heads the rows; never {@code null}
	 * @return the tasks by bizId, without a row that is gone since it was listed; never {@code null}
	 */
	private static @Nonnull Map<String, TaskMetaData> parsed(@Nonnull List<StoredHead> heads) {
		Map<String, TaskMetaData> result = new HashMap<>();
		Map<String, StoredHead> unparsed = new HashMap<>();
		for (StoredHead head : heads) {
			String bizId = head.bizId();
			String problem = head.problem();
			if (problem != null) {
				result.put(bizId, unusable(head.name(), problem));
			}
			else {
				TaskMetaData task = PARSED.get(cacheKey(bizId, head.bizVersion()));
				if (task == null) {
					unparsed.put(bizId, head);
				}
				else {
					result.put(bizId, task);
				}
			}
		}
		for (Map.Entry<String, String> xml : StoredDefinitionStore.xmls(StoredTasks.TASK_DOCUMENT_NAME, unparsed.keySet()).entrySet()) {
			String bizId = xml.getKey();
			result.put(bizId, parsed(unparsed.get(bizId), xml.getValue()));
		}
		return result;
	}

	/**
	 * Returns the task of a row a listing read, parsed from its XML ({@link #parsed(String, int, String, String, String)}).
	 *
	 * @param head the row; never {@code null}
	 * @param xml the row's XML; never {@code null}
	 * @return the task; never {@code null}
	 */
	private static @Nonnull TaskMetaData parsed(@Nonnull StoredHead head, @Nonnull String xml) {
		return parsed(head.bizId(), head.bizVersion(), head.module(), head.name(), xml);
	}

	/**
	 * Returns a row's task, parsed once per version, or a stand-in.
	 *
	 * @param row the row; never {@code null}
	 * @return the task; never {@code null}
	 */
	private static @Nonnull TaskMetaData parsed(@Nonnull StoredRow row) {
		String name = row.name();
		String problem = row.problem();
		if (problem != null) {
			return unusable(name, problem);
		}
		String bizId = row.bizId();
		int version = row.bizVersion();
		TaskMetaData result = PARSED.get(cacheKey(bizId, version));
		return (result == null) ? parsed(bizId, version, row.module(), name, row.xml()) : result;
	}

	/**
	 * Parses a row's XML and keeps the task, or for XML that cannot be used an {@link UnreadableTask}, logged at WARN
	 * with the row's bizId (once per version, as the stand-in is kept too).
	 *
	 * @param bizId the row's bizId; never {@code null}
	 * @param version the row's optimistic lock version
	 * @param module the row's module; never {@code null}
	 * @param name the row's name; never {@code null}
	 * @param xml the row's XML; never {@code null}
	 * @return the task; never {@code null}
	 */
	private static @Nonnull TaskMetaData parsed(@Nonnull String bizId, int version, @Nonnull String module, @Nonnull String name, @Nonnull String xml) {
		TaskMetaData result;
		try {
			result = StoredTasks.parse(xml);
		}
		catch (MetaDataException e) {
			LOGGER.warn("Stored agent task {} ({}.{}) cannot be read: {}", bizId, module, name, StoredTasks.parseProblem(e, xml));
			result = new UnreadableTask(name);
		}
		PARSED.put(cacheKey(bizId, version), result);
		return result;
	}

	/**
	 * Returns the stand-in of a row that has a problem of its own.
	 *
	 * @param name the row's name; never {@code null}
	 * @param problem the problem; never {@code null}
	 * @return the stand-in; never {@code null}
	 */
	private static @Nonnull TaskMetaData unusable(@Nonnull String name, @Nonnull String problem) {
		return new UnreadableTask(name, "The task's definition cannot be used.", TaskProblem.LOAD, problem);
	}

	/**
	 * Returns the key a row's parsed task is kept by.
	 *
	 * @param bizId the row's bizId; never {@code null}
	 * @param version the row's optimistic lock version
	 * @return the key; never {@code null}
	 */
	private static @Nonnull String cacheKey(@Nonnull String bizId, int version) {
		return bizId + '#' + version;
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
