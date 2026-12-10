package org.skyve.sail.engine;

import java.util.List;
import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reads the agent engine's observation as an MCP client reads it (maps, lists and scalars): its fields, actions, grids
 * and zoom path, and a grid's rows. The keys are the agent tools' contract (phase 1b's observation, and phase 2a's
 * {@code zoom} and {@code grids}).
 */
final class Observations {
	/** The key of a conversation's {@code c}. */
	static final String C = "c";
	/** The key of an observation's fields. */
	static final String FIELDS = "fields";
	/** The key of an observation's actions. */
	static final String ACTIONS = "actions";
	/** The key of an observation's grids. */
	static final String GRIDS = "grids";
	/** The key of an observation's zoom path, outermost first; absent at the root. */
	static final String ZOOM = "zoom";
	/** The key of an observation's messages. */
	static final String MESSAGES = "messages";
	/** The key of a field's, column's or data grid's binding. */
	static final String BINDING = "binding";
	/** The key of an action's name, or a list grid's name. */
	static final String NAME = "name";
	/** The key of an action's confirmation text. */
	static final String CONFIRM = "confirm";
	/** The key of a field's options. */
	static final String OPTIONS = "options";
	/** The key of an option's code. */
	static final String CODE = "code";
	/** The key of an option's description, or a lookup's description of its value. */
	static final String DESCRIPTION = "description";
	/** The key of a lookup field's query or model. */
	static final String LOOKUP = "lookup";
	/** The key of a value. */
	static final String VALUE = "value";
	/** The key of a membership's members, a list of bizIds. */
	static final String MEMBERS = "members";
	/** The key of a grid's or a page's rows. */
	static final String ROWS = "rows";
	/** The key of a row's values. */
	static final String VALUES = "values";
	/** The key of a row's bizId. */
	static final String BIZ_ID = "bizId";
	/** The conversation an observation's conversation was opened from, by a list grid's zoom or add. */
	static final String OPENED_FROM = "openedFrom";
	/** How many rows a grid has, of which its observation shows a page. */
	static final String TOTAL = "total";
	/** Whether a page of query or find rows has more after it. */
	static final String MORE = "more";
	/** A query row's business key. */
	static final String BIZ_KEY = "bizKey";
	/** The key of a list grid's query. */
	static final String QUERY = "query";
	/** The key of a list grid's model. */
	static final String MODEL = "model";
	/** The key of whether a data grid edits its rows in place. */
	static final String INLINE = "inline";
	/** The key of whether a grid has more rows than it shows. */
	static final String TRUNCATED = "truncated";
	/** The key of a message's severity. */
	static final String SEVERITY = "severity";
	/** The key of a message's text. */
	static final String SUMMARY = "summary";
	/** The key of the document of an observation. */
	static final String DOCUMENT = "document";
	/** The key of the module of an observation. */
	static final String MODULE = "module";
	/** The key of a pending question's id. */
	static final String ID = "id";
	/** The key of a pending question's title: the record it is about. */
	static final String TITLE = "title";
	/** The key of a pending question's message. */
	static final String MESSAGE = "message";
	/** The key of a pending question's buttons' codes. */
	static final String BUTTONS = "buttons";
	/** The key of a pending question's codes of the buttons that end the call. */
	static final String ABORTS = "aborts";
	/** The keys of a row's description: a grid row's {@value #DESCRIPTION}, or a query row's {@value #BIZ_KEY}. */
	private static final List<String> DESCRIBED_BY = List.of(DESCRIPTION, BIZ_KEY);

	/** Prevents instances: the reads are static. */
	private Observations() {
	}

	/**
	 * Returns a list of maps under a key, such as an observation's fields.
	 *
	 * @param map the map; never {@code null}
	 * @param key the key; never {@code null}
	 * @return the list, or an empty list if the key is absent; never {@code null}
	 */
	@SuppressWarnings("unchecked") // the agent tools' answers are maps, lists and scalars
	static @Nonnull List<Map<String, Object>> list(@Nonnull Map<String, Object> map, @Nonnull String key) {
		Object result = map.get(key);
		return (result == null) ? List.of() : (List<Map<String, Object>>) result;
	}

	/**
	 * Returns the entry of a list whose key has a value, such as the field with a binding.
	 *
	 * @param map the map holding the list; never {@code null}
	 * @param listKey the list's key; never {@code null}
	 * @param key the entry's key to match; never {@code null}
	 * @param value the value to match; never {@code null}
	 * @return the first such entry, or {@code null} if none has it
	 */
	static @Nullable Map<String, Object> entry(@Nonnull Map<String, Object> map,
												@Nonnull String listKey,
												@Nonnull String key,
												@Nonnull String value) {
		for (Map<String, Object> entry : list(map, listKey)) {
			if (value.equals(entry.get(key))) {
				return entry;
			}
		}
		return null;
	}

	/**
	 * Returns how deep in its conversation the observed frame is.
	 *
	 * @param observation the observation; never {@code null}
	 * @return the length of its zoom path: 0 at the root
	 */
	static int depth(@Nonnull Map<String, Object> observation) {
		return list(observation, ZOOM).size();
	}

	/**
	 * Returns the data grid or data repeater of the observation with a binding.
	 *
	 * @param observation the observation; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @return the grid; never {@code null}
	 * @throws IllegalStateException if the observation shows no grid with the binding
	 */
	static @Nonnull Map<String, Object> dataGrid(@Nonnull Map<String, Object> observation, @Nonnull String binding) {
		Map<String, Object> result = entry(observation, GRIDS, BINDING, binding);
		if (result == null) {
			throw new IllegalStateException("The view shows no data grid [" + binding + "]: it shows " + gridNames(observation));
		}
		return result;
	}

	/**
	 * Returns a grid of an observation by its binding (a data grid) or its name (a list grid).
	 *
	 * @param observation the observation; never {@code null}
	 * @param bindingOrName the grid's binding or name; never {@code null}
	 * @return the grid; never {@code null}
	 * @throws IllegalStateException if the observation shows no such grid
	 */
	static @Nonnull Map<String, Object> grid(@Nonnull Map<String, Object> observation, @Nonnull String bindingOrName) {
		Map<String, Object> result = entry(observation, GRIDS, BINDING, bindingOrName);
		if (result == null) {
			result = entry(observation, GRIDS, NAME, bindingOrName);
		}
		if (result == null) {
			throw new IllegalStateException("The view shows no grid [" + bindingOrName + "]: it shows " + gridNames(observation));
		}
		return result;
	}

	/**
	 * Indicates whether there are rows after a page: a grid's {@value #TOTAL} is more than the rows read so far, or a
	 * page of query or find rows says {@value #MORE}.
	 *
	 * @param page the grid or the page; never {@code null}
	 * @param read how many rows have been read so far, this page's included
	 * @return {@code true} if there are more rows
	 */
	static boolean hasMore(@Nonnull Map<String, Object> page, int read) {
		Object total = page.get(TOTAL);
		if (total instanceof Number number) {
			return read < number.longValue();
		}
		return Boolean.TRUE.equals(page.get(MORE));
	}

	/**
	 * Returns the list grid, list repeater or tree grid of the observation that shows a query or model. As in the
	 * browsers, a script written before {@code model=} worked may name a model's grid as a query.
	 *
	 * @param observation the observation; never {@code null}
	 * @param queryName the query the step names (or a model, named as a query), or {@code null}
	 * @param modelName the model the step names, or {@code null}
	 * @return the grid; never {@code null}
	 * @throws IllegalStateException if the observation shows no such grid
	 */
	static @Nonnull Map<String, Object> listGrid(@Nonnull Map<String, Object> observation,
													@Nullable String queryName,
													@Nullable String modelName) {
		Map<String, Object> result = null;
		if (modelName != null) {
			result = entry(observation, GRIDS, MODEL, modelName);
		}
		else if (queryName != null) {
			result = entry(observation, GRIDS, QUERY, queryName);
			if (result == null) {
				result = entry(observation, GRIDS, MODEL, queryName);
			}
		}
		if (result == null) {
			throw new IllegalStateException("The view shows no list grid of " + ((modelName == null) ? "query " + queryName : "model " + modelName) +
												": it shows " + gridNames(observation));
		}
		return result;
	}

	/**
	 * Names the grids an observation shows, for a failure message.
	 *
	 * @param observation the observation; never {@code null}
	 * @return the grids' bindings, queries or models; never {@code null}
	 */
	private static @Nonnull String gridNames(@Nonnull Map<String, Object> observation) {
		StringBuilder result = new StringBuilder(64).append('[');
		for (Map<String, Object> grid : list(observation, GRIDS)) {
			if (result.length() > 1) {
				result.append(", ");
			}
			Object name = grid.get(BINDING);
			if (name == null) {
				name = grid.get(NAME);
			}
			result.append(name);
		}
		return result.append(']').toString();
	}

	/**
	 * Returns the bizId of a row a SAIL step names: the row at a zero-based position, or the first row with a value
	 * containing some text. A row's values are compared as the agent tools answer them (typed JSON, so a lookup column
	 * holds a bizId and a date its ISO form), not as a browser shows them.
	 *
	 * @param rows the rows, in the order the grid shows them; never {@code null}
	 * @param row the zero-based row, or {@code null} to search
	 * @param rowContaining the text to search for when there is no row, or {@code null}
	 * @return the bizId, or {@code null} if no row is at the position or contains the text
	 */
	static @Nullable String rowBizId(@Nonnull List<Map<String, Object>> rows, @Nullable Integer row, @Nullable String rowContaining) {
		if (row != null) {
			int index = row.intValue();
			return ((index >= 0) && (index < rows.size())) ? (String) rows.get(index).get(BIZ_ID) : null;
		}
		if (rowContaining != null) {
			for (Map<String, Object> candidate : rows) {
				if (contains(candidate, rowContaining)) {
					return (String) candidate.get(BIZ_ID);
				}
			}
		}
		return null;
	}

	/**
	 * Counts the rows with a value containing some text.
	 *
	 * @param rows the rows; never {@code null}
	 * @param rowContaining the text, or {@code null} to count every row
	 * @return the count
	 */
	static int count(@Nonnull List<Map<String, Object>> rows, @Nullable String rowContaining) {
		if (rowContaining == null) {
			return rows.size();
		}
		int result = 0;
		for (Map<String, Object> candidate : rows) {
			if (contains(candidate, rowContaining)) {
				result++;
			}
		}
		return result;
	}

	/**
	 * Indicates whether a row has a value, or a description, containing some text.
	 *
	 * @param row the row; never {@code null}
	 * @param text the text; never {@code null}
	 * @return {@code true} if a value's text or the row's description contains it
	 */
	@SuppressWarnings("unchecked") // the agent tools' answers are maps, lists and scalars
	static boolean contains(@Nonnull Map<String, Object> row, @Nonnull String text) {
		for (String key : DESCRIBED_BY) {
			Object description = row.get(key);
			if ((description != null) && description.toString().contains(text)) {
				return true;
			}
		}
		Object values = row.get(VALUES);
		if (values instanceof Map<?, ?> map) {
			for (Object value : ((Map<String, Object>) map).values()) {
				if ((value != null) && value.toString().contains(text)) {
					return true;
				}
			}
		}
		return false;
	}
}
