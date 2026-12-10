package org.skyve.sail.engine;

import java.util.List;
import java.util.Map;

import org.skyve.domain.Bean;
import org.skyve.impl.web.service.agent.AgentToolNames;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reads the agent engine's observation as an MCP client reads it (maps, lists and scalars): its fields, actions, grids
 * and zoom path, and a grid's rows. The keys are the agent tools' contract ({@link AgentToolNames}).
 */
final class Observations {
	/** The keys of a row's description: a grid row's {@value AgentToolNames#DESCRIPTION_KEY}, or a query row's {@value Bean#BIZ_KEY}. */
	private static final List<String> DESCRIBED_BY = List.of(AgentToolNames.DESCRIPTION_KEY, Bean.BIZ_KEY);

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
		return list(observation, AgentToolNames.ZOOM_KEY).size();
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
		Map<String, Object> result = entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.BINDING_KEY, binding);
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
		Map<String, Object> result = entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.BINDING_KEY, bindingOrName);
		if (result == null) {
			result = entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.NAME_KEY, bindingOrName);
		}
		if (result == null) {
			throw new IllegalStateException("The view shows no grid [" + bindingOrName + "]: it shows " + gridNames(observation));
		}
		return result;
	}

	/**
	 * Indicates whether there are rows after a page: a grid's {@value AgentToolNames#TOTAL_KEY} is more than the rows read so far, or a
	 * page of query or find rows says {@value AgentToolNames#MORE_KEY}.
	 *
	 * @param page the grid or the page; never {@code null}
	 * @param read how many rows have been read so far, this page's included
	 * @return {@code true} if there are more rows
	 */
	static boolean hasMore(@Nonnull Map<String, Object> page, int read) {
		Object total = page.get(AgentToolNames.TOTAL_KEY);
		if (total instanceof Number number) {
			return read < number.longValue();
		}
		return Boolean.TRUE.equals(page.get(AgentToolNames.MORE_KEY));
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
			result = entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.MODEL_KEY, modelName);
		}
		else if (queryName != null) {
			result = entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.QUERY_KEY, queryName);
			if (result == null) {
				result = entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.MODEL_KEY, queryName);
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
		for (Map<String, Object> grid : list(observation, AgentToolNames.GRIDS_KEY)) {
			if (result.length() > 1) {
				result.append(", ");
			}
			Object name = grid.get(AgentToolNames.BINDING_KEY);
			if (name == null) {
				name = grid.get(AgentToolNames.NAME_KEY);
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
			return ((index >= 0) && (index < rows.size())) ? (String) rows.get(index).get(Bean.DOCUMENT_ID) : null;
		}
		if (rowContaining != null) {
			for (Map<String, Object> candidate : rows) {
				if (contains(candidate, rowContaining)) {
					return (String) candidate.get(Bean.DOCUMENT_ID);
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
		Object values = row.get(AgentToolNames.VALUES_KEY);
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
