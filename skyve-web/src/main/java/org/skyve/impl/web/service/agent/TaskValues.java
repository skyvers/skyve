package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Turns what the conversation engine answers into what a task expression sees: the current view's visible fields as a
 * flat map keyed by binding, and each value as an expression reads it.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
final class TaskValues {
	/**
	 * Prevents construction: the class is static.
	 */
	private TaskValues() {
		// static
	}

	/**
	 * Returns the current view's visible fields from an observation, as the {@code bean} of a task expression: a flat
	 * map keyed by binding as the observation lists them ({@code "contact.name"}). Only what the observation lists is
	 * there: a hidden field, a field bound to a {@code secret} attribute and a value the observation leaves out (such as
	 * a file the user may not access) are absent.
	 *
	 * <p>A field's value is typed as {@link AgentValues#decode} types a value on the wire, a decimal as a
	 * {@link BigDecimal} (so that EL keeps its scale), an integer as an {@link Integer}, a long integer as a {@link Long},
	 * a date, date-time, timestamp or time as Skyve's type; an enumeration stays its code, an association its bizId, a
	 * geometry its Well-Known Text and an implicit attribute its text. A membership field is the list of its members'
	 * bizIds, and a data grid, under its binding, the list of the rows the observation shows, each a map of its bizId
	 * and its columns' values by binding, typed the same way.
	 *
	 * @param observation a conversation call's result ({@link org.skyve.agent.AgentAnswer#result()}); never
	 * 			{@code null}
	 * @return the fields by binding; never {@code null}
	 */
	static @Nonnull Map<String, Object> viewMap(@Nonnull Map<String, Object> observation) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (Object item : list(observation.get(AgentToolNames.FIELDS_KEY))) {
			Map<?, ?> field = (Map<?, ?>) item;
			String binding = (String) field.get(AgentToolNames.BINDING_KEY);
			Object members = field.get(AgentToolNames.MEMBERS_KEY);
			if (members != null) {
				result.put(binding, forExpression(members));
			}
			else if (field.containsKey(AgentToolNames.VALUE_KEY)) {
				result.put(binding, decode((String) field.get(AgentToolNames.TYPE_KEY), field.get(AgentToolNames.VALUE_KEY)));
			}
		}
		for (Object item : list(observation.get(AgentToolNames.GRIDS_KEY))) {
			Map<?, ?> grid = (Map<?, ?>) item;
			Object binding = grid.get(AgentToolNames.BINDING_KEY);
			if (binding != null) {
				result.put((String) binding, rows(grid));
			}
		}
		return result;
	}

	/**
	 * Returns a value as a task expression sees it: a Skyve {@code Decimal} as a {@link java.math.BigDecimal}, so that
	 * EL keeps its precision and scale, in a list or map too.
	 *
	 * @param value the value, as the engine or the caller's inputs give it, or {@code null}
	 * @return the value for an expression, or {@code null}; a new list or map for a list or map
	 */
	static @Nullable Object forExpression(@Nullable Object value) {
		if (value instanceof Decimal decimal) {
			return decimal.bigDecimalValue();
		}
		if (value instanceof List<?> values) {
			List<Object> result = new ArrayList<>(values.size());
			for (Object element : values) {
				result.add(forExpression(element));
			}
			return result;
		}
		if (value instanceof Map<?, ?> values) {
			Map<Object, Object> result = new LinkedHashMap<>();
			for (Map.Entry<?, ?> entry : values.entrySet()) {
				result.put(entry.getKey(), forExpression(entry.getValue()));
			}
			return result;
		}
		return value;
	}

	/**
	 * Returns the rows a data grid's observation shows, each a map of its bizId and its columns' values by binding.
	 *
	 * @param grid the grid's observation
	 * @return the rows; never {@code null}
	 */
	private static @Nonnull List<Object> rows(@Nonnull Map<?, ?> grid) {
		Map<Object, String> types = new HashMap<>();
		for (Object item : list(grid.get(AgentToolNames.COLUMNS_KEY))) {
			Map<?, ?> column = (Map<?, ?>) item;
			types.put(column.get(AgentToolNames.BINDING_KEY), (String) column.get(AgentToolNames.TYPE_KEY));
		}
		List<Object> result = new ArrayList<>();
		for (Object item : list(grid.get(AgentToolNames.ROWS_KEY))) {
			Map<?, ?> row = (Map<?, ?>) item;
			Map<Object, Object> values = new LinkedHashMap<>();
			values.put(Bean.DOCUMENT_ID, row.get(Bean.DOCUMENT_ID));
			if (row.get(AgentToolNames.VALUES_KEY) instanceof Map<?, ?> cells) {
				for (Map.Entry<?, ?> cell : cells.entrySet()) {
					Object binding = cell.getKey();
					values.put(binding, decode(types.get(binding), cell.getValue()));
				}
			}
			result.add(values);
		}
		return result;
	}

	/**
	 * Types a value on the wire for an expression (see {@link #viewMap(Map)}).
	 *
	 * @param type the name of its attribute type, {@code implicit} for an implicit attribute, or {@code null} when
	 * 			not known
	 * @param value the value on the wire, or {@code null}
	 * @return the typed value, or {@code null}
	 */
	private static @Nullable Object decode(@Nullable String type, @Nullable Object value) {
		if ((value == null) || (type == null) || ConversationEngine.IMPLICIT.equals(type)) {
			return forExpression(value);
		}
		return switch (AttributeType.valueOf(type)) {
			case decimal2, decimal5, decimal10 -> (value instanceof Decimal decimal) ? decimal.bigDecimalValue() : new BigDecimal(value.toString());
			case integer -> Integer.valueOf(((Number) value).intValue());
			case longInteger -> Long.valueOf(((Number) value).longValue());
			case date -> new DateOnly(LocalDate.parse((String) value));
			case dateTime -> new DateTime(LocalDateTime.parse((String) value));
			case timestamp -> new Timestamp(LocalDateTime.parse((String) value));
			case time -> new TimeOnly(LocalTime.parse((String) value));
			default -> forExpression(value);
		};
	}

	/**
	 * Returns an observation's list, or an empty one when it has none.
	 *
	 * @param value the observation's value
	 * @return the list; never {@code null}
	 */
	private static @Nonnull List<?> list(@Nullable Object value) {
		return (value instanceof List<?> result) ? result : List.of();
	}
}
