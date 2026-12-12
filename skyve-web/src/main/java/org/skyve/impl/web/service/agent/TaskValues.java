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

import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.repository.task.TaskLiterals;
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
	 * <p>A field's value is typed as {@link AgentValues#decode} types a value on the wire, a decimal as its Skyve type at
	 * its scale ({@code Decimal2}, {@code Decimal5} or {@code Decimal10}), an integer as an {@link Integer}, a long
	 * integer as a {@link Long}, a date, date-time, timestamp or time as Skyve's type; an enumeration stays its code, an
	 * association its bizId and an implicit attribute its text; a geometry, which the observation gives as its
	 * Well-Known Text, is a JTS {@link Geometry}, so that an expression can measure it. A membership field is the list of
	 * its members' bizIds, and a data grid, under its binding, the list of the rows the observation shows, each a map
	 * of its bizId and its columns' values by binding, typed the same way.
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
				result.put(binding, members);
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
		if ((type == null) || ConversationEngine.IMPLICIT.equals(type)) {
			return value;
		}
		return decode(AttributeType.valueOf(type), value);
	}

	/**
	 * Types a value on the wire, of an attribute type, for an expression: a decimal as its Skyve type at its scale, a
	 * whole number as an {@code Integer} or a {@code Long}, a date, time, date-time or timestamp as its Skyve type, and
	 * a geometry from its Well-Known Text; any other as it is.
	 *
	 * @param attributeType the attribute's type; never {@code null}
	 * @param value the value on the wire, or {@code null}
	 * @return the typed value, or {@code null}
	 */
	static @Nullable Object decode(@Nonnull AttributeType attributeType, @Nullable Object value) {
		if (value == null) {
			return null;
		}
		return switch (attributeType) {
			case decimal2, decimal5, decimal10 -> AgentValues.atScale(attributeType, (value instanceof Number number) ? number : new BigDecimal(value.toString()));
			case integer -> Integer.valueOf(((Number) value).intValue());
			case longInteger -> Long.valueOf(((Number) value).longValue());
			case date -> new DateOnly(LocalDate.parse((String) value));
			case dateTime -> new DateTime(LocalDateTime.parse((String) value));
			case timestamp -> new Timestamp(LocalDateTime.parse((String) value));
			case time -> new TimeOnly(LocalTime.parse((String) value));
			case geometry -> geometry(value);
			default -> value;
		};
	}

	/**
	 * Reads a geometry from its Well-Known Text, as {@link TaskLiterals} reads a geometry literal.
	 *
	 * @param value the geometry, or its text; never {@code null}
	 * @return the geometry; never {@code null}
	 * @throws IllegalStateException if the text is not a geometry's
	 */
	private static @Nonnull Geometry geometry(@Nonnull Object value) {
		if (value instanceof Geometry geometry) {
			return geometry;
		}
		Object result = TaskLiterals.decode(AttributeType.geometry, value.toString());
		if (result instanceof Geometry geometry) {
			return geometry;
		}
		throw new IllegalStateException("A geometry value is not Well-Known Text: " + value);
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
