package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.Month;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;

/**
 * Tests {@link TaskValues}: the view map holds what an observation lists, by binding, each value typed for an
 * expression, whether the observation was made in process (Skyve decimals, integers) or read from JSON (big decimals,
 * longs); a field with no value listed is absent; a data grid is the list of its rows; a list grid, which has no
 * binding, is not there.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class TaskValuesTest {
	private static final String DECIMAL2 = "decimal2";
	private static final String INTEGER = "integer";
	private static final String TEXT = "text";
	private static final String AMOUNT = "amount";

	/**
	 * Each wire type is typed as an expression reads it.
	 */
	@Test
	void fieldsAreTypedForExpressions() {
		Map<String, Object> observation = Map.of(AgentToolNames.FIELDS_KEY,
													List.of(field(AMOUNT, DECIMAL2, new Decimal2("22.00")),
															field("rate", "decimal5", new BigDecimal("0.10000")),
															field("tenth", "decimal10", "0.1000000000"),
															field("count", INTEGER, Integer.valueOf(3)),
															field("countFromJson", INTEGER, Long.valueOf(4)),
															field("big", "longInteger", Integer.valueOf(5)),
															field("due", "date", "2026-12-11"),
															field("at", "dateTime", "2026-12-11T10:20:30"),
															field("stamp", "timestamp", "2026-12-11T10:20:31"),
															field("time", "time", "10:20:30"),
															field("kind", "enumeration", "Travel"),
															field("category", "association", "c1"),
															field(Bean.BIZ_KEY, ConversationEngine.IMPLICIT, "Claim 1"),
															field(TEXT, TEXT, null),
															Map.of(AgentToolNames.BINDING_KEY, "photo", AgentToolNames.TYPE_KEY, "content"),
															Map.of(AgentToolNames.BINDING_KEY, "roles", AgentToolNames.TYPE_KEY, "collection",
																	AgentToolNames.MEMBERS_KEY, List.of("r1", "r2"))));
		Map<String, Object> map = TaskValues.viewMap(observation);
		assertAll(() -> assertEquals(new BigDecimal("22.00"), map.get(AMOUNT)),
					() -> assertEquals(new BigDecimal("0.10000"), map.get("rate")),
					() -> assertEquals(new BigDecimal("0.1000000000"), map.get("tenth")),
					() -> assertEquals(Integer.valueOf(3), map.get("count")),
					() -> assertEquals(Integer.valueOf(4), map.get("countFromJson")),
					() -> assertEquals(Long.valueOf(5), map.get("big")),
					() -> assertEquals(new DateOnly(LocalDate.of(2026, Month.DECEMBER, 11)), map.get("due")),
					() -> assertEquals(new DateTime(LocalDateTime.of(2026, Month.DECEMBER, 11, 10, 20, 30)), map.get("at")),
					() -> assertEquals(new Timestamp(LocalDateTime.of(2026, Month.DECEMBER, 11, 10, 20, 31)), map.get("stamp")),
					() -> assertEquals(new TimeOnly(LocalTime.of(10, 20, 30)), map.get("time")),
					() -> assertEquals("Travel", map.get("kind")),
					() -> assertEquals("c1", map.get("category")),
					() -> assertEquals("Claim 1", map.get(Bean.BIZ_KEY)),
					() -> assertTrue(map.containsKey(TEXT)),
					() -> assertNull(map.get(TEXT)),
					() -> assertFalse(map.containsKey("photo"), "a value the observation leaves out is absent"),
					() -> assertEquals(List.of("r1", "r2"), map.get("roles")));
	}

	/**
	 * A data grid is the list of the rows the observation shows, each its bizId and its typed cells; a list grid, with
	 * no binding, is not there.
	 */
	@Test
	void aDataGridIsTheListOfItsRows() {
		Map<String, Object> row = Map.of(Bean.DOCUMENT_ID, "l1",
											AgentToolNames.VALUES_KEY, Map.of(AMOUNT, new Decimal2("2.25"), TEXT, "L1"));
		Map<String, Object> grid = Map.of(AgentToolNames.BINDING_KEY, "lines",
											AgentToolNames.COLUMNS_KEY, List.of(column(AMOUNT, DECIMAL2), column(TEXT, TEXT)),
											AgentToolNames.ROWS_KEY, List.of(row, Map.of(Bean.DOCUMENT_ID, "l2")));
		Map<String, Object> list = Map.of(AgentToolNames.NAME_KEY, "list",
											AgentToolNames.ROWS_KEY, List.of(Map.of(Bean.DOCUMENT_ID, "x")));
		Map<String, Object> map = TaskValues.viewMap(Map.of(AgentToolNames.GRIDS_KEY, List.of(grid, list)));
		Map<String, Object> first = new LinkedHashMap<>();
		first.put(Bean.DOCUMENT_ID, "l1");
		first.put(AMOUNT, new BigDecimal("2.25"));
		first.put(TEXT, "L1");
		assertAll(() -> assertEquals(List.of(first, Map.of(Bean.DOCUMENT_ID, "l2")), map.get("lines")),
					() -> assertEquals(1, map.size(), map::toString));
	}

	/**
	 * A Skyve decimal is a {@link BigDecimal} for an expression, in a list or a map too; anything else is itself.
	 */
	@Test
	void decimalsAreBigDecimalsWhereverTheyAre() {
		Object text = "x";
		Map<String, Object> nested = new HashMap<>();
		nested.put(AMOUNT, new Decimal2("1.50"));
		nested.put(TEXT, text);
		assertAll(() -> assertEquals(new BigDecimal("1.50"), TaskValues.forExpression(new Decimal2("1.50"))),
					() -> assertEquals(List.of(new BigDecimal("1.50"), text), TaskValues.forExpression(List.of(new Decimal2("1.50"), text))),
					() -> assertEquals(Map.of(AMOUNT, new BigDecimal("1.50"), TEXT, text), TaskValues.forExpression(nested)),
					() -> assertSame(text, TaskValues.forExpression(text)),
					() -> assertNull(TaskValues.forExpression(null)));
	}

	/**
	 * Builds an observed field.
	 */
	private static Map<String, Object> field(String binding, String type, Object value) {
		Map<String, Object> result = new HashMap<>();
		result.put(AgentToolNames.BINDING_KEY, binding);
		result.put(AgentToolNames.TYPE_KEY, type);
		result.put(AgentToolNames.VALUE_KEY, value);
		return result;
	}

	/**
	 * Builds an observed data grid column.
	 */
	private static Map<String, Object> column(String binding, String type) {
		return Map.of(AgentToolNames.BINDING_KEY, binding, AgentToolNames.TYPE_KEY, type);
	}
}
