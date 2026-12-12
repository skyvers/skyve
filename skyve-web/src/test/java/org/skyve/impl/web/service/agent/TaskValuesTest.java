package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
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
import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * Tests {@link TaskValues}: the view map holds what an observation lists, by binding, each value typed for an
 * expression, whether the observation was made in process (Skyve decimals, integers) or read from JSON (big decimals,
 * longs), a decimal as its Skyve type at its scale (gap D33); a field with no value listed is absent; a data grid is the list of its rows; a list grid, which has no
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
		assertAll(() -> assertEquals(new Decimal2("22.00"), assertInstanceOf(Decimal2.class, map.get(AMOUNT))),
					() -> assertEquals(new Decimal5("0.10000"), assertInstanceOf(Decimal5.class, map.get("rate"))),
					() -> assertEquals(new Decimal10("0.1000000000"), assertInstanceOf(Decimal10.class, map.get("tenth"))),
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
		first.put(AMOUNT, new Decimal2("2.25"));
		first.put(TEXT, "L1");
		assertAll(() -> assertEquals(List.of(first, Map.of(Bean.DOCUMENT_ID, "l2")), map.get("lines")),
					() -> assertEquals(1, map.size(), map::toString));
	}

	/**
	 * A decimal is put at its field's scale whatever number or text the observation gives, and one with more places than
	 * its type keeps fails loudly; members and an untyped value are the observation's own.
	 */
	@Test
	void decimalsAreAtTheirFieldsScaleAndOtherValuesAreThemselves() {
		List<String> members = List.of("r1");
		Object implicit = new Decimal2("1.50");
		Map<String, Object> map = TaskValues.viewMap(Map.of(AgentToolNames.FIELDS_KEY,
															List.of(field("whole", DECIMAL2, Long.valueOf(3)),
																	field("short", "decimal5", "1.5"),
																	field("wide", "decimal10", new Decimal2("1.25")),
																	field("total", ConversationEngine.IMPLICIT, implicit),
																	Map.of(AgentToolNames.BINDING_KEY, "roles", AgentToolNames.TYPE_KEY, "collection",
																			AgentToolNames.MEMBERS_KEY, members))));
		Map<String, Object> tooPrecise = Map.of(AgentToolNames.FIELDS_KEY, List.of(field(AMOUNT, DECIMAL2, new BigDecimal("1.255"))));
		assertAll(() -> assertEquals("3.00", assertInstanceOf(Decimal2.class, map.get("whole")).toString()),
					() -> assertEquals("1.50000", assertInstanceOf(Decimal5.class, map.get("short")).toString()),
					() -> assertEquals("1.2500000000", assertInstanceOf(Decimal10.class, map.get("wide")).toString()),
					() -> assertSame(implicit, map.get("total")),
					() -> assertSame(members, map.get("roles")),
					() -> assertThrows(IllegalStateException.class, () -> TaskValues.viewMap(tooPrecise)));
	}

	/**
	 * A geometry, which the observation gives as its Well-Known Text, is a JTS geometry for an expression (decision O2),
	 * a geometry already read is kept, text that is not a geometry's fails loudly, and a geometry a task gives back out
	 * is its Well-Known Text again.
	 */
	@Test
	void aGeometryIsAGeometryInAndWellKnownTextOut() {
		Map<String, Object> map = TaskValues.viewMap(Map.of(AgentToolNames.FIELDS_KEY,
															List.of(field("where", "geometry", "POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))"))));
		Map<String, Object> notGeometry = Map.of(AgentToolNames.FIELDS_KEY, List.of(field("where", "geometry", "POLYGON ((0 0")));
		Geometry where = assertInstanceOf(Geometry.class, map.get("where"));
		Map<String, Object> read = TaskValues.viewMap(Map.of(AgentToolNames.FIELDS_KEY, List.of(field("where", "geometry", where))));
		assertAll(() -> assertEquals(4.0, where.getArea()),
					() -> assertSame(where, read.get("where")),
					() -> assertEquals("A geometry value is not Well-Known Text: POLYGON ((0 0",
										assertThrows(IllegalStateException.class, () -> TaskValues.viewMap(notGeometry)).getMessage()),
					() -> assertEquals("POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))", DefaultTaskRunner.wire(AttributeType.geometry, where)),
					() -> assertEquals("POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))", DefaultTaskRunner.wire(where)));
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
