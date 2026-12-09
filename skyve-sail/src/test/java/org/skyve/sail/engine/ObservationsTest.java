package org.skyve.sail.engine;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

/**
 * Tests {@link Observations}: reading the engine's observations as the SAIL engine executor does.
 */
@SuppressWarnings("static-method")
class ObservationsTest {
	/** A data grid of two rows. */
	private static final Map<String, Object> ITEMS = Map.of(Observations.BINDING, "items",
															Observations.ROWS, List.of(row("a", "Apple tart", 1L), row("b", "Banana", 22L)));
	/** A list grid of a query. */
	private static final Map<String, Object> CONTACTS = Map.of(Observations.NAME, "contacts", Observations.QUERY, "qContacts", Observations.ROWS, List.of());
	/** A list grid of a model. */
	private static final Map<String, Object> MODELLED = Map.of(Observations.NAME, "modelled", Observations.MODEL, "mThings");
	/** An observation, zoomed two deep, showing the grids. */
	private static final Map<String, Object> OBSERVATION = Map.of(Observations.GRIDS, List.of(ITEMS, CONTACTS, MODELLED),
																	Observations.ZOOM, List.of("items", "subItems"));

	/**
	 * Makes a grid row.
	 *
	 * @param bizId the row's bizId
	 * @param description its description
	 * @param quantity its quantity value
	 * @return the row
	 */
	private static Map<String, Object> row(String bizId, String description, long quantity) {
		return Map.of(Observations.BIZ_ID, bizId, Observations.DESCRIPTION, description, Observations.VALUES, Map.of("quantity", Long.valueOf(quantity)));
	}

	@Test
	void aMissingListIsEmpty() {
		assertTrue(Observations.list(Map.of(), Observations.GRIDS).isEmpty());
	}

	@Test
	void anEntryIsFoundByKeyAndValue() {
		assertSame(ITEMS, Observations.entry(OBSERVATION, Observations.GRIDS, Observations.BINDING, "items"));
		assertNull(Observations.entry(OBSERVATION, Observations.GRIDS, Observations.BINDING, "nothing"));
	}

	@Test
	void theDepthIsTheZoomPathsLength() {
		assertEquals(2, Observations.depth(OBSERVATION));
		assertEquals(0, Observations.depth(Map.of()));
	}

	@Test
	void aDataGridIsFoundByBindingOrRefusedNamingTheGridsShown() {
		assertSame(ITEMS, Observations.dataGrid(OBSERVATION, "items"));
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> Observations.dataGrid(OBSERVATION, "missing"));
		assertEquals("The view shows no data grid [missing]: it shows [items, contacts, modelled]", e.getMessage());
	}

	@Test
	void aListGridIsFoundByModelOrQueryOrRefused() {
		assertSame(MODELLED, Observations.listGrid(OBSERVATION, "qContacts", "mThings"));
		assertSame(CONTACTS, Observations.listGrid(OBSERVATION, "qContacts", null));
		// a model's grid named as a query, as scripts did before model= worked
		assertSame(MODELLED, Observations.listGrid(OBSERVATION, "mThings", null));
		IllegalStateException query = assertThrows(IllegalStateException.class, () -> Observations.listGrid(OBSERVATION, "qOther", null));
		String queryMessage = query.getMessage();
		assertTrue(queryMessage.startsWith("The view shows no list grid of query qOther"), queryMessage);
		IllegalStateException model = assertThrows(IllegalStateException.class, () -> Observations.listGrid(OBSERVATION, null, "mOther"));
		String modelMessage = model.getMessage();
		assertTrue(modelMessage.startsWith("The view shows no list grid of model mOther"), modelMessage);
		assertThrows(IllegalStateException.class, () -> Observations.listGrid(OBSERVATION, null, null));
	}

	@Test
	void aRowIsFoundByPositionOrText() {
		List<Map<String, Object>> rows = Observations.list(ITEMS, Observations.ROWS);
		assertEquals("b", Observations.rowBizId(rows, Integer.valueOf(1), null));
		assertNull(Observations.rowBizId(rows, Integer.valueOf(2), null));
		assertNull(Observations.rowBizId(rows, Integer.valueOf(-1), null));
		assertEquals("b", Observations.rowBizId(rows, null, "Ban"));
		assertEquals("b", Observations.rowBizId(rows, null, "22"));
		assertNull(Observations.rowBizId(rows, null, "Cherry"));
		assertNull(Observations.rowBizId(rows, null, null));
	}

	@Test
	void rowsAreCountedAllOrContainingText() {
		List<Map<String, Object>> rows = Observations.list(ITEMS, Observations.ROWS);
		assertEquals(2, Observations.count(rows, null));
		assertEquals(2, Observations.count(rows, "a"));
		assertEquals(1, Observations.count(rows, "App"));
		assertEquals(0, Observations.count(rows, "Cherry"));
	}

	@Test
	void aGridIsFoundByBindingOrName() {
		assertSame(ITEMS, Observations.grid(OBSERVATION, "items"));
		assertSame(CONTACTS, Observations.grid(OBSERVATION, "contacts"));
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> Observations.grid(OBSERVATION, "missing"));
		assertEquals("The view shows no grid [missing]: it shows [items, contacts, modelled]", e.getMessage());
	}

	@Test
	void thereAreMoreRowsBelowTheTotalOrWhenThePageSaysSo() {
		assertTrue(Observations.hasMore(Map.of(Observations.TOTAL, Long.valueOf(3)), 2));
		assertFalse(Observations.hasMore(Map.of(Observations.TOTAL, Long.valueOf(3)), 3));
		assertTrue(Observations.hasMore(Map.of(Observations.MORE, Boolean.TRUE), 100));
		assertFalse(Observations.hasMore(Map.of(), 0));
	}

	@Test
	void aQueryRowIsMatchedByItsBizKey() {
		assertTrue(Observations.contains(Map.of(Observations.BIZ_KEY, "Claim R-1"), "R-1"));
	}

	@Test
	void aRowWithoutDescriptionOrValuesContainsNothing() {
		assertFalse(Observations.contains(Map.of(Observations.BIZ_ID, "x"), "x"));
	}
}
