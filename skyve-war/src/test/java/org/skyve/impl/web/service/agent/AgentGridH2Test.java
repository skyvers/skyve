package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.action;
import static org.skyve.impl.web.service.agent.AgentConversationClient.actions;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import modules.kitchensink.AgentGridFixtureRow.AgentGridFixtureRowBizlet;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureLine;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.kitchensink.domain.ConditionsFixture;
import modules.kitchensink.domain.ConditionsFixtureNode;
import modules.kitchensink.domain.EscapingFixture;
import modules.kitchensink.domain.InlineGrid;
import modules.kitchensink.domain.LookupDescription;
import modules.kitchensink.domain.ModelLookupFixture;
import modules.kitchensink.domain.ModelLookupRow;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent grid fixture's edit view through the agent service's grid and zoom tools, as an agent would with a
 * {@code write} token: rows added through a data grid, filled in the zoom, zoomed out and saved with OK; an inline
 * grid's cells set in place; a zoom out that does not validate; remove, and its disable condition; the record's own
 * operations refused below it; list grids whose rows depend on the bean, their select and zoom; actions tagged human
 * held for the person at each place an agent can reach them, and those tagged never refused; a lookup's Edit and New
 * and the zoomIn widget; the rights each operation needs; and the observation's row cap and the rows tool's limits.
 * Each bizlet hook is counted by the fixture, so that each is seen to run once.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentGridH2Test extends AbstractSkyveTest {
	private static final String GRID_FIXTURE = AgentGridFixture.DOCUMENT_NAME;
	private static final String ROWS = AgentGridFixture.rowsPropertyName;
	private static final String LINES = AgentGridFixture.linesPropertyName;
	private static final String NAME = AgentGridFixture.namePropertyName;
	private static final String CATEGORY = AgentGridFixture.categoryPropertyName;
	private static final String CATEGORIES = "qAgentFixtureCategories";
	private static final String NEVER_CATEGORIES = "qAgentFixtureCategories#2";
	private static final String LISTED = "qAgentFixtureCategories#3";
	private static final String ESCAPING_ROWS = EscapingFixture.gridRowsPropertyName;
	private static final String ESCAPING_LIST = "qEscapingFixture";
	private static final String RERENDER_FIXTURE = "RerenderFixture";
	private static final String NODES = "qConditionsFixtureNodes";
	private static final String CONDITIONS_GRID = "dataGrid1";
	private static final String MODEL_LOOKUP_FIXTURE = ModelLookupFixture.DOCUMENT_NAME;
	private static final String MODEL_LOOKUP_ROWS = ModelLookupFixture.rowsPropertyName;
	private static final String MODEL_LOOKUP_SELECTION = ModelLookupRow.selectionPropertyName;
	private static final String MODEL_LOOKUP_SINGLE = ModelLookupRow.singleSelectionPropertyName;
	private static final String HUMAN_ACTION = "HumanAction";
	private static final String NEVER_ACTION = "NeverAction";
	private static final String TRAVEL = "Travel";
	private static final String GRIDS = AgentToolNames.GRIDS_KEY;
	private static final String KITCHEN_SINK_DOCUMENT = "KitchenSink";
	private static final String INLINE_GRID = "inlineGrid";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixture's view, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores access control and the customer's agent roles, and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Two rows are added through the Rows grid, each filled in its zoom and zoomed out of, and the record is saved with
	 * OK, which ends the conversation; the rows are in the database, and the row bizlet's Add and ZoomOut, and the
	 * fixture bizlet's OK, each ran once for each.
	 */
	@Test
	@SuppressWarnings("java:S5961") // one order's whole life, each step checked
	void rowsAreAddedThroughTheGridFilledInTheZoomAndSavedWithOk() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Order 1");
		Map<String, Object> root = ok(client.observe(conversation));
		Map<String, Object> added = ok(add(conversation, ROWS));
		String first = c(added);
		first = client.setOk(first, AgentGridFixtureRow.namePropertyName, "First");
		first = client.setOk(first, AgentGridFixtureRow.amountPropertyName, new BigDecimal("10.50"));
		Map<String, Object> zoomedOut = ok(zoomOut(first));
		String second = client.setOk(c(ok(add(c(zoomedOut), ROWS))), AgentGridFixtureRow.namePropertyName, "Second");
		Map<String, Object> back = ok(zoomOut(second));
		Map<String, Object> saved = ok(client.call(AgentToolNames.OK, args(c(back))));
		AgentAnswer ended = client.observe(c(back));
		AgentGridFixture stored = stored(bizId(saved));

		List<Map<String, Object>> zoom = list(added, AgentToolNames.ZOOM_KEY);
		Map<String, Object> rows = grid(back, ROWS);
		List<AgentGridFixtureRow> storedRows = stored.getRows();
		List<String> names = new ArrayList<>();
		for (AgentGridFixtureRow row : storedRows) {
			names.add(row.getName());
		}
		assertAll(() -> assertNull(root.get(AgentToolNames.ZOOM_KEY), "no zoom at the record"),
					() -> assertTrue(actions(root).containsAll(List.of("OK", "Cancel", "Save")), actions(root).toString()),
					() -> assertFalse(actions(root).contains("ZoomOut"), actions(root).toString()),
					() -> assertEquals(1, zoom.size()),
					() -> assertEquals(ROWS, zoom.get(0).get(AgentToolNames.BINDING_KEY)),
					() -> assertEquals(bizId(added), zoom.get(0).get(AgentToolNames.ROW_KEY)),
					() -> assertEquals("kitchensink.AgentGridFixtureRow", zoom.get(0).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(AgentGridFixtureRow.DOCUMENT_NAME, added.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertTrue(actions(added).contains("ZoomOut"), actions(added).toString()),
					() -> assertFalse(actions(added).contains("Save") || actions(added).contains("OK"), actions(added).toString()),
					() -> assertNull(zoomedOut.get(AgentToolNames.ZOOM_KEY), "back at the record"),
					() -> assertEquals(new Decimal2("10.50"), rowValues(grid(zoomedOut, ROWS), 0).get(AgentGridFixtureRow.amountPropertyName)),
					() -> assertEquals(2, list(rows, AgentToolNames.ROWS_KEY).size()),
					() -> assertEquals(Integer.valueOf(2), rows.get(AgentToolNames.TOTAL_KEY)),
					() -> assertEquals(Boolean.FALSE, rows.get(AgentToolNames.TRUNCATED_KEY)),
					() -> assertEquals("dataGrid", rows.get(AgentToolNames.KIND_KEY)),
					() -> assertEquals(Boolean.TRUE, rows.get(AgentToolNames.CAN_ADD_KEY)),
					() -> assertEquals(Integer.valueOf(2), value(back, AgentGridFixture.addCountPropertyName)),
					() -> assertEquals(Integer.valueOf(2), value(back, AgentGridFixture.zoomOutCountPropertyName)),
					() -> assertEquals(Boolean.TRUE, saved.get(AgentToolNames.SAVED_KEY)),
					() -> assertRefused(ended, AgentRefusal.CONVERSATION_ENDED),
					() -> assertEquals(List.of("First", "Second"), names),
					() -> assertEquals(new Decimal2("10.50"), storedRows.get(0).getAmount()),
					() -> assertEquals(Integer.valueOf(2), stored.getAddCount()),
					() -> assertEquals(Integer.valueOf(0), stored.getEditCount()),
					() -> assertEquals(Integer.valueOf(2), stored.getZoomOutCount()),
					() -> assertEquals(Integer.valueOf(1), stored.getOkCount()));
	}

	/**
	 * A line is added to the inline Lines grid without zooming into it, and its Name and Amount cells are set in place
	 * with set's grid and row; its Code cell, whose column is not editable, and a cell of the Rows grid, which is not
	 * inline, are refused as disabled; a cell needs both its grid and a row that is a bizId. The record saves with the
	 * line.
	 */
	@Test
	void anInlineGridsCellsAreSetInPlace() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Inline");
		Map<String, Object> added = ok(add(conversation, LINES));
		String line = rowId(grid(added, LINES), 0);
		conversation = c(ok(cell(c(added), LINES, line, AgentGridFixtureLine.namePropertyName, "L1")));
		Map<String, Object> amounted = ok(cell(conversation, LINES, line, AgentGridFixtureLine.amountPropertyName, new BigDecimal("2.25")));
		AgentAnswer code = cell(conversation, LINES, line, AgentGridFixtureLine.codePropertyName, "C");
		String row = rowId(grid(ok(zoomOut(client.setOk(c(ok(add(conversation, ROWS))), AgentGridFixtureRow.namePropertyName, "R"))), ROWS), 0);
		AgentAnswer notInline = cell(conversation, ROWS, row, AgentGridFixtureRow.namePropertyName, "X");
		AgentAnswer noRow = cell(conversation, LINES, "nosuchrow", AgentGridFixtureLine.namePropertyName, "X");
		AgentAnswer gridOnly = client.call(AgentToolNames.SET, args(conversation, AgentToolNames.GRID_KEY, LINES,
																AgentToolNames.BINDING_KEY, AgentGridFixtureLine.namePropertyName, AgentToolNames.VALUE_KEY, "X"));
		AgentAnswer notARow = cell(conversation, LINES, "x').name", AgentGridFixtureLine.namePropertyName, "X");
		AgentAnswer bracketed = cell(conversation, LINES, "x[0]", AgentGridFixtureLine.namePropertyName, "X");
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(conversation)));
		AgentGridFixture stored = stored(bizId(saved));

		Map<String, Object> values = rowValues(grid(amounted, LINES), 0);
		AgentGridFixtureLine storedLine = stored.getLines().get(0);
		assertAll(() -> assertNull(added.get(AgentToolNames.ZOOM_KEY), "an inline add does not zoom"),
					() -> assertEquals(Boolean.TRUE, grid(added, LINES).get(AgentToolNames.INLINE_KEY)),
					() -> assertEquals("L1", values.get(AgentGridFixtureLine.namePropertyName)),
					() -> assertEquals(new Decimal2("2.25"), values.get(AgentGridFixtureLine.amountPropertyName)),
					() -> assertRefused(code, "disabled"),
					() -> assertRefused(notInline, "disabled"),
					() -> assertRefused(noRow, AgentRefusal.NOT_FOUND),
					() -> assertRefused(gridOnly, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(notARow, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(bracketed, AgentRefusal.BAD_REQUEST),
					() -> assertEquals("A row is a bizId", bracketed.message()),
					() -> assertEquals("L1", storedLine.getName()),
					() -> assertEquals(new Decimal2("2.25"), storedLine.getAmount()),
					() -> assertNull(storedLine.getCode()));
	}

	/**
	 * Zooming out of a row whose required Name is empty is refused as invalid, with the field's message, and the zoom
	 * stays; once Name is set, the zoom out runs the row bizlet's ZoomOut once (the refused one was rolled back).
	 */
	@Test
	void aZoomOutThatDoesNotValidateIsInvalidAndTheZoomStays() {
		String conversation = c(ok(add(client.conversation(GRID_FIXTURE), ROWS)));
		AgentAnswer invalid = zoomOut(conversation);
		Map<String, Object> still = ok(client.observe(conversation));
		Map<String, Object> out = ok(zoomOut(client.setOk(conversation, AgentGridFixtureRow.namePropertyName, "Named")));

		assertAll(() -> assertRefused(invalid, AgentRefusal.INVALID),
					() -> assertTrue(String.valueOf(invalid.message()).contains("Name"), invalid.message()),
					() -> assertEquals(1, list(still, AgentToolNames.ZOOM_KEY).size(), "still zoomed in"),
					() -> assertEquals(AgentGridFixtureRow.DOCUMENT_NAME, still.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertNull(out.get(AgentToolNames.ZOOM_KEY)),
					() -> assertEquals(Integer.valueOf(1), value(out, AgentGridFixture.zoomOutCountPropertyName)));
	}

	/**
	 * Remove of a row by the grid runs the row bizlet's Remove once and takes the row out; with Lock Rows set, the
	 * grid's remove is disabled and refused, by the grid and from inside a zoom into the row, which then lists no
	 * Remove; and a row zoomed into is removed with remove and no row, which zooms out. Once saved, a row's zoom
	 * lists Remove to a user who may delete it, as SmartClient's zoomed-in view does, and removes it.
	 */
	@Test
	@SuppressWarnings("java:S5961") // the grid's and the zoom's removes, each checked
	void removeRunsTheBizletsRemoveAndIsRefusedWhenTheGridDisablesIt() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Removing");
		conversation = addRow(conversation, "a");
		Map<String, Object> two = ok(client.observe(addRow(conversation, "b")));
		Map<String, Object> rows = grid(two, ROWS);
		String a = rowId(rows, 0);
		String b = rowId(rows, 1);
		Map<String, Object> removed = ok(client.call(AgentToolNames.REMOVE, args(c(two), AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, a)));
		String locked = client.setOk(c(removed), AgentGridFixture.lockRowsPropertyName, Boolean.TRUE);
		Map<String, Object> lockedObservation = ok(client.observe(locked));
		AgentAnswer refused = client.call(AgentToolNames.REMOVE, args(locked, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, b));
		Map<String, Object> lockedZoom = ok(zoomIn(locked, ROWS, b));
		AgentAnswer lockedFrame = client.call(AgentToolNames.REMOVE, args(c(lockedZoom)));
		String unlocked = client.setOk(c(ok(zoomOut(c(lockedZoom)))), AgentGridFixture.lockRowsPropertyName, Boolean.FALSE);
		Map<String, Object> zoomed = ok(zoomIn(unlocked, ROWS, b));
		Map<String, Object> removedZoomed = ok(client.call(AgentToolNames.REMOVE, args(c(zoomed))));
		AgentAnswer half = client.call(AgentToolNames.REMOVE, args(c(removedZoomed), AgentToolNames.BINDING_KEY, ROWS));
		String saved = c(ok(client.call(AgentToolNames.SAVE, args(addRow(c(removedZoomed), "c")))));
		Map<String, Object> stored = ok(client.observe(saved));
		Map<String, Object> savedZoom = ok(zoomIn(saved, ROWS, rowId(grid(stored, ROWS), 0)));
		Map<String, Object> savedFrame = ok(client.call(AgentToolNames.REMOVE, args(c(savedZoom))));

		assertAll(() -> assertEquals(List.of(b), rowIds(grid(removed, ROWS))),
					() -> assertEquals(Integer.valueOf(1), value(removed, AgentGridFixture.removeCountPropertyName)),
					() -> assertEquals(Boolean.TRUE, rowOf(rows, 0).get(AgentToolNames.CAN_REMOVE_KEY)),
					() -> assertEquals(Boolean.FALSE, rowOf(grid(lockedObservation, ROWS), 0).get(AgentToolNames.CAN_REMOVE_KEY)),
					() -> assertRefused(refused, "disabled"),
					() -> assertFalse(actions(lockedZoom).contains("Remove"), actions(lockedZoom).toString()),
					() -> assertRefused(lockedFrame, "disabled"),
					() -> assertTrue(actions(zoomed).contains("Remove"), actions(zoomed).toString()),
					() -> assertEquals(Integer.valueOf(2), value(removedZoomed, AgentGridFixture.editCountPropertyName)),
					() -> assertEquals(Integer.valueOf(2), value(removedZoomed, AgentGridFixture.removeCountPropertyName)),
					() -> assertNull(removedZoomed.get(AgentToolNames.ZOOM_KEY), "zoomed out"),
					() -> assertEquals(List.of(), rowIds(grid(removedZoomed, ROWS))),
					() -> assertRefused(half, AgentRefusal.BAD_REQUEST),
					() -> assertEquals(Boolean.TRUE, stored.get(AgentToolNames.PERSISTED_KEY)),
					() -> assertTrue(actions(savedZoom).contains("Remove"), actions(savedZoom).toString()),
					() -> assertNull(savedFrame.get(AgentToolNames.ZOOM_KEY), "zoomed out"),
					() -> assertEquals(List.of(), rowIds(grid(savedFrame, ROWS))));
	}

	/**
	 * Below the record, save, ok and delete are refused as zoomed in and cancel ends the whole conversation; at the
	 * record, zoomOut and a remove of what is zoomed into are refused as not zoomed in; and ok is refused where the
	 * view does not offer it.
	 */
	@Test
	void theRecordsOperationsAreRefusedBelowItAndZoomOutAtIt() {
		String atRecord = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Zoomed");
		String zoomed = c(ok(add(atRecord, ROWS)));
		AgentAnswer save = client.call(AgentToolNames.SAVE, args(zoomed));
		AgentAnswer okd = client.call(AgentToolNames.OK, args(zoomed));
		AgentAnswer delete = client.call(AgentToolNames.DELETE, args(zoomed, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		Map<String, Object> cancelled = ok(client.call(AgentToolNames.CANCEL, args(zoomed)));
		AgentAnswer ended = client.observe(zoomed);
		String fresh = client.conversation(GRID_FIXTURE);
		AgentAnswer out = zoomOut(fresh);
		AgentAnswer remove = client.call(AgentToolNames.REMOVE, args(fresh));
		AgentAnswer notOffered = client.call(AgentToolNames.OK, args(client.conversation(RERENDER_FIXTURE)));

		assertAll(() -> assertRefused(notOffered, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertRefused(save, AgentRefusal.ZOOMED_IN),
					() -> assertRefused(okd, AgentRefusal.ZOOMED_IN),
					() -> assertRefused(delete, AgentRefusal.ZOOMED_IN),
					() -> assertEquals(Boolean.TRUE, cancelled.get(AgentToolNames.CANCELLED_KEY)),
					() -> assertRefused(ended, AgentRefusal.CONVERSATION_ENDED),
					() -> assertRefused(out, AgentRefusal.NOT_ZOOMED_IN),
					() -> assertRefused(remove, AgentRefusal.NOT_ZOOMED_IN));
	}

	/**
	 * The first Categories list grid lists the active categories of the fixture's Kind, as its filter parameter gives
	 * them from the bean; select of a row it does not list is refused, and of one it lists sets Selected Category Id and
	 * runs its selected handler once; rows filters on a filterable column and refuses another; and the second list grid,
	 * with no parameter, lists both kinds.
	 */
	@Test
	void aListGridListsWhatItsQueryGivesWithTheBeansParameters() {
		String suffix = " " + System.nanoTime();
		String travel = category("Travel" + suffix, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String office = category("Office" + suffix, AgentFixtureCategory.Kind.office, true, true).getBizId();
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.kindPropertyName, TRAVEL);
		Map<String, Object> observed = ok(client.observe(conversation));
		AgentAnswer notListed = select(conversation, CATEGORIES, office);
		Map<String, Object> selected = ok(select(conversation, CATEGORIES, travel));
		String selectedId = stored(bizId(ok(client.call(AgentToolNames.SAVE, args(c(selected)))))).getSelectedCategoryId();
		Map<String, Object> filtered = ok(client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, CATEGORIES,
																			AgentToolNames.FILTER_KEY, List.of(term("name", "equals", "Travel" + suffix)))));
		AgentAnswer unfilterable = client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, CATEGORIES,
																		AgentToolNames.FILTER_KEY, List.of(term("description", "equals", "x"))));

		Map<String, Object> categories = grid(observed, CATEGORIES);
		List<String> listed = rowIds(categories);
		List<String> both = rowIds(grid(observed, NEVER_CATEGORIES));
		assertAll(() -> assertEquals("listGrid", categories.get(AgentToolNames.KIND_KEY)),
					() -> assertEquals(CATEGORIES, categories.get(AgentToolNames.QUERY_KEY)),
					() -> assertNull(categories.get(AgentToolNames.BINDING_KEY), "a list grid has no binding"),
					() -> assertTrue(listed.contains(travel), listed.toString()),
					() -> assertFalse(listed.contains(office), listed.toString()),
					() -> assertTrue(both.contains(travel) && both.contains(office), both.toString()),
					() -> assertEquals(AgentFixtureCategory.DOCUMENT_NAME, rowOf(categories, 0).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertRefused(notListed, AgentRefusal.NOT_FOUND),
					() -> assertEquals(travel, selectedId),
					() -> assertEquals(Integer.valueOf(1), value(selected, AgentGridFixture.selectedCountPropertyName)),
					() -> assertEquals(List.of(travel), rowIds(grid(filtered, CATEGORIES))),
					() -> assertEquals(Integer.valueOf(0), grid(filtered, CATEGORIES).get(AgentToolNames.OFFSET_KEY)),
					() -> assertRefused(unfilterable, AgentRefusal.BAD_REQUEST));
	}

	/**
	 * A list grid that does not continue the conversation opens its row's record in a new conversation, which names
	 * the one it was opened from, and leaves that one as it was; a zoom into a row it does not list is refused; and its
	 * add opens a new record in a new conversation too.
	 */
	@Test
	void aListGridsZoomAndAddOpenANewConversation() {
		String travel = category("Zoomed " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String office = category("Elsewhere " + System.nanoTime(), AgentFixtureCategory.Kind.office, true, true).getBizId();
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.kindPropertyName, TRAVEL);
		Map<String, Object> opened = ok(zoomIn(conversation, CATEGORIES, travel));
		AgentAnswer notListed = zoomIn(conversation, CATEGORIES, office);
		Map<String, Object> created = ok(add(conversation, CATEGORIES));
		Map<String, Object> original = ok(client.observe(conversation));

		assertAll(() -> assertEquals(AgentFixtureCategory.DOCUMENT_NAME, opened.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(travel, bizId(opened)),
					() -> assertNotEquals(conversation, c(opened)),
					() -> assertEquals(conversation, opened.get(AgentToolNames.OPENED_FROM_KEY)),
					() -> assertNull(opened.get(AgentToolNames.ZOOM_KEY)),
					() -> assertRefused(notListed, AgentRefusal.NOT_FOUND),
					() -> assertEquals(AgentFixtureCategory.DOCUMENT_NAME, created.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(Boolean.FALSE, created.get(AgentToolNames.PERSISTED_KEY)),
					() -> assertEquals(conversation, created.get(AgentToolNames.OPENED_FROM_KEY)),
					() -> assertEquals(GRID_FIXTURE, original.get(AgentToolNames.DOCUMENT_KEY), "left as it was"));
	}

	/**
	 * A grid offers only what it shows: Escaping Fixture's data grid shows no add, zoom or remove, so each is refused
	 * as not on the view, and its disabled list grid refuses zoom, add and select as disabled; neither offers its add
	 * in the observation. A grid, zoom or lookup the view does not have is not on the view, and a list grid's remove is
	 * not supported.
	 */
	@Test
	void aGridOffersOnlyWhatItShows() {
		String conversation = client.conversation(EscapingFixture.DOCUMENT_NAME);
		Map<String, Object> observed = ok(client.observe(conversation));
		AgentAnswer dataAdd = add(conversation, ESCAPING_ROWS);
		AgentAnswer dataZoom = zoomIn(conversation, ESCAPING_ROWS, "norow");
		AgentAnswer dataRemove = client.call(AgentToolNames.REMOVE, args(conversation, AgentToolNames.BINDING_KEY, ESCAPING_ROWS, AgentToolNames.ROW_KEY, "norow"));
		AgentAnswer listZoom = zoomIn(conversation, ESCAPING_LIST, "norow");
		AgentAnswer listAdd = add(conversation, ESCAPING_LIST);
		AgentAnswer listSelect = select(conversation, ESCAPING_LIST, "norow");
		String fixture = client.conversation(GRID_FIXTURE);
		AgentAnswer noGrid = client.call(AgentToolNames.ROWS, args(fixture, AgentToolNames.BINDING_KEY, "noSuchGrid"));
		AgentAnswer noZoom = zoomIn(fixture, "noSuchBinding", null);
		AgentAnswer noLookup = add(fixture, "noSuchBinding");
		AgentAnswer notALookup = add(fixture, NAME);
		AgentAnswer listRemove = client.call(AgentToolNames.REMOVE, args(fixture, AgentToolNames.BINDING_KEY, CATEGORIES, AgentToolNames.ROW_KEY, "norow"));

		assertAll(() -> assertEquals(Boolean.FALSE, grid(observed, ESCAPING_ROWS).get(AgentToolNames.CAN_ADD_KEY)),
					() -> assertEquals(Boolean.FALSE, grid(observed, ESCAPING_LIST).get(AgentToolNames.CAN_ADD_KEY)),
					() -> assertRefused(dataAdd, "notOnView"),
					() -> assertRefused(dataZoom, "notOnView"),
					() -> assertRefused(dataRemove, "notOnView"),
					() -> assertRefused(listZoom, "disabled"),
					() -> assertRefused(listAdd, "disabled"),
					() -> assertRefused(listSelect, "disabled"),
					() -> assertRefused(noGrid, "notOnView"),
					() -> assertRefused(noZoom, "notOnView"),
					() -> assertRefused(noLookup, "notOnView"),
					() -> assertRefused(notALookup, "notOnView"),
					() -> assertRefused(listRemove, AgentRefusal.UNSUPPORTED));
	}

	/**
	 * An invisible grid is left out of the observation, and refused as invisible by rows and select: Conditions
	 * Fixture's first data grid is shown only while Show is set.
	 */
	@Test
	void anInvisibleGridIsLeftOutAndRefused() {
		String conversation = client.setOk(client.conversation(ConditionsFixture.DOCUMENT_NAME), ConditionsFixture.showPropertyName, Boolean.FALSE);
		Map<String, Object> observed = ok(client.observe(conversation));
		AgentAnswer paged = client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, CONDITIONS_GRID));
		AgentAnswer selected = select(conversation, CONDITIONS_GRID, "norow");
		Map<String, Object> shown = ok(client.observe(client.setOk(conversation, ConditionsFixture.showPropertyName, Boolean.TRUE)));

		assertAll(() -> assertNull(gridOrNull(observed, CONDITIONS_GRID), "left out"),
					() -> assertRefused(paged, "invisible"),
					() -> assertRefused(selected, "invisible"),
					() -> assertNotNull(gridOrNull(shown, CONDITIONS_GRID), "shown"));
	}

	/**
	 * A data grid's select sets its selected id binding to the row, which saves with the record, and runs its selected
	 * handler once.
	 */
	@Test
	void aDataGridsSelectSetsItsSelectedIdAndRunsItsHandler() {
		String conversation = addRow(client.setOk(client.conversation(GRID_FIXTURE), NAME, "Selecting"), "s");
		String row = rowId(grid(ok(client.observe(conversation)), ROWS), 0);
		Map<String, Object> selected = ok(select(conversation, ROWS, row));
		AgentGridFixture stored = stored(bizId(ok(client.call(AgentToolNames.SAVE, args(c(selected))))));

		assertAll(() -> assertEquals(Integer.valueOf(1), value(selected, AgentGridFixture.selectedCountPropertyName)),
					() -> assertEquals(row, stored.getSelectedRowId()));
	}

	/**
	 * Select with no row deselects as the grids' Deselect does: a list grid's and a data grid's selected id binding is
	 * cleared, which saves with the record, and their selected handler runs again; with nothing selected, a deselect
	 * runs nothing. A grid that keeps no selected id runs its selected handlers, here held for the person as any
	 * human action is.
	 */
	@Test
	void selectWithNoRowDeselectsAndRunsTheSelectedHandlers() {
		String travel = category("Deselected " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = addRow(client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.kindPropertyName, TRAVEL), "d");
		String row = rowId(grid(ok(client.observe(conversation)), ROWS), 0);
		Map<String, Object> nothingSelected = ok(deselect(conversation, CATEGORIES));
		ok(select(conversation, CATEGORIES, travel));
		ok(select(conversation, ROWS, row));
		Map<String, Object> listDeselected = ok(deselect(conversation, CATEGORIES));
		Map<String, Object> gridDeselected = ok(deselect(conversation, ROWS));
		Map<String, Object> again = ok(deselect(conversation, ROWS));
		AgentGridFixture stored = stored(bizId(ok(client.call(AgentToolNames.SAVE, args(c(again))))));
		Map<String, Object> lined = ok(add(c(again), LINES));
		Map<String, Object> deselectLines = args(c(lined), AgentToolNames.BINDING_KEY, LINES);
		AgentAnswer held = client.call(AgentToolNames.SELECT, deselectLines);
		Map<String, Object> confirmed = ok(client.confirm(confirmation(held).id(), AgentToolNames.SELECT, deselectLines));

		assertAll(() -> assertEquals(Integer.valueOf(0), value(nothingSelected, AgentGridFixture.selectedCountPropertyName), "nothing ran"),
					() -> assertEquals(Integer.valueOf(3), value(listDeselected, AgentGridFixture.selectedCountPropertyName)),
					() -> assertEquals(Integer.valueOf(4), value(gridDeselected, AgentGridFixture.selectedCountPropertyName)),
					() -> assertEquals(Integer.valueOf(4), value(again, AgentGridFixture.selectedCountPropertyName), "nothing ran"),
					() -> assertNull(stored.getSelectedCategoryId()),
					() -> assertNull(stored.getSelectedRowId()),
					() -> assertEquals(Integer.valueOf(4), stored.getSelectedCount()),
					() -> assertEquals(Integer.valueOf(1), value(confirmed, AgentGridFixture.humanCountPropertyName)));
	}

	/**
	 * A deselect is checked as a select is, and runs nothing when refused: a disabled or invisible grid refuses it; a
	 * selected id the grid does not list is not found; and a grid whose selected handler runs an action tagged never is
	 * refused, its selected id kept.
	 */
	@Test
	void aRefusedDeselectRunsNothing() {
		String office = category("Office " + System.nanoTime(), AgentFixtureCategory.Kind.office, true, true).getBizId();
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		fixture.setName("Deselect refused");
		fixture.setKind(AgentGridFixture.Kind.travel);
		fixture.setSelectedCategoryId(office);
		fixture.setNeverCategoryId(office);
		fixture = AgentFixtures.commit(fixture);
		String conversation = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, fixture.getBizId()))));
		AgentAnswer notListed = deselect(conversation, CATEGORIES);
		AgentAnswer never = deselect(conversation, NEVER_CATEGORIES);
		Map<String, Object> after = ok(client.observe(conversation));
		AgentGridFixture stored = stored(bizId(ok(client.call(AgentToolNames.SAVE, args(conversation)))));
		AgentAnswer disabled = deselect(client.conversation(EscapingFixture.DOCUMENT_NAME), ESCAPING_LIST);
		String conditions = client.setOk(client.conversation(ConditionsFixture.DOCUMENT_NAME), ConditionsFixture.showPropertyName, Boolean.FALSE);
		AgentAnswer invisible = deselect(conditions, CONDITIONS_GRID);

		assertAll(() -> assertRefused(notListed, AgentRefusal.NOT_FOUND),
					() -> assertRefused(never, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(disabled, "disabled"),
					() -> assertRefused(invisible, "invisible"),
					() -> assertEquals(Integer.valueOf(0), value(after, AgentGridFixture.selectedCountPropertyName)),
					() -> assertEquals(Integer.valueOf(0), value(after, AgentGridFixture.neverCountPropertyName)),
					() -> assertEquals(office, stored.getSelectedCategoryId()),
					() -> assertEquals(office, stored.getNeverCategoryId()));
	}

	/**
	 * A lookup's Edit is offered only to a user who may update the record it zooms into: a user who may only read
	 * lookup values is refused the zoom into Model Lookup Fixture's Selection, which has no zoomIn widget to zoom
	 * through instead.
	 */
	@Test
	void aLookupsEditNeedsTheRightToUpdateItsRecord() {
		LookupDescription description = LookupDescription.newInstance();
		description.setDescription("Read only " + System.nanoTime());
		String picked = AgentFixtures.commit(description).getBizId();
		AgentConversationClient reader = new AgentConversationClient(u, agentUser(AGENT_USER));
		User readerUser = reader.principal().user();
		AgentFixtures.permit(readerUser, MODEL_LOOKUP_FIXTURE, DocumentPermission.CRUDD);
		AgentFixtures.permit(readerUser, ModelLookupRow.DOCUMENT_NAME, DocumentPermission.CRUDD);
		AgentFixtures.permit(readerUser, LookupDescription.DOCUMENT_NAME, DocumentPermission._R__C);
		String conversation = reader.setOk(reader.conversation(MODEL_LOOKUP_FIXTURE), ModelLookupFixture.selectionPropertyName, picked);
		AgentAnswer zoomed = zoomIn(reader, conversation, ModelLookupFixture.selectionPropertyName, null);

		assertRefused(zoomed, AgentRefusal.SECURITY);
	}

	/**
	 * A list grid that continues the conversation opens its row's record in the same conversation, as a record of its
	 * own, once the record below is saved: it is set and saved with ok, which goes back to the record below; its add
	 * opens a new record there too, which cancel leaves unsaved, going back again.
	 */
	@Test
	void aListGridThatContinuesTheConversationOpensItsRecordsInIt() {
		String listed = category("Listed " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = c(ok(client.call(AgentToolNames.SAVE, args(client.setOk(client.conversation(GRID_FIXTURE), NAME, "Listing")))));
		Map<String, Object> opened = ok(zoomIn(conversation, LISTED, listed));
		String rated = client.setOk(c(opened), AgentFixtureCategory.taxRatePropertyName, new BigDecimal("0.25"));
		Map<String, Object> back = ok(client.call(AgentToolNames.OK, args(rated)));
		Map<String, Object> fixture = ok(client.observe(conversation));
		Map<String, Object> created = ok(add(conversation, LISTED));
		Map<String, Object> cancelled = ok(client.call(AgentToolNames.CANCEL, args(c(created))));
		Map<String, Object> after = ok(client.observe(conversation));

		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		AgentFixtureCategory stored = Objects.requireNonNull(persistence.retrieve(AgentFixtureCategory.MODULE_NAME, AgentFixtureCategory.DOCUMENT_NAME, listed));
		assertAll(() -> assertEquals(conversation, c(opened)),
					() -> assertEquals(AgentFixtureCategory.DOCUMENT_NAME, opened.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(listed, bizId(opened)),
					() -> assertTrue(actions(opened).contains("OK"), actions(opened).toString()),
					() -> assertEquals(conversation, back.get(AgentToolNames.CONVERSATION_KEY)),
					() -> assertEquals(GRID_FIXTURE, fixture.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals("Listing", value(fixture, NAME)),
					() -> assertEquals(new Decimal5("0.25"), stored.getTaxRate()),
					() -> assertEquals(AgentFixtureCategory.DOCUMENT_NAME, created.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(Boolean.FALSE, created.get(AgentToolNames.PERSISTED_KEY)),
					() -> assertEquals(conversation, c(created)),
					() -> assertEquals(conversation, cancelled.get(AgentToolNames.CONVERSATION_KEY)),
					() -> assertEquals(GRID_FIXTURE, after.get(AgentToolNames.DOCUMENT_KEY)));
	}

	/**
	 * Zooms nest: into an inline grid's row, then into a new record made by the row's lookup New, whose zoom path names
	 * both; zooming out of each in turn attaches the new record to the row and the row to the record, which saves with
	 * both. A second New in the row cannot be removed from its zoom, which removes only a data grid's row: it is
	 * zoomed out of and its lookup cleared with set, which leaves the row's lookup empty.
	 */
	@Test
	void zoomsNestAndUnwindInTurn() {
		String conversation = client.setOk(client.conversation(MODEL_LOOKUP_FIXTURE), NAME, "Nested");
		Map<String, Object> added = ok(add(conversation, MODEL_LOOKUP_ROWS));
		String row = rowId(grid(added, MODEL_LOOKUP_ROWS), 0);
		Map<String, Object> inRow = ok(zoomIn(c(added), MODEL_LOOKUP_ROWS, row));
		Map<String, Object> inLookup = ok(add(c(inRow), MODEL_LOOKUP_SELECTION));
		String description = "Nested " + System.nanoTime();
		Map<String, Object> outOfLookup = ok(zoomOut(client.setOk(c(inLookup), "description", description)));
		Map<String, Object> again = ok(add(c(outOfLookup), MODEL_LOOKUP_SINGLE));
		AgentAnswer removeNew = client.call(AgentToolNames.REMOVE, args(c(again)));
		String named = client.setOk(c(again), "description", description + " again");
		Map<String, Object> cleared = ok(client.set(c(ok(zoomOut(named))), MODEL_LOOKUP_SINGLE, null));
		Map<String, Object> outOfRow = ok(zoomOut(c(cleared)));
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(c(outOfRow))));

		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		ModelLookupFixture stored = Objects.requireNonNull(persistence.retrieve(ModelLookupFixture.MODULE_NAME, MODEL_LOOKUP_FIXTURE, bizId(saved)));
		ModelLookupRow storedRow = stored.getRows().get(0);
		LookupDescription selection = Objects.requireNonNull(storedRow.getSelection(), "attached");
		assertAll(() -> assertEquals(1, list(inRow, AgentToolNames.ZOOM_KEY).size()),
					() -> assertEquals(2, list(inLookup, AgentToolNames.ZOOM_KEY).size()),
					() -> assertEquals(LookupDescription.DOCUMENT_NAME, inLookup.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(ModelLookupRow.DOCUMENT_NAME, outOfLookup.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertFalse(actions(again).contains("Remove"), actions(again).toString()),
					() -> assertRefused(removeNew, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertEquals(ModelLookupRow.DOCUMENT_NAME, cleared.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertNull(outOfRow.get(AgentToolNames.ZOOM_KEY)),
					() -> assertEquals(description, selection.getDescription()),
					() -> assertNull(storedRow.getSingleSelection(), "the removed New left the lookup empty"));
	}

	/**
	 * A tree grid's rows are listed flat, each child with its parent's bizId, which a root row has none of.
	 */
	@Test
	void aTreeGridsRowsNameTheirParents() {
		ConditionsFixtureNode root = ConditionsFixtureNode.newInstance();
		root.setText("Root " + System.nanoTime());
		String rootId = AgentFixtures.commit(root).getBizId();
		ConditionsFixtureNode child = ConditionsFixtureNode.newInstance();
		child.setText("Child " + System.nanoTime());
		child.setBizParentId(rootId);
		String childId = AgentFixtures.commit(child).getBizId();
		Map<String, Object> paged = ok(client.call(AgentToolNames.ROWS, args(client.conversation(GRID_FIXTURE), AgentToolNames.BINDING_KEY, NODES,
																			AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_ROWS_LIMIT))));

		Map<String, Object> nodes = grid(paged, NODES);
		Map<String, Object> rootRow = rowById(nodes, rootId);
		Map<String, Object> childRow = rowById(nodes, childId);
		assertAll(() -> assertEquals("treeGrid", nodes.get(AgentToolNames.KIND_KEY)),
					() -> assertNull(rootRow.get(AgentToolNames.PARENT_ID_KEY), "a root has no parent"),
					() -> assertEquals(rootId, childRow.get(AgentToolNames.PARENT_ID_KEY)));
	}

	/**
	 * A secret column (Lines' PIN) is never listed, neither its column nor its cells, in an observation or a rows page,
	 * and its cell cannot be set, though the inline grid's column is editable.
	 */
	@Test
	void aSecretColumnIsNeverSent() {
		Map<String, Object> added = ok(add(client.setOk(client.conversation(GRID_FIXTURE), NAME, "Secret"), LINES));
		String conversation = c(added);
		String line = rowId(grid(added, LINES), 0);
		Map<String, Object> paged = ok(client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, LINES)));
		AgentAnswer set = cell(conversation, LINES, line, AgentGridFixtureLine.pinPropertyName, "1234");

		String pin = AgentGridFixtureLine.pinPropertyName;
		assertAll(() -> assertFalse(columnBindings(grid(added, LINES)).contains(pin)),
					() -> assertFalse(rowValues(grid(added, LINES), 0).containsKey(pin)),
					() -> assertFalse(columnBindings(grid(paged, LINES)).contains(pin)),
					() -> assertFalse(rowValues(grid(paged, LINES), 0).containsKey(pin)),
					() -> assertRefused(set, "notOnView"));
	}

	/**
	 * Name is in a component the view includes: it is set and got as any field of the view.
	 */
	@Test
	void aFieldInAComponentIsSetAndGot() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Component");
		Map<String, Object> got = ok(client.get(conversation, NAME));

		assertEquals("Component", got.get(AgentToolNames.VALUE_KEY));
	}

	/**
	 * Human Action is held for the person wherever an agent reaches it: through the Lines grid's selected handler,
	 * through Run Human's server change handler, and as the button's action; each runs once the person confirms the
	 * same call. The held call is not kept, not even the value it set before reaching the hold: Run Human is still
	 * empty and Name unchanged while the person is asked. Never Action is refused at each of the three places, and
	 * never runs. The observation lists both actions with their policies, and an untagged one with none.
	 */
	@Test
	void aHumanActionIsHeldAndANeverActionRefusedWhereverItIsReached() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Held");
		Map<String, Object> lined = ok(add(conversation, LINES));
		String line = rowId(grid(lined, LINES), 0);
		conversation = c(lined);

		Map<String, Object> selectArgs = args(conversation, AgentToolNames.BINDING_KEY, LINES, AgentToolNames.ROW_KEY, line);
		AgentAnswer heldSelect = client.call(AgentToolNames.SELECT, selectArgs);
		Map<String, Object> selected = ok(client.confirm(confirmation(heldSelect).id(), AgentToolNames.SELECT, selectArgs));
		// the first value changes the record before the second reaches Human Action's hold
		Map<String, Object> setArgs = args(c(selected), AgentToolNames.VALUES_KEY,
											List.of(Map.of(AgentToolNames.BINDING_KEY, NAME, AgentToolNames.VALUE_KEY, "Partial"),
													Map.of(AgentToolNames.BINDING_KEY, AgentGridFixture.runHumanPropertyName, AgentToolNames.VALUE_KEY, Boolean.TRUE)));
		AgentAnswer heldSet = client.call(AgentToolNames.SET, setArgs);
		Map<String, Object> whileAsked = ok(client.observe(c(selected)));
		Map<String, Object> set = ok(client.confirm(confirmation(heldSet).id(), AgentToolNames.SET, setArgs));
		Map<String, Object> actionArgs = args(c(set), AgentToolNames.NAME_KEY, HUMAN_ACTION);
		AgentAnswer heldAction = client.call(AgentToolNames.ACTION, actionArgs);
		Map<String, Object> acted = ok(client.confirm(confirmation(heldAction).id(), AgentToolNames.ACTION, actionArgs));

		String after = c(acted);
		AgentAnswer neverSet = client.set(after, AgentGridFixture.runNeverPropertyName, Boolean.TRUE);
		String category = category("Never " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		AgentAnswer neverSelect = select(after, NEVER_CATEGORIES, category);
		AgentAnswer neverAction = client.action(after, NEVER_ACTION);
		Map<String, Object> last = ok(client.observe(after));

		AgentConfirmation asked = confirmation(heldSelect);
		assertAll(() -> assertEquals("human", action(last, HUMAN_ACTION).get(AgentToolNames.POLICY_KEY)),
					() -> assertEquals("never", action(last, NEVER_ACTION).get(AgentToolNames.POLICY_KEY)),
					() -> assertNull(action(last, "Save").get(AgentToolNames.POLICY_KEY), "no policy"),
					() -> assertEquals("Run Human Action?", asked.message()),
					() -> assertEquals("Agent Grid Fixture: Held", asked.title()),
					() -> assertEquals(Integer.valueOf(1), value(selected, AgentGridFixture.humanCountPropertyName)),
					() -> assertNull(value(whileAsked, AgentGridFixture.runHumanPropertyName), "the held set is not kept"),
					() -> assertEquals("Held", value(whileAsked, NAME), "nor the value set before the hold"),
					() -> assertEquals("Partial", value(set, NAME)),
					() -> assertEquals(Integer.valueOf(2), value(set, AgentGridFixture.humanCountPropertyName)),
					() -> assertEquals(Boolean.TRUE, value(set, AgentGridFixture.runHumanPropertyName)),
					() -> assertEquals(Integer.valueOf(3), value(acted, AgentGridFixture.humanCountPropertyName)),
					() -> assertRefused(neverSet, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(neverSelect, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(neverAction, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals(Integer.valueOf(0), value(last, AgentGridFixture.neverCountPropertyName)),
					() -> assertNull(value(last, AgentGridFixture.runNeverPropertyName)));
	}

	/**
	 * A person's confirmation is of one call: replayed with another tool and the same arguments, or with other
	 * arguments, or after another call has changed the conversation, it has expired and runs nothing; with the same
	 * arguments in another order it runs.
	 */
	@Test
	void aConfirmationRunsOnlyTheCallItWasGivenFor() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Bound");
		Map<String, Object> lined = ok(add(c(ok(add(conversation, LINES))), LINES));
		conversation = c(lined);
		String first = rowId(grid(lined, LINES), 0);
		String second = rowId(grid(lined, LINES), 1);
		Map<String, Object> selectFirst = args(conversation, AgentToolNames.BINDING_KEY, LINES, AgentToolNames.ROW_KEY, first);

		String firstId = confirmation(client.call(AgentToolNames.SELECT, selectFirst)).id();
		AgentAnswer otherRow = client.confirm(firstId, AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, LINES, AgentToolNames.ROW_KEY, second));
		String againId = confirmation(client.call(AgentToolNames.SELECT, selectFirst)).id();
		AgentAnswer otherTool = client.confirm(againId, AgentToolNames.ZOOM_IN, selectFirst);
		String thirdId = confirmation(client.call(AgentToolNames.SELECT, selectFirst)).id();
		Map<String, Object> reordered = new LinkedHashMap<>();
		reordered.put(AgentToolNames.ROW_KEY, first);
		reordered.put(AgentToolNames.BINDING_KEY, LINES);
		reordered.put(AgentToolNames.CONVERSATION_KEY, conversation);
		Map<String, Object> ran = ok(client.confirm(thirdId, AgentToolNames.SELECT, reordered));
		ok(client.call(AgentToolNames.SAVE, args(conversation)));
		AgentConfirmation stored = confirmation(client.call(AgentToolNames.SELECT, selectFirst));
		String fourthId = stored.id();
		client.setOk(conversation, NAME, "Changed meanwhile");
		AgentAnswer changedMeanwhile = client.confirm(fourthId, AgentToolNames.SELECT, selectFirst);

		assertAll(() -> assertRefused(otherRow, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(otherTool, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(changedMeanwhile, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertEquals("Agent Grid Fixture: Bound", stored.title(), "titled from the record"),
					() -> assertEquals(Integer.valueOf(1), value(ran, AgentGridFixture.humanCountPropertyName)));
	}

	/**
	 * A lookup's New makes a category attached to Category and zooms into it; zooming out runs the added handler once,
	 * and OK saves the category with the record. Reopened, the lookup's Edit zooms into the category and zooming out
	 * runs the edited handler once. An empty Category cannot be zoomed into.
	 */
	@Test
	void aLookupsNewAndEditZoomInTheSameConversation() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Looked up");
		AgentAnswer empty = zoomIn(conversation, CATEGORY, null);
		conversation = client.setOk(conversation, AgentGridFixture.kindPropertyName, TRAVEL);
		Map<String, Object> created = ok(add(conversation, CATEGORY));
		String newName = "New " + System.nanoTime();
		String filled = client.setOk(c(created), AgentFixtureCategory.namePropertyName, newName);
		Map<String, Object> attached = ok(zoomOut(filled));
		Map<String, Object> saved = ok(client.call(AgentToolNames.OK, args(c(attached))));
		AgentGridFixture stored = stored(bizId(saved));
		AgentFixtureCategory storedCategory = Objects.requireNonNull(stored.getCategory(), "attached");

		String reopened = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, stored.getBizId()))));
		Map<String, Object> edited = ok(zoomIn(reopened, CATEGORY, null));
		Map<String, Object> editedOut = ok(zoomOut(client.setOk(c(edited), AgentFixtureCategory.namePropertyName, newName + " edited")));

		List<Map<String, Object>> zoom = list(created, AgentToolNames.ZOOM_KEY);
		assertAll(() -> assertRefused(empty, "disabled"),
					() -> assertEquals(CATEGORY, zoom.get(0).get(AgentToolNames.BINDING_KEY)),
					() -> assertEquals(AgentFixtureCategory.DOCUMENT_NAME, created.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(Integer.valueOf(1), value(attached, AgentGridFixture.lookupAddedCountPropertyName)),
					() -> assertEquals(newName, storedCategory.getName()),
					() -> assertEquals(Integer.valueOf(1), stored.getLookupAddedCount()),
					() -> assertEquals(Integer.valueOf(1), stored.getOkCount()),
					() -> assertEquals(storedCategory.getBizId(), bizId(edited)),
					() -> assertEquals(Integer.valueOf(1), value(editedOut, AgentGridFixture.lookupEditedCountPropertyName)),
					() -> assertEquals(Integer.valueOf(1), value(editedOut, AgentGridFixture.lookupAddedCountPropertyName)));
	}

	/**
	 * A user who may update the fixture but only read categories is offered no lookup Edit, so zoomIn on Category zooms
	 * through the zoomIn widget, which runs no edited handler and from which the association cannot be removed (it is
	 * cleared through its field), and an empty Category is refused there too; and the lookup's New needs create on
	 * categories.
	 */
	@Test
	void theZoomInWidgetZoomsWhenTheLookupsEditIsNotOffered() {
		String category = category("Read only " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		AgentConversationClient reader = permitted(DocumentPermission.CRUDD, DocumentPermission._R__C);
		String conversation = reader.setOk(reader.conversation(GRID_FIXTURE), AgentGridFixture.kindPropertyName, TRAVEL);
		AgentAnswer empty = zoomIn(reader, conversation, CATEGORY, null);
		conversation = reader.setOk(conversation, CATEGORY, category);
		Map<String, Object> zoomed = ok(zoomIn(reader, conversation, CATEGORY, null));
		AgentAnswer removed = reader.call(AgentToolNames.REMOVE, args(c(zoomed)));
		Map<String, Object> out = ok(zoomOut(reader, c(zoomed)));
		AgentAnswer created = reader.call(AgentToolNames.ADD, args(c(out), AgentToolNames.BINDING_KEY, CATEGORY));

		assertAll(() -> assertRefused(empty, "disabled"),
					() -> assertEquals(category, bizId(zoomed)),
					() -> assertFalse(actions(zoomed).contains("Remove"), actions(zoomed).toString()),
					() -> assertRefused(removed, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertEquals(Integer.valueOf(0), value(out, AgentGridFixture.lookupEditedCountPropertyName)),
					() -> assertRefused(created, AgentRefusal.SECURITY));
	}

	/**
	 * A user who may change the fixture but has no rights on its rows (though an entry for them), lines or categories
	 * cannot add or zoom into a row (the observation says so), and is not shown the list grids, whose rows it cannot
	 * read, nor select or deselect in one: a deselect with no row reads the list as a select does.
	 */
	@Test
	void eachOperationNeedsTheUsersRightsOnTheRowsDocument() {
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		fixture.setName("Rights");
		AgentGridFixtureRow row = AgentGridFixtureRow.newInstance();
		row.setName("Stored");
		fixture.addRowsElement(row);
		fixture = AgentFixtures.commit(fixture);
		String rowId = fixture.getRows().get(0).getBizId();
		AgentConversationClient limited = new AgentConversationClient(u, agentUser(AGENT_USER));
		AgentFixtures.permit(limited.principal().user(), GRID_FIXTURE, DocumentPermission.CRUDD);
		// an entry with no rights: the rows' document is accessible, but cannot be read
		AgentFixtures.permit(limited.principal().user(), AgentGridFixtureRow.DOCUMENT_NAME, DocumentPermission._____);
		Map<String, Object> observed = ok(limited.open(open(KITCHEN_SINK, GRID_FIXTURE, fixture.getBizId())));
		String conversation = c(observed);
		AgentAnswer added = limited.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, ROWS));
		AgentAnswer zoomed = zoomIn(limited, conversation, ROWS, rowId);
		AgentAnswer listed = limited.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, CATEGORIES));
		AgentAnswer selected = limited.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, LISTED, AgentToolNames.ROW_KEY, rowId));
		AgentAnswer deselected = limited.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, LISTED));

		Map<String, Object> rows = grid(observed, ROWS);
		assertAll(() -> assertEquals(Boolean.FALSE, rows.get(AgentToolNames.CAN_ADD_KEY)),
					() -> assertEquals(Boolean.FALSE, rowOf(rows, 0).get(AgentToolNames.CAN_ZOOM_KEY)),
					() -> assertNull(gridOrNull(observed, CATEGORIES), "a list the user cannot read is not shown"),
					() -> assertRefused(added, AgentRefusal.SECURITY),
					() -> assertRefused(zoomed, AgentRefusal.SECURITY),
					() -> assertRefused(listed, AgentRefusal.SECURITY),
					() -> assertRefused(selected, AgentRefusal.SECURITY),
					() -> assertRefused(deselected, AgentRefusal.SECURITY));
	}

	/**
	 * A grid's cell is set, and its row removed, with the rights on the row document that the browsers check, not the
	 * record's: a user who may only read the record, but change and delete its rows and lines, is shown the cells as
	 * editable and the rows as removable, sets a line's cell, removes a row by the grid and a saved row from the zoom
	 * into it, and is refused only the save. A user who may change the record, but only read its lines and not delete
	 * its rows, is shown neither, is refused the cell's set and the row's remove, and the zoom into a saved row lists
	 * no Remove and refuses it, while the zoom into a new row lists it.
	 */
	@Test
	@SuppressWarnings("java:S5961") // both users' cells and removes, each checked
	void aGridsCellsAndRemovesNeedTheRightsOnTheRowDocumentAsTheBrowsersCheck() {
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		fixture.setName("Row rights");
		for (String name : new String[] {"First", "Second"}) {
			AgentGridFixtureRow row = AgentGridFixtureRow.newInstance();
			row.setName(name);
			fixture.addRowsElement(row);
		}
		AgentGridFixtureLine line = AgentGridFixtureLine.newInstance();
		line.setName("Line");
		fixture.addLinesElement(line);
		fixture = AgentFixtures.commit(fixture);
		String fixtureId = fixture.getBizId();
		List<AgentGridFixtureRow> storedRows = fixture.getRows();
		String first = storedRows.get(0).getBizId();
		String second = storedRows.get(1).getBizId();
		String lineId = fixture.getLines().get(0).getBizId();
		String lineName = AgentGridFixtureLine.namePropertyName;

		AgentConversationClient rowsOnly = rightsClient(DocumentPermission._R__D, DocumentPermission.CRUDD, DocumentPermission.CRUDD);
		Map<String, Object> opened = ok(rowsOnly.open(open(KITCHEN_SINK, GRID_FIXTURE, fixtureId)));
		Map<String, Object> celled = ok(cell(rowsOnly, c(opened), LINES, lineId, lineName, "Changed"));
		Map<String, Object> removed = ok(rowsOnly.call(AgentToolNames.REMOVE, args(c(celled), AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, first)));
		Map<String, Object> savedZoom = ok(zoomIn(rowsOnly, c(removed), ROWS, second));
		Map<String, Object> zoomRemoved = ok(rowsOnly.call(AgentToolNames.REMOVE, args(c(savedZoom))));
		AgentAnswer unsaved = rowsOnly.call(AgentToolNames.SAVE, args(c(zoomRemoved)));

		AgentConversationClient recordOnly = rightsClient(DocumentPermission.CRUDD, DocumentPermission.CRU_D, DocumentPermission._R__D);
		Map<String, Object> observed = ok(recordOnly.open(open(KITCHEN_SINK, GRID_FIXTURE, fixtureId)));
		String conversation = c(observed);
		AgentAnswer cellRefused = cell(recordOnly, conversation, LINES, lineId, lineName, "Refused");
		AgentAnswer removeRefused = recordOnly.call(AgentToolNames.REMOVE, args(conversation, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, first));
		Map<String, Object> refusedZoom = ok(zoomIn(recordOnly, conversation, ROWS, first));
		AgentAnswer zoomRemoveRefused = recordOnly.call(AgentToolNames.REMOVE, args(c(refusedZoom)));
		String out = c(ok(zoomOut(recordOnly, c(refusedZoom))));
		Map<String, Object> newZoom = ok(recordOnly.call(AgentToolNames.ADD, args(out, AgentToolNames.BINDING_KEY, ROWS)));

		Map<String, Object> openedLines = grid(opened, LINES);
		Map<String, Object> observedLines = grid(observed, LINES);
		assertAll(() -> assertEquals(Boolean.TRUE, editable(openedLines, lineName)),
					() -> assertEquals(Boolean.TRUE, rowOf(grid(opened, ROWS), 0).get(AgentToolNames.CAN_REMOVE_KEY)),
					() -> assertEquals("Changed", rowValues(grid(celled, LINES), 0).get(lineName)),
					() -> assertEquals(List.of(second), rowIds(grid(removed, ROWS))),
					() -> assertTrue(actions(savedZoom).contains("Remove"), actions(savedZoom).toString()),
					() -> assertEquals(List.of(), rowIds(grid(zoomRemoved, ROWS))),
					() -> assertRefused(unsaved, AgentRefusal.SECURITY),
					() -> assertEquals(Boolean.FALSE, editable(observedLines, lineName)),
					() -> assertEquals(Boolean.FALSE, rowOf(grid(observed, ROWS), 0).get(AgentToolNames.CAN_REMOVE_KEY)),
					() -> assertRefused(cellRefused, AgentRefusal.SECURITY),
					() -> assertRefused(removeRefused, AgentRefusal.SECURITY),
					() -> assertFalse(actions(refusedZoom).contains("Remove"), actions(refusedZoom).toString()),
					() -> assertRefused(zoomRemoveRefused, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertTrue(actions(newZoom).contains("Remove"), actions(newZoom).toString()));
	}

	/**
	 * The observation shows at most 50 rows of a grid, saying it is truncated; rows pages the rest, to at most 200 a
	 * call, and takes no filter for a data grid.
	 */
	@Test
	void anObservationCapsAGridsRowsAndRowsPagesTheRest() {
		String conversation = client.conversation(GRID_FIXTURE);
		for (int i = 0; i < 51; i++) {
			conversation = c(ok(add(conversation, LINES)));
		}
		Map<String, Object> observed = ok(client.observe(conversation));
		Map<String, Object> paged = ok(client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, LINES, AgentToolNames.OFFSET_KEY, Integer.valueOf(50))));
		AgentAnswer tooMany = client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, LINES, AgentToolNames.LIMIT_KEY, Integer.valueOf(201)));
		AgentAnswer filtered = client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, LINES,
																	AgentToolNames.FILTER_KEY, List.of(term("name", "equals", "x"))));

		Map<String, Object> lines = grid(observed, LINES);
		Map<String, Object> page = grid(paged, LINES);
		assertAll(() -> assertEquals(50, list(lines, AgentToolNames.ROWS_KEY).size()),
					() -> assertEquals(Integer.valueOf(51), lines.get(AgentToolNames.TOTAL_KEY)),
					() -> assertEquals(Boolean.TRUE, lines.get(AgentToolNames.TRUNCATED_KEY)),
					() -> assertEquals(1, list(page, AgentToolNames.ROWS_KEY).size()),
					() -> assertEquals(Integer.valueOf(50), page.get(AgentToolNames.OFFSET_KEY)),
					() -> assertEquals(Boolean.FALSE, page.get(AgentToolNames.TRUNCATED_KEY)),
					() -> assertRefused(tooMany, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(filtered, AgentRefusal.BAD_REQUEST));
	}

	/**
	 * A row's zoom remembers the grid it was opened from when two grids show the same collection: on a view built in
	 * code, Rows offers remove and its second grid does not, so Remove is listed and works zoomed in from Rows, and is
	 * neither listed nor run zoomed in from the second grid.
	 */
	@Test
	void aRowsZoomRemembersTheGridItWasOpenedFrom() {
		ProvidedRepository repository = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, """
					<form>
						<column />
						<row>
							<item>
								<textField binding="name" />
							</item>
						</row>
					</form>
					<dataGrid binding="rows" title="Rows">
						<boundColumn binding="name" />
					</dataGrid>
					<dataGrid binding="rows" title="Rows again" disableRemove="true">
						<boundColumn binding="name" />
					</dataGrid>
					<actions>
						<defaults />
					</actions>
					""");
			String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Two grids");
			Map<String, Object> second = ok(add(conversation, ROWS + "#2"));
			AgentAnswer secondRemove = client.call(AgentToolNames.REMOVE, args(c(second)));
			String row = rowId(grid(ok(zoomOut(client.setOk(c(second), AgentGridFixtureRow.namePropertyName, "Twice shown"))), ROWS), 0);
			Map<String, Object> first = ok(zoomIn(conversation, ROWS, row));
			Map<String, Object> removed = ok(client.call(AgentToolNames.REMOVE, args(c(first))));

			assertAll(() -> assertFalse(actions(second).contains("Remove"), actions(second).toString()),
						() -> assertRefused(secondRemove, "disabled"),
						() -> assertTrue(actions(first).contains("Remove"), actions(first).toString()),
						() -> assertEquals(List.of(), rowIds(grid(removed, ROWS))));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	/**
	 * A row that application code takes out of its collection while the agent is zoomed into it is refused as not
	 * found, and nothing is changed: here the row bizlet's ZoomOut removes the row and answers another one in its
	 * place.
	 */
	@Test
	void aZoomedRowThatApplicationCodeRemovesIsNotFound() {
		ProvidedRepository repository = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteBizlet(AgentGridFixtureRow.DOCUMENT_NAME, new AgentGridFixtureRowBizlet() {
				@Override
				public AgentGridFixtureRow preExecute(ImplicitActionName actionName,
														AgentGridFixtureRow bean,
														Bean parentBean,
														WebContext webContext)
				throws Exception {
					if (actionName == ImplicitActionName.ZoomOut) {
						Objects.requireNonNull(bean.getParent(), "the fixture").getRows().remove(bean);
						return AgentGridFixtureRow.newInstance();
					}
					return super.preExecute(actionName, bean, parentBean, webContext);
				}
			});
			String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Removed");
			String zoomed = client.setOk(c(ok(add(conversation, ROWS))), AgentGridFixtureRow.namePropertyName, "Taken out");
			AgentAnswer out = zoomOut(zoomed);
			Map<String, Object> still = ok(client.observe(zoomed));

			assertAll(() -> assertRefused(out, AgentRefusal.NOT_FOUND),
						() -> assertEquals("The zoomed-in rows is no longer there: application code removed it, so nothing was changed", out.message()),
						() -> assertEquals(AgentGridFixtureRow.DOCUMENT_NAME, still.get(AgentToolNames.DOCUMENT_KEY), "still zoomed in"));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	/**
	 * An inline grid's combo columns list their options, as a combo field does, unless their domain is dynamic, whose
	 * values are each row's own; a cell is set to an offered option's code.
	 */
	@Test
	void anInlineGridsComboColumnsListTheirOptions() {
		Map<String, Object> added = ok(add(client.conversation(KITCHEN_SINK_DOCUMENT), INLINE_GRID));
		Map<String, Object> inline = grid(added, INLINE_GRID);
		List<Map<String, Object>> constantOptions = list(column(inline, InlineGrid.constantDomainPropertyName), AgentToolNames.OPTIONS_KEY);
		Object code = constantOptions.get(1).get(AgentToolNames.CODE_KEY);
		Map<String, Object> set = ok(cell(c(added), INLINE_GRID, rowId(inline, 0), InlineGrid.constantDomainPropertyName, code));

		assertAll(() -> assertEquals(List.of(Map.of(AgentToolNames.CODE_KEY, "one", AgentToolNames.DESCRIPTION_KEY, "One (1)!"),
												Map.of(AgentToolNames.CODE_KEY, "two", AgentToolNames.DESCRIPTION_KEY, "Two (2)!"),
												Map.of(AgentToolNames.CODE_KEY, "three", AgentToolNames.DESCRIPTION_KEY, "Three (3)!")),
											constantOptions),
					() -> assertFalse(list(column(inline, InlineGrid.variantDomainPropertyName), AgentToolNames.OPTIONS_KEY).isEmpty()),
					() -> assertNull(column(inline, InlineGrid.dynamicDomainPropertyName).get(AgentToolNames.OPTIONS_KEY), "a dynamic domain's are per row"),
					() -> assertNull(column(inline, InlineGrid.booleanFlagPropertyName).get(AgentToolNames.OPTIONS_KEY), "not a combo"),
					() -> assertEquals("two", rowValues(grid(set, INLINE_GRID), 0).get(InlineGrid.constantDomainPropertyName)));
	}

	// harness

	/** Adds a row through a grid or a lookup. */
	private AgentAnswer add(String conversation, String binding) {
		return client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, binding));
	}

	/** Adds a row to Rows, names it and zooms out, and returns the conversation. */
	private String addRow(String conversation, String name) {
		String zoomed = client.setOk(c(ok(add(conversation, ROWS))), AgentGridFixtureRow.namePropertyName, name);
		return c(ok(zoomOut(zoomed)));
	}

	/** Zooms into a grid's row, or an association with no row. */
	private AgentAnswer zoomIn(String conversation, String binding, String row) {
		return zoomIn(client, conversation, binding, row);
	}

	/** Zooms into a grid's row, or an association with no row, as a client's agent. */
	private static AgentAnswer zoomIn(AgentConversationClient caller, String conversation, String binding, String row) {
		Map<String, Object> arguments = args(conversation, AgentToolNames.BINDING_KEY, binding);
		if (row != null) {
			arguments.put(AgentToolNames.ROW_KEY, row);
		}
		return caller.call(AgentToolNames.ZOOM_IN, arguments);
	}

	/** Zooms out. */
	private AgentAnswer zoomOut(String conversation) {
		return zoomOut(client, conversation);
	}

	/** Zooms out as a client's agent. */
	private static AgentAnswer zoomOut(AgentConversationClient caller, String conversation) {
		return caller.call(AgentToolNames.ZOOM_OUT, args(conversation));
	}

	/** Selects a grid's row. */
	private AgentAnswer select(String conversation, String binding, String row) {
		return client.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, binding, AgentToolNames.ROW_KEY, row));
	}

	/** Deselects a grid's row: select with no row. */
	private AgentAnswer deselect(String conversation, String binding) {
		return client.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, binding));
	}

	/** Sets a data grid's cell. */
	private AgentAnswer cell(String conversation, String grid, String row, String binding, Object value) {
		return cell(client, conversation, grid, row, binding, value);
	}

	/** Sets a data grid's cell as a client's agent. */
	private static AgentAnswer cell(AgentConversationClient caller, String conversation, String grid, String row, String binding, Object value) {
		return caller.call(AgentToolNames.SET, args(conversation, AgentToolNames.GRID_KEY, grid, AgentToolNames.ROW_KEY, row,
												AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value));
	}

	/** Returns whether a grid's column, which the grid must list, says its cells can be set. */
	private static Object editable(Map<String, Object> grid, String binding) {
		for (Map<String, Object> column : list(grid, AgentToolNames.COLUMNS_KEY)) {
			if (binding.equals(column.get(AgentToolNames.BINDING_KEY))) {
				return column.get(AgentToolNames.EDITABLE_KEY);
			}
		}
		throw new AssertionError(binding + " is not a column of " + grid);
	}

	/** Returns a grid's column by its binding, which the grid must list. */
	private static Map<String, Object> column(Map<String, Object> grid, String binding) {
		for (Map<String, Object> column : list(grid, AgentToolNames.COLUMNS_KEY)) {
			if (binding.equals(column.get(AgentToolNames.BINDING_KEY))) {
				return column;
			}
		}
		throw new AssertionError(binding + " is not a column of " + grid);
	}

	/** Returns a grid's row by its bizId, which the grid must list. */
	private static Map<String, Object> rowById(Map<String, Object> grid, String bizId) {
		for (Map<String, Object> row : list(grid, AgentToolNames.ROWS_KEY)) {
			if (bizId.equals(row.get(Bean.DOCUMENT_ID))) {
				return row;
			}
		}
		throw new AssertionError(bizId + " is not in " + grid);
	}

	/** Returns the bindings of a grid's columns. */
	private static List<Object> columnBindings(Map<String, Object> grid) {
		List<Object> result = new ArrayList<>();
		for (Map<String, Object> column : list(grid, AgentToolNames.COLUMNS_KEY)) {
			result.add(column.get(AgentToolNames.BINDING_KEY));
		}
		return result;
	}

	/** Builds a filter term of rows. */
	private static Map<String, Object> term(String binding, String op, Object value) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.BINDING_KEY, binding);
		result.put(AgentToolNames.OP_KEY, op);
		result.put(AgentToolNames.VALUE_KEY, value);
		return result;
	}

	/** Returns the person's confirmation a held call asks for. */
	private static AgentConfirmation confirmation(AgentAnswer held) {
		assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED);
		return Objects.requireNonNull(held.confirmation(), "the person is asked");
	}

	/** Returns an observation's grid by name, which it must show. */
	private static Map<String, Object> grid(Map<String, Object> observation, String name) {
		Map<String, Object> result = gridOrNull(observation, name);
		assertNotNull(result, name + " in " + observation);
		return result;
	}

	/** Returns an observation's grid by name, or null if it does not show it. */
	private static Map<String, Object> gridOrNull(Map<String, Object> observation, String name) {
		for (Map<String, Object> grid : list(observation, GRIDS)) {
			if (name.equals(grid.get(AgentToolNames.NAME_KEY))) {
				return grid;
			}
		}
		return null;
	}

	/** Returns a grid's row at an index. */
	private static Map<String, Object> rowOf(Map<String, Object> grid, int index) {
		return list(grid, AgentToolNames.ROWS_KEY).get(index);
	}

	/** Returns the bizId of a grid's row at an index. */
	private static String rowId(Map<String, Object> grid, int index) {
		return (String) rowOf(grid, index).get(org.skyve.domain.Bean.DOCUMENT_ID);
	}

	/** Returns the bizIds of a grid's rows. */
	private static List<String> rowIds(Map<String, Object> grid) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> row : list(grid, AgentToolNames.ROWS_KEY)) {
			result.add((String) row.get(org.skyve.domain.Bean.DOCUMENT_ID));
		}
		return result;
	}

	/** Returns the values of a grid's row at an index. */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> rowValues(Map<String, Object> grid, int index) {
		return (Map<String, Object>) rowOf(grid, index).get(AgentToolNames.VALUES_KEY);
	}

	/**
	 * A client for an agent of a user who may use agents, with permissions on the fixture and its row documents, and
	 * on the categories.
	 */
	private AgentConversationClient permitted(DocumentPermission fixture, DocumentPermission categories) {
		AgentConversationClient result = new AgentConversationClient(u, agentUser(AGENT_USER));
		AgentFixtures.permit(result.principal().user(), GRID_FIXTURE, fixture);
		AgentFixtures.permit(result.principal().user(), AgentGridFixtureRow.DOCUMENT_NAME, fixture);
		AgentFixtures.permit(result.principal().user(), AgentGridFixtureLine.DOCUMENT_NAME, fixture);
		AgentFixtures.permit(result.principal().user(), AgentFixtureCategory.DOCUMENT_NAME, categories);
		return result;
	}

	/**
	 * A client for an agent of a user who may use agents, with permissions on the fixture, its rows and its lines.
	 */
	private AgentConversationClient rightsClient(DocumentPermission fixture, DocumentPermission rows, DocumentPermission lines) {
		AgentConversationClient result = new AgentConversationClient(u, agentUser(AGENT_USER));
		User user = result.principal().user();
		AgentFixtures.permit(user, GRID_FIXTURE, fixture);
		AgentFixtures.permit(user, AgentGridFixtureRow.DOCUMENT_NAME, rows);
		AgentFixtures.permit(user, AgentGridFixtureLine.DOCUMENT_NAME, lines);
		return result;
	}

	/**
	 * Retrieves a fixture as it is committed, in a transaction of its own, and gives the thread's next persistence to
	 * the test's user.
	 */
	private static AgentGridFixture stored(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		AgentGridFixture result = persistence.retrieve(AgentGridFixture.MODULE_NAME, GRID_FIXTURE, bizId);
		assertNotNull(result, bizId);
		// read the collections and the association before the session ends
		result.getRows().size();
		result.getLines().size();
		AgentFixtureCategory category = result.getCategory();
		if (category != null) {
			category.getName();
		}
		return result;
	}
}
