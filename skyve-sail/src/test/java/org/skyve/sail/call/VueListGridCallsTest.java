package org.skyve.sail.call;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.skyve.sail.call.AbstractSailCallTest.mockSelenide;
import static org.skyve.sail.call.AbstractSailCallTest.run;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.InOrder;
import org.openqa.selenium.WebDriver;

import org.skyve.sail.PrimeFacesVueListGrid;
import org.skyve.sail.PrimeFacesVueListGrid.Page;
import org.skyve.sail.PrimeFacesVueListGrid.Snapshot;
import org.skyve.sail.SmartClientSelenide;
import org.skyve.sail.browser.FakeBrowserControl;

/**
 * Tests the Vue list grid calls with a mock grid driver: each reads its parameters, refusing bad ones before it looks
 * for the grid; finds the grid by the step's names; does the gesture; and gives its variable.
 */
class VueListGridCallsTest {
	private static final String GRID = "s12";

	private PrimeFacesVueListGrid grids;
	private Function<AbstractSailCall.Context, PrimeFacesVueListGrid> driver;
	private AbstractSailCall.Context context;

	@BeforeEach
	void setUp() {
		grids = mock(PrimeFacesVueListGrid.class);
		when(grids.find(any(), any(), any(), any())).thenReturn(GRID);
		driver = c -> grids;
		context = new AbstractSailCall.Context(() -> mock(WebDriver.class), mockSelenide(), d -> FakeBrowserControl.supportingAll(), () -> "run1");
	}

	private static String message(Class<? extends Throwable> type, Executable executable) {
		return assertThrows(type, executable).getMessage();
	}

	/** A state as the driver reads it from a grid of two columns with a sum in its footer. */
	private static Map<String, Object> state() {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("columns", List.of("Text", "Doubled"));
		result.put("rows", Long.valueOf(12));
		result.put("empty", null);
		Map<String, Object> footer = new LinkedHashMap<>();
		footer.put("Normal Integer", "78");
		footer.put("Decimal 2", "97.50");
		result.put("footer", footer);
		result.put("operator", "Match All");
		result.put("snapshot", "None");
		result.put("newButton", "enabled");
		result.put("fab", "absent");
		result.put("zoom", "enabled");
		result.put("rowClickZooms", Boolean.TRUE);
		result.put("filterable", List.of("Text"));
		result.put("filtered", List.of());
		result.put("sortable", List.of("Text", "Doubled"));
		result.put("sort", List.of("Doubled descending"));
		result.put("selected", null);
		result.put("toolbar", "row");
		result.put("pager", "centred");
		result.put("page", "1");
		result.put("pages", null);
		result.put("rowsPerPage", "25");
		result.put("summary", "Sum");
		result.put("chooser", "Text, Doubled");
		result.put("error", null);
		result.put("images", Long.valueOf(1));
		result.put("links", Long.valueOf(0));
		result.put("header", null);
		return result;
	}

	@Test
	void theStepsNamesFindTheGridAfterTheParametersAreRead() throws Exception {
		when(grids.unselect(GRID)).thenReturn("vue1 01");
		String unselected = run(new VueListGridUnselect(driver), context, "module", "kitchensink", "query", "qVueListGridSelection");
		VueListGridCheck check = new VueListGridCheck(driver);
		String badCount = message(IllegalArgumentException.class, () -> run(check, context, "document", "D", "rows", "many"));
		assertAll(() -> assertEquals("vue1 01", unselected),
					() -> verify(grids).find("kitchensink", null, "qVueListGridSelection", null),
					() -> assertTrue(badCount.contains("rows"), badCount),
					() -> verify(grids, never()).find(null, "D", null, null));
	}

	@Test
	@SuppressWarnings("static-method")
	void aGridIsInPrimeFacesOnly() {
		AbstractSailCall.Context smartClient = new AbstractSailCall.Context(() -> mock(WebDriver.class),
																			mock(SmartClientSelenide.class),
																			d -> FakeBrowserControl.supportingAll(),
																			() -> "run1");
		String wrong = message(IllegalStateException.class, () -> run(new VueListGridUnselect(), smartClient));
		assertTrue(wrong.startsWith("A Vue list grid is in PrimeFaces only, but this leg runs "), wrong);
	}

	@Test
	void everyCallTakesTheGridsNames() {
		List<AbstractSailCall> calls = List.of(new VueListGridCheck(), new VueListGridColumns(), new VueListGridSummary(),
												new VueListGridOperator(), new VueListGridSnapshot(), new VueListGridPage(),
												new VueListGridContextMenu(), new VueListGridUnselect(), new VueListGridDismissError(),
												new VueListGridFilterRule(), new VueListGridOpenRow());
		assertAll(calls.stream().map(call -> (Executable) () -> {
			String refused = message(IllegalArgumentException.class, () -> run(call, context, "bogus", "1"));
			assertTrue(refused.contains("[bogus]") && refused.contains("document, ") && refused.contains("model, ") &&
							refused.contains("module, ") && refused.contains("query"),
						refused);
		}));
		verifyNoInteractions(grids);
	}

	@Test
	void aCheckThatHoldsGivesTheStateAsJson() throws Exception {
		Map<String, Object> state = state();
		state.put("page", null);
		when(grids.state(GRID)).thenReturn(state);
		String json = run(new VueListGridCheck(driver), context,
							"columns", "Text, Doubled",
							"rows", "12",
							"footer", "Normal Integer=78; Decimal 2=97.50",
							"operator", "Match All",
							"rowClickZooms", "true",
							"filtered", "none",
							"sort", "Doubled descending",
							"selected", "none",
							"summary", "Sum",
							"images", "1",
							"absent", "paginator");
		assertAll(() -> assertTrue(json.startsWith("{") && json.contains("\"columns\":[\"Text\",\"Doubled\"]"), json),
					() -> verify(grids).find(null, null, null, null));
	}

	@Test
	void aCheckNamesEveryExpectationThatFails() {
		Map<String, Object> state = state();
		state.put("footer", null);
		state.put("selected", "vue1 03");
		state.put("summary", "");
		when(grids.state(GRID)).thenReturn(state);
		VueListGridCheck check = new VueListGridCheck(driver);
		String failed = message(AssertionError.class,
								() -> run(check, context,
											"columns", "Doubled",
											"rows", "5",
											"empty", "No rows",
											"footer", "Normal Integer=78",
											"operator", "Match Any",
											"rowClickZooms", "false",
											"selected", "none",
											"summary", "Count",
											"absent", "chooser",
											"filterable", "none",
											"sort", "none",
											"pages", "3",
											"error", "refused",
											"fab", "enabled"));
		assertAll(() -> assertTrue(failed.startsWith("VueListGridCheck of s12: "), failed),
					() -> assertTrue(failed.contains("columns should be [Doubled] but the grid shows [Text, Doubled]"), failed),
					() -> assertTrue(failed.contains("rows should be 5 but the grid shows 12"), failed),
					() -> assertTrue(failed.contains("empty should contain 'No rows' but the grid shows none"), failed),
					() -> assertTrue(failed.contains("footer Normal Integer should be 78 but the grid shows none"), failed),
					() -> assertTrue(failed.contains("operator should be 'Match Any' but the grid shows 'Match All'"), failed),
					() -> assertTrue(failed.contains("rowClickZooms should be false but the grid shows true"), failed),
					() -> assertTrue(failed.contains("selected should be none but the grid shows 'vue1 03'"), failed),
					() -> assertTrue(failed.contains("summary should be Count but the grid shows ''"), failed),
					() -> assertTrue(failed.contains("the grid should not show its chooser, but it shows 'Text, Doubled'"), failed),
					() -> assertTrue(failed.contains("filterable should be [] but the grid shows [Text]"), failed),
					() -> assertTrue(failed.contains("sort should be [] but the grid shows [Doubled descending]"), failed),
					() -> assertTrue(failed.contains("pages should be '3' but the grid shows none"), failed),
					() -> assertTrue(failed.contains("error should contain 'refused' but the grid shows none"), failed),
					() -> assertTrue(failed.contains("fab should be 'enabled' but the grid shows 'absent'"), failed));
	}

	@Test
	void aCheckOfNoFooterFailsOnAFooter() {
		when(grids.state(GRID)).thenReturn(state());
		VueListGridCheck check = new VueListGridCheck(driver);
		String failed = message(AssertionError.class, () -> run(check, context, "footer", "none", "summary", "none", "selected", "vue",
																"error", "none", "sortable", "none"));
		assertAll(() -> assertTrue(failed.contains("footer should be none but the grid shows {Normal Integer=78, Decimal 2=97.50}"), failed),
					() -> assertTrue(failed.contains("summary should be none but the grid shows 'Sum'"), failed),
					() -> assertTrue(failed.contains("selected should contain 'vue' but the grid shows none"), failed),
					() -> assertTrue(failed.contains("sortable should be [] but the grid shows [Text, Doubled]"), failed),
					() -> assertTrue(! failed.contains("error"), failed));
	}

	@Test
	void aCheckRefusesBadExpectationsBeforeItLooks() {
		VueListGridCheck check = new VueListGridCheck(driver);
		String control = message(IllegalArgumentException.class, () -> run(check, context, "absent", "chooser, toolbar"));
		String footer = message(IllegalArgumentException.class, () -> run(check, context, "footer", "Total 78"));
		assertAll(() -> assertEquals("VueListGridCheck's absent takes [chooser, snapshot, operator, summary, paginator], not toolbar", control),
					() -> assertEquals("VueListGridCheck's footer takes Title=value pairs separated by ';', not 'Total 78'", footer),
					() -> verifyNoInteractions(grids));
	}

	@Test
	void columnsShowsTheNamedColumnsOrResets() throws Exception {
		when(grids.showColumns(GRID, List.of("Text", "Memo"))).thenReturn(List.of("Text", "Memo"));
		when(grids.showColumns(GRID, List.of())).thenReturn(List.of("Text", "Doubled"));
		String shown = run(new VueListGridColumns(driver), context, "show", "Text, Memo");
		String reset = run(new VueListGridColumns(driver), context, "reset", "true");
		VueListGridColumns columns = new VueListGridColumns(driver);
		String neither = message(IllegalArgumentException.class, () -> run(columns, context));
		String both = message(IllegalArgumentException.class, () -> run(columns, context, "show", "Text", "reset", "true"));
		assertAll(() -> assertEquals("Text, Memo", shown),
					() -> assertEquals("Text, Doubled", reset),
					() -> assertEquals("VueListGridColumns takes either show (the columns' titles) or reset=true", neither),
					() -> assertEquals(neither, both));
	}

	@Test
	void summaryChoosesItsLabelAndGivesTheFooterInColumnOrder() throws Exception {
		Map<String, Object> state = state();
		state.put("columns", List.of("Text", "Decimal 2", "Normal Integer"));
		when(grids.state(GRID)).thenReturn(state);
		String sum = run(new VueListGridSummary(driver), context, "summary", "sum");
		state.put("footer", null);
		String none = run(new VueListGridSummary(driver), context, "summary", "NONE");
		VueListGridSummary summary = new VueListGridSummary(driver);
		String bad = message(IllegalArgumentException.class, () -> run(summary, context, "summary", "total"));
		assertAll(() -> assertEquals("Decimal 2=97.50; Normal Integer=78", sum),
					() -> assertEquals("", none),
					() -> verify(grids).summary(GRID, "Sum"),
					() -> verify(grids).summary(GRID, ""),
					() -> assertTrue(bad.contains("total"), bad));
	}

	@Test
	void operatorChoosesMatchAllOrAny() throws Exception {
		Map<String, Object> state = state();
		state.put("operator", "Match Any");
		when(grids.state(GRID)).thenReturn(state);
		String any = run(new VueListGridOperator(driver), context, "match", "any");
		run(new VueListGridOperator(driver), context, "match", "all");
		VueListGridOperator operator = new VueListGridOperator(driver);
		String missing = message(IllegalArgumentException.class, () -> run(operator, context));
		assertAll(() -> assertEquals("Match Any", any),
					() -> verify(grids).operator(GRID, true),
					() -> verify(grids).operator(GRID, false),
					() -> assertTrue(missing.contains("match"), missing));
	}

	@Test
	void snapshotNeedsANameExceptForNone() throws Exception {
		when(grids.snapshot(GRID, Snapshot.NEW, "Mine run1")).thenReturn("Mine run1");
		when(grids.snapshot(GRID, Snapshot.NONE, null)).thenReturn("None");
		String made = run(new VueListGridSnapshot(driver), context, "action", "new", "name", "Mine run1");
		String none = run(new VueListGridSnapshot(driver), context, "action", "none");
		VueListGridSnapshot snapshot = new VueListGridSnapshot(driver);
		String unnamed = message(IllegalArgumentException.class, () -> run(snapshot, context, "action", "delete"));
		String named = message(IllegalArgumentException.class, () -> run(snapshot, context, "action", "none", "name", "x"));
		assertAll(() -> assertEquals("Mine run1", made),
					() -> assertEquals("None", none),
					() -> assertTrue(unnamed.contains("name"), unnamed),
					() -> assertEquals("VueListGridSnapshot takes no name with action none", named),
					() -> verify(grids, never()).snapshot(GRID, Snapshot.DELETE, null));
	}

	@Test
	void pageChoosesRowsPerPageThenThePage() throws Exception {
		Map<String, Object> state = state();
		state.put("page", "3");
		when(grids.state(GRID)).thenReturn(state);
		String third = run(new VueListGridPage(driver), context, "rowsPerPage", "5", "page", "3");
		run(new VueListGridPage(driver), context, "page", "Last");
		InOrder order = inOrder(grids);
		order.verify(grids).rowsPerPage(GRID, 5);
		order.verify(grids).page(GRID, Page.NUMBER, 3);
		order.verify(grids).page(GRID, Page.LAST, 0);
		VueListGridPage page = new VueListGridPage(driver);
		String neither = message(IllegalArgumentException.class, () -> run(page, context));
		String rows = message(IllegalArgumentException.class, () -> run(page, context, "rowsPerPage", "7"));
		String number = message(IllegalArgumentException.class, () -> run(page, context, "page", "number"));
		String zero = message(IllegalArgumentException.class, () -> run(page, context, "page", "0"));
		assertAll(() -> assertEquals("3", third),
					() -> assertEquals("VueListGridPage takes page, rowsPerPage or both", neither),
					() -> assertEquals("VueListGridPage's rowsPerPage is one of 5, 10, 25, 50, 75 or 100, not 7", rows),
					() -> assertEquals("VueListGridPage's page is first, previous, next, last or a page's number", number),
					() -> assertTrue(zero.contains("page"), zero));
	}

	@Test
	void contextMenuFindsTheRowAndChecksTheMenu() throws Exception {
		doReturn(Integer.valueOf(2)).when(grids).rowContaining(GRID, "vue1 03");
		doReturn(Integer.valueOf(-1)).when(grids).rowContaining(GRID, "nope");
		when(grids.contextMenu(GRID, 2, "Popout Detail")).thenReturn("View Detail, Popout Detail");
		when(grids.contextMenu(GRID, 0, null)).thenReturn("none");
		String popped = run(new VueListGridContextMenu(driver), context, "rowContaining", "vue1 03", "item", "Popout Detail");
		String none = run(new VueListGridContextMenu(driver), context, "row", "0", "expected", "none");
		VueListGridContextMenu menu = new VueListGridContextMenu(driver);
		String differs = message(AssertionError.class, () -> run(menu, context, "row", "0", "expected", "View Detail"));
		String neither = message(IllegalArgumentException.class, () -> run(menu, context, "item", "View Detail"));
		String both = message(IllegalArgumentException.class, () -> run(menu, context, "row", "1", "rowContaining", "x"));
		String missing = message(IllegalStateException.class, () -> run(menu, context, "rowContaining", "nope"));
		assertAll(() -> assertEquals("View Detail, Popout Detail", popped),
					() -> assertEquals("none", none),
					() -> assertEquals("VueListGridContextMenu: the context menu of row 0 of s12 should offer View Detail but offers none", differs),
					() -> assertEquals("VueListGridContextMenu takes either row or rowContaining", neither),
					() -> assertEquals(neither, both),
					() -> assertEquals("VueListGridContextMenu: the Vue list grid s12 has no row containing 'nope'", missing));
	}

	@Test
	void dismissErrorFailsTheTestWithoutTheDialog() throws Exception {
		when(grids.dismissError()).thenReturn("Warning Could not load the rows");
		String shown = run(new VueListGridDismissError(driver), context, "contains", "Could not load");
		VueListGridDismissError dismiss = new VueListGridDismissError(driver);
		String lacks = message(AssertionError.class, () -> run(dismiss, context, "contains", "Timeout"));
		when(grids.dismissError()).thenThrow(new IllegalStateException("No error dialog shows"));
		String absent = message(AssertionError.class, () -> run(dismiss, context));
		assertAll(() -> assertEquals("Warning Could not load the rows", shown),
					() -> assertEquals("VueListGridDismissError: the error dialog should contain 'Timeout' but shows 'Warning Could not load the rows'", lacks),
					() -> assertEquals("VueListGridDismissError: No error dialog shows", absent),
					() -> verify(grids, never()).find(any(), any(), any(), any()));
	}

	/** A footer with columns the grid does not list is given in the order it came; a dialog is not checked when no text is asked for. */
	@Test
	void aFooterWithoutColumnsAndADialogWithoutExpectedText() throws Exception {
		Map<String, Object> state = state();
		state.put("columns", null);
		state.put("footer", new LinkedHashMap<>(Map.of("Only", "1")));
		when(grids.state(GRID)).thenReturn(state);
		when(grids.dismissError()).thenReturn("Warning Could not load the rows");
		assertAll(() -> assertEquals("Only=1", run(new VueListGridSummary(driver), context, "summary", "sum")),
					() -> assertEquals("Warning Could not load the rows", run(new VueListGridDismissError(driver), context)));
	}

	/** Only the rows per page may be given, and then the page is left as it is. */
	@Test
	void pageCanChooseOnlyTheRowsPerPage() throws Exception {
		Map<String, Object> state = state();
		when(grids.state(GRID)).thenReturn(state);
		run(new VueListGridPage(driver), context, "rowsPerPage", "100");
		verify(grids).rowsPerPage(GRID, 100);
		verify(grids, never()).page(any(), any(), org.mockito.ArgumentMatchers.anyInt());
	}

	/** A grid of a PrimeFaces leg is driven through its Selenide. */
	@Test
	@SuppressWarnings("static-method")
	void aPrimeFacesLegGetsItsGridDriver() throws Exception {
		AbstractSailCall.Context primeFaces = new AbstractSailCall.Context(() -> mock(WebDriver.class), mockSelenide(),
																			d -> FakeBrowserControl.supportingAll(), () -> "run1");
		java.lang.reflect.Method gridsMethod = AbstractVueListGridCall.class.getDeclaredMethod("grids", AbstractSailCall.Context.class);
		gridsMethod.setAccessible(true);
		assertTrue(gridsMethod.invoke(null, primeFaces) instanceof PrimeFacesVueListGrid);
	}

	@Test
	void filterRuleAddsARuleWithTheChosenMatch() throws Exception {
		run(new VueListGridFilterRule(driver), context, "column", "text", "matchMode", "Equals", "value", "vt1 12", "match", "any");
		run(new VueListGridFilterRule(driver), context, "column", "text", "matchMode", "Contains", "value", "vt", "match", "all");
		run(new VueListGridFilterRule(driver), context, "column", "normalInteger", "matchMode", "Less Than", "value", "6");
		VueListGridFilterRule rule = new VueListGridFilterRule(driver);
		String noValue = message(IllegalArgumentException.class, () -> run(rule, context, "column", "text", "matchMode", "Equals"));
		String badMatch = message(IllegalArgumentException.class, () -> run(rule, context, "column", "text", "matchMode", "Equals", "value", "x", "match", "some"));
		assertAll(() -> verify(grids).addFilterRule(GRID, "text", "Match Any", "Equals", "vt1 12"),
					() -> verify(grids).addFilterRule(GRID, "text", "Match All", "Contains", "vt"),
					() -> verify(grids).addFilterRule(GRID, "normalInteger", null, "Less Than", "6"),
					() -> assertTrue(noValue.contains("value"), noValue),
					() -> assertTrue(badMatch.contains("some"), badMatch));
	}

	@Test
	void openRowClicksTheRowNamedByNumberOrText() throws Exception {
		doReturn(Integer.valueOf(0)).when(grids).rowContaining(GRID, "vl1 40");
		doReturn(Integer.valueOf(-1)).when(grids).rowContaining(GRID, "nope");
		when(grids.openRow(GRID, 0)).thenReturn("vl1 40");
		when(grids.openRow(GRID, 3)).thenReturn("vl1 37");
		String byText = run(new VueListGridOpenRow(driver), context, "rowContaining", "vl1 40");
		String byNumber = run(new VueListGridOpenRow(driver), context, "row", "3");
		VueListGridOpenRow open = new VueListGridOpenRow(driver);
		String neither = message(IllegalArgumentException.class, () -> run(open, context));
		String missing = message(IllegalStateException.class, () -> run(open, context, "rowContaining", "nope"));
		assertAll(() -> assertEquals("vl1 40", byText),
					() -> assertEquals("vl1 37", byNumber),
					() -> assertEquals("VueListGridOpenRow takes either row or rowContaining", neither),
					() -> assertEquals("VueListGridOpenRow: the Vue list grid s12 has no row containing 'nope'", missing));
	}

	/** A check whose expectations all hold gives the state, whatever mix of lists, texts, counts and footers it makes. */
	@Test
	void aCheckWhoseExpectationsAllHoldGivesTheState() throws Exception {
		Map<String, Object> state = state();
		state.put("empty", "No rows to show");
		state.put("selected", "vue1 03");
		state.put("error", "The refusal: text");
		when(grids.state(GRID)).thenReturn(state);
		VueListGridCheck check = new VueListGridCheck(driver);
		String shown = run(check, context,
							"rows", "12",
							"empty", "No rows",
							"selected", "vue1",
							"error", "refusal",
							"footer", "Normal Integer=78;; Decimal 2=97.50",
							"summary", "Sum",
							"rowClickZooms", "true",
							"columns", "Text, Doubled");
		assertTrue(shown.contains("\"rows\""), shown);
	}

	/** A check of no footer holds on a grid that shows none. */
	@Test
	void aCheckOfNoFooterHoldsOnAGridWithNoFooter() throws Exception {
		Map<String, Object> state = state();
		state.put("footer", Map.of());
		when(grids.state(GRID)).thenReturn(state);
		String shown = run(new VueListGridCheck(driver), context, "footer", "none");
		assertTrue(shown.contains("\"footer\""), shown);
	}
}
