package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;
import static org.skyve.sail.FakePage.assertMessage;
import static org.skyve.sail.FakePage.inTurn;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.Answers;
import org.mockito.InOrder;
import org.mockito.invocation.InvocationOnMock;
import org.openqa.selenium.By;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Interactive;
import org.skyve.impl.bind.BindUtil;
import org.skyve.sail.PrimeFacesVueListGrid.Page;
import org.skyve.sail.PrimeFacesVueListGrid.Snapshot;

/**
 * Tests the Vue list grid driver against a page whose scripts are answered by what they look for: how each control is
 * found and used, what is waited for, and how each gesture fails when the grid lacks the control or does not show its
 * outcome. The browser's side, the scripts themselves, is the Vue list grid SAIL suite's to test.
 */
class PrimeFacesVueListGridTest {
	/** The grid's container's client id. */
	private static final String GRID = "s3";

	/**
	 * A page in a mocked browser: each script is answered by the latest answer whose fragment it contains (a script with none fails the test); each
	 * wait evaluates its condition until it holds, as a wait polls, failing after a few tries; gestures do nothing.
	 */
	private static final class Grid {
		/** The page's answers to the scripts. */
		private final FakePage scripts = new FakePage();
		/** The grid's state, which answers the state script, or null if the page has no grid. */
		private Map<String, Object> state = null;
		/** The page's Selenide, answering as the page does. */
		final PrimeFacesSelenide selenide = mock(PrimeFacesSelenide.class, this::answer);
		/** The driver under test. */
		final PrimeFacesVueListGrid grids = new PrimeFacesVueListGrid(selenide);

		/** Makes a page with no grid: the scripts that look a grid up (they begin with the same lookup) and the hooks and marks it makes answer nothing. */
		Grid() {
			scripts.script("var grid = c ? c.querySelector('.skyve-vue-list-grid') : null;if (! grid) return null;", (Object) null);
			scripts.script("window.sailSnapObserver = new PerformanceObserver", (Object) null);
			scripts.script("window.sailPage = true;", (Object) null);
		}

		/** Answers a script containing the fragment with the result. */
		Grid script(String fragment, Object result) {
			return script(fragment, arguments -> result);
		}

		/** Answers a script containing the fragment with what the function makes of its arguments. */
		Grid script(String fragment, Function<Object[], Object> result) {
			scripts.script(fragment, result);
			return this;
		}

		/** Answers the state script with the grid's state. */
		Grid state(Map<String, Object> shown) {
			state = shown;
			return this;
		}

		/** Answers a script or a wait as the page does, and anything else as a plain mock. */
		@SuppressWarnings("unchecked")
		private Object answer(InvocationOnMock invocation) throws Throwable {
			String name = invocation.getMethod().getName();
			Object[] arguments = invocation.getArguments();
			if ("js".equals(name)) {
				if (state != null) {
					// answered last of all that the test gave, so that the other fragments in the state script's text (it holds the
					// helpers other scripts are named for) do not take the state script from it
					Map<String, Object> shown = state;
					scripts.script("var r = {};", a -> shown);
					state = null;
				}
				return scripts.run(arguments);
			}
			if ("waitFor".equals(name)) {
				Function<WebDriver, Object> condition = (Function<WebDriver, Object>) arguments[arguments.length - 1];
				for (int i = 0; i < 5; i++) {
					Object result = condition.apply(null);
					if ((result != null) && (! Boolean.FALSE.equals(result))) {
						return result;
					}
				}
				throw new AssertionError("The wait's condition never held");
			}
			return Answers.RETURNS_DEFAULTS.answer(invocation);
		}
	}

	/**
	 * Returns a grid's state: its keys and values, in pairs.
	 */
	private static Map<String, Object> state(Object... pairs) {
		Map<String, Object> result = new HashMap<>();
		for (int i = 0; i < pairs.length; i += 2) {
			result.put((String) pairs[i], pairs[i + 1]);
		}
		return result;
	}

	/**
	 * Returns an element with text and attributes, in pairs.
	 */
	private static WebElement element(String text, String... attributes) {
		WebElement result = mock(WebElement.class);
		when(result.getText()).thenReturn(text);
		for (int i = 0; i < attributes.length; i += 2) {
			when(result.getDomAttribute(attributes[i])).thenReturn(attributes[i + 1]);
		}
		when(Boolean.valueOf(result.isEnabled())).thenReturn(Boolean.TRUE);
		return result;
	}

	/**
	 * A snapshot's label is its name, cut at 45 characters with an ellipsis.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSnapshotsLabelIsCutAt45Characters() {
		String fortyFour = "a".repeat(44);
		String fortyFive = "b".repeat(45);
		assertAll(() -> assertEquals(fortyFour, PrimeFacesVueListGrid.truncated(fortyFour)),
					() -> assertEquals(fortyFive + '…', PrimeFacesVueListGrid.truncated(fortyFive)),
					() -> assertEquals("b".repeat(45) + '…', PrimeFacesVueListGrid.truncated(fortyFive + "cd")));
	}

	/**
	 * A row is found once the grid has settled; a grid not on the page fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRowIsFoundOnceTheGridHasSettled() {
		PrimeFacesSelenide selenide = mock(PrimeFacesSelenide.class);
		when(Integer.valueOf(selenide.rowContaining("g", "found"))).thenReturn(Integer.valueOf(3));
		when(Integer.valueOf(selenide.rowContaining("g", "lost"))).thenReturn(Integer.valueOf(-1));
		when(Integer.valueOf(selenide.rowContaining("gone", "any"))).thenReturn(Integer.valueOf(-2));
		PrimeFacesVueListGrid grids = new PrimeFacesVueListGrid(selenide);
		int found = grids.rowContaining("g", "found");
		int lost = grids.rowContaining("g", "lost");
		IllegalStateException gone = assertThrows(IllegalStateException.class, () -> grids.rowContaining("gone", "any"));
		InOrder order = inOrder(selenide);
		assertAll(() -> assertEquals(3, found),
					() -> assertEquals(-1, lost),
					() -> assertEquals("The Vue list grid gone is not on the page", gone.getMessage()),
					() -> order.verify(selenide).waitForAjaxResponse(),
					() -> order.verify(selenide).rowContaining("g", "found"));
	}

	/**
	 * A grid is found by its names when exactly one grid on the page has them; otherwise the failure names the grids
	 * the page shows.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aGridIsFoundByItsNames() {
		Grid one = new Grid().script("var matches", Map.of("matches", List.of(GRID), "all", List.of("kitchensink.q")));
		Grid none = new Grid().script("var matches", Map.of("matches", List.of(), "all", List.of("kitchensink.q")));
		Grid two = new Grid().script("var matches", Map.of("matches", List.of("a", "b"), "all", List.of("kitchensink.q", "kitchensink.r")));
		assertAll(() -> assertEquals(GRID, one.grids.find("kitchensink", null, "q", null)),
					() -> assertMessage("No Vue list grid module=kitchensink document=D query=q model=M on the page: it shows [kitchensink.q]",
										() -> none.grids.find("kitchensink", "D", "q", "M")),
					() -> assertMessage("More than one Vue list grid (any) on the page: it shows [kitchensink.q, kitchensink.r]",
										() -> two.grids.find(null, null, null, null)));
	}

	/**
	 * A grid's state is what the page shows, once it has settled; a grid not on the page has none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aGridsStateIsReadOnceItHasSettled() {
		Map<String, Object> shown = state("rows", Long.valueOf(3));
		Grid grid = new Grid().state(shown);
		Map<String, Object> read = grid.grids.state(GRID);
		InOrder order = inOrder(grid.selenide);
		assertAll(() -> assertEquals(shown, read),
					() -> order.verify(grid.selenide).waitForAjaxResponse(),
					() -> order.verify(grid.selenide).waitForRenderedFrame(),
					() -> assertMessage("The Vue list grid s9 is not on the page", () -> new Grid().grids.state("s9")));
	}

	/**
	 * The column chooser ticks the columns to show and unticks the others, leaving those already right alone; a column it
	 * does not offer fails, once the chooser is closed; a grid without one fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void columnsAreShownWithTheColumnChooser() {
		WebElement chooser = element("Columns");
		WebElement panel = element("");
		WebElement a = element("A", "aria-selected", "false");
		WebElement b = element("B", "aria-selected", "true");
		WebElement c = element("C", "aria-selected", "true");
		Map<String, WebElement> items = Map.of("A", a, "B", b, "C", c);
		Grid grid = new Grid().state(state("columns", List.of("A", "C")))
								.script("return toolbar ? toolbar.querySelector('.p-multiselect')", chooser)
								.script("-enter-/.test(p.className))) ? p : null", panel)
								.script("li.p-multiselect-item')).map", List.of("A", "B", "C"))
								.script("li.p-multiselect-item')).find", arguments -> items.get(arguments[1]))
								.script("'.p-multiselect-panel')).find(function(x) {return x.getClientRects().length > 0;}) || null;", inTurn(panel, null));

		List<String> shown = grid.grids.showColumns(GRID, List.of("A", "C"));

		assertAll(() -> assertEquals(List.of("A", "C"), shown),
					() -> verify(grid.selenide, times(4)).click(any()),
					() -> assertMessage("The column chooser of s3 has no column D: it offers [A, B, C]", () -> grid.grids.showColumns(GRID, List.of("D"))),
					() -> assertMessage("The Vue list grid s3 has no column chooser", () -> new Grid().grids.showColumns(GRID, List.of("A"))));
	}

	/**
	 * A summary, or none, is chosen in its drop down, which fetches the rows again; the summary shown already is left; a
	 * summary the drop down does not offer fails; a grid without the drop down fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aSummaryIsChosenInItsDropDown() {
		WebElement label = element("Summary", "aria-controls", "list");
		WebElement dropdown = element("");
		when(dropdown.findElement(By.cssSelector(".p-dropdown-label"))).thenReturn(label);
		WebElement option = element("Count");
		Map<String, Object> chosen = new HashMap<>(state("summary", ""));
		Grid grid = new Grid().script("var r = {};", arguments -> chosen)
								.script("return pager ? pager.querySelector('.p-paginator-left-content", dropdown)
								.script("var l = document.getElementById(arguments[0])",
										arguments -> ("Count".equals(arguments[1]) || "".equals(arguments[1])) ? option : "Count, Sum")
								.script("return document.getElementById(arguments[0]);", inTurn(option, null));

		grid.grids.summary(GRID, "");
		grid.grids.summary(GRID, "Count");
		chosen.put("summary", "Count");
		grid.grids.summary(GRID, "Count");
		grid.grids.summary(GRID, "");

		assertAll(() -> verify(grid.selenide, times(2)).markVueListGridFetch(),
					() -> verify(grid.selenide, times(2)).waitForVueListGridFetch(0L),
					() -> assertMessage("The drop down has no option 'Max': its options are Count, Sum", () -> grid.grids.summary(GRID, "Max")),
					() -> assertMessage("The Vue list grid s3 has no summary", () -> new Grid().grids.summary(GRID, "Count")));
	}

	/**
	 * Match All or Any is chosen in the toolbar; the rows are fetched again only when a column is filtered; the choice
	 * shown already is left; a grid without the choice fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void matchAllOrAnyIsChosenInTheToolbar() {
		WebElement dropdown = element("");
		Grid filtered = new Grid().state(state("operator", "Match All", "filtered", List.of("Text")))
									.script("return toolbar ? toolbar.querySelector('.p-dropdown')", dropdown);
		Grid unfiltered = new Grid().state(state("operator", "Match All", "filtered", List.of()))
									.script("return toolbar ? toolbar.querySelector('.p-dropdown')", dropdown);

		filtered.grids.operator(GRID, true);
		filtered.grids.operator(GRID, false);
		unfiltered.grids.operator(GRID, true);

		assertAll(() -> verify(filtered.selenide).chooseVueDropdownOption(dropdown, "Match Any"),
					() -> verify(filtered.selenide, times(1)).waitForVueListGridFetch(0L),
					() -> verify(unfiltered.selenide).chooseVueDropdownOption(dropdown, "Match Any"),
					() -> verify(unfiltered.selenide, never()).waitForVueListGridFetch(0L),
					() -> assertMessage("The Vue list grid s3 has no Match All or Match Any choice", () -> new Grid().grids.operator(GRID, true)));
	}

	/**
	 * The paginator goes to a page with its buttons or a page link, and the grid must show another page afterwards; a
	 * missing or disabled button, or a page that does not change, fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void thePaginatorGoesToAPage() {
		WebElement button = element("2");
		AtomicInteger reads = new AtomicInteger();
		Grid grid = new Grid().script("var r = {};", arguments -> state("page", (reads.getAndIncrement() % 2 == 0) ? "1" : "2"))
								.script("var buttons = Array.from(pager.querySelectorAll(arguments[1]))", button);
		WebElement disabled = element("1", "class", "p-paginator-first p-disabled");
		Grid stuck = new Grid().state(state("page", "1"))
								.script("var buttons = Array.from(pager.querySelectorAll(arguments[1]))", disabled);
		WebElement off = element("1");
		when(Boolean.valueOf(off.isEnabled())).thenReturn(Boolean.FALSE);
		Grid offGrid = new Grid().state(state("page", "1"))
									.script("var buttons = Array.from(pager.querySelectorAll(arguments[1]))", off);
		Grid still = new Grid().state(state("page", "1"))
								.script("var buttons = Array.from(pager.querySelectorAll(arguments[1]))", button);

		grid.grids.page(GRID, Page.NEXT, 0);
		grid.grids.page(GRID, Page.NUMBER, 2);
		grid.grids.page(GRID, Page.NUMBER, 1);

		assertAll(() -> verify(grid.selenide, times(2)).click(any()),
					() -> assertMessage("The paginator of s3 has no button for the last page", () -> new Grid().grids.page(GRID, Page.LAST, 0)),
					() -> assertMessage("The paginator of s3 cannot go to the first page: its button is disabled", () -> stuck.grids.page(GRID, Page.FIRST, 0)),
					() -> assertMessage("The paginator of s3 cannot go to the page 1: its button is disabled", () -> offGrid.grids.page(GRID, Page.NUMBER, 1)),
					() -> assertMessage("The paginator of s3 shows page 1 after going to the previous page from page 1", () -> still.grids.page(GRID, Page.PREVIOUS, 0)),
					() -> assertMessage("The paginator of s3 shows page 1 after going to the page 2 from page 1", () -> still.grids.page(GRID, Page.NUMBER, 2)));
	}

	/**
	 * The rows per page are chosen in the paginator, which fetches the rows again; the number shown already is left; a
	 * paginator without the choice fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theRowsPerPageAreChosen() {
		WebElement dropdown = element("");
		Grid grid = new Grid().state(state("rowsPerPage", "10"))
								.script("return pager ? pager.querySelector('.p-paginator-rpp-options')", dropdown);

		grid.grids.rowsPerPage(GRID, 25);
		grid.grids.rowsPerPage(GRID, 10);

		assertAll(() -> verify(grid.selenide).chooseVueDropdownOption(dropdown, "25"),
					() -> verify(grid.selenide, times(1)).waitForVueListGridFetch(0L),
					() -> assertMessage("The paginator of s3 has no rows per page choice", () -> new Grid().grids.rowsPerPage(GRID, 25)));
	}

	/**
	 * The Snapshot menu saves, chooses, updates and deletes snapshots, or shows none, waiting for the snapshot service;
	 * a disabled item fails; a grid without the menu fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theSnapshotMenuIsUsed() {
		WebElement button = element("Snapshot: None");
		WebElement item = element("");
		WebElement name = element("");
		WebElement save = element("Save");
		Map<String, Object> chosen = new HashMap<>(state("snapshot", "None"));
		Grid grid = new Grid().script("var r = {};", arguments -> chosen)
								.script("return /^Snapshot:/.test(text(b));}) || null) : null;", button)
								.script("return window.sailSnaps;", Long.valueOf(2))
								.script("return window.sailSnaps >= arguments[0];", inTurn(Boolean.FALSE, Boolean.TRUE))
								.script("var label = arguments[0], menu", item)
								.script("return document.querySelector('.p-tieredmenu-overlay');", inTurn(item, null))
								.script("document.getElementById('snapName')", name)
								.script("return b.textContent.trim() === 'Save';", save);

		String none = grid.grids.snapshot(GRID, Snapshot.NONE, null);
		chosen.put("snapshot", "Mine");
		String made = grid.grids.snapshot(GRID, Snapshot.NEW, "Mine");
		String selected = grid.grids.snapshot(GRID, Snapshot.SELECT, "Mine");
		String updated = grid.grids.snapshot(GRID, Snapshot.UPDATE, "Mine");
		String other = grid.grids.snapshot(GRID, Snapshot.DELETE, "Other");
		Grid disabled = new Grid().state(state("snapshot", "None"))
									.script("return /^Snapshot:/.test(text(b));}) || null) : null;", button)
									.script("return window.sailSnaps >= arguments[0];", Boolean.TRUE)
									.script("var label = arguments[0], menu", "disabled");

		assertAll(() -> assertEquals("None", none),
					() -> assertEquals("Mine", made),
					() -> assertEquals("Mine", selected),
					() -> assertEquals("Mine", updated),
					() -> assertEquals("Mine", other),
					() -> verify(name).sendKeys("Mine"),
					() -> assertMessage("The Snapshot menu's item Mine is disabled", () -> disabled.grids.snapshot(GRID, Snapshot.DELETE, "Mine")),
					() -> assertMessage("The Vue list grid s3 has no Snapshot menu", () -> new Grid().grids.snapshot(GRID, Snapshot.NONE, null)));
	}

	/**
	 * Deleting the chosen snapshot leaves the grid with none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void deletingTheChosenSnapshotLeavesNone() {
		WebElement button = element("Snapshot: Mine");
		AtomicInteger reads = new AtomicInteger();
		// The button shows the deleted snapshot until the snapshots are listed again
		Grid grid = new Grid().script("var r = {};", arguments -> state("snapshot", (reads.getAndIncrement() < 2) ? "Mine" : "None"))
								.script("return /^Snapshot:/.test(text(b));}) || null) : null;", button)
								.script("return window.sailSnaps >= arguments[0];", Boolean.TRUE)
								.script("var label = arguments[0], menu", element(""))
								.script("return document.querySelector('.p-tieredmenu-overlay');", (Object) null);

		assertEquals("None", grid.grids.snapshot(GRID, Snapshot.DELETE, "Mine"));
	}

	/**
	 * Returns a grid whose first row has a context menu offering View Detail, Popout Detail and a disabled Delete, or,
	 * without a menu, none; in a browser that takes the right click and Escape.
	 */
	private static Grid contextMenu(boolean menu, WebElement choice) {
		Grid result = new Grid().script("var r = rows[arguments[1]]; return r ? r.querySelector('td') :",
										arguments -> (Integer.valueOf(0).equals(arguments[1])) ? element("Alpha") : null)
								.script("skyveConfig.showContextMenu;", Boolean.valueOf(menu))
								.script("return (m && ! /-enter-/", inTurn(null, Boolean.TRUE))
								.script("return m || null;", inTurn(element(""), null))
								.script("var wanted = arguments[0]; var i", arguments -> "Delete".equals(arguments[0]) ? null : choice)
								.script("return m ? Array.from", menu ? List.of(List.of("View Detail", Boolean.FALSE),
																				List.of("Popout Detail", Boolean.FALSE),
																				List.of("Delete", Boolean.TRUE)) : null);
		result.selenide.driver = mock(WebDriver.class, withSettings().extraInterfaces(Interactive.class));
		return result;
	}

	/**
	 * A row's context menu is read with a right click and closed with Escape, or an item chosen: View Detail waits for
	 * the row's page, Popout Detail opens a tab; a disabled item, or a row with no menu, fails; a grid without a menu
	 * shows none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRowsContextMenuIsReadOrChosenFrom() {
		String offered = "View Detail, Popout Detail, Delete (disabled)";
		WebElement choice = element("View Detail");
		Grid read = contextMenu(true, choice);
		Grid viewed = contextMenu(true, choice);
		Grid popped = contextMenu(true, choice);
		Grid none = contextMenu(false, choice);

		String closed = read.grids.contextMenu(GRID, 0, null);
		String view = viewed.grids.contextMenu(GRID, 0, "View Detail");
		String popout = popped.grids.contextMenu(GRID, 0, "Popout Detail");
		String nothing = none.grids.contextMenu(GRID, 0, null);

		assertAll(() -> assertEquals(offered, closed),
					() -> verify((Interactive) read.selenide.driver, times(2)).perform(any()),
					() -> assertEquals(offered, view),
					() -> verify(viewed.selenide).waitForNewPage(),
					() -> assertEquals(offered, popout),
					() -> verify(popped.selenide).click(any()),
					() -> verify(popped.selenide, never()).waitForNewPage(),
					() -> assertEquals("none", nothing),
					() -> verify(none.selenide).waitForRenderedFrame(),
					() -> assertMessage("The context menu of row 0 of s3 has no enabled Delete: it offers " + offered,
										() -> read.grids.contextMenu(GRID, 0, "Delete")),
					() -> assertMessage("Row 0 of s3 shows no context menu, so View Detail cannot be chosen",
										() -> none.grids.contextMenu(GRID, 0, "View Detail")),
					() -> assertMessage("The Vue list grid s3 has no row 4", () -> read.grids.contextMenu(GRID, 4, null)));
	}

	/**
	 * A filter rule is added to the column's field: its binding, or its sanitised binding when the grid has no column
	 * with the compound binding.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aFilterRuleIsAddedToTheColumnsField() {
		Grid grid = new Grid();
		when(grid.selenide.vueListGridColumn(GRID, "text")).thenReturn(List.of("text"));
		when(grid.selenide.vueListGridColumn(GRID, "parent.text")).thenReturn(null);

		grid.grids.addFilterRule(GRID, "text", null, "Contains", "a");
		grid.grids.addFilterRule(GRID, "parent.text", "Match Any", "Equals", "b");

		assertAll(() -> verify(grid.selenide).vueListGridAddFilterRule(GRID, "text", null, "Contains", "a"),
					() -> verify(grid.selenide).vueListGridAddFilterRule(GRID, Objects.requireNonNull(BindUtil.sanitiseBinding("parent.text")), "Match Any", "Equals", "b"));
	}

	/**
	 * A row is opened with a click on its first cell, and its page waited for; a grid that does not open a row on a
	 * click, or has no such row, fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRowIsOpenedWithAClick() {
		WebElement cell = element(" Alpha ");
		Grid grid = new Grid().state(state("rowClickZooms", Boolean.TRUE))
								.script("td:not(.skyve-vue-list-grid-action)", arguments -> (Integer.valueOf(0).equals(arguments[1])) ? cell : null);

		String opened = grid.grids.openRow(GRID, 0);

		assertAll(() -> assertEquals("Alpha", opened),
					() -> verify(grid.selenide).waitForNewPage(),
					() -> assertMessage("The Vue list grid s3 has no row 5", () -> grid.grids.openRow(GRID, 5)),
					() -> assertMessage("The Vue list grid s3 doesn't open a row on a click", () -> new Grid().state(state()).grids.openRow(GRID, 0)));
	}

	/**
	 * The selected row is unselected with a click on it; a grid with no selected row, or one still selected after the
	 * click, fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theSelectedRowIsUnselectedWithAClick() {
		WebElement cell = element(" Alpha ");
		Grid grid = new Grid().state(state())
								.script("rows.find(isSelected)", cell);
		Grid stuck = new Grid().state(state("selected", "Alpha"))
								.script("rows.find(isSelected)", cell);

		String unselected = grid.grids.unselect(GRID);

		assertAll(() -> assertEquals("Alpha", unselected),
					() -> assertMessage("The Vue list grid s3 still shows Alpha as selected after a click on it", () -> stuck.grids.unselect(GRID)),
					() -> assertMessage("No row of the Vue list grid s3 shows as selected", () -> new Grid().grids.unselect(GRID)));
	}

	/**
	 * The grid's load error dialog is dismissed with its Ok button, giving its text; no dialog fails.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theErrorDialogIsDismissed() {
		WebElement dialog = element("");
		WebElement content = element(" Refused ");
		when(dialog.findElement(By.cssSelector(".p-dialog-content"))).thenReturn(content);
		Grid grid = new Grid().script("t.textContent.trim() === 'Warning'", inTurn(dialog, dialog, null))
								.script("return b.textContent.trim() === 'Ok';", element("Ok"));

		String text = grid.grids.dismissError();

		assertAll(() -> assertEquals("Refused", text),
					() -> verify(grid.selenide).click(any()),
					() -> assertMessage("No list grid error dialog shows", () -> new Grid().script("t.textContent.trim() === 'Warning'", (Object) null).grids.dismissError()));
	}
}
