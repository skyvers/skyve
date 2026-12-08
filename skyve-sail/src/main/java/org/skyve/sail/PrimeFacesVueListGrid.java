package org.skyve.sail;

import static com.codeborne.selenide.Selenide.$;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.openqa.selenium.By;
import org.openqa.selenium.Keys;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Actions;
import org.skyve.impl.bind.BindUtil;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Drives the parts of skyve-vue's list grid (a PrimeVue data table that a PrimeFaces view mounts in a list grid's
 * container) that the list grid steps don't: its column chooser, summary, Match All or Any, snapshots, paginator, row
 * context menu, unselecting a row and its error dialog; and reads what it shows. The {@code org.skyve.sail.call.VueListGrid*}
 * calls use it.
 * <p>
 * Each gesture is a user's: a click on the control the grid shows, and the waits are for the grid's own events (its fetch
 * of rows, a menu's or dialog's opening and closing transition, the snapshot service's answers). A grid is named by its
 * container's client id, which {@link #find(String, String, String, String)} gives.
 * <p>
 * Threading: thread-confined, as the Selenide it uses is.
 */
public class PrimeFacesVueListGrid {
	/** Suffix of the trace line for a gesture that is not needed because the grid shows the wanted state. */
	private static final String ALREADY = " already";
	/** Prefix of the trace line for a choice. */
	private static final String CHOOSE = "    choose ";
	/** Key of the Snapshot button's label in the grid state that the page reports. */
	private static final String SNAPSHOT = "snapshot";
	/**
	 * Defines {@code grids}: each mounted Vue list grid on the page as {@code {id, c}}, its container's id and its
	 * configuration ({@code skyveConfig}: owningModule, owningDocument, drivingModule, drivingDocument, query, model ...).
	 */
	private static final String GRIDS_JS = "var grids = [];" +
											"document.querySelectorAll('.skyve-vue-list-grid').forEach(function(g) {" +
											"  for (var e = g.parentElement; e; e = e.parentElement) {" +
											"    var app = e.id ? window[e.id] : null;" +
											"    if (app && app.skyveConfig) {grids.push({id: e.id, c: app.skyveConfig}); return;}" +
											"  }" +
											"});";

	/** Defines {@code grid} (the Vue list grid in the container {@code arguments[0]}, or returns null) and helpers. */
	private static final String GRID_JS = "var c = document.getElementById(arguments[0]);" +
											"var grid = c ? c.querySelector('.skyve-vue-list-grid') : null;" +
											"if (! grid) return null;" +
											"var text = function(e) {return e ? e.textContent.replace(/\\s+/g, ' ').trim() : null;};" +
											"var shown = function(e) {return (!! e) && (e.getClientRects().length > 0);};" +
											"var heads = Array.from(grid.querySelectorAll('.p-datatable-thead > tr > th')).filter(function(h) {" +
											"  return ! h.classList.contains('skyve-vue-list-grid-action');});" +
											"var title = function(h) {return text(h.querySelector('.p-column-title'));};" +
											"var body = grid.querySelector('tbody.p-datatable-tbody');" +
											"var rows = body ? Array.from(body.children).filter(function(r) {" +
											"  return (r.tagName === 'TR') && (! r.classList.contains('p-datatable-emptymessage'));}) : [];" +
											"var isSelected = function(r) {return r.classList.contains('p-highlight') || " +
											"  (r.getAttribute('aria-selected') === 'true') || (r.getAttribute('data-p-highlight') === 'true');};" +
											"var toolbar = grid.querySelector('.skyve-vue-list-grid-toolbar');" +
											"var pager = grid.querySelector('.p-paginator');";

	/** Returns what the grid shows: see {@link #state(String)}. */
	private static final String STATE_JS = GRID_JS +
											"var cfg = window[arguments[0]].skyveConfig;" +
											"var r = {};" +
											"r.columns = heads.map(title);" +
											"r.rows = rows.length;" +
											"var empty = body ? body.querySelector('tr.p-datatable-emptymessage') : null;" +
											"r.empty = empty ? text(empty) : null;" +
											"r.footer = {};" +
											"var foot = grid.querySelector('.p-datatable-tfoot > tr');" +
											"if (foot) Array.from(foot.children).forEach(function(td, i) {" +
											"  if (i < r.columns.length) {var t = text(td); if (t) r.footer[r.columns[i]] = t;}});" +
											"var operator = toolbar ? toolbar.querySelector('.p-dropdown') : null;" +
											"r.operator = operator ? text(operator.querySelector('.p-dropdown-label')) : null;" +
											"var snap = toolbar ? Array.from(toolbar.querySelectorAll('button')).find(function(b) {" +
											"  return /^Snapshot:/.test(text(b));}) : null;" +
											"r.snapshot = snap ? text(snap).replace(/^Snapshot:\\s*/, '') : null;" +
											"var newButton = grid.querySelector('button.skyve-vue-list-grid-new');" +
											"r.newButton = newButton ? (newButton.disabled ? 'disabled' : 'enabled') : 'absent';" +
											"var fab = grid.querySelector('.skyve-vue-list-grid-fab');" +
											"r.fab = fab ? (fab.classList.contains('skyve-vue-list-grid-fab-hidden') ? 'hidden' : " +
											"  (fab.querySelector('button').disabled ? 'disabled' : 'enabled')) : 'absent';" +
											"var zoom = rows.length ? rows[0].querySelector('td.skyve-vue-list-grid-action button') : null;" +
											"r.zoom = zoom ? (zoom.disabled ? 'disabled' : 'enabled') : 'absent';" +
											"r.rowClickZooms = grid.classList.contains('skyve-vue-list-grid-zoomable');" +
											"r.filterable = heads.filter(function(h) {return !! h.querySelector('.p-column-filter-menu-button');}).map(title);" +
											"r.filtered = heads.filter(function(h) {return !! h.querySelector('.p-column-filter-menu-button-active');}).map(title);" +
											"r.sortable = heads.filter(function(h) {return h.classList.contains('p-sortable-column');}).map(title);" +
											"r.sort = heads.filter(function(h) {var s = h.getAttribute('aria-sort'); return s && (s !== 'none');})" +
											"  .map(function(h) {var b = h.querySelector('.p-sortable-column-badge');" +
											"    return {t: title(h) + ' ' + h.getAttribute('aria-sort'), n: b ? Number(text(b)) : 0};})" +
											"  .sort(function(a, b) {return a.n - b.n;}).map(function(x) {return x.t;});" +
											"var selected = rows.find(isSelected);" +
											"r.selected = selected ? text(selected.querySelector('td')) : null;" +
											"r.toolbar = toolbar ? (toolbar.classList.contains('skyve-vue-list-grid-toolbar-stacked') ? 'stacked' : 'row') : null;" +
											"var layout = Array.from(grid.classList).find(function(x) {return x.indexOf('skyve-vue-list-grid-pager-') === 0;});" +
											"r.pager = layout ? layout.substring('skyve-vue-list-grid-pager-'.length) : null;" +
											"var page = pager ? pager.querySelector('.p-paginator-page.p-highlight') : null;" +
											"var report = pager ? pager.querySelector('.p-paginator-current') : null;" +
											"r.page = page ? text(page) : (report ? text(report).split('/')[0].trim() : null);" +
											"r.pages = report ? text(report).split('/')[1].trim() : null;" +
											"var rpp = pager ? pager.querySelector('.p-paginator-rpp-options .p-dropdown-label') : null;" +
											"r.rowsPerPage = rpp ? text(rpp) : null;" +
											"var summary = pager ? pager.querySelector('.p-paginator-left-content .p-dropdown') : null;" +
											"var summaryLabel = summary ? text(summary.querySelector('.p-dropdown-label')) : null;" +
											"r.summary = summary ? ((summaryLabel === 'Summary') ? '' : summaryLabel) : null;" +
											"var chooser = toolbar ? toolbar.querySelector('.p-multiselect') : null;" +
											"r.chooser = chooser ? text(chooser.querySelector('.p-multiselect-label')) : null;" +
											"var dialog = Array.from(document.querySelectorAll('.p-dialog')).find(function(d) {" +
											"  return shown(d) && (text(d.querySelector('.p-dialog-title')) === 'Warning');});" +
											"r.error = dialog ? text(dialog.querySelector('.p-dialog-content')) : null;" +
											"r.images = rows.reduce(function(n, row) {return n + Array.from(row.querySelectorAll('img')).filter(function(i) {" +
											"  return i.complete && (i.naturalWidth > 0);}).length;}, 0);" +
											"r.links = rows.reduce(function(n, row) {return n + Array.from(row.querySelectorAll('a')).filter(function(a) {" +
											"  return text(a) === 'Content';}).length;}, 0);" +
											"r.header = null;" +
											"if (cfg.stickyHeaderAnchorSelector) {" +
											"  var top = 0;" +
											"  document.querySelectorAll(cfg.stickyHeaderAnchorSelector).forEach(function(e) {top += e.getBoundingClientRect().height;});" +
											// The grid moves its header cells (not the thead) down as the page scrolls
											"  var table = grid.querySelector('table'), th = grid.querySelector('.p-datatable-thead > tr > th');" +
											"  var tableTop = table.getBoundingClientRect().top, headTop = th.getBoundingClientRect().top;" +
											"  r.header = (tableTop >= (top - 1)) ? 'inPlace' : ((Math.abs(headTop - top) <= 3) ? 'pinned' : 'scrolledAway');" +
											"}" +
											"return r;";

	/** Defines m: the context menu showing, or undefined. */
	private static final String VISIBLE_MENU_JS = "var m = Array.from(document.querySelectorAll('.p-contextmenu')).find(function(x) {" +
													"  return x.getClientRects().length > 0;});";

	/** Finds the shown load error dialog (a Warning dialog), or null. */
	private static final String ERROR_DIALOG_JS = "return Array.from(document.querySelectorAll('.p-dialog')).find(function(d) {" +
													"  var t = d.querySelector('.p-dialog-title');" +
													"  return (d.getClientRects().length > 0) && t && (t.textContent.trim() === 'Warning');}) || null;";

	/** The PrimeFaces harness whose browser, clicks and waits this class uses. */
	private final PrimeFacesSelenide selenide;

	/**
	 * Drives the Vue list grids of a PrimeFaces leg.
	 *
	 * @param selenide	the leg's Selenide
	 */
	public PrimeFacesVueListGrid(@Nonnull PrimeFacesSelenide selenide) {
		this.selenide = selenide;
	}

	/**
	 * Finds a Vue list grid on the page, named as the list grid steps name a list grid: by its query, or its model, or its
	 * document, each optionally with its module; or with no names, the page's only Vue list grid.
	 *
	 * @param module	the module of the grid's query, model or document, or null for any
	 * @param document	the document whose model the grid lists, or the document a grid without a query or model lists
	 * @param query	the grid's query, or null
	 * @param model	the grid's model, or null
	 * @return	the grid's container's client id
	 * @throws IllegalStateException	if no grid, or more than one, on the page has the names, naming the grids there are
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull String find(@Nullable String module, @Nullable String document, @Nullable String query, @Nullable String model) {
		selenide.waitForAjaxResponse();
		Map<String, Object> result = (Map<String, Object>) selenide.js(GRIDS_JS +
				"var m = arguments[0], d = arguments[1], q = arguments[2], mo = arguments[3];" +
				"var matches = grids.filter(function(g) {var c = g.c;" +
				"  if (m && (c.owningModule !== m) && (c.drivingModule !== m)) return false;" +
				"  if (q) return c.query === q;" +
				"  if (mo) return (c.model === mo) && ((! d) || (c.owningDocument === d));" +
				"  if (d) return (! c.model) && ((c.drivingDocument === d) || (c.owningDocument === d));" +
				"  return true;});" +
				"return {matches: matches.map(function(g) {return g.id;}), all: grids.map(function(g) {var c = g.c;" +
				"  return c.owningModule + '.' + (c.query || (c.owningDocument + (c.model ? '.' + c.model : '')));})};",
				module, document, query, model);
		List<String> matches = (List<String>) Objects.requireNonNull(result).get("matches");
		if (matches.size() == 1) {
			return matches.get(0);
		}
		String named = describe(module, document, query, model);
		throw new IllegalStateException(String.format("%s Vue list grid %s on the page: it shows %s",
														matches.isEmpty() ? "No" : "More than one", named, result.get("all")));
	}

	/**
	 * Describes the grid properties asked for, for the failure message.
	 *
	 * @param module	the owning or driving module, or null
	 * @param document	the owning or driving document, or null
	 * @param query	the query, or null
	 * @param model	the model, or null
	 * @return the properties given as {@code name=value} pairs, or {@code (any)} if all are null
	 */
	private static @Nonnull String describe(@Nullable String module, @Nullable String document, @Nullable String query, @Nullable String model) {
		StringBuilder result = new StringBuilder(32);
		if (module != null) {
			result.append("module=").append(module).append(' ');
		}
		if (document != null) {
			result.append("document=").append(document).append(' ');
		}
		if (query != null) {
			result.append("query=").append(query).append(' ');
		}
		if (model != null) {
			result.append("model=").append(model).append(' ');
		}
		return result.isEmpty() ? "(any)" : result.toString().trim();
	}

	/**
	 * Reads what a Vue list grid shows, after waiting for the page and the grid's fetches to settle and a frame to be drawn.
	 *
	 * @param gridId	the grid's container's client id
	 * @return	the state: {@code columns} (the shown columns' titles in order), {@code rows}, {@code empty} (the text a grid
	 * 			with no rows shows), {@code footer} (each summary cell's text by its column's title), {@code operator}
	 * 			({@code Match All} or {@code Match Any}), {@code snapshot} (its button's label after "Snapshot: "),
	 * 			{@code newButton}, {@code zoom} (the first row's View Detail; each {@code enabled}, {@code disabled} or
	 * 			{@code absent}), {@code fab} (the list view's floating New: {@code enabled}, {@code disabled}, {@code hidden}
	 * 			or {@code absent}), {@code rowClickZooms}, {@code filterable}, {@code filtered} and {@code sortable} (column
	 * 			titles), {@code sort} (each sorted column as {@code Title ascending} in sort order), {@code selected} (the
	 * 			selected row's first cell), {@code toolbar} ({@code row} or {@code stacked}), {@code pager} ({@code centred},
	 * 			{@code uncentred}, {@code stacked} or {@code compact}), {@code page}, {@code pages} (the compact paginator's
	 * 			total), {@code rowsPerPage}, {@code summary} (the chosen summary, empty for none), {@code chooser} (the column
	 * 			chooser's label), {@code error} (the load error dialog's text), {@code images} (thumbnails loaded),
	 * 			{@code links} (Content links), {@code header} (a list view's sticky header: {@code inPlace},
	 * 			{@code pinned} under the top bar, or {@code scrolledAway}); any other control the grid doesn't show is null
	 * @throws IllegalStateException	if the grid is not on the page
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull Map<String, Object> state(@Nonnull String gridId) {
		selenide.waitForAjaxResponse();
		selenide.waitForRenderedFrame();
		Map<String, Object> result = (Map<String, Object>) selenide.js(STATE_JS, gridId);
		if (result == null) {
			throw new IllegalStateException("The Vue list grid " + gridId + " is not on the page");
		}
		return result;
	}

	/**
	 * Shows exactly the columns with the titles, with the grid's column chooser: ticks and unticks its options. With
	 * none, every option is unticked, and the grid shows its default columns (those its query doesn't hide).
	 *
	 * @param gridId	the grid's container's client id
	 * @param titles	the titles of the columns to show
	 * @return	the titles of the columns shown afterwards, in order
	 * @throws IllegalStateException	if the grid has no column chooser, or no column with a title
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull List<String> showColumns(@Nonnull String gridId, @Nonnull List<String> titles) {
		selenide.waitForAjaxResponse();
		WebElement chooser = (WebElement) selenide.js(GRID_JS + "return toolbar ? toolbar.querySelector('.p-multiselect') : null;", gridId);
		if (chooser == null) {
			throw new IllegalStateException("The Vue list grid " + gridId + " has no column chooser");
		}
		selenide.trace("    open the column chooser");
		selenide.click($(chooser));
		// Wait for the chooser's options to show and its opening transition to end
		WebElement panel = selenide.waitFor("the column chooser of " + gridId + " to open", d -> (WebElement) selenide.js(
				"var p = Array.from(document.querySelectorAll('.p-multiselect-panel')).find(function(x) {return x.getClientRects().length > 0;});" +
				"return (p && (! /-enter-/.test(p.className))) ? p : null;"));
		List<String> offered = (List<String>) selenide.js("return Array.from(arguments[0].querySelectorAll('li.p-multiselect-item')).map(function(i) {" +
															"  return i.getAttribute('aria-label') || i.textContent.trim();});", panel);
		for (String title : titles) {
			if (! Objects.requireNonNull(offered).contains(title)) {
				closeChooser(chooser);
				throw new IllegalStateException(String.format("The column chooser of %s has no column %s: it offers %s", gridId, title, offered));
			}
		}
		for (String option : Objects.requireNonNull(offered)) {
			boolean wanted = titles.contains(option);
			WebElement item = (WebElement) selenide.js("var wanted = arguments[1]; return Array.from(arguments[0].querySelectorAll('li.p-multiselect-item')).find(function(i) {" +
														"  return (i.getAttribute('aria-label') || i.textContent.trim()) === wanted;});", panel, option);
			boolean ticked = "true".equals(Objects.requireNonNull(item).getDomAttribute("aria-selected"));
			if (ticked != wanted) {
				selenide.trace("    " + (wanted ? "tick " : "untick ") + option);
				selenide.click($(item));
			}
		}
		closeChooser(chooser);
		return (List<String>) state(gridId).get("columns");
	}

	/**
	 * Closes the column chooser by clicking it, and waits for its options to close.
	 *
	 * @param chooser	the column chooser
	 */
	private void closeChooser(@Nonnull WebElement chooser) {
		selenide.trace("    close the column chooser");
		selenide.click($(chooser));
		// Wait for the chooser's options to close (after their closing transition)
		selenide.waitFor("the column chooser to close", d -> (selenide.js(
				"return Array.from(document.querySelectorAll('.p-multiselect-panel')).find(function(x) {return x.getClientRects().length > 0;}) || null;") == null) ?
						Boolean.TRUE : null);
	}

	/**
	 * Chooses a summary in the drop down at the start of the grid's paginator, which fetches the rows again with the
	 * summary as the grid's footer, and waits for the fetch.
	 *
	 * @param gridId	the grid's container's client id
	 * @param summary	{@code Count}, {@code Avg}, {@code Sum}, {@code Min} or {@code Max}; or empty for none
	 * @throws IllegalStateException	if the grid has no summary drop down, or it has no such option
	 */
	public void summary(@Nonnull String gridId, @Nonnull String summary) {
		selenide.waitForAjaxResponse();
		WebElement dropdown = (WebElement) selenide.js(GRID_JS + "return pager ? pager.querySelector('.p-paginator-left-content .p-dropdown') : null;", gridId);
		if (dropdown == null) {
			throw new IllegalStateException("The Vue list grid " + gridId + " has no summary");
		}
		if (summary.equals(state(gridId).get("summary"))) {
			selenide.trace("    the summary is " + (summary.isEmpty() ? "none" : summary) + ALREADY);
			return;
		}
		selenide.trace("    choose the summary " + (summary.isEmpty() ? "(none)" : summary));
		long fetches = selenide.markVueListGridFetch();
		chooseOption(dropdown, summary);
		selenide.waitForVueListGridFetch(fetches);
	}

	/**
	 * Chooses Match All or Match Any in the grid's toolbar. A grid with filters fetches its rows again, and this waits for it.
	 *
	 * @param gridId	the grid's container's client id
	 * @param any	true for Match Any, false for Match All
	 * @throws IllegalStateException	if the grid shows no such choice
	 */
	@SuppressWarnings("unchecked")
	public void operator(@Nonnull String gridId, boolean any) {
		selenide.waitForAjaxResponse();
		WebElement dropdown = (WebElement) selenide.js(GRID_JS + "return toolbar ? toolbar.querySelector('.p-dropdown') : null;", gridId);
		if (dropdown == null) {
			throw new IllegalStateException("The Vue list grid " + gridId + " has no Match All or Match Any choice");
		}
		String label = any ? "Match Any" : "Match All";
		Map<String, Object> state = state(gridId);
		if (label.equals(state.get("operator"))) {
			selenide.trace("    it shows " + label + ALREADY);
			return;
		}
		selenide.trace(CHOOSE + label);
		// The operator is in the grid's request only when a column is filtered
		boolean fetch = ! ((List<String>) Objects.requireNonNull(state.get("filtered"))).isEmpty();
		long fetches = selenide.markVueListGridFetch();
		selenide.chooseVueDropdownOption(dropdown, label);
		if (fetch) {
			selenide.waitForVueListGridFetch(fetches);
		}
	}

	/**
	 * How {@link PrimeFacesVueListGrid#page(String, Page, int)} moves through the pages.
	 */
	public enum Page {
		/** The first page. */
		FIRST,
		/** The page before. */
		PREVIOUS,
		/** The page after. */
		NEXT,
		/** The last page. */
		LAST,
		/** A page by its number, with its page link. */
		NUMBER
	}

	/**
	 * Changes the page the grid shows, with its paginator's buttons or a page link, and waits for the fetch.
	 *
	 * @param gridId	the grid's container's client id
	 * @param page	the button to press
	 * @param number	the page's number (from 1), for {@link Page#NUMBER}
	 * @throws IllegalStateException	if the paginator has no such button or link, or it is disabled (the grid is on that
	 * 									page already), or the grid does not show the page afterwards
	 */
	public void page(@Nonnull String gridId, @Nonnull Page page, int number) {
		selenide.waitForAjaxResponse();
		String selector = switch (page) {
			case FIRST -> "button.p-paginator-first";
			case PREVIOUS -> "button.p-paginator-prev";
			case NEXT -> "button.p-paginator-next";
			case LAST -> "button.p-paginator-last";
			case NUMBER -> "button.p-paginator-page";
		};
		WebElement button = (WebElement) selenide.js(GRID_JS + "if (! pager) return null;" +
														"var buttons = Array.from(pager.querySelectorAll(arguments[1])), wanted = arguments[2];" +
														"return (wanted === null) ? (buttons[0] || null) : " +
														"  (buttons.find(function(b) {return text(b) === wanted;}) || null);",
														gridId, selector, (page == Page.NUMBER) ? String.valueOf(number) : null);
		String what = (page == Page.NUMBER) ? "page " + number : page.name().toLowerCase() + " page";
		if (button == null) {
			throw new IllegalStateException(String.format("The paginator of %s has no button for the %s", gridId, what));
		}
		if ((! button.isEnabled()) || Objects.toString(button.getDomAttribute("class"), "").contains("p-disabled")) {
			throw new IllegalStateException(String.format("The paginator of %s cannot go to the %s: its button is disabled", gridId, what));
		}
		Object before = state(gridId).get("page");
		if ((page == Page.NUMBER) && String.valueOf(number).equals(before)) {
			selenide.trace("    it shows page " + number + ALREADY);
			return;
		}
		selenide.trace("    go to the " + what);
		long fetches = selenide.markVueListGridFetch();
		selenide.click($(button));
		selenide.waitForVueListGridFetch(fetches);
		Object after = state(gridId).get("page");
		if (((page == Page.NUMBER) && (! String.valueOf(number).equals(after))) || Objects.equals(before, after)) {
			throw new IllegalStateException(String.format("The paginator of %s shows page %s after going to the %s from page %s", gridId, after, what, before));
		}
	}

	/**
	 * Chooses how many rows a page of the grid shows, in its paginator, and waits for the fetch.
	 *
	 * @param gridId	the grid's container's client id
	 * @param rows	5, 10, 25, 50, 75 or 100
	 * @throws IllegalStateException	if the paginator offers no such choice
	 */
	public void rowsPerPage(@Nonnull String gridId, int rows) {
		selenide.waitForAjaxResponse();
		WebElement dropdown = (WebElement) selenide.js(GRID_JS + "return pager ? pager.querySelector('.p-paginator-rpp-options') : null;", gridId);
		if (dropdown == null) {
			throw new IllegalStateException("The paginator of " + gridId + " has no rows per page choice");
		}
		String label = String.valueOf(rows);
		if (label.equals(state(gridId).get("rowsPerPage"))) {
			selenide.trace("    it shows " + rows + " rows per page already");
			return;
		}
		selenide.trace(CHOOSE + rows + " rows per page");
		long fetches = selenide.markVueListGridFetch();
		selenide.chooseVueDropdownOption(dropdown, label);
		selenide.waitForVueListGridFetch(fetches);
	}

	/**
	 * What {@link PrimeFacesVueListGrid#snapshot(String, Snapshot, String)} does with the grid's Snapshot menu.
	 */
	public enum Snapshot {
		/** New Snapshot: saves the grid's state under a name, and chooses it. */
		NEW,
		/** A snapshot's Select Snapshot: applies its state to the grid. */
		SELECT,
		/** The chosen snapshot's Update Snapshot: saves the grid's state in it. */
		UPDATE,
		/** A snapshot's Delete Snapshot: deletes it; the grid shows no snapshot if it was the chosen one. */
		DELETE,
		/** No Snapshot: the grid's default state (columns, no filters, sort or summary). */
		NONE
	}

	/**
	 * Uses the grid's Snapshot menu as a user does, and waits for the snapshot service's answers and the fetch that the
	 * grid's new state makes.
	 *
	 * @param gridId	the grid's container's client id
	 * @param action	what to do
	 * @param name	the snapshot's name (not for {@link Snapshot#NONE})
	 * @return	the snapshot the grid shows afterwards (its button's label after "Snapshot: ")
	 * @throws IllegalStateException	if the grid has no Snapshot menu, or the menu lacks the snapshot or the item
	 */
	public @Nonnull String snapshot(@Nonnull String gridId, @Nonnull Snapshot action, @Nullable String name) {
		selenide.waitForAjaxResponse();
		WebElement button = (WebElement) selenide.js(GRID_JS + "return toolbar ? (Array.from(toolbar.querySelectorAll('button')).find(function(b) {" +
														"  return /^Snapshot:/.test(text(b));}) || null) : null;", gridId);
		if (button == null) {
			throw new IllegalStateException("The Vue list grid " + gridId + " has no Snapshot menu");
		}
		// Deleting the chosen snapshot shows None once the snapshots are listed again
		boolean deletingChosen = (action == Snapshot.DELETE) &&
									truncated(Objects.requireNonNull(name, "name")).equals(String.valueOf(state(gridId).get(SNAPSHOT)));
		long snaps = markSnapshotRequests();
		selenide.trace("    open the Snapshot menu");
		selenide.click($(button));
		// The menu lists the snapshots as the service answers
		waitForSnapshotRequests(snaps + 1);
		switch (action) {
			case NONE -> clickMenuItem("No Snapshot");
			case NEW -> {
				clickMenuItem("New Snapshot");
				nameNewSnapshot(Objects.requireNonNull(name, "name"));
				// The service saves it, then lists the snapshots again
				waitForSnapshotRequests(snaps + 3);
			}
			case SELECT -> {
				clickMenuItem(Objects.requireNonNull(name, "name"));
				clickMenuItem("Select Snapshot");
			}
			case UPDATE -> {
				clickMenuItem(Objects.requireNonNull(name, "name"));
				clickMenuItem("Update Snapshot");
				// The service updates it, then lists the snapshots again
				waitForSnapshotRequests(snaps + 3);
			}
			case DELETE -> {
				clickMenuItem(Objects.requireNonNull(name, "name"));
				clickMenuItem("Delete Snapshot");
				// The service deletes it, then lists the snapshots again
				waitForSnapshotRequests(snaps + 3);
			}
			default -> throw new IllegalArgumentException("Unknown snapshot action " + action);
		}
		// Wait for the menu to close (after its closing transition)
		selenide.waitFor("the Snapshot menu to close", d -> (selenide.js("return document.querySelector('.p-tieredmenu-overlay');") == null) ? Boolean.TRUE : null);
		String expected = switch (action) {
			case NEW, SELECT -> Objects.requireNonNull(name);
			case NONE -> "None";
			case DELETE -> deletingChosen ? "None" : null;
			default -> null;
		};
		if (expected != null) {
			// Wait for the button to show the snapshot (the grid applies its state as it does)
			selenide.waitFor("the Snapshot button to show " + expected, d -> String.valueOf(state(gridId).get(SNAPSHOT)).equals(truncated(expected)) ? Boolean.TRUE : null);
		}
		// Applying a snapshot's state can fetch the rows: wait for the grid to settle
		selenide.waitForRenderedFrame();
		selenide.waitForAjaxResponse();
		return String.valueOf(state(gridId).get(SNAPSHOT));
	}

	/**
	 * Returns a snapshot's label as the Snapshot menu and button show it: its name, cut at 45 characters with an ellipsis.
	 *
	 * @param name	the snapshot's name
	 * @return the label
	 */
	static @Nonnull String truncated(@Nonnull String name) {
		return (name.length() < 45) ? name : name.substring(0, 45) + '…';
	}

	/**
	 * Types a name into the new snapshot dialog once it has opened, and presses its Save button.
	 *
	 * @param name	the snapshot's name
	 */
	private void nameNewSnapshot(@Nonnull String name) {
		// Wait for the name dialog to open and its opening transition to end
		WebElement input = selenide.waitFor("the new snapshot's name dialog to open", d -> (WebElement) selenide.js(
				"var i = document.getElementById('snapName'); var d = i ? i.closest('.p-dialog') : null;" +
				"return (d && (d.getClientRects().length > 0) && (! /-enter-/.test(d.className))) ? i : null;"));
		selenide.trace("    name it " + name + " and Save");
		selenide.click($(input));
		input.sendKeys(name);
		WebElement save = (WebElement) selenide.js("return Array.from(arguments[0].closest('.p-dialog').querySelectorAll('button')).find(function(b) {" +
													"  return b.textContent.trim() === 'Save';}) || null;", input);
		selenide.click($(Objects.requireNonNull(save, "Save")));
	}

	/**
	 * Clicks an item of the open Snapshot menu, once its opening transition has ended.
	 *
	 * @param label	the item's label (cut as {@link #truncated(String)} cuts it)
	 * @throws IllegalStateException	if the item is disabled
	 */
	private void clickMenuItem(@Nonnull String label) {
		String shownLabel = truncated(label);
		selenide.trace(CHOOSE + shownLabel);
		// Wait for the item to be shown, and its menu's opening transition to end
		Object found = selenide.waitFor(d -> selenide.js(
				"var label = arguments[0], menu = document.querySelector('.p-tieredmenu-overlay');" +
				"if ((! menu) || /-enter-/.test(menu.className)) return null;" +
				"var items = Array.from(menu.querySelectorAll('li[role=menuitem]')).filter(function(i) {return i.getClientRects().length > 0;});" +
				"var item = items.find(function(i) {return i.getAttribute('aria-label') === label;});" +
				"if (item && (item.getAttribute('aria-disabled') !== 'true')) return item.querySelector('.p-menuitem-content');" +
				"return item ? 'disabled' : null;", shownLabel));
		if (! (found instanceof WebElement item)) {
			throw new IllegalStateException("The Snapshot menu's item " + shownLabel + " is disabled");
		}
		selenide.click($(item));
	}

	/**
	 * Counts the snapshot service's answers the page has had, counting from the first call on the page.
	 *
	 * @return the number of answers
	 */
	private long markSnapshotRequests() {
		// A resource timing entry is made for each request when its response has been received
		Number result = (Number) selenide.js("if (! window.sailSnapObserver) {" +
												"  window.sailSnaps = 0;" +
												"  window.sailSnapObserver = new PerformanceObserver(function(list) {list.getEntries().forEach(function(e) {" +
												"    if (/\\/smartsnap(\\?|$)/.test(e.name)) window.sailSnaps++;});});" +
												"  window.sailSnapObserver.observe({type: 'resource'});" +
												"}" +
												"return window.sailSnaps;");
		return (result == null) ? 0 : result.longValue();
	}

	/**
	 * Waits for the snapshot service to have answered a number of requests.
	 *
	 * @param count	the number of answers, as {@link #markSnapshotRequests()} counts them
	 */
	private void waitForSnapshotRequests(long count) {
		// Wait for the snapshot service to have answered the requests
		selenide.waitFor("the snapshot service to answer", d -> Boolean.TRUE.equals(selenide.js("return window.sailSnaps >= arguments[0];", Long.valueOf(count))) ? Boolean.TRUE : null);
	}

	/**
	 * Right clicks a row of the grid and reads its context menu, then chooses an item or closes the menu.
	 * View Detail opens the row in the same window and waits for its page, so a navigation or context step must follow;
	 * Popout Detail opens it in a new tab, which {@code org.skyve.sail.call.CheckOpenedTab} can check.
	 *
	 * @param gridId	the grid's container's client id
	 * @param row	the zero-based row
	 * @param item	the item to choose, such as {@code View Detail}, or null to close the menu
	 * @return	the menu's items, each with {@code (disabled)} after it when it is disabled, comma separated; or
	 * 			{@code none} when no menu shows (the grid has no context menu)
	 * @throws IllegalStateException	if the grid has no such row, or the item is not in the menu or is disabled
	 */
	@SuppressWarnings({
		"unchecked", // the script returns a JavaScript array, which Selenium gives as a List
		"java:S3776" // one right-click gesture: find the row, open the menu, then close it or choose an item
	})
	public @Nonnull String contextMenu(@Nonnull String gridId, int row, @Nullable String item) {
		selenide.waitForAjaxResponse();
		WebElement cell = (WebElement) selenide.js(GRID_JS + "var r = rows[arguments[1]]; return r ? r.querySelector('td') : null;", gridId, Integer.valueOf(row));
		if (cell == null) {
			throw new IllegalStateException(String.format("The Vue list grid %s has no row %d", gridId, Integer.valueOf(row)));
		}
		selenide.scrollToCentre(cell);
		selenide.trace("    right click row " + row);
		boolean hasMenu = ! Boolean.FALSE.equals(selenide.js("return window[arguments[0]].skyveConfig.showContextMenu;", gridId));
		new Actions(selenide.driver).contextClick(cell).perform();
		if (hasMenu) {
			// The menu closes on an outside click or Escape only once its enter transition has ended (PrimeVue binds
			// those listeners then), so wait for it to end
			selenide.waitFor("the context menu to show", d -> (selenide.js(VISIBLE_MENU_JS + "return (m && ! /-enter-/.test(m.className)) || null;") != null) ? Boolean.TRUE : null);
		}
		else {
			// The grid has no context menu: give a menu the frame it would draw in, then check none shows
			selenide.waitForRenderedFrame();
		}
		List<List<Object>> items = (List<List<Object>>) selenide.js(VISIBLE_MENU_JS +
																	"return m ? Array.from(m.querySelectorAll('li[role=menuitem]')).map(function(i) {" +
																	"  return [i.getAttribute('aria-label'), i.getAttribute('aria-disabled') === 'true'];}) : null;");
		if (items == null) {
			if (item != null) {
				throw new IllegalStateException(String.format("Row %d of %s shows no context menu, so %s cannot be chosen", Integer.valueOf(row), gridId, item));
			}
			return "none";
		}
		List<String> labels = new ArrayList<>(items.size());
		for (List<Object> i : items) {
			labels.add(i.get(0) + (Boolean.TRUE.equals(i.get(1)) ? " (disabled)" : ""));
		}
		String result = String.join(", ", labels);
		if (item == null) {
			selenide.trace("    the menu offers " + result + "; close it");
			// Escape closes it, as it does for a user
			new Actions(selenide.driver).sendKeys(Keys.ESCAPE).perform();
			// Wait for the menu to close (after its closing transition)
			selenide.waitFor("the context menu to close", d -> (selenide.js(VISIBLE_MENU_JS + "return m || null;") == null) ? Boolean.TRUE : null);
			return result;
		}
		WebElement choice = (WebElement) selenide.js(VISIBLE_MENU_JS +
														"var wanted = arguments[0]; var i = Array.from(m.querySelectorAll('li[role=menuitem]')).find(function(x) {" +
														"  return (x.getAttribute('aria-label') === wanted) && (x.getAttribute('aria-disabled') !== 'true');});" +
														"return i ? i.querySelector('.p-menuitem-content') : null;", item);
		if (choice == null) {
			throw new IllegalStateException(String.format("The context menu of row %d of %s has no enabled %s: it offers %s", Integer.valueOf(row), gridId, item, result));
		}
		selenide.trace(CHOOSE + item);
		if ("Popout Detail".equals(item)) {
			selenide.click($(choice));
		}
		else {
			selenide.js("window.sailPage = true;");
			selenide.click($(choice));
			// Wait for the row's edit page to replace this one and load
			selenide.waitForNewPage();
		}
		return result;
	}

	/**
	 * Adds a rule to a column's filter, in the column's filter menu, as a user does; see
	 * {@link PrimeFacesSelenide#vueListGridAddFilterRule(String, String, String, String, String)}.
	 *
	 * @param gridId	the grid's container's client id
	 * @param column	the column's binding
	 * @param operator	Match All or Match Any, chosen for the column's rules first, or null to leave it
	 * @param matchMode	the new rule's match mode label
	 * @param value	the new rule's value
	 */
	public void addFilterRule(@Nonnull String gridId, @Nonnull String column, @Nullable String operator, @Nonnull String matchMode, @Nonnull String value) {
		selenide.trace(String.format("    add a rule to the filter of column %s: %s %s", column, matchMode, value));
		// The column's field is its binding, sanitised if it is compound (as <listGridFilter/> finds it)
		String field = column;
		String sanitised = BindUtil.sanitiseBinding(column);
		if ((selenide.vueListGridColumn(gridId, column) == null) && (sanitised != null)) {
			field = sanitised;
		}
		selenide.vueListGridAddFilterRule(gridId, field, operator, matchMode, value);
	}

	/**
	 * Opens a row of a grid that opens a row on a click, as a user does: clicks its first cell, and waits for the row's
	 * edit page. ({@code <listGridZoom/>} presses the row's View Detail button.)
	 *
	 * @param gridId	the grid's container's client id
	 * @param row	the zero-based row
	 * @return	the first cell's text
	 * @throws IllegalStateException	if the grid has no such row, or doesn't open a row on a click
	 */
	public @Nonnull String openRow(@Nonnull String gridId, int row) {
		selenide.waitForAjaxResponse();
		if (! Boolean.TRUE.equals(state(gridId).get("rowClickZooms"))) {
			throw new IllegalStateException(String.format("The Vue list grid %s doesn't open a row on a click (it has a selected action, or zooming is disabled)", gridId));
		}
		WebElement cell = (WebElement) selenide.js(GRID_JS + "var r = rows[arguments[1]]; return r ? r.querySelector('td:not(.skyve-vue-list-grid-action)') : null;",
													gridId, Integer.valueOf(row));
		if (cell == null) {
			throw new IllegalStateException(String.format("The Vue list grid %s has no row %d", gridId, Integer.valueOf(row)));
		}
		String result = cell.getText().trim();
		selenide.trace("    click row " + row + ": " + result);
		selenide.js("window.sailPage = true;");
		selenide.click($(cell));
		// Wait for the row's edit page to replace this one and load
		selenide.waitForNewPage();
		return result;
	}

	/**
	 * Finds the first row on the grid's page with a cell containing the text (case-sensitively).
	 *
	 * @param gridId	the grid's container's client id
	 * @param text	the text
	 * @return	the zero-based row, or -1 if no row has the text
	 * @throws IllegalStateException	if the grid is not on the page
	 */
	public int rowContaining(@Nonnull String gridId, @Nonnull String text) {
		selenide.waitForAjaxResponse();
		int result = selenide.rowContaining(gridId, text);
		if (result < -1) {
			throw new IllegalStateException("The Vue list grid " + gridId + " is not on the page");
		}
		return result;
	}

	/**
	 * Unselects the grid's selected row as a user does, with a click on it, which runs the grid's selected action with
	 * no row; and waits for the action.
	 *
	 * @param gridId	the grid's container's client id
	 * @return	the first cell of the row that was selected
	 * @throws IllegalStateException	if no row shows as selected, or it still does after the click
	 */
	public @Nonnull String unselect(@Nonnull String gridId) {
		selenide.waitForAjaxResponse();
		WebElement cell = (WebElement) selenide.js(GRID_JS + "var r = rows.find(isSelected); return r ? r.querySelector('td') : null;", gridId);
		if (cell == null) {
			throw new IllegalStateException("No row of the Vue list grid " + gridId + " shows as selected");
		}
		String result = cell.getText().trim();
		selenide.trace("    click the selected row " + result + " to unselect it");
		selenide.click($(cell));
		// The click runs the selected action (a PrimeFaces remote command): wait for its response
		selenide.waitForAjaxResponse();
		Object selected = state(gridId).get("selected");
		if (selected != null) {
			throw new IllegalStateException(String.format("The Vue list grid %s still shows %s as selected after a click on it", gridId, selected));
		}
		return result;
	}

	/**
	 * Presses Ok in the grid's load error dialog (the Warning dialog a grid shows when the server refuses its fetch).
	 *
	 * @return	the dialog's text
	 * @throws IllegalStateException	if no such dialog shows
	 */
	public @Nonnull String dismissError() {
		selenide.waitForAjaxResponse();
		WebElement dialog = (WebElement) selenide.js(ERROR_DIALOG_JS);
		if (dialog == null) {
			throw new IllegalStateException("No list grid error dialog shows");
		}
		String result = dialog.findElement(By.cssSelector(".p-dialog-content")).getText().trim();
		WebElement ok = (WebElement) selenide.js("return Array.from(arguments[0].querySelectorAll('button')).find(function(b) {" +
													"  return b.textContent.trim() === 'Ok';}) || null;", dialog);
		selenide.trace("    press Ok in the error dialog: " + result);
		selenide.click($(Objects.requireNonNull(ok, "Ok")));
		// Wait for the dialog to close (after its closing transition)
		selenide.waitFor("the error dialog to close", d -> (selenide.js(ERROR_DIALOG_JS) == null) ? Boolean.TRUE : null);
		return result;
	}

	/**
	 * Chooses an option of a PrimeVue drop down by its label, including an empty one (which the drop down shows as its
	 * placeholder).
	 *
	 * @param dropdown	the drop down
	 * @param label	the option's label
	 * @throws IllegalStateException	if the drop down has no option with the label
	 */
	private void chooseOption(@Nonnull WebElement dropdown, @Nonnull String label) {
		WebElement trigger = dropdown.findElement(By.cssSelector(".p-dropdown-label"));
		String listId = Objects.requireNonNull(trigger.getDomAttribute("aria-controls"), "drop down list id");
		selenide.click($(trigger));
		// Wait for the drop down's options to show and its opening transition to end: the option, or the labels if none matches
		Object option = selenide.waitFor(d -> selenide.js("var l = document.getElementById(arguments[0]); var p = l ? l.closest('.p-dropdown-panel') : null;" +
															"if ((! p) || (p.getClientRects().length === 0) || /-enter-/.test(p.className)) return null;" +
															"var items = Array.from(l.querySelectorAll('li.p-dropdown-item')); var wanted = arguments[1];" +
															"return items.find(function(i) {return (i.getAttribute('aria-label') || i.textContent.trim()) === wanted;}) || " +
															"  items.map(function(i) {return i.textContent.trim();}).join(', ');", listId, label));
		if (! (option instanceof WebElement element)) {
			throw new IllegalStateException(String.format("The drop down has no option '%s': its options are %s", label, option));
		}
		selenide.click($(element));
		// Wait for the drop down's options to close (after their closing transition)
		selenide.waitFor(d -> (selenide.js("return document.getElementById(arguments[0]);", listId) == null) ? Boolean.TRUE : null);
	}
}
