package sail.kitchenSink.pf;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.By;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebElement;

import com.codeborne.selenide.Selenide;
import com.codeborne.selenide.WebDriverRunner;

import jakarta.annotation.Nonnull;
import util.AbstractPrimeFacesInterpretedSail;
import org.skyve.sail.BrowserConfiguration;
import org.skyve.sail.BrowserConfiguration.Browsers;
import org.skyve.sail.Devices;

/**
 * The Vue list grid's filter on a variant domain column (List Attributes' variantDomain), which the server matches
 * against the values' descriptions as contains or not contains: its menu offers only Contains and Not Contains, and a
 * filter saved before it did, in the grid's own state or in a snapshot, shows the one that the server applies to its
 * mode. Another text column keeps every mode it offers, and the mode it was saved with.
 * <p>
 * The pf-kitchensink-sail.xml script filters with it and checks the rows; this test checks the filter's menu and the
 * saved filters, which SAIL has no steps for.
 * <p>
 * Runs against the server named by {@code -Dsail.baseUrl} (required), headless unless {@code -Dsail.headless=false}.
 */
@Tag("sail")
class PrimeFacesVariantFilterSailIT extends AbstractPrimeFacesInterpretedSail {
	/** The list grid's data source, which names its saved state and its snapshots. */
	private static final String DATA_SOURCE = "kitchensink_ListAttributes";
	private static final String VARIANT = "variantDomain";
	/** A text column with no domain, which the list shows. */
	private static final String OTHER = "colour";
	private static final String CONTAINS = "Contains";
	private static final String NOT_CONTAINS = "Not Contains";

	/** The saved match modes, and the one that each shows as: every mode a text or numeric column has offered. */
	private static final Map<String, String> SAVED_MODES = Map.of("iContains", CONTAINS,
																	"iStartsWith", CONTAINS,
																	"iEndsWith", CONTAINS,
																	"iEquals", CONTAINS,
																	"equals", CONTAINS,
																	"lessThan", CONTAINS,
																	"iNotContains", NOT_CONTAINS,
																	"iNotEqual", NOT_CONTAINS,
																	"notEqual", NOT_CONTAINS);

	public PrimeFacesVariantFilterSailIT() {
		super(new BrowserConfiguration()
				.browser(Browsers.chrome)
				.userAgentString(Devices.ipad.userAgentString));
	}

	@Test
	void theMenuOffersOnlyContainsAndNotContains() {
		openList();

		assertEquals(List.of(CONTAINS, NOT_CONTAINS), offeredModes(VARIANT));
		assertEquals(List.of("Starts With", CONTAINS, NOT_CONTAINS, "Ends With", "Equals", "Not Equals"), offeredModes(OTHER));

		sailString(automation("<logout />"));
	}

	@Test
	void aFilterInTheGridsSavedStateShowsTheModeTheServerApplies() {
		openList();
		for (Map.Entry<String, String> saved : SAVED_MODES.entrySet()) {
			js("var s = JSON.parse(sessionStorage.getItem(arguments[0]));" +
				"s.filters[arguments[1]].constraints = [{value: 'two', matchMode: arguments[2]}];" +
				"s.filters.colour.constraints = [{value: 'SAIL', matchMode: 'iEndsWith'}];" +
				"sessionStorage.setItem(arguments[0], JSON.stringify(s));", DATA_SOURCE, VARIANT, saved.getKey());
			Selenide.refresh();
			awaitFilter();

			assertEquals(saved.getValue(), shownMode(VARIANT), "saved as " + saved.getKey());
			assertEquals("Ends With", shownMode(OTHER), "another text column keeps its mode");
		}
		sailString(automation("<logout />"));
	}

	@Test
	void aFilterInASnapshotShowsTheModeTheServerApplies() {
		openList();
		for (String matchMode : List.of("iStartsWith", "iNotEqual")) {
			String name = "SAIL variant " + matchMode + ' ' + System.currentTimeMillis();
			String id = createSnapshot(name, matchMode);
			try {
				selectSnapshot(name);
				awaitFilter();

				assertEquals(SAVED_MODES.get(matchMode), shownMode(VARIANT), "in a snapshot as " + matchMode);
				assertEquals("Ends With", shownMode(OTHER), "another text column keeps its mode");
			}
			finally {
				snapshots("{a: 'D', i: '" + id + "'}");
			}
		}
		sailString(automation("<logout />"));
	}

	private void openList() {
		sailString(automation("<login user=\"admin\" password=\"admin\" />" +
								"<testSuccess />" +
								"<navigateList module=\"kitchensink\" document=\"ListAttributes\" />"));
	}

	/** Waits for the grid to show that the variant domain column is filtered (its saved filter has been restored). */
	private void awaitFilter() {
		selenium.waitFor("the column to show its saved filter",
							d -> Boolean.TRUE.equals(js("var b = " + BUTTON_JS + " return (!! b) && b.classList.contains('p-column-filter-menu-button-active');", VARIANT)) ? Boolean.TRUE : null);
	}

	/** The filter menu button of the column with the field arguments[0], or null. */
	private static final String BUTTON_JS = "(function(field) {" +
												"var grid = document.querySelector('.skyve-vue-list-grid');" +
												"if (! grid) return null;" +
												"var c = grid, app = null;" +
												"while (c && (! app)) {app = (c.id && window[c.id] && window[c.id].skyveConfig) ? window[c.id] : null; c = c.parentElement;}" +
												"var col = app ? app.skyveConfig.columns.find(function(x) {return x.field === field;}) : null;" +
												"var th = col ? Array.from(grid.querySelectorAll('.p-datatable-thead th')).find(function(h) {" +
												"  var t = h.querySelector('.p-column-title'); return t && (t.textContent.trim() === col.header.trim());}) : null;" +
												"return th ? th.querySelector('.p-column-filter-menu-button') : null;})(arguments[0]);";

	/** The match mode that the column's filter menu shows. */
	private @Nonnull String shownMode(@Nonnull String field) {
		WebElement dropdown = openMenu(field);
		String result = dropdown.findElement(By.cssSelector(".p-dropdown-label")).getText().trim();
		closeMenu(field);
		return result;
	}

	/** The match modes that the column's filter menu offers, in order. */
	private @Nonnull List<String> offeredModes(@Nonnull String field) {
		WebElement dropdown = openMenu(field);
		dropdown.click();
		// Wait for the drop down's options to be drawn
		List<WebElement> options = selenium.waitFor("the match modes to be offered", d -> {
			List<WebElement> shown = d.findElements(By.cssSelector(".p-dropdown-panel .p-dropdown-item"));
			return shown.isEmpty() ? null : shown;
		});
		List<String> result = options.stream().map(o -> String.valueOf(js("return arguments[0].textContent.trim();", o))).toList();
		dropdown.click();
		// Wait for the options to close (after their transition)
		selenium.waitFor("the match modes to close", d -> d.findElements(By.cssSelector(".p-dropdown-panel")).isEmpty() ? Boolean.TRUE : null);
		closeMenu(field);
		return result;
	}

	private @Nonnull WebElement openMenu(@Nonnull String field) {
		clickMenuButton(field);
		// Wait for the filter menu to open and its opening transition to end
		return selenium.waitFor("the filter menu of " + field + " to open",
									d -> (WebElement) js("var o = document.querySelector('.p-column-filter-overlay');" +
															"return (o && (! /-enter-/.test(o.className))) ? o.querySelector('.p-column-filter-matchmode-dropdown') : null;"));
	}

	private void closeMenu(@Nonnull String field) {
		clickMenuButton(field); // the button toggles its menu
		// Wait for the filter menu to close (after its transition)
		selenium.waitFor("the filter menu to close", d -> d.findElements(By.cssSelector(".p-column-filter-overlay")).isEmpty() ? Boolean.TRUE : null);
	}

	private static void clickMenuButton(@Nonnull String field) {
		js("var b = " + BUTTON_JS + " b.scrollIntoView({block: 'center', inline: 'center'}); b.click();", field);
	}

	/** Saves a snapshot as the grid does, of its state with the variant domain column filtered with the mode. */
	private static @Nonnull String createSnapshot(@Nonnull String name, @Nonnull String matchMode) {
		Map<?, ?> created = snapshots("{a: 'N', n: '" + name + "', s: JSON.stringify({" +
										"filters: {" + VARIANT + ": {operator: 'and', constraints: [{value: 'two', matchMode: '" + matchMode + "'}]}," +
										OTHER + ": {operator: 'and', constraints: [{value: 'SAIL', matchMode: 'iEndsWith'}]}}," +
										"operator: 'and', visibleColumns: [], summarySelection: '', sortColumns: [], columnWidths: []})}");
		return String.valueOf(created.get("bizId"));
	}

	/** Posts to the snapshot service as the grid's SnapshotService does. */
	private static @Nonnull Map<?, ?> snapshots(@Nonnull String parameters) {
		Object result = ((JavascriptExecutor) WebDriverRunner.getWebDriver()).executeAsyncScript(
				"var done = arguments[arguments.length - 1];" +
				"var p = Object.assign({d: '" + DATA_SOURCE + "', t: 'vue'}, " + parameters + ");" +
				"fetch('smartsnap', {method: 'POST', body: new URLSearchParams(p)})" +
				".then(function(r) {return r.text();})" +
				".then(function(t) {done(t ? JSON.parse(t) : {});})" +
				".catch(function(e) {done({error: String(e)});});");
		return (Map<?, ?>) result;
	}

	/** Chooses the snapshot in the grid's Snapshot menu: its item, then Select Snapshot in that item's menu. */
	private void selectSnapshot(@Nonnull String name) {
		js("Array.from(document.querySelectorAll('.skyve-vue-list-grid button')).find(function(b) {return /^Snapshot:/.test(b.textContent.trim());}).click();");
		// The menu asks the server for the snapshots as it opens, then a click on the snapshot's item opens its own menu
		clickMenuItem(name);
		clickMenuItem("Select Snapshot");
	}

	private void clickMenuItem(@Nonnull String label) {
		// Wait for the item to be shown, and its menu's opening transition to end
		WebElement item = selenium.waitFor(label + " to be in the menu", d -> (WebElement) js(
				"var label = arguments[0], menu = document.querySelector('.p-tieredmenu-overlay');" +
				"if ((! menu) || /-enter-/.test(menu.className)) return null;" +
				"var item = Array.from(menu.querySelectorAll('li[role=menuitem]')).find(function(i) {" +
				"  return (i.getClientRects().length > 0) && (i.getAttribute('aria-label') === label);});" +
				"return item ? item.querySelector('.p-menuitem-content') : null;", label));
		item.click();
	}

	private static Object js(@Nonnull String script, Object... arguments) {
		return ((JavascriptExecutor) WebDriverRunner.getWebDriver()).executeScript(script, arguments);
	}

	private static @Nonnull String automation(@Nonnull String steps) {
		return "<automation uxui=\"tablet\" userAgentType=\"tablet\" testStrategy=\"Assert\" xmlns=\"http://www.skyve.org/xml/sail\">" +
				"<description>Runs part of the variant domain filter test in the PrimeFaces tablet UX/UI as admin: signing in and opening the kitchensink ListAttributes list, or signing out. " +
				"The test checks in the browser which match modes the variant domain column's filter offers, and which it shows for a saved filter.</description>" +
				"<interaction name=\"Variant domain filter\"><description>Does one stage of the variant domain filter test: opens the list, or signs out.</description><method>" + steps + "</method></interaction></automation>";
	}
}
