package org.skyve.sail;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import jakarta.annotation.Nonnull;
import util.AbstractInterpretedSailScenario;

/**
 * Filters a PrimeFaces data table while a filter request carrying the old text goes out first, every time, and checks
 * that each filter step ends only once the table shows the rows of the text it typed.
 * <p>
 * A typed filter step selects the filter's text with Ctrl+A (Cmd+A on a Mac), then types the value. PrimeFaces counts
 * the chord's key up as a filter key, so on a machine slow enough that the table's filter delay passes before the value
 * is typed, a request carrying the old text goes out, and is answered, before the one carrying the value. A step that
 * waited for any request to be answered then ended with the table still showing the old text's rows, so the next
 * step read the wrong rows (as {@code pf-converters-numbers} once did on a busy machine). Here a script step forces
 * that order: the chord's key up filters at once, as when the filter delay has passed, so the request carrying the old
 * text goes out, and every key up after it waits 5 seconds to filter, so the request carrying the value goes out well
 * after the one carrying the old text has been answered. The script records what each filter request carried, in
 * order, and the interaction checks that the stale request really went first, so a pass cannot come from a race that
 * did not happen.
 * <p>
 * Two filter steps meet the race: typing {@code 0} into an empty filter, and deleting it again. The script runs under
 * Verify, so a step that ends too early shows as the wrong row count after it, and the requests are still recorded.
 * It makes two {@code kitchensink.ConvertersFixture} records named with the run's token, and leaves them, as the
 * converters suite does. Runs against {@code -Dsail.baseUrl} (required), like the other SAIL ITs.
 */
@Tag("sail")
class PrimeFacesDataTableFilterRaceSailIT extends AbstractInterpretedSailScenario {
	/** The name of the run's records, without the record's letter: the name filter's text. */
	private static final String NAME = "SAIL filter race {run}";

	/**
	 * Returns the step that arms the race on the data table filtered by the run's name. The next select-all chord's key
	 * up in one of its filters filters at once, as PrimeFaces does when its filter delay has passed before the next key
	 * (a slow machine), so the request carrying the old text goes out; every key up after it waits 5 seconds to filter,
	 * so the request carrying the typed text goes out long after that one has been answered. The page records each
	 * filter request, sent and answered, as the column titles and texts of the filters it carried.
	 */
	private static @Nonnull String armTheRace() {
		return """
				<execute><![CDATA[
					var name = 'SAIL filter race ' + sail.run;
					var input = Array.from(document.querySelectorAll('.ui-datatable input.ui-column-filter')).find(function(i) {return i.value === name;});
					if (! input) throw new Error('No data table is filtered by ' + name);
					var table = input.closest('.ui-datatable');
					var widget = Object.values(PrimeFaces.widgets).find(function(w) {return w.jq && (w.jq[0] === table);});
					var carried = function(data) {
						var p = new URLSearchParams(data);
						return Array.from(table.querySelectorAll('input.ui-column-filter')).map(function(i) {
							var text = p.get(i.name);
							return text ? i.closest('th').querySelector('.ui-column-title').textContent.trim() + '=' + text : null;
						}).filter(Boolean).join(', ');
					};
					window.sailRace = [];
					jQuery(document).off('.sailRace');
					jQuery(document).on('pfAjaxSend.sailRace', function(e, xhr, settings) {
						if ((typeof settings.data === 'string') && (new URLSearchParams(settings.data).get(table.id + '_filtering') === 'true')) {
							xhr.sailRace = carried(settings.data);
							window.sailRace.push('sent [' + xhr.sailRace + ']');
						}
					});
					jQuery(document).on('pfAjaxComplete.sailRace', function(e, xhr) {
						if (xhr.sailRace !== undefined) window.sailRace.push('answered [' + xhr.sailRace + ']');
					});
					// After PrimeFaces' own key up handler (on the filter), which has started the filter delay
					window.sailRaceKeyUp = function(e) {
						if ((e.metaKey || e.ctrlKey) && (e.key.toLowerCase() === 'a') && e.target.matches('input.ui-column-filter')) {
							table.removeEventListener('keyup', window.sailRaceKeyUp);
							clearTimeout(widget.filterTimeout);
							widget.filterTimeout = null;
							widget.filter();
							widget.cfg.filterDelay = 5000;
						}
					};
					window.sailRaceDelay = widget.cfg.filterDelay;
					table.addEventListener('keyup', window.sailRaceKeyUp);
				]]></execute>
				""";
	}

	/**
	 * Returns the steps that wait for the table to answer the request carrying the typed text (the last key up's, sent
	 * 5 seconds after it), then disarm the race and check what the filter requests carried, in order.
	 *
	 * @param old	what the request sent by the chord carried: the filters' texts before the step
	 * @param typed	what the last request carried: the filters' texts the step typed
	 */
	private static @Nonnull String checkTheRace(@Nonnull String old, @Nonnull String typed) {
		return """
				<executeAsync><![CDATA[
					var token = function(text) {return text.split('{run}').join(sail.run);};
					var typed = token('answered [%2$s]');
					// Wait for the page to record the answer to the request carrying the typed text
					await new Promise(function(resolve) {
						var answered = function() {return window.sailRace.indexOf(typed) >= 0;};
						if (answered()) {
							resolve();
							return;
						}
						jQuery(document).on('pfAjaxComplete.sailRaceWait', function() {
							if (answered()) {
								jQuery(document).off('.sailRaceWait');
								resolve();
							}
						});
					});
					jQuery(document).off('.sailRace');
					var name = 'SAIL filter race ' + sail.run;
					var table = Array.from(document.querySelectorAll('.ui-datatable input.ui-column-filter')).find(function(i) {return i.value === name;}).closest('.ui-datatable');
					table.removeEventListener('keyup', window.sailRaceKeyUp);
					Object.values(PrimeFaces.widgets).find(function(w) {return w.jq && (w.jq[0] === table);}).cfg.filterDelay = window.sailRaceDelay;
				]]></executeAsync>
				<execute variable="requests"><![CDATA[ return window.sailRace.join('; '); ]]></execute>
				<comment>The filter requests, in order: {var:requests}</comment>
				<testScript message="The request carrying the old text went out, and was answered, before the one carrying the typed text"><![CDATA[
					return sail.vars.requests === 'sent [%1$s]; answered [%1$s]; sent [%2$s]; answered [%2$s]'.split('{run}').join(sail.run);
				]]></testScript>
				""".formatted(old, typed);
	}

	/**
	 * Typing a value into a data table's empty filter, and deleting it again, each end once the table shows the rows of
	 * the typed text, though a request carrying the old text was answered first.
	 */
	@Test
	@SuppressWarnings("java:S2699") // a failed step throws an AssertionError, so the scenario run is the assertion
	void aTypedFilterWaitsForTheRequestCarryingItsText() {
		String name = "Name=SAIL filter race {run}";
		String filtered = name + ", Decimal10Integer=0";
		sailScenarioString("""
				<automation uxui="tablet" userAgentType="tablet" testStrategy="Verify" xmlns="http://www.skyve.org/xml/sail">
					<before>
						<login user="admin" password="admin" />
					</before>
					<interaction name="Two records, one with 0">
						<method>
							<navigateEdit module="kitchensink" document="ConvertersFixture" />
							<dataEnter binding="name" value="%1$s a" />
							<dataEnter binding="decimal10Integer" value="0" />
							<save />
							<testSuccess />
							<navigateEdit module="kitchensink" document="ConvertersFixture" />
							<dataEnter binding="name" value="%1$s b" />
							<dataEnter binding="decimal10Integer" value="1" />
							<save />
							<testSuccess />
						</method>
					</interaction>
					<interaction name="Filter the data table while a request carrying the old text goes first">
						<method>
							<navigateEdit module="kitchensink" document="ConvertersDataTables" />
							<listGridClearFilter module="kitchensink" query="qConvertersNumbers" />
							<listGridFilter module="kitchensink" query="qConvertersNumbers" column="name" value="%1$s" />
							<testGridRows module="kitchensink" query="qConvertersNumbers" minRows="2" maxRows="2" />
							<comment>Type 0: the chord's request carries the empty filter</comment>
							%2$s
							<listGridFilter module="kitchensink" query="qConvertersNumbers" column="decimal10Integer" value="0" operator="equals" />
							<testGridRows module="kitchensink" query="qConvertersNumbers" minRows="1" maxRows="1" />
							%3$s
							<comment>Delete 0: the chord's request carries 0</comment>
							%2$s
							<listGridFilter module="kitchensink" query="qConvertersNumbers" column="decimal10Integer" />
							<testGridRows module="kitchensink" query="qConvertersNumbers" minRows="2" maxRows="2" />
							%4$s
						</method>
					</interaction>
				</automation>
				""".formatted(NAME, armTheRace(), checkTheRace(name, filtered), checkTheRace(filtered, name)));
	}
}
