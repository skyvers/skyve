package sail.kitchenSink;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import util.AbstractInterpretedSailScenario;

/**
 * Runs the Vue list grid regression suite, {@code sail/kitchenSink/vueListGrid.suite.xml}: skyve-vue's list grid in
 * PrimeFaces (tablet), in an edit view and a list view, driven with the list grid steps and the
 * {@code org.skyve.sail.call.VueListGrid*} calls (see the suite file).
 * <p>
 * Runs against {@code -Dsail.baseUrl} (required). Non-destructive: its members make and delete only their own rows.
 * {@code -Dsail.suite.only=pf/pf-vue-list-grid-tools} (or another member) runs part of it.
 */
@Tag("sail")
class VueListGridSuiteSailIT extends AbstractInterpretedSailScenario {
	@Test
	@SuppressWarnings("java:S2699") // the suite's test steps are the assertions: the harness fails the test when a member fails
	void suite() {
		sailSuite("sail/kitchenSink/vueListGrid.suite.xml");
	}
}
