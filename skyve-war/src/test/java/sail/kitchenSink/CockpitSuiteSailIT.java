package sail.kitchenSink;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import util.AbstractInterpretedSailWorkflow;

/**
 * Runs the cockpit suite, {@code sail/kitchenSink/cockpit.suite.xml}: a push to the badge, the panel docking and staying
 * open across a page load, and marking a notification read, in PrimeFaces and in SmartClient. Runs against
 * {@code -Dsail.baseUrl} (required), signed in as the demo customer's admin.
 */
@Tag("sail")
class CockpitSuiteSailIT extends AbstractInterpretedSailWorkflow {
	@Test
	@SuppressWarnings("java:S2699") // the suite's test steps are the assertions: the harness fails the test when a member fails
	void suite() {
		sailSuite("sail/kitchenSink/cockpit.suite.xml");
	}
}
