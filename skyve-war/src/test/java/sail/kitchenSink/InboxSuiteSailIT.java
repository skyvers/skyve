package sail.kitchenSink;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import util.AbstractInterpretedSailScenario;

/**
 * Runs the cockpit's inbox suite, {@code sail/kitchenSink/inbox.suite.xml}: the Inbox tab filled by the kitchen sink's
 * stand-in provider, in PrimeFaces and in SmartClient, with a last step that clears the inbox whatever failed. Runs
 * against {@code -Dsail.baseUrl} (required), signed in as the demo customer's admin. The provider's items are in the
 * server's memory, so it writes no row and is not destructive.
 */
@Tag("sail")
class InboxSuiteSailIT extends AbstractInterpretedSailScenario {
	@Test
	@SuppressWarnings("java:S2699") // the suite's test steps are the assertions: the harness fails the test when a member fails
	void suite() {
		sailSuite("sail/kitchenSink/inbox.suite.xml");
	}
}
