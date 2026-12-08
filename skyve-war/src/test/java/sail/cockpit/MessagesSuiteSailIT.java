package sail.cockpit;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import util.AbstractInterpretedSailScenario;

/**
 * Runs the cockpit's Messages suite, {@code sail/cockpit/messages.suite.xml}, across both renderers: channels, direct
 * messages and mentions, live push between two tabs, a record's discussion and its {@code ?t=} link, the
 * administrators' channel list, and message auditing with its log, in PrimeFaces (editorial, {@code pf/}) and
 * SmartClient ({@code sc/}), inside a backup, marker and restore bracket. See the suite file for the bracket and the
 * users its set-up makes.
 * <p>
 * It backs up, changes and restores the data: run it only against a disposable server, with the {@code demo}
 * customer's cockpit roles. Runs against {@code -Dsail.baseUrl} (required); {@code -Dsail.suite.only=pf/} (or
 * {@code sc/}) runs one renderer's members, with the bracket.
 */
@Tag("sail")
@Tag("destructive")
class MessagesSuiteSailIT extends AbstractInterpretedSailScenario {
	@Test
	@SuppressWarnings("java:S2699") // the suite's test steps are the assertions: the harness fails the test when a member fails
	void suite() {
		sailSuite("sail/cockpit/messages.suite.xml");
	}
}
