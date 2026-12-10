package sail.parity;

import java.util.List;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import sail.parity.AuditComparison.Kind;
import sail.parity.AuditComparison.KnownDifference;

/**
 * Parity layer 2 of the kitchen sink suite's {@code scenario/kitchensink-scenario.xml}: a lookup value
 * ({@code kitchensink.LookupDescription}) is made in PrimeFaces' external UX/UI, then found by the number the server gave
 * it and deleted in SmartClient. The browser leg and the engine leg over {@code /mcp} must insert and delete the same
 * record, with the same number (see {@link AbstractParitySail}, and docs/sail.md, "Parity layer 2").
 *
 * <p>Why this member: it crosses both renderers in one run, so its browser leg is the oracle for both, and it inserts and
 * deletes, with a document number the server gives (the bracket's restore makes the engine leg's number the browser
 * leg's); it signs in only as admin ({@code {var:password}}, set here to admin's). It does not cover updates of a lookup
 * value, nor the conformance scripts' many widgets, which save little (layer 1 covers them); a lookup value has no
 * association or content, so nothing it saves is out of the audit's sight.
 */
@Tag("sail")
class KitchenSinkScenarioParitySailIT extends AbstractParitySail {
	/**
	 * The differences accepted, each with its kind and the reason found in the oracle code.
	 * <table>
	 * <caption>Known differences</caption>
	 * <tr><th>Kind</th><th>Difference</th><th>Reason</th></tr>
	 * <tr><td>executor gap</td><td>the delete is browser only</td><td>{@code SailEngineExecutor.executeSwitchMode} throws
	 * 		not yet supported, and the SmartClient automation's {@code <before>} has {@code <switchMode/>}, so the automation
	 * 		that finds the lookup value and deletes it does not run in the engine leg (2026-12-10, on the seam
	 * 		{@code 05b64477db})</td></tr>
	 * </table>
	 */
	private static final List<KnownDifference> KNOWN = List.of(
			new KnownDifference(Kind.EXECUTOR_GAP,
								"switchMode is not yet supported (SailEngineExecutor.executeSwitchMode), so the SmartClient automation that deletes the lookup value does not run",
								"^browser only: browser #\\d+ D kitchensink\\.LookupDescription ", 1));

	/**
	 * Compares what the browser and the engine save for the scenario.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every row by its leg's actor
	void parity() {
		settings().variable("password", ADMIN_PASSWORD);
		parity("sail/kitchenSink/scenario/kitchensink-scenario.xml", KNOWN);
	}
}
