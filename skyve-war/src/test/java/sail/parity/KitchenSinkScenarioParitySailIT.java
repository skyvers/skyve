package sail.parity;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult.Outcome;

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
	 * The differences accepted: none. The engine runs both automations, the SmartClient one's {@code <switchMode/>}
	 * included, which is a step without effect in the engine (agent-2 {@code 06410ce738}).
	 */
	private static final List<KnownDifference> KNOWN = List.of();

	/** How many of the engine leg's steps have each outcome: every step passes, as in layer 1 ({@code KitchenSinkEngineH2Test}: 21 passed). */
	private static final Map<Outcome, Integer> ENGINE_OUTCOMES = Map.of(Outcome.PASSED, Integer.valueOf(21));

	/**
	 * Compares what the browser and the engine save for the scenario.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every row by its leg's actor, the engine's outcomes
	void parity() {
		settings().variable("password", ADMIN_PASSWORD);
		parity("sail/kitchenSink/scenario/kitchensink-scenario.xml", KNOWN, ENGINE_OUTCOMES);
	}
}
