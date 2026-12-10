package sail.parity;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import sail.parity.AuditComparison.KnownDifference;

/**
 * Parity layer 2 of the converters suite's {@code pf/pf-converters-dates.xml}: the dates of
 * {@code kitchensink.ConvertersFixture} typed in PrimeFaces (tablet), in each converter's format, into the record's fields
 * and an inline grid row, then saved. The browser leg and the engine leg over {@code /mcp} must save the same records
 * with the same dates (see {@link AbstractParitySail} for the run, and docs/sail.md, "Parity layer 2").
 *
 * <p>Why this member: it saves typed values of every date converter in fields and in a grid row, so the comparison checks
 * that the engine turns each display text into the value the browser saves; it signs in only as admin and makes its own
 * records, which the bracket's restore removes. Its filters and checks save nothing, so layer 2 does not cover them
 * (layer 1 does). The record has no association or content, so nothing it saves is out of the audit's sight.
 */
@Tag("sail")
class ConvertersDatesParitySailIT extends AbstractParitySail {
	/**
	 * The differences accepted, each with its kind and the reason found in the oracle code.
	 */
	private static final List<KnownDifference> KNOWN = List.of();

	/** How many of the engine leg's steps have each outcome: every step passes, as in layer 1 ({@code ConvertersEngineH2Test}: dates, 265 passed). */
	private static final Map<Outcome, Integer> ENGINE_OUTCOMES = Map.of(Outcome.PASSED, Integer.valueOf(265));

	/**
	 * Compares what the browser and the engine save for the script.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every row by its leg's actor, the engine's outcomes
	void parity() {
		parity("sail/kitchenSink/pf/pf-converters-dates.xml", KNOWN, ENGINE_OUTCOMES);
	}
}
