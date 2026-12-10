package sail.engine;

import java.util.List;

import org.skyve.sail.engine.EngineStepResult;

import jakarta.annotation.Nonnull;
import util.AbstractEngineSail.EngineRun;

/**
 * Layer 1's known differences, for parity layer 2 ({@code sail.parity}): a parity IT holds its engine leg, the member's
 * run through a deployed server's {@code /mcp}, to the same table of known differences and the same count of each
 * outcome as the member's run through the in-process engine. Every step that does not pass must be the step the table
 * names, for the cause it names, so a leg with layer 1's counts at other steps fails, and the two layers share one
 * table, which cannot drift.
 * <p>
 * Each method throws the layer 1 test's assertion failure, naming each step that does not meet the table.
 */
public final class LayerOne {
	/**
	 * Statics only.
	 */
	private LayerOne() {
		// statics only
	}

	/**
	 * Asserts that a run of admin suite member {@code pf/02-contacts-communications.xml} meets its layer 1 table
	 * ({@code AdminSuiteEngineH2Test}).
	 *
	 * @param steps the run's step results; never {@code null}
	 */
	public static void assertAdminContactsPrimeFaces(@Nonnull List<EngineStepResult> steps) {
		AdminSuiteEngineH2Test.assertPrimeFacesContactsAndCommunications(run(steps));
	}

	/**
	 * Asserts that a run of admin suite member {@code sc/02-contacts-communications.xml} meets its layer 1 table
	 * ({@code AdminSuiteEngineH2Test}).
	 *
	 * @param steps the run's step results; never {@code null}
	 */
	public static void assertAdminContactsSmartClient(@Nonnull List<EngineStepResult> steps) {
		AdminSuiteEngineH2Test.assertSmartClientContactsAndCommunications(run(steps));
	}

	/**
	 * Asserts that a run of the kitchen sink scenario meets its layer 1 table ({@code KitchenSinkEngineH2Test}).
	 *
	 * @param steps the run's step results; never {@code null}
	 */
	public static void assertKitchenSinkScenario(@Nonnull List<EngineStepResult> steps) {
		KitchenSinkEngineH2Test.assertScenario(run(steps));
	}

	/**
	 * Asserts that a run of {@code pf-converters-dates.xml} meets its layer 1 table ({@code ConvertersEngineH2Test}).
	 *
	 * @param steps the run's step results; never {@code null}
	 */
	public static void assertConvertersDatesPrimeFaces(@Nonnull List<EngineStepResult> steps) {
		ConvertersEngineH2Test.assertPrimeFaces("dates", run(steps));
	}

	/**
	 * Returns steps as a run with no failure, as layer 1's assertions take it.
	 *
	 * @param steps the step results
	 * @return the run
	 */
	private static @Nonnull EngineRun run(@Nonnull List<EngineStepResult> steps) {
		return new EngineRun(List.copyOf(steps), null);
	}
}
