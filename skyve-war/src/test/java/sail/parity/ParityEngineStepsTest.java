package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import sail.engine.LayerOne;

/**
 * Tests the parity IT's checks of its engine leg's steps: a step that failed for the transport (a 429) is found
 * ({@link AbstractParitySail#transportProblems}); and the leg is held to the member's layer 1 table ({@link LayerOne}),
 * so a step dropped, a leg cut short, and a leg with layer 1's counts at other steps all fail (re-checks 1 and 2, R2
 * and R4).
 */
@SuppressWarnings("static-method") // tests are instance methods
class ParityEngineStepsTest {
	/** A request over the rate limit, as the endpoint reports it. */
	private static final String RATE_LIMITED = "IllegalStateException: The server refused tools/call as over the user's rate limit (HTTP 429, Retry-After 60); the endpoint does not wait to send it again: {}";
	/** The admin PrimeFaces 02 member's interaction whose step 22 layer 1 names. */
	private static final String COMMUNICATIONS = "Communications: create, every tab, safe actions, delete";

	/**
	 * Returns a step result.
	 *
	 * @param procedure the step's interaction; never {@code null}
	 * @param number the step's number
	 * @param opCode its op-code; never {@code null}
	 * @param outcome its outcome; never {@code null}
	 * @param reason why it did not pass, or {@code null}
	 * @return the result; never {@code null}
	 */
	private static @Nonnull EngineStepResult step(@Nonnull String procedure,
													int number,
													@Nonnull String opCode,
													@Nonnull Outcome outcome,
													@Nullable String reason) {
		return new EngineStepResult(procedure, number, opCode, "<" + opCode + " />", outcome, reason, List.of());
	}

	/**
	 * Returns passing steps of one interaction.
	 *
	 * @param count how many
	 * @return the steps, numbered from 1; never {@code null}
	 */
	private static @Nonnull List<EngineStepResult> passed(int count) {
		List<EngineStepResult> result = new ArrayList<>(count);
		for (int i = 1; i <= count; i++) {
			result.add(step("Scenario", i, "testValue", Outcome.PASSED, null));
		}
		return result;
	}

	/**
	 * Returns a run shaped as the admin PrimeFaces 02 member's layer 1 run: 75 passed, 5 not supported (a tab
	 * selection twice, a tab's state, an upload, and the upload action) and 2 vacuous checks after the upload action.
	 *
	 * @param uploadAction the number of the step pressing the upload action, which layer 1 names as step 22
	 * @return the steps; never {@code null}
	 */
	private static @Nonnull List<EngineStepResult> adminContactsPrimeFaces(int uploadAction) {
		List<EngineStepResult> result = new ArrayList<>();
		for (int i = 1; i <= 82; i++) {
			EngineStepResult step;
			if ((i == 5) || (i == 6)) {
				step = step(COMMUNICATIONS, i, "tabSelect", Outcome.NOT_SUPPORTED,
								"not yet supported: tabSelect of tab [Details], which a condition may hide, a state the engine does not observe");
			}
			else if (i == 7) {
				step = step(COMMUNICATIONS, i, "testWidget", Outcome.NOT_SUPPORTED, "not yet supported: testWidget of a tab's state");
			}
			else if (i == 8) {
				step = step(COMMUNICATIONS, i, "upload", Outcome.NOT_SUPPORTED, "not yet supported: upload");
			}
			else if (i == uploadAction) {
				step = step(COMMUNICATIONS, i, "action", Outcome.NOT_SUPPORTED,
								"not yet supported: by the engine (unsupported: uploadFile is an upload action)");
			}
			else if ((i == 23) || (i == 24)) {
				step = step(COMMUNICATIONS, i, "testValue", Outcome.VACUOUS, "step " + uploadAction + " did nothing");
			}
			else {
				step = step(COMMUNICATIONS, i, (i == 22) ? "action" : "testValue", Outcome.PASSED, null);
			}
			result.add(step);
		}
		return result;
	}

	/**
	 * A step that failed for the transport is found; a step that failed for another cause is layer 1's to judge.
	 */
	@Test
	void aRateLimitedStepIsATransportProblem() {
		List<EngineStepResult> steps = new ArrayList<>(passed(2));
		steps.add(step("Dates", 3, "testGridRows", Outcome.FAILED, RATE_LIMITED));
		steps.add(step("Dates", 4, "testGridRows", Outcome.FAILED, "expected 2 to 2 rows but found 1"));
		assertEquals(List.of("FAILED Dates #3 <testGridRows /> -- " + RATE_LIMITED), AbstractParitySail.transportProblems(steps));
	}

	/**
	 * The kitchen sink scenario's layer 1 table (21 passed) holds a run that passes every step, and fails a run with a
	 * step dropped and one cut short by a failed step with the step after it not run.
	 */
	@Test
	void aLegCutShortFailsLayerOnesTable() {
		List<EngineStepResult> cut = new ArrayList<>(passed(19));
		cut.add(step("Scenario", 20, "testValue", Outcome.FAILED, "IllegalStateException: no such row"));
		cut.add(step("Scenario", 21, "testValue", Outcome.NOT_RUN, "step 20 threw"));
		List<EngineStepResult> short20 = passed(20);
		AssertionError dropped = assertThrows(AssertionError.class, () -> LayerOne.assertKitchenSinkScenario(short20));
		AssertionError cutShort = assertThrows(AssertionError.class, () -> LayerOne.assertKitchenSinkScenario(cut));
		String message = cutShort.getMessage();
		assertAll(() -> assertDoesNotThrow(() -> LayerOne.assertKitchenSinkScenario(passed(21))),
					() -> assertTrue(dropped.getMessage().contains("The count of each outcome"), dropped.getMessage()),
					() -> assertTrue(message.contains("FAILED Scenario #20 <testValue /> -- IllegalStateException: no such row"), message),
					() -> assertTrue(message.contains("The steps that ended their procedure"), message));
	}

	/**
	 * The admin PrimeFaces 02 member's layer 1 table holds a run that does not pass at the steps it names, and fails a
	 * run with the same count of each outcome at other steps: the upload action not supported at step 30, not 22.
	 */
	@Test
	void layerOnesCountsAtOtherStepsFailItsTable() {
		List<EngineStepResult> uploadAt30 = adminContactsPrimeFaces(30);
		AssertionError moved = assertThrows(AssertionError.class, () -> LayerOne.assertAdminContactsPrimeFaces(uploadAt30));
		String message = moved.getMessage();
		assertAll(() -> assertDoesNotThrow(() -> LayerOne.assertAdminContactsPrimeFaces(adminContactsPrimeFaces(22))),
					() -> assertTrue(message.contains("NOT_SUPPORTED " + COMMUNICATIONS + " #30"), message),
					() -> assertTrue(message.contains("Named steps that pass (or did not run)"), message),
					() -> assertFalse(message.contains("The count of each outcome"), message));
	}
}
