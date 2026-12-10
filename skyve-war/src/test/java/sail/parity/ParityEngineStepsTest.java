package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Tests the parity IT's check of its engine leg's steps ({@link AbstractParitySail#engineStepProblems}): a leg that ran
 * as the IT expects passes; a step dropped, failed or not run, and a step that failed for the transport (a 429), are
 * found, so a leg cut short is never green (re-check 1, R2).
 */
@SuppressWarnings("static-method") // tests are instance methods
class ParityEngineStepsTest {
	/** A request over the rate limit, as the endpoint reports it. */
	private static final String RATE_LIMITED = "IllegalStateException: The server refused tools/call as over the user's rate limit (HTTP 429, Retry-After 60); the endpoint does not wait to send it again: {}";

	/**
	 * Returns a step result.
	 *
	 * @param number the step's number
	 * @param outcome its outcome; never {@code null}
	 * @param reason why it did not pass, or {@code null}
	 * @return the result; never {@code null}
	 */
	private static @Nonnull EngineStepResult step(int number, @Nonnull Outcome outcome, @Nullable String reason) {
		return new EngineStepResult("Dates", number, "testGridRows", "<testGridRows />", outcome, reason, List.of());
	}

	/**
	 * Returns passing steps.
	 *
	 * @param count how many
	 * @return the steps; never {@code null}
	 */
	private static @Nonnull List<EngineStepResult> passed(int count) {
		List<EngineStepResult> result = new ArrayList<>(count);
		for (int i = 1; i <= count; i++) {
			result.add(step(i, Outcome.PASSED, null));
		}
		return result;
	}

	/**
	 * A leg whose outcomes are those expected has no problem, an outcome not given counting as none.
	 */
	@Test
	void aLegThatRanAsExpectedHasNoProblem() {
		List<EngineStepResult> steps = new ArrayList<>(passed(3));
		steps.add(step(4, Outcome.NOT_SUPPORTED, "not yet supported: captureTitle"));
		assertEquals(List.of(), AbstractParitySail.engineStepProblems(steps, Map.of(Outcome.PASSED, Integer.valueOf(3), Outcome.NOT_SUPPORTED, Integer.valueOf(1))));
	}

	/**
	 * A dropped step, and a leg cut short by a failed step with those after it not run, are found, naming each step
	 * that did not pass.
	 */
	@Test
	void aLegCutShortIsFound() {
		List<String> dropped = AbstractParitySail.engineStepProblems(passed(2), Map.of(Outcome.PASSED, Integer.valueOf(3)));
		List<EngineStepResult> cut = new ArrayList<>(passed(1));
		cut.add(step(2, Outcome.FAILED, "IllegalStateException: no such row"));
		cut.add(step(3, Outcome.NOT_RUN, "the step before it threw"));
		List<String> problems = AbstractParitySail.engineStepProblems(cut, Map.of(Outcome.PASSED, Integer.valueOf(3)));
		String text = String.join("\n", problems);
		assertAll(() -> assertEquals(1, dropped.size(), String.valueOf(dropped)),
					() -> assertTrue(dropped.get(0).startsWith("outcomes {PASSED=2, "), dropped.get(0)),
					() -> assertEquals(3, problems.size(), text),
					() -> assertTrue(problems.get(1).startsWith("FAILED Dates #2 <testGridRows /> -- IllegalStateException: no such row"), text),
					() -> assertTrue(problems.get(2).startsWith("NOT_RUN Dates #3"), text));
	}

	/**
	 * A step that failed for the transport fails the leg even when the IT expects a failed step.
	 */
	@Test
	void aRateLimitedStepIsAlwaysAProblem() {
		List<EngineStepResult> steps = new ArrayList<>(passed(2));
		steps.add(step(3, Outcome.FAILED, RATE_LIMITED));
		List<String> problems = AbstractParitySail.engineStepProblems(steps, Map.of(Outcome.PASSED, Integer.valueOf(2), Outcome.FAILED, Integer.valueOf(1)));
		assertEquals(List.of("failed for the transport: FAILED Dates #3 <testGridRows /> -- " + RATE_LIMITED), problems);
	}
}
