package org.skyve.sail.engine;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult.Outcome;

/**
 * Tests {@link EngineStepResult#table(List)}.
 */
@SuppressWarnings("static-method")
class EngineStepResultTest {
	@Test
	void theTableCountsEachOutcomeAndListsEachStepWithItsReason() {
		List<EngineStepResult> results = List.of(new EngineStepResult("Login", 1, "login", "login admin", Outcome.PASSED, null),
													new EngineStepResult("Login", 2, "pause", "pause", Outcome.NOT_SUPPORTED, "not yet supported: pause"),
													new EngineStepResult("Login", 3, "testValue", "testValue x", Outcome.FAILED, "expected"),
													new EngineStepResult("Login", 4, "save", "save", Outcome.NOT_RUN, "step 3 threw"));
		assertEquals("""
						4 steps: PASSED 1 FAILED 1 NOT_SUPPORTED 1 NOT_RUN 1
						PASSED        Login #1 login admin
						NOT_SUPPORTED Login #2 pause -- not yet supported: pause
						FAILED        Login #3 testValue x -- expected
						NOT_RUN       Login #4 save -- step 3 threw""",
						EngineStepResult.table(results));
	}

	@Test
	void anEmptyTableHasOnlyItsCounts() {
		assertEquals("0 steps: PASSED 0 FAILED 0 NOT_SUPPORTED 0 NOT_RUN 0", EngineStepResult.table(List.of()));
	}
}
