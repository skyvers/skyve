package org.skyve.sail.engine;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult.Hold;
import org.skyve.sail.engine.EngineStepResult.HoldAnswer;
import org.skyve.sail.engine.EngineStepResult.HoldKind;
import org.skyve.sail.engine.EngineStepResult.Outcome;

/**
 * Tests {@link EngineStepResult#table(List)}.
 */
@SuppressWarnings("static-method")
class EngineStepResultTest {
	@Test
	void theTableCountsEachOutcomeAndListsEachStepWithItsReason() {
		List<EngineStepResult> results = List.of(new EngineStepResult("Login", 1, "login", "login admin", Outcome.PASSED, null, List.of()),
													new EngineStepResult("Login", 2, "pause", "pause", Outcome.NOT_SUPPORTED, "not yet supported: pause", List.of()),
													new EngineStepResult("Login", 3, "testValue", "testValue x", Outcome.FAILED, "expected", List.of()),
													new EngineStepResult("Login", 4, "save", "save", Outcome.NOT_RUN, "step 3 threw", List.of()),
													new EngineStepResult("Other", 3, "testSuccess", "testSuccess", Outcome.VACUOUS, "step 2 did nothing", List.of()));
		assertEquals("""
						5 steps: PASSED 1 FAILED 1 NOT_SUPPORTED 1 NOT_RUN 1 VACUOUS 1
						PASSED        Login #1 login admin
						NOT_SUPPORTED Login #2 pause -- not yet supported: pause
						FAILED        Login #3 testValue x -- expected
						NOT_RUN       Login #4 save -- step 3 threw
						VACUOUS       Other #3 testSuccess -- step 2 did nothing""",
						EngineStepResult.table(results));
	}

	@Test
	void anEmptyTableHasOnlyItsCounts() {
		assertEquals("0 steps: PASSED 0 FAILED 0 NOT_SUPPORTED 0 NOT_RUN 0 VACUOUS 0", EngineStepResult.table(List.of()));
	}

	@Test
	void theTableShowsEachHoldAStepMetAndHowItWasAnswered() {
		List<EngineStepResult> results = List.of(new EngineStepResult("Claims",
																		1,
																		"delete",
																		"delete",
																		Outcome.PASSED,
																		null,
																		List.of(new Hold(HoldKind.VIEW_CONFIRMATION, "delete", "Delete", "Delete this claim?", HoldAnswer.CONFIRMED),
																				new Hold(HoldKind.DELETE, "delete", "Claim: R-1", "Delete this claim?", HoldAnswer.CONFIRMED))),
													new EngineStepResult("Claims",
																			2,
																			"action",
																			"action Approve",
																			Outcome.PASSED,
																			null,
																			List.of(new Hold(HoldKind.HUMAN_ACTION, "action", "Claim: R-2", "Run Approve?", HoldAnswer.DECLINED))));
		assertEquals("""
						2 steps: PASSED 2 FAILED 0 NOT_SUPPORTED 0 NOT_RUN 0 VACUOUS 0
						PASSED        Claims #1 delete
						              hold: view confirmation held by delete on Delete (Delete this claim?): confirmed
						              hold: delete held by delete on Claim: R-1 (Delete this claim?): confirmed
						PASSED        Claims #2 action Approve
						              hold: human action held by action on Claim: R-2 (Run Approve?): declined""",
						EngineStepResult.table(results));
	}
}
