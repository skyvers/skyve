package org.skyve.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import org.junit.jupiter.api.Test;

/**
 * Tests that a rate limit refusal always says how long to wait, at least a second.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentRateLimitExceptionTest {
	@Test
	void aRefusalSaysHowLongToWait() {
		AgentRateLimitException e = new AgentRateLimitException("Wait", 7);

		assertAll(() -> assertEquals(7, e.getRetryAfterSeconds()),
					() -> assertEquals("Wait", e.getMessage()));
	}

	@Test
	void aRefusalWithNoWaitFailsLoudly() {
		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> new AgentRateLimitException("Wait", 0)),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentRateLimitException("Wait", -1)));
	}
}
