package org.skyve.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.Map;

import org.junit.jupiter.api.Test;

/**
 * Tests that an answer enforces its invariant when it is made: exactly one of a result and a refusal code, a message
 * exactly with a code, and seconds to wait exactly for {@code rateLimited}.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentAnswerTest {
	private static final Map<String, Object> RESULT = Map.of("rows", Integer.valueOf(0));

	@Test
	void aResultAndEachRefusalAreAccepted() {
		assertAll(() -> assertDoesNotThrow(() -> new AgentAnswer(RESULT, null, null, 0)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, "notFound", "There is no tool x", 0)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, "rateLimited", "Wait", 5)));
	}

	@Test
	void anAnswerThatBreaksItsInvariantFailsLoudly() {
		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, null, null, 0), "neither"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, "notFound", "No", 0), "both"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, "notFound", null, 0), "no message"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, null, "Why", 0), "a message with a result"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, "rateLimited", "Wait", 0), "no wait"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, "notFound", "No", 5), "a wait for another code"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, null, null, -1), "a negative wait"));
	}
}
