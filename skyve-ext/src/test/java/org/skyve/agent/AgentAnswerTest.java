package org.skyve.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.Map;

import org.junit.jupiter.api.Test;

/**
 * Tests that an answer enforces its invariant when it is made: exactly one of a result and a refusal code, and a
 * message exactly with a code.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentAnswerTest {
	private static final Map<String, Object> RESULT = Map.of("rows", Integer.valueOf(0));

	@Test
	void aResultAndARefusalAreAccepted() {
		assertAll(() -> assertDoesNotThrow(() -> new AgentAnswer(RESULT, null, null)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, "notFound", "There is no tool x")));
	}

	@Test
	void anAnswerThatBreaksItsInvariantFailsLoudly() {
		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, null, null), "neither"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, "notFound", "No"), "both"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, "notFound", null), "no message"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, null, "Why"), "a message with a result"));
	}
}
