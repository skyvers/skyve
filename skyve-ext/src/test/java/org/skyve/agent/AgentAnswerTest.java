package org.skyve.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

/**
 * Tests that an answer enforces its invariant when it is made: exactly one of a result and a refusal code, a message
 * exactly with a code, a detail only with a code, and a confirmation exactly with the code
 * {@value AgentAnswer#HUMAN_CONFIRMATION_REQUIRED}; and that a confirmation never prints its id.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentAnswerTest {
	private static final Map<String, Object> RESULT = Map.of("rows", Integer.valueOf(0));
	private static final Map<String, Object> DETAIL = Map.of("messages", List.of("Bad"));
	private static final AgentConfirmation CONFIRMATION = new AgentConfirmation("0b6c7e2a-confirmation-id", "Delete this claim?", "Claim: C-1");

	@Test
	void aResultAndARefusalAreAccepted() {
		assertAll(() -> assertDoesNotThrow(() -> new AgentAnswer(RESULT, null, null)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, "notFound", "There is no tool x")),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, "invalid", "Bad", DETAIL, null)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Ask", null, CONFIRMATION)));
	}

	@Test
	void anAnswerThatBreaksItsInvariantFailsLoudly() {
		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, null, null), "neither"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, "notFound", "No"), "both"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, "notFound", null), "no message"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, null, "Why"), "a message with a result"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, null, null, DETAIL, null), "a detail with a result"),
					() -> assertThrows(IllegalArgumentException.class,
										() -> new AgentAnswer(null, "notFound", "No", null, CONFIRMATION),
										"a confirmation with another code"),
					() -> assertThrows(IllegalArgumentException.class,
										() -> new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Ask"),
										"the code with no confirmation"));
	}

	@Test
	void aConfirmationNeverPrintsItsId() {
		String printed = CONFIRMATION.toString();
		assertAll(() -> assertFalse(printed.contains(CONFIRMATION.id()), printed),
					() -> assertTrue(printed.contains("Delete this claim?"), printed),
					() -> assertTrue(printed.contains("Claim: C-1"), printed));
	}
}
