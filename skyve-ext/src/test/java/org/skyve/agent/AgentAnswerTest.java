package org.skyve.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.HashMap;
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
	private static final AgentQuestion QUESTION = AgentQuestion.ofButtons("5d1f9a3b-question-id", "Claim: C-1", "Send: Send it?", List.of("OK", "CANCEL"), List.of("CANCEL"));

	@Test
	void aResultAndARefusalAreAccepted() {
		assertAll(() -> assertDoesNotThrow(() -> new AgentAnswer(RESULT, null, null)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, "notFound", "There is no tool x")),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, "invalid", "Bad", DETAIL, null, null)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, "Ask", null, CONFIRMATION, null)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, AgentAnswer.QUESTION_PENDING, "Asked", DETAIL, null, QUESTION)),
					() -> assertDoesNotThrow(() -> new AgentAnswer(null, AgentAnswer.QUESTION_PENDING, "Waits", DETAIL, null, null)));
	}

	@Test
	void anAnswerThatBreaksItsInvariantFailsLoudly() {
		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, null, null), "neither"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, "notFound", "No"), "both"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(null, "notFound", null), "no message"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, null, "Why"), "a message with a result"),
					() -> assertThrows(IllegalArgumentException.class, () -> new AgentAnswer(RESULT, null, null, DETAIL, null, null), "a detail with a result"),
					() -> assertThrows(IllegalArgumentException.class,
										() -> new AgentAnswer(null, "notFound", "No", null, CONFIRMATION, null),
										"a confirmation with another code"),
					() -> assertThrows(IllegalArgumentException.class,
										() -> new AgentAnswer(null, "notFound", "No", null, null, QUESTION),
										"a question with another code"),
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

	/**
	 * A question offers a person the buttons that do not end the call, never prints its id, and cannot be changed
	 * through the lists it was made with.
	 */
	@Test
	void aQuestionOffersTheButtonsThatGoOnAndNeverPrintsItsId() {
		List<String> buttons = new ArrayList<>(List.of("YES", "NO"));
		AgentQuestion question = AgentQuestion.ofButtons("question-id", "Claim: C-1", "Send: Send it?", buttons, List.of());
		buttons.clear();
		String printed = QUESTION.toString();
		assertAll(() -> assertEquals(List.of("OK"), QUESTION.goingOn()),
					() -> assertEquals(List.of("YES", "NO"), question.goingOn()),
					() -> assertFalse(printed.contains(QUESTION.id()), printed),
					() -> assertTrue(printed.contains("Send: Send it?"), printed));
	}

	/**
	 * A run's question offers its labelled options that do not end the run, labels kept; a question made of buttons
	 * labels each with its code.
	 */
	@Test
	void aQuestionOffersItsLabelledOptionsThatGoOn() {
		List<AgentQuestion.Option> options = new ArrayList<>(List.of(new AgentQuestion.Option("taxi", "Taxi fare"),
																		new AgentQuestion.Option("meal", "Meal"),
																		new AgentQuestion.Option("stop", "Stop the run")));
		AgentQuestion question = new AgentQuestion("run-question-id", "Claim", "Which category?", options, List.of("stop"));
		options.clear();
		assertAll(() -> assertEquals(List.of(new AgentQuestion.Option("taxi", "Taxi fare"), new AgentQuestion.Option("meal", "Meal")),
										question.goingOnOptions()),
					() -> assertEquals(List.of("taxi", "meal", "stop"), question.buttons()),
					() -> assertEquals(List.of("taxi", "meal"), question.goingOn()),
					() -> assertEquals(List.of(new AgentQuestion.Option("OK", "OK"), new AgentQuestion.Option("CANCEL", "CANCEL")),
										QUESTION.options()));
	}

	/**
	 * A confirmation keeps a copy of its operations, which it prints but a transport's confirmation lacks.
	 */
	@Test
	void aConfirmationKeepsItsOperations() {
		Map<String, Integer> operations = new HashMap<>(Map.of("kitchensink.AgentFixture.Approve", Integer.valueOf(2)));
		AgentConfirmation confirmation = new AgentConfirmation("hold-id", "Run Approve twice?", "Claim: C-1", operations);
		operations.clear();
		String printed = confirmation.toString();
		assertAll(() -> assertEquals(Map.of("kitchensink.AgentFixture.Approve", Integer.valueOf(2)), confirmation.operations()),
					() -> assertEquals(Map.of(), CONFIRMATION.operations()),
					() -> assertTrue(printed.contains("kitchensink.AgentFixture.Approve"), printed),
					() -> assertFalse(printed.contains("hold-id"), printed));
	}
}
