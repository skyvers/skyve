package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentQuestion.Option;
import org.skyve.domain.Bean;

/**
 * Tests {@link TaskInterpreter#options}: the choices of an ambiguous {@code find} never show the person two labels
 * alike, even when a candidate's own description reads like another's suffix.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class TaskInterpreterOptionsTest {
	/**
	 * Descriptions {@code Fares}, {@code Fares} and {@code Fares (2)} give {@code Fares (1)}, {@code Fares (3)} and
	 * {@code Fares (2)}: the second {@code Fares} skips the number the third candidate's description already takes.
	 */
	@Test
	void aSuffixSkipsALabelAlreadyTaken() {
		List<Option> options = TaskInterpreter.options(List.of(candidate("a", "Fares"),
																candidate("b", "Fares"),
																candidate("c", "Fares (2)")));
		assertEquals(List.of("a=Fares (1)", "b=Fares (3)", "c=Fares (2)"), shown(options));
	}

	/**
	 * Suffixes that would repeat one another, and a candidate with no description, still give labels all different: the
	 * bizId stands for a missing description.
	 */
	@Test
	void everyLabelIsUnique() {
		List<Option> options = TaskInterpreter.options(List.of(candidate("a", "Fares"),
																candidate("b", "Fares (1)"),
																candidate("c", "Fares"),
																candidate("d", "Fares (1)"),
																Map.of(Bean.DOCUMENT_ID, "e"),
																candidate("f", "Taxi")));
		assertEquals(List.of("a=Fares (2)", "b=Fares (1) (1)", "c=Fares (3)", "d=Fares (1) (2)", "e=e", "f=Taxi"),
						shown(options));
	}

	private static Map<String, Object> candidate(String bizId, String description) {
		return Map.of(Bean.DOCUMENT_ID, bizId, AgentToolNames.DESCRIPTION_KEY, description);
	}

	private static List<String> shown(List<Option> options) {
		List<String> result = new ArrayList<>(options.size());
		for (Option option : options) {
			result.add(option.code() + '=' + option.label());
		}
		return result;
	}
}
