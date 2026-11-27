package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.util.PushMessage;

/**
 * Tests {@link CockpitResult}: its answers and refusals, the copy of its pushes, and the invariant its constructor
 * keeps.
 */
@SuppressWarnings("static-method")
class CockpitResultTest {
	@Test
	void anAnswerIsA200WithItsBodyAndItsPushesInOrder() {
		PushMessage first = new PushMessage().cockpit(InternalCockpit.MESSAGES_CHANGED, "t1");
		PushMessage second = new PushMessage().cockpit(org.skyve.cockpit.Cockpit.ACTIVITY);
		Map<String, Object> body = Map.of("id", "t1");

		CockpitResult<Map<String, Object>> result = CockpitResult.answered(body, List.of(first, second));

		assertEquals(200, result.status());
		assertEquals(body, result.answer());
		assertNull(result.error());
		assertEquals(List.of(first, second), result.pushes());
	}

	@Test
	void anAnswerWithoutPushesPushesNothing() {
		CockpitResult<Map<String, Object>> result = CockpitResult.answered(Map.of());

		assertEquals(200, result.status());
		assertEquals(Map.of(), result.answer());
		assertEquals(List.of(), result.pushes());
	}

	@Test
	void thePushesAreAnUnmodifiableCopy() {
		List<PushMessage> pushes = new ArrayList<>();
		pushes.add(new PushMessage().cockpit(InternalCockpit.MESSAGES_CHANGED, "t1"));

		CockpitResult<Map<String, Object>> result = CockpitResult.answered(Map.of(), pushes);
		pushes.clear();

		assertEquals(1, result.pushes().size(), "a later change to the list given does not reach the result");
		List<PushMessage> held = result.pushes();
		PushMessage another = new PushMessage();
		assertThrows(UnsupportedOperationException.class, () -> held.add(another));
	}

	@Test
	void aRefusalIsA4xxWithItsTextAndNoAnswerOrPushes() {
		CockpitResult<Map<String, Object>> result = CockpitResult.refused(404, "That conversation was not found.");

		assertEquals(404, result.status());
		assertNull(result.answer());
		assertEquals("That conversation was not found.", result.error());
		assertEquals(List.of(), result.pushes());
	}

	@Test
	void aRefusalMustBeA4xx() {
		assertThrows(IllegalArgumentException.class, () -> CockpitResult.refused(500, "failed"));
		assertThrows(IllegalArgumentException.class, () -> CockpitResult.refused(399, "not a refusal"));
		assertThrows(IllegalArgumentException.class, () -> CockpitResult.refused(200, "not a refusal"));
	}

	@Test
	void theConstructorKeepsTheInvariant() {
		List<PushMessage> none = List.of();
		List<PushMessage> one = List.of(new PushMessage().cockpit(InternalCockpit.MESSAGES_CHANGED, "t1"));
		Map<String, Object> body = Map.of();

		assertEquals(499, new CockpitResult<>(499, null, "refused", none).status(), "the last 4xx is a refusal");
		assertThrows(IllegalArgumentException.class, () -> new CockpitResult<>(200, null, null, none), "an answer needs a body");
		assertThrows(IllegalArgumentException.class, () -> new CockpitResult<>(200, body, "error", none), "an answer has no error");
		assertThrows(IllegalArgumentException.class, () -> new CockpitResult<>(201, body, null, none), "an answer is a 200");
		assertThrows(IllegalArgumentException.class, () -> new CockpitResult<>(400, body, "refused", none), "a refusal has no body");
		assertThrows(IllegalArgumentException.class, () -> new CockpitResult<>(400, null, null, none), "a refusal needs a text");
		assertThrows(IllegalArgumentException.class, () -> new CockpitResult<>(409, null, "refused", one), "a refusal pushes nothing");
	}
}
