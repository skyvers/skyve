package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.HashMap;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;

/**
 * What a person confirmed for a run ({@link TaskCaller.Scope}): a hold is within it only when every operation's key
 * was shown, none is a delete, and each runs no more times than are left; a key shown with no count is allowed any
 * number; each use counts down; and only the confirmation texts shown are confirmed. A reply's text keeps its id out.
 */
@SuppressWarnings("static-method")
class TaskCallerScopeTest {
	private static final String META_HUMAN = "kitchensink.AgentGridFixture.MetaHuman";
	private static final String HUMAN_ACTION = "kitchensink.AgentGridFixture.HumanAction";

	/**
	 * Two Meta Humans were shown and any number of Human Actions: one Meta Human is covered, then a second, but not a
	 * third; Human Action is covered however often; a key not shown, a delete, and no operations at all are not.
	 */
	@Test
	void aHoldIsCoveredOnlyWithinWhatWasShown() {
		Map<String, Integer> shown = new HashMap<>();
		shown.put(META_HUMAN, Integer.valueOf(2));
		shown.put(HUMAN_ACTION, null);
		TaskCaller.Scope scope = new TaskCaller.Scope(shown, Set.of("Approve this claim?"));
		Map<String, Integer> once = Map.of(META_HUMAN, Integer.valueOf(1));

		boolean first = scope.covers(once);
		scope.use(once);
		boolean second = scope.covers(once);
		scope.use(once);
		boolean third = scope.covers(once);
		boolean twice = new TaskCaller.Scope(shown, Set.of()).covers(Map.of(META_HUMAN, Integer.valueOf(3)));
		boolean any = scope.covers(Map.of(HUMAN_ACTION, Integer.valueOf(50)));
		boolean unshown = scope.covers(Map.of("kitchensink.AgentGridFixture.Other", Integer.valueOf(1)));
		boolean delete = new TaskCaller.Scope(Map.of(ConversationEngine.DELETE_ACTION, Integer.valueOf(1)), Set.of())
								.covers(Map.of(ConversationEngine.DELETE_ACTION, Integer.valueOf(1)));
		boolean none = scope.covers(Map.of());

		assertAll(() -> assertTrue(first),
					() -> assertTrue(second),
					() -> assertFalse(third, "two were shown"),
					() -> assertFalse(twice, "more than shown at once"),
					() -> assertTrue(any, "shown with no count"),
					() -> assertFalse(unshown),
					() -> assertFalse(delete, "a delete is always asked"),
					() -> assertFalse(none, "a hold with no operations"));
	}

	/**
	 * A reply's text never shows its id, which would confirm or answer for the person.
	 */
	@Test
	void aReplysTextHasNoId() {
		String text = new TaskCaller.Reply("a-secret-id", "runTask", true, "OK", Map.of()).toString();

		assertAll(() -> assertFalse(text.contains("a-secret-id"), text),
					() -> assertTrue(text.contains("tool=runTask") && text.contains("code=OK"), text));
	}

	/**
	 * Only a confirmation text the person was shown is confirmed for them.
	 */
	@Test
	void onlyATextShownIsConfirmed() {
		TaskCaller.Scope scope = new TaskCaller.Scope(Map.of(), Set.of("Approve this claim?"));

		assertAll(() -> assertTrue(scope.shows("Approve this claim?")),
					() -> assertFalse(scope.shows("Delete this claim?")));
	}
}
