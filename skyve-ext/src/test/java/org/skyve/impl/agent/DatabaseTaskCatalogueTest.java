package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.impl.agent.DatabaseTaskCatalogue.LeastRecentlyUsed;
import org.skyve.impl.metadata.repository.task.TaskMetaData;

/**
 * Tests the bound of {@link DatabaseTaskCatalogue}'s parsed tasks and the text filter's {@code like} literal, which
 * need no database. That a search keeps a row's task and does not parse it again is tested against H2 in skyve-war
 * ({@code StoredTaskH2Test}).
 */
@SuppressWarnings("static-method") // tests are instance methods
class DatabaseTaskCatalogueTest {
	/**
	 * The parsed tasks keep at most their capacity, dropping the one used least recently: a task read since it was
	 * kept stays, in place of the one not read since.
	 */
	@Test
	void theParsedTasksKeepTheCapacityUsedMostRecently() {
		LeastRecentlyUsed parsed = new LeastRecentlyUsed(2);
		TaskMetaData first = new TaskMetaData();
		parsed.put("first#1", first);
		parsed.put("second#1", new TaskMetaData());
		TaskMetaData read = parsed.get("first#1");
		parsed.put("third#1", new TaskMetaData());

		assertAll(() -> assertEquals(first, read),
					() -> assertEquals(List.of("first#1", "third#1"), List.copyOf(parsed.keySet())),
					() -> assertTrue(parsed.containsKey("first#1"), "read since it was kept"),
					() -> assertFalse(parsed.containsKey("second#1"), "used least recently"));
	}

	/**
	 * A text filter's {@code like} literal matches only the text: its wildcards and the escape character are escaped,
	 * and the rest is as it was.
	 */
	@Test
	void aTextFilterMatchesOnlyItsText() {
		assertAll(() -> assertEquals("100!% sure", StoredDefinitionStore.likeLiteral("100% sure")),
					() -> assertEquals("a!_b", StoredDefinitionStore.likeLiteral("a_b")),
					() -> assertEquals("wow!!", StoredDefinitionStore.likeLiteral("wow!")),
					() -> assertEquals("plain claim", StoredDefinitionStore.likeLiteral("plain claim")));
	}
}
