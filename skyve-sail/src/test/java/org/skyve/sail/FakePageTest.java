package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.Test;

/**
 * Tests the fake page that the drivers' tests share: which answer a script gets, and that a script no answer matches
 * fails with the script named.
 */
class FakePageTest {
	/** A script that no answer matches fails with a message that names it, and a long script is cut. */
	@Test
	@SuppressWarnings("static-method")
	void anUnansweredScriptFailsNamingIt() {
		FakePage page = new FakePage().script("_sail.settled(", "answer");
		AssertionError e = assertThrows(AssertionError.class, () -> page.run(new Object[] {"return  _sail.unknown(arguments[0])"}));
		AssertionError cut = assertThrows(AssertionError.class, () -> page.run(new Object[] {"x".repeat(200)}));
		assertAll(() -> assertEquals("The page has no answer for the script: return _sail.unknown(arguments[0])", e.getMessage()),
					() -> assertEquals("The page has no answer for the script: " + "x".repeat(80) + "...", cut.getMessage()),
					() -> assertEquals(List.of("return  _sail.unknown(arguments[0])", "x".repeat(200)), page.scripts(), "the failed scripts are recorded"));
	}

	/** A page that ignores the scripts it was not given answers null to them. */
	@Test
	@SuppressWarnings("static-method")
	void aPageThatIgnoresOthersAnswersNull() {
		FakePage page = new FakePage().script("known", "answer").ignoreOthers();
		assertAll(() -> assertEquals("answer", page.run(new Object[] {"a known script"})),
					() -> assertNull(page.run(new Object[] {"another script"})));
	}

	/** The latest answer added whose fragment a script contains answers it, and a script's arguments are passed to the answer without the script. */
	@Test
	@SuppressWarnings("static-method")
	void theLatestMatchingAnswerWins() {
		FakePage page = new FakePage().script("find(", "general")
										.script("_sail.find(", arguments -> "particular " + arguments[0])
										.script("_sail.find(arguments[0], true)", FakePage.inTurn("first", "second"));
		assertAll(() -> assertEquals("general", page.run(new Object[] {"return find(x)"})),
					() -> assertEquals("particular a", page.run(new Object[] {"return _sail.find(arguments[0])", "a"})),
					() -> assertEquals("first", page.run(new Object[] {"return _sail.find(arguments[0], true)"})),
					() -> assertEquals("second", page.run(new Object[] {"return _sail.find(arguments[0], true)"})),
					() -> assertEquals(3, page.ran("_sail.find(")),
					() -> assertTrue(page.ran("find(") == 4));
	}
}
