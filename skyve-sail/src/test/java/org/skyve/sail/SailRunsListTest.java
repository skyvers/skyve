package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.sail.SailRunsList.ListedRun;

/**
 * Tests the list of runs ({@link SailRunsList}) for the runs the media pages tests do not build: a run with no
 * {@value SailMedia#RUN_JSON} or a damaged one, a run outside a session, and units whose legs share no words.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // test-only assertions
class SailRunsListTest {
	private static Map<String, Object> summary(Object... pairs) {
		Map<String, Object> result = new HashMap<>();
		for (int i = 0; i < pairs.length; i += 2) {
			result.put((String) pairs[i], pairs[i + 1]);
		}
		return result;
	}

	private static Path folder(Path base, String name, boolean steps, boolean video) throws IOException {
		Path result = Files.createDirectories(base.resolve(name));
		if (steps) {
			Files.writeString(result.resolve("index.html"), "steps");
		}
		if (video) {
			Files.writeString(result.resolve("player.html"), "video");
		}
		return result;
	}

	@Test
	void aRunWithoutASummaryIsNamedByItsFolderAndNeverFailed(@TempDir Path base) {
		ListedRun run = new ListedRun(base.resolve("20261106-120000-000-B.test"), null);
		assertAll(() -> assertEquals("20261106-120000-000-B.test", run.name()),
					() -> assertEquals("", run.session()),
					() -> assertEquals(0L, run.unit()),
					() -> assertEquals(0L, run.millis()),
					() -> assertEquals(null, run.label()),
					() -> assertEquals(null, run.suite()),
					() -> assertEquals("20261106-120000-000-B.test", run.title()),
					() -> assertFalse(run.failed()));
	}

	@Test
	void aRunWithASummaryReadsItsValues(@TempDir Path base) {
		ListedRun run = new ListedRun(base.resolve("r"), summary("session", "s1", "unit", Integer.valueOf(4), "millis", Long.valueOf(250L),
																"label", "01.xml", "suite", "suite.xml", "title", "A title", "passed", Boolean.FALSE));
		ListedRun passed = new ListedRun(base.resolve("p"), summary("passed", Boolean.TRUE));
		ListedRun noTitle = new ListedRun(base.resolve("n"), summary());
		assertAll(() -> assertEquals("s1", run.session()),
					() -> assertEquals(4L, run.unit()),
					() -> assertEquals(250L, run.millis()),
					() -> assertEquals("01.xml", run.label()),
					() -> assertEquals("suite.xml", run.suite()),
					() -> assertEquals("A title", run.title()),
					() -> assertTrue(run.failed()),
					() -> assertFalse(passed.failed()),
					() -> assertEquals("n", noTitle.title()),
					// a value that is not a number counts as none
					() -> assertEquals(0L, new ListedRun(base.resolve("x"), summary("unit", "four", "millis", "slow")).unit()),
					() -> assertEquals(0L, new ListedRun(base.resolve("x"), summary("unit", "four", "millis", "slow")).millis()));
	}

	@Test
	void aMissingOrDamagedRunJsonLeavesTheRunListedByItsFolder(@TempDir Path base) throws IOException {
		folder(base, "20261106-100000-000-None.test", true, false);
		Path damaged = folder(base, "20261106-110000-000-Damaged.test", false, true);
		Files.writeString(damaged.resolve(SailMedia.RUN_JSON), "{ not json");
		Path good = folder(base, "20261106-120000-000-Good.test", true, true);
		Files.writeString(good.resolve(SailMedia.RUN_JSON), "{\"title\":\"Good run\",\"passed\":true}");
		Files.createDirectories(base.resolve("not-a-run")); // no pages: not a run
		Files.writeString(base.resolve("file.txt"), "not a folder");

		List<ListedRun> runs = SailRunsList.listedRuns(base);

		// runs outside a session come in reverse order of their folders, as the third sort key says
		assertAll(() -> assertEquals(List.of("20261106-120000-000-Good.test", "20261106-110000-000-Damaged.test", "20261106-100000-000-None.test"),
										runs.stream().map(ListedRun::name).toList()),
					() -> assertEquals("Good run", runs.get(0).title()),
					() -> assertEquals(null, runs.get(1).summary(), "the damaged file is shown by its folder"),
					() -> assertEquals(null, runs.get(2).summary()));
	}

	@Test
	void aRunWithoutASummaryIsAnUnknownRowWithItsStartFromTheFolderName(@TempDir Path base) throws IOException {
		ListedRun withPages = new ListedRun(folder(base, "20261106-120102-000-A.test", true, true), null);
		ListedRun unnamed = new ListedRun(folder(base, "odd name", false, false), null);

		String html = SailRunsList.runsIndexHtml(List.of(withPages, unnamed));

		assertAll(() -> assertTrue(html.contains("<td class=\"num\">2026-11-06 12:01:02</td><td><div class=\"summary\">20261106-120102-000-A.test</div></td>"
													+ "<td><span class=\"badge\">unknown</span></td>"), html),
					() -> assertTrue(html.contains("<a class=\"btn\" href=\"20261106-120102-000-A.test/index.html\">Steps</a>"
													+ "<a class=\"btn\" href=\"20261106-120102-000-A.test/player.html\">Video</a>"), html),
					() -> assertTrue(html.contains("<td class=\"num\"></td><td><div class=\"summary\">odd name</div></td>"), "a folder not named by its start: no start"),
					() -> assertTrue(html.contains("2 runs, newest session first"), html),
					() -> assertTrue(html.contains("<h2>Earlier runs"), html));
	}

	@Test
	void aRunOutsideASessionShowsItsFullStartAndASessionRunJustItsTime(@TempDir Path base) throws IOException {
		ListedRun alone = new ListedRun(folder(base, "a", true, false),
										summary("started", "2026-11-05 09:00:00", "test", "T.t", "steps", Integer.valueOf(3), "millis", Long.valueOf(1500L)));
		ListedRun inSession = new ListedRun(folder(base, "b", true, false),
											summary("session", "20261106-115900-000", "started", "2026-11-06 12:00:00", "test", "U.t", "label", "01.xml",
													"failed", Integer.valueOf(2), "passed", Boolean.FALSE));
		ListedRun failedNoSteps = new ListedRun(folder(base, "c", true, false),
												summary("session", "20261106-115900-000", "started", "2026-11-06 12:00:05", "test", "U.t", "label", "01.xml",
														"passed", Boolean.FALSE));

		String html = SailRunsList.runsIndexHtml(List.of(inSession, failedNoSteps, alone), "media/");

		assertAll(() -> assertTrue(html.contains("<td class=\"num\">2026-11-05 09:00:00</td>"), "outside a session: the whole start"),
					() -> assertTrue(html.contains("<td class=\"num\">12:00:00</td>"), "in a session: the time"),
					() -> assertTrue(html.contains("<span class=\"badge fail\">2 failed</span>"), "failed steps counted"),
					() -> assertTrue(html.contains("<span class=\"badge fail\">Failed</span>"), "failed with no failed steps"),
					() -> assertTrue(html.contains("T.t</div>") && html.contains("U.t &middot; 01.xml</div>"), "the test, and the file when there is one"),
					() -> assertTrue(html.contains("<td class=\"num\">1.5 s</td>"), html),
					() -> assertTrue(html.contains("href=\"media/a/index.html\""), "the runs' directory link"),
					() -> assertTrue(html.contains("2 runs &middot; U.t</span> <span class=\"badge fail\">2 failed</span>"), html));
	}

	@Test
	void aUnitIsTitledByTheWordsItsLegsShare() {
		ListedRun one = new ListedRun(Path.of("a"), summary("title", "HM2: office recalls it"));
		ListedRun two = new ListedRun(Path.of("b"), summary("title", "HM2: home lists them"));
		ListedRun differ = new ListedRun(Path.of("c"), summary("title", "Totally other"));
		ListedRun punct = new ListedRun(Path.of("d"), summary("title", "HM2 - office"));
		ListedRun punct2 = new ListedRun(Path.of("e"), summary("title", "HM2 - home"));
		assertAll(() -> assertEquals("HM2", SailRunsList.unitTitle(List.of(one, two)), "the shared words, without trailing punctuation"),
					() -> assertEquals("HM2: office recalls it", SailRunsList.unitTitle(List.of(one, differ)), "nothing shared: the first leg's title"),
					() -> assertEquals("HM2", SailRunsList.unitTitle(List.of(punct, punct2))),
					() -> assertEquals("HM2: office recalls it", SailRunsList.unitTitle(List.of(one))));
	}

	@Test
	void legsOfAUnitAreListedUnderTheUnitAndASuiteAndFileHeading(@TempDir Path base) throws IOException {
		Map<String, Object> common = summary("session", "20261106-115900-000", "suite", "s.xml", "label", "07.xml", "suiteDescription", "Suite words",
												"scenarioDescription", "Scenario words", "description", "Run words", "unit", Long.valueOf(7L));
		Map<String, Object> first = new HashMap<>(common);
		first.putAll(summary("title", "W1 first", "started", "2026-11-06 12:00:00", "passed", Boolean.TRUE));
		Map<String, Object> second = new HashMap<>(common);
		second.putAll(summary("title", "W1 second", "started", "2026-11-06 12:01:00", "passed", Boolean.FALSE));
		Map<String, Object> single = summary("session", "20261106-115900-000", "suite", "s.xml", "label", "08.xml", "title", "Solo", "unit", Long.valueOf(8L),
												"scenarioDescription", "Solo scenario", "started", "2026-11-06 12:02:00");

		String html = SailRunsList.runsIndexHtml(List.of(new ListedRun(folder(base, "r1", true, false), first),
															new ListedRun(folder(base, "r2", true, false), second),
															new ListedRun(folder(base, "r3", true, false), single)));

		assertAll(() -> assertTrue(html.contains("Suite s.xml<div class=\"desc\"><p>Suite words</p></div>"), html),
					() -> assertTrue(html.contains(">07.xml</td>") && html.contains(">08.xml</td>"), "a heading for each suite file"),
					() -> assertTrue(html.contains("<div class=\"summary\">W1</div><div class=\"muted small\">scenario of 2 legs</div>"), html),
					() -> assertTrue(html.contains("<span class=\"leg-no\">leg 1</span>") && html.contains("<span class=\"leg-no\">leg 2</span>"), html),
					() -> assertTrue(html.contains("class=\"unit fail\""), "a failed leg fails its unit"),
					// a scenario of one has no unit heading, so its run shows the scenario's description
					() -> assertTrue(html.contains("Solo</div><div class=\"muted small\">null &middot; 08.xml</div><div class=\"desc\"><p>Solo scenario</p></div>"), html));
	}

	@Test
	void theRunsOrderScriptListsEachRunsPagesAndOutcome(@TempDir Path base) throws IOException {
		ListedRun nothing = new ListedRun(folder(base, "n", false, false), null);
		ListedRun both = new ListedRun(folder(base, "b", true, true), summary("passed", Boolean.FALSE, "title", "T \"q\""));
		String script = SailRunsList.runsOrderScript(List.of(nothing, both));
		assertAll(() -> assertTrue(script.startsWith("window.SAIL_RUNS = [") && script.endsWith("];\n"), script),
					() -> assertTrue(script.contains("\"n\": \"n\"") || script.contains("\"n\":\"n\""), script),
					() -> assertTrue(script.contains("T \\\"q\\\""), script));
	}

	/** A title that is a leg's whole title ends the shared words there, and a unit number is a unit only within its session. */
	@Test
	void aShorterLegTitleEndsTheSharedWordsAndAUnitNumberBelongsToItsSession(@TempDir Path base) throws IOException {
		ListedRun longer = new ListedRun(Path.of("a"), summary("title", "HM2 office recalls it"));
		ListedRun shorter = new ListedRun(Path.of("b"), summary("title", "HM2"));
		Map<String, Object> inFirst = summary("session", "s1", "suite", "s.xml", "label", "01.xml", "title", "One", "unit", Long.valueOf(7L),
												"started", "2026-11-06 12:00:00");
		Map<String, Object> inSecond = summary("session", "s2", "suite", "s.xml", "label", "01.xml", "title", "Two", "unit", Long.valueOf(7L),
												"started", "2026-11-06 12:01:00");
		String html = SailRunsList.runsIndexHtml(List.of(new ListedRun(folder(base, "r1", true, false), inFirst),
															new ListedRun(folder(base, "r2", true, false), inSecond)));
		assertAll(() -> assertEquals("HM2", SailRunsList.unitTitle(List.of(longer, shorter))),
					() -> assertFalse(html.contains("scenario of 2 legs"), "the runs of two sessions are not one unit: " + html));
	}
}
