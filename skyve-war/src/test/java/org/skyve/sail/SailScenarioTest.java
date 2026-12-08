package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.openqa.selenium.WebDriver;
import org.opentest4j.TestAbortedException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.execution.RunState;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Suite;
import org.skyve.metadata.sail.language.SuiteMember;
import org.skyve.metadata.sail.language.Scenario;
import org.skyve.web.UserAgentType;

/**
 * Tests the browser's lifecycle in the scenario engine, without a browser: the browsers are mocks, and each leg only
 * records that it ran. A suite member that passes keeps its browser for the next, unless the suite opts in to a browser
 * per member, which stops it; one that fails stops it; a scenario on its own stops its browser when it ends; a browser
 * that fails to start is never reused.
 */
@SuppressWarnings("java:S5960") // test-only assertions
class SailScenarioTest {
	private static final String AUTOMATION = "<automation uxui=\"tablet\" userAgentType=\"tablet\" xmlns=\"http://www.skyve.org/xml/sail\">" +
												"<interaction name=\"i\"><method><comment>a step</comment></method></interaction></automation>";
	private static final String SMART_CLIENT_AUTOMATION = AUTOMATION.replace("uxui=\"tablet\" userAgentType=\"tablet\"",
																				"uxui=\"desktop\" userAgentType=\"desktop\"");
	private static final Suite SUITE = XMLMetaData.unmarshalSAILSuiteString("<suite xmlns=\"http://www.skyve.org/xml/sail\">" +
																				"<member file=\"a.xml\"/><member file=\"b.xml\"/><member file=\"c.xml\"/>" +
																				"</suite>", "s.suite.xml");

	/** What happened, in order: "start 1", "run 1 a.xml", "stop 1". */
	private final List<String> events = new ArrayList<>();
	private final Map<Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?>, Integer> ids = new IdentityHashMap<>();
	/** The members whose leg fails. */
	private final Set<String> failing = new HashSet<>();
	/** The members whose leg a step skips. */
	private final Set<String> skipping = new HashSet<>();
	/** True while starting a browser fails. */
	private boolean startFails;
	/** The run each leg ran in, in order. */
	private final List<RunState> runs = new ArrayList<>();
	/** True to start fakes that remember their configuration, as a started browser does, instead of mocks. */
	private boolean realSelenides;
	/** What a leg's step does to its browser, e.g. restarts it; or null. */
	private java.util.function.Consumer<Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?>> step;
	/** The member running. */
	private String current;
	/** True for each leg to make a device profile folder of its run, as a {@code StartDevice} step's browser does. */
	private boolean makeProfile;
	/** The root of the device profiles that the legs make. */
	@TempDir
	Path profiles;

	private final SailScenario engine = new SailScenario(new SailViewRoles(),
															(smartClient, configuration, resolved) -> start(smartClient, configuration, resolved),
															(automation, browser, run, settings) -> {
																String which = ids.containsKey(browser) ? String.valueOf(ids.get(browser)) : browser.getClass().getSimpleName();
																events.add("run " + which + ' ' + current);
																runs.add(run);
																if (step != null) {
																	step.accept(browser);
																}
																if (makeProfile) {
																	makeProfile(run, settings);
																}
																if (failing.contains(current)) {
																	throw new AssertionError(current + " failed its step");
																}
																if (skipping.contains(current)) {
																	throw new TestAbortedException(current + " skipped its step");
																}
															},
															new SailSettings.Environment(Map.of(SailSettings.BASE_URL, "http://localhost:1/sail-scenario-test/"),
																							Map.of(), null, Path.of("").toAbsolutePath()));
	private Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?> start(boolean smartClient, BrowserConfiguration configuration, SailSettings resolved) {
		if (startFails) {
			events.add("start fails");
			throw new IllegalStateException("the browser did not start");
		}
		Integer id = Integer.valueOf(ids.size() + 1);
		if (realSelenides) {
			PrimeFacesSelenide fake = new PrimeFacesSelenide() {
				@Override
				public void startBrowser(BrowserConfiguration c, SailSettings r) {
					recordStart(c, r); // what a started browser remembers, without starting one
					events.add("start " + id);
				}

				@Override
				public void stopBrowser() {
					events.add("stop " + id);
				}
			};
			ids.put(fake, id);
			fake.startBrowser(configuration, resolved);
			return fake;
		}
		Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?> result = smartClient ? mock(SmartClientSelenide.class) : mock(PrimeFacesSelenide.class);
		ids.put(result, id);
		doAnswer(i -> {
			events.add("stop " + id);
			return null;
		}).when(result).stopBrowser();
		events.add("start " + id);
		return result;
	}

	/** Makes a device profile folder of a run, where {@code StartDevice} would put it. */
	private static void makeProfile(RunState run, SailSettings settings) {
		try {
			Files.createDirectories(SailProfiles.folder(settings, run.getRunToken(), "phone1"));
		}
		catch (IOException e) {
			throw new UncheckedIOException(e);
		}
	}

	/** Returns the device profile folder of the run of a leg, by the leg's place in the order the legs ran. */
	private Path runFolder(int leg) {
		return profiles.resolve(runs.get(leg).getRunToken() + '-' + ProcessHandle.current().pid());
	}

	private void member(String file) {
		member(file, AUTOMATION);
	}

	private void member(String file, String automation) {
		current = file;
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(automation);
		SuiteMember member = SUITE.getMember(file);
		assertNotNull(member, file);
		engine.runMember(file, scenario, new SailScenario.Member(SUITE, "s.suite.xml", member, null));
	}

	@AfterEach
	@SuppressWarnings("static-method")
	void releaseServer() {
		SailServerLock.releaseAll();
	}

	/** Opting in: a member that passes stops its browser, so the next starts one of its own and finds no state. */
	@Test
	void aMemberThatOptsInStopsItsBrowserWhenItEnds() {
		ownBrowserMember("a.xml");
		ownBrowserMember("b.xml");
		engine.closeBrowser(); // nothing is left to stop
		assertEquals(List.of("start 1", "run 1 a.xml", "stop 1", "start 2", "run 2 b.xml", "stop 2"), events);
	}

	/** Opting in: a failed member stops its browser too. */
	@Test
	void aFailedMemberThatOptsInStopsItsBrowser() {
		failing.add("a.xml");
		current = "a.xml";
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(AUTOMATION);
		SuiteMember a = SUITE.getMember("a.xml");
		assertNotNull(a);
		SailScenario.Member member = new SailScenario.Member(SUITE, "s.suite.xml", a, null);
		assertThrows(AssertionError.class, () -> engine.runMember("a.xml", scenario, member, true));
		assertEquals(List.of("start 1", "run 1 a.xml", "stop 1"), events);
	}

	/** An opted-in member leaves alone a browser that an earlier member of the default kind kept. */
	@Test
	void aMemberThatOptsInDoesNotUseAKeptBrowser() {
		member("a.xml");
		ownBrowserMember("b.xml");
		engine.closeBrowser();
		assertEquals(List.of("start 1", "run 1 a.xml", "start 2", "run 2 b.xml", "stop 2", "stop 1"), events);
	}

	private void ownBrowserMember(String file) {
		current = file;
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(AUTOMATION);
		SuiteMember member = SUITE.getMember(file);
		assertNotNull(member, file);
		engine.runMember(file, scenario, new SailScenario.Member(SUITE, "s.suite.xml", member, null), true);
	}

	private static final List<String> HANDED_ON = List.of("start 1", "stop 1");
	private static final List<String> OWN_BROWSERS = List.of("start 1", "stop 1", "start 2", "stop 2");

	/** Runs a suite of two members on the engine, and returns the browsers started and stopped. */
	private List<String> browsersOfSuite(String resource, boolean optInInCode) {
		SailSettings.Environment environment = new SailSettings.Environment(Map.of(SailSettings.BASE_URL, "http://localhost:1/sail-scenario-test/"),
																			Map.of(), null, Path.of("").toAbsolutePath());
		events.clear();
		ids.clear();
		current = "suite";
		SailSuite suite = SailSuite.resource(resource, engine).environment(environment);
		if (optInInCode) {
			suite.browserPerMember();
		}
		suite.run();
		engine.closeBrowser();
		return browserEvents();
	}

	/** By default a suite hands its browser on. */
	@Test
	void aSuiteHandsItsBrowserOn() {
		assertEquals(HANDED_ON, browsersOfSuite("org/skyve/sail/fixtures/login.suite.xml", false));
	}

	/** The suite's setting in code reaches the engine: each member has its own browser. */
	@Test
	void aSuiteThatOptsInInCodeHasABrowserPerMember() {
		assertEquals(OWN_BROWSERS, browsersOfSuite("org/skyve/sail/fixtures/login.suite.xml", true));
	}

	/** The suite file's {@code browserPerMember="true"} does the same, with no code. */
	@Test
	void aSuiteFileThatOptsInHasABrowserPerMember() {
		assertEquals(OWN_BROWSERS, browsersOfSuite("org/skyve/sail/fixtures/login-attribute.suite.xml", false));
	}

	/** Either turns it on: both asking is the same as one. */
	@Test
	void aSuiteFileAndCodeThatBothOptInHaveABrowserPerMember() {
		assertEquals(OWN_BROWSERS, browsersOfSuite("org/skyve/sail/fixtures/login-attribute.suite.xml", true));
	}

	/** The browsers started and stopped, without the legs run in them. */
	private List<String> browserEvents() {
		return events.stream().filter(event -> ! event.startsWith("run ")).toList();
	}

	@Test
	void aPassedMemberKeepsItsBrowserForTheNextUntilTheSuiteCloses() {
		member("a.xml");
		member("b.xml");
		engine.closeBrowser();
		engine.closeBrowser(); // nothing is left to stop
		assertEquals(List.of("start 1", "run 1 a.xml", "run 1 b.xml", "stop 1"), events);
	}

	@Test
	void aFailedMembersBrowserIsStoppedAndTheNextStartsItsOwn() {
		failing.add("a.xml");
		assertThrows(AssertionError.class, () -> member("a.xml"));
		member("b.xml");
		engine.closeBrowser();
		assertEquals(List.of("start 1", "run 1 a.xml", "stop 1", "start 2", "run 2 b.xml", "stop 2"), events);
	}

	@Test
	void aScenarioOnItsOwnStopsItsBrowserWhenItEnds() {
		current = "w.xml";
		engine.runScenario("w.xml", XMLMetaData.unmarshalSAILScenarioString(AUTOMATION));
		engine.closeBrowser();
		assertEquals(List.of("start 1", "run 1 w.xml", "stop 1"), events);
	}

	/**
	 * A scenario of several files is described by its files' scenario descriptions, each once, in order, while its legs
	 * run; and by none once it ends.
	 */
	@Test
	void aScenarioOfSeveralFilesIsDescribedByEachFilesDescriptionOnce() {
		String first = "<scenario xmlns=\"http://www.skyve.org/xml/sail\"><description>First.</description>" + AUTOMATION + "</scenario>";
		String second = first.replace("First.", "Second.");
		List<String> seen = new ArrayList<>();
		step = browser -> seen.add(SailMedia.story(new Automation()).scenarioDescription());
		PrintStream original = System.out;
		ByteArrayOutputStream captured = new ByteArrayOutputStream();
		try (PrintStream capture = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
			System.setOut(capture);
			engine.runStrings(first, AUTOMATION, second, first);
		}
		finally {
			System.setOut(original);
		}
		engine.closeBrowser();
		String out = captured.toString(StandardCharsets.UTF_8);
		assertAll(() -> assertEquals(Collections.nCopies(4, "First.\n\nSecond."), seen),
					() -> assertTrue(out.startsWith("SAIL scenario description: First.\nSAIL scenario description: Second.\n"),
										"a line per paragraph, before the first leg: " + out),
					() -> assertEquals(2, out.split("SAIL scenario description: ", -1).length - 1, "once: " + out),
					() -> assertNull(SailMedia.story(new Automation()).scenarioDescription(), "cleared when the scenario ends"));
	}

	/** A leg that a step skips makes the scenario skipped, not failed, naming the leg; and its browser is stopped. */
	@Test
	void aSkippedLegSkipsTheScenarioAndStopsItsBrowser() {
		current = "w.xml";
		skipping.add("w.xml");
		TestAbortedException e = assertThrows(TestAbortedException.class, () -> engine.runStrings(AUTOMATION));
		engine.closeBrowser(); // nothing is left to stop
		assertAll(() -> assertEquals("SAIL scenario: script 1 skipped: w.xml skipped its step", e.getMessage()),
					() -> assertEquals("w.xml skipped its step", e.getCause().getMessage(), "the skip is the cause"),
					() -> assertEquals(List.of("start 1", "run 1 w.xml", "stop 1"), events));
	}

	/**
	 * When the next member needs another browser and it fails to start, the old one has been stopped and nothing is
	 * kept: the member after that starts a browser of its own.
	 */
	@Test
	void aBrowserThatFailsToStartIsNeverReused() {
		member("a.xml");
		Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?> first = ids.keySet().iterator().next();
		when(first.browserChange(any(), any())).thenReturn("headless true -> false");
		startFails = true;
		assertThrows(IllegalStateException.class, () -> member("b.xml"));
		startFails = false;
		member("c.xml");
		engine.closeBrowser();
		assertEquals(List.of("start 1", "run 1 a.xml", "stop 1", "start fails", "start 2", "run 2 c.xml", "stop 2"), events);
	}

	/** When carrying on with the kept browser fails (a new timeout cannot be applied), that browser is stopped. */
	@Test
	void aKeptBrowserThatCannotTakeTheNextMembersSettingsIsStopped() {
		member("a.xml");
		Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?> first = ids.keySet().iterator().next();
		doThrow(new IllegalStateException("the browser has gone")).when(first).useSettings(any(), any());
		assertThrows(IllegalStateException.class, () -> member("b.xml"));
		engine.closeBrowser();
		assertEquals(List.of("start 1", "run 1 a.xml", "stop 1"), events);
	}

	/** Each call is a run of its own, so the run token differs between calls, unless the runner shares its run. */
	@Test
	void callsShareARunOnlyWhenTheRunnerIsToldTo() {
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(AUTOMATION);
		current = "w.xml";
		engine.runScenario("w.xml", scenario);
		engine.runScenario("w.xml", scenario);
		RunState first = runs.get(0);
		RunState second = runs.get(1);
		assertNotSame(first, second, "without sharing, each call has its own run");
		engine.shareRunAcrossCalls();
		engine.runScenario("w.xml", scenario);
		engine.runScenario("w.xml", scenario);
		member("a.xml");
		assertAll(() -> assertEquals(5, runs.size()),
					() -> assertSame(runs.get(2), runs.get(3), "a shared run is the same in the next call"),
					() -> assertSame(runs.get(2), runs.get(4), "and in a suite member"),
					() -> assertNotSame(first, runs.get(2), "it is not one of the earlier runs"));
		engine.closeBrowser();
	}

	/**
	 * A step that restarts the leg's browser on another device leaves the Selenide with that device: the next leg that
	 * asks for it reuses the browser, and one that asks for the first device stops it and starts another.
	 */
	@Test
	void aLegAfterAStepThatRestartedTheBrowserComparesWithTheRestartedDevice() {
		realSelenides = true;
		BrowserConfiguration a = new BrowserConfiguration().profile(Path.of("target", "a"));
		BrowserConfiguration b = new BrowserConfiguration().profile(Path.of("target", "b"));
		// the leg wanting a profile is the one that runs: leg 1 wants a, 2 wants b, 3 wants a
		engine.browser(UserAgentType.tablet, () -> (runs.isEmpty() || (runs.size() == 2)) ? a : b);
		step = browser -> {
			if (runs.size() == 1) { // the first leg's step restarts its browser on b
				SailSettings legSettings = java.util.Objects.requireNonNull(browser.getSettings()); // the engine's test environment, which b would not resolve
				browser.stopBrowser();
				browser.startBrowser(b, legSettings);
			}
		};
		current = "w.xml";
		Scenario threeLegs = XMLMetaData.unmarshalSAILScenarioString("<scenario xmlns=\"http://www.skyve.org/xml/sail\">" +
																		AUTOMATION.replace(" xmlns=\"http://www.skyve.org/xml/sail\"", "").repeat(3) +
																		"</scenario>");

		engine.runScenario("w.xml", threeLegs);

		assertEquals(List.of("start 1", "run 1 w.xml", "stop 1", "start 1", "run 1 w.xml",
								"stop 1", "start 2", "run 2 w.xml", "stop 2"),
						events);
	}

	/** A SmartClient member drives the PrimeFaces member's browser through SmartClient's Selenide, and stops it at the end. */
	@Test
	void aSmartClientMemberDrivesTheBrowserThatAPrimeFacesMemberLeft() {
		member("a.xml");
		Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?> first = ids.keySet().iterator().next();
		WebDriver driver = mock(WebDriver.class, RETURNS_DEEP_STUBS);
		first.driver = driver;
		member("b.xml", SMART_CLIENT_AUTOMATION);
		engine.closeBrowser();
		assertEquals(List.of("start 1", "run 1 a.xml", "run SmartClientSelenide b.xml"), events);
		verify(driver).quit();
	}

	/** A scenario run after a suite member on the same engine carries on in the kept browser, then stops it. */
	@Test
	void aScenarioAfterASuiteMemberUsesItsBrowserThenStopsIt() {
		member("a.xml");
		current = "w.xml";
		engine.runScenario("w.xml", XMLMetaData.unmarshalSAILScenarioString(AUTOMATION));
		engine.closeBrowser();
		assertEquals(List.of("start 1", "run 1 a.xml", "run 1 w.xml", "stop 1"), events);
	}

	/** A load run that stops during a scenario: no further leg starts, so no new browser either. */
	@Test
	void aStoppingEngineStartsNoFurtherLeg() {
		current = "w.xml";
		engine.stopWhen(() -> ! events.isEmpty() && events.get(events.size() - 1).startsWith("run")); // stops after a leg ran
		Scenario twoLegs = XMLMetaData.unmarshalSAILScenarioString("<scenario xmlns=\"http://www.skyve.org/xml/sail\">" +
																		AUTOMATION.replace(" xmlns=\"http://www.skyve.org/xml/sail\"", "").repeat(2) +
																		"</scenario>");

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> engine.runScenario("w.xml", twoLegs));

		assertEquals("SAIL scenario: w.xml automation 2 of 2 did not start: the run is stopping", e.getMessage());
		assertEquals(List.of("start 1", "run 1 w.xml", "stop 1"), events);
	}

	/** A load run that stops during a suite: its remaining members are skipped, and start no browser. */
	@Test
	void aStoppingEngineSkipsASuitesRemainingMembers() {
		engine.stopWhen(() -> events.stream().anyMatch(event -> event.startsWith("run")));
		SailSuite suite = SailSuite.resource("org/skyve/sail/fixtures/plain.suite.xml", engine)
									.environment(new SailSettings.Environment(Map.of(), Map.of(), null, Path.of("").toAbsolutePath()));

		SailSuite.Summary summary = suite.execute();

		assertEquals(List.of("start 1", "run 1 null", "stop 1"), events, "one member ran");
		assertEquals(4, summary.members(SailSuite.Outcome.SKIPPED).size(), summary.describe("kitchensink"));
		assertEquals(List.of("the run is stopping"), summary.skips().values().stream().distinct().toList());
	}

	/** A run of its own ends its device profiles when its call returns: a passed run's are deleted, a failed run's kept. */
	@Test
	void aRunOfItsOwnEndsItsProfilesWhenItsCallReturns() {
		engine.settings().profiles(profiles);
		makeProfile = true;
		current = "w.xml";
		engine.runStrings(AUTOMATION);
		failing.add("w.xml");
		assertThrows(AssertionError.class, () -> engine.runStrings(AUTOMATION));
		assertAll(() -> assertFalse(Files.exists(runFolder(0)), "the passed run's folder is deleted"),
					() -> assertTrue(Files.isDirectory(runFolder(1).resolve("phone1")), "the failed run's folder is kept"));
	}

	/** A shared run's device profiles survive from call to call, and are deleted when the scenario closes after passing calls. */
	@Test
	void aSharedRunsProfilesSurviveItsCallsAndAreDeletedOnClose() {
		engine.settings().profiles(profiles);
		makeProfile = true;
		current = "w.xml";
		SailScenario shared = engine.shareRunAcrossCalls();
		boolean kept;
		boolean keptAgain;
		try {
			shared.runStrings(AUTOMATION);
			kept = Files.isDirectory(runFolder(0).resolve("phone1"));
			shared.runStrings(AUTOMATION);
			keptAgain = Files.isDirectory(runFolder(1).resolve("phone1"));
		}
		finally {
			shared.close();
		}
		assertAll(() -> assertSame(runs.get(0), runs.get(1), "one run"),
					() -> assertTrue(kept, "kept after the first call"),
					() -> assertTrue(keptAgain, "kept after the second call"),
					() -> assertFalse(Files.exists(runFolder(0)), "deleted on close"));
	}

	/** A shared run with a call that failed keeps its device profiles when the scenario closes. */
	@Test
	void aSharedRunWithAFailedCallKeepsItsProfilesOnClose() {
		engine.settings().profiles(profiles);
		makeProfile = true;
		current = "w.xml";
		SailScenario shared = engine.shareRunAcrossCalls();
		try {
			shared.runStrings(AUTOMATION);
			failing.add("w.xml");
			assertThrows(AssertionError.class, () -> shared.runStrings(AUTOMATION));
			failing.clear();
			shared.runStrings(AUTOMATION);
		}
		finally {
			shared.close();
		}
		assertTrue(Files.isDirectory(runFolder(0).resolve("phone1")), "kept on close: a call failed");
	}

	/**
	 * Sharing a run again ends the run shared so far, as closing would: a failed one keeps its device profiles and a
	 * passed one deletes them. After the close no run is shared, so the next call is a run of its own.
	 */
	@Test
	void sharingARunAgainEndsTheRunSharedSoFar() {
		engine.settings().profiles(profiles);
		makeProfile = true;
		current = "w.xml";
		engine.shareRunAcrossCalls();
		failing.add("w.xml");
		assertThrows(AssertionError.class, () -> engine.runStrings(AUTOMATION));
		failing.clear();
		engine.shareRunAcrossCalls();
		boolean failedKept = Files.isDirectory(runFolder(0).resolve("phone1"));
		engine.runStrings(AUTOMATION);
		engine.shareRunAcrossCalls();
		boolean passedDeleted = ! Files.exists(runFolder(1));
		engine.runStrings(AUTOMATION);
		engine.close();
		engine.runStrings(AUTOMATION);
		assertAll(() -> assertTrue(failedKept, "the first shared run failed: kept when the second began"),
					() -> assertTrue(passedDeleted, "the second passed: deleted when the third began"),
					() -> assertNotSame(runs.get(0), runs.get(1), "a new run each time"),
					() -> assertFalse(Files.exists(runFolder(2)), "the third deleted on close"),
					() -> assertNotSame(runs.get(2), runs.get(3), "after the close, a run of its own"),
					() -> assertFalse(Files.exists(runFolder(3)), "which ended when its call returned"));
	}

	/** Sharing a run stops a browser a suite member left open, as closing does, so no run ends under a live browser. */
	@Test
	void sharingARunStopsAKeptBrowser() {
		member("a.xml");
		engine.shareRunAcrossCalls();
		List<String> afterSharing = List.copyOf(events);
		engine.close();
		assertEquals(List.of("start 1", "run 1 a.xml", "stop 1"), afterSharing);
	}

	/**
	 * A suite member that passes keeps its browser for the next member, so its device profiles end only when that
	 * browser stops; a member with a browser of its own ends them when it ends.
	 */
	@Test
	void aPassedMembersProfilesWaitForTheBrowserItKept() {
		engine.settings().profiles(profiles);
		makeProfile = true;
		member("a.xml");
		boolean whileKept = Files.isDirectory(runFolder(0).resolve("phone1"));
		member("b.xml");
		boolean whileStillKept = Files.isDirectory(runFolder(0).resolve("phone1"));
		ownBrowserMember("c.xml");
		boolean ownEnded = ! Files.exists(runFolder(2));
		boolean keptStill = Files.isDirectory(runFolder(1).resolve("phone1"));
		engine.close();
		assertAll(() -> assertTrue(whileKept, "a.xml's folder while its browser is kept"),
					() -> assertTrue(whileStillKept, "and while b.xml carries on in it"),
					() -> assertTrue(ownEnded, "c.xml, with a browser of its own, ends its folder when it ends"),
					() -> assertTrue(keptStill, "b.xml's folder while its browser is kept"),
					() -> assertFalse(Files.exists(runFolder(0)), "a.xml's folder once the kept browser stops"),
					() -> assertFalse(Files.exists(runFolder(1)), "b.xml's folder too"),
					() -> assertEquals(List.of("start 1", "run 1 a.xml", "run 1 b.xml", "start 2", "run 2 c.xml", "stop 2", "stop 1"), events));
	}

	/** A PrimeFaces member drives the browser that a SmartClient member left, through PrimeFaces' Selenide, and stops it at the end. */
	@Test
	void aPrimeFacesMemberDrivesTheBrowserThatASmartClientMemberLeft() {
		member("a.xml", SMART_CLIENT_AUTOMATION);
		Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?> first = ids.keySet().iterator().next();
		WebDriver driver = mock(WebDriver.class, RETURNS_DEEP_STUBS);
		first.driver = driver;
		member("b.xml");
		engine.closeBrowser();
		assertAll(() -> assertEquals(List.of("start 1", "run 1 a.xml", "run PrimeFacesSelenide b.xml"), events),
					() -> verify(driver).quit());
	}

	/** The default browser is Chrome, with a device's user agent (and for a phone, its window) for a tablet or a phone. */
	@Test
	@SuppressWarnings("static-method")
	void theDefaultBrowserFollowsTheUserAgentType() {
		BrowserConfiguration desktop = SailScenario.defaultBrowser(UserAgentType.desktop);
		BrowserConfiguration tablet = SailScenario.defaultBrowser(UserAgentType.tablet);
		BrowserConfiguration phone = SailScenario.defaultBrowser(UserAgentType.phone);
		assertAll(() -> assertNull(desktop.getUserAgentString()),
					() -> assertNull(desktop.getResolution()),
					() -> assertEquals(Devices.ipad.userAgentString, tablet.getUserAgentString()),
					() -> assertNull(tablet.getResolution()),
					() -> assertEquals(Devices.iphone.userAgentString, phone.getUserAgentString()),
					() -> assertEquals(Devices.iphone.resolution, phone.getResolution()));
	}

	/** Scripts in files run in order, each as a scenario (or a single automation). */
	@Test
	void scriptFilesRunInOrder(@TempDir Path directory) throws IOException {
		Path first = Files.writeString(directory.resolve("first.xml"), AUTOMATION);
		Path second = Files.writeString(directory.resolve("second.xml"),
										"<scenario xmlns=\"http://www.skyve.org/xml/sail\">" + AUTOMATION.replace(" xmlns=\"http://www.skyve.org/xml/sail\"", "") + "</scenario>");
		current = "files";

		engine.runFiles(first.toString(), second.toString());
		engine.closeBrowser();

		assertEquals(List.of("start 1", "run 1 files", "run 1 files", "stop 1"), events);
	}

	/** A script that is not on the classpath fails with its name, and one that cannot be read says so. */
	@Test
	@SuppressWarnings("static-method")
	void aResourceThatIsMissingOrUnreadableFailsNamingIt() {
		ClassLoader original = Thread.currentThread().getContextClassLoader();
		try {
			IllegalArgumentException missing = assertThrows(IllegalArgumentException.class, () -> SailScenario.resource("sail/not/there.xml"));
			Thread.currentThread().setContextClassLoader(new ClassLoader(original) {
				@Override
				@SuppressWarnings("resource") // the stream is the test's stand-in for an unreadable resource, closed by the reader
				public java.io.InputStream getResourceAsStream(String name) {
					return new java.io.InputStream() {
						@Override
						public int read() throws IOException {
							throw new IOException("disk on fire");
						}
					};
				}
			});
			IllegalArgumentException unreadable = assertThrows(IllegalArgumentException.class, () -> SailScenario.resource("sail/broken.xml"));
			assertAll(() -> assertEquals("SAIL resource sail/not/there.xml is not on the test classpath", missing.getMessage()),
						() -> assertEquals("Could not read resource sail/broken.xml", unreadable.getMessage()),
						() -> assertEquals("disk on fire", unreadable.getCause().getMessage()));
		}
		finally {
			Thread.currentThread().setContextClassLoader(original);
		}
	}

	@Test
	void aScenarioWithNoAutomationFails() {
		Scenario empty = new Scenario();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> engine.runScenario("empty.xml", empty));
		assertAll(() -> assertEquals("A SAIL scenario needs at least one automation", e.getMessage()),
					() -> assertEquals(List.of(), events, "no browser started"));
	}

	/** Scripts on the classpath run in order, each as a scenario. */
	@Test
	void scriptResourcesRunInOrder() {
		current = "resources";

		engine.runResources("org/skyve/sail/fixtures/scenario.xml", "org/skyve/sail/fixtures/scenario.xml");
		engine.closeBrowser();

		assertEquals(List.of("start 1", "run 1 resources", "run 1 resources", "stop 1"), events);
	}

	/**
	 * The default leg runner runs the automation in the leg's browser as a user with every role, with the settings
	 * given, and puts the test's user back, for a SmartClient leg and a PrimeFaces one.
	 */
	@Test
	@SuppressWarnings({"unchecked", "static-method"})
	void theDefaultLegRunnerRunsTheAutomationInTheLegsBrowserAndPutsTheTestUserBack() throws ReflectiveOperationException {
		SailViewRolesTest.Fixture fixture = new SailViewRolesTest.Fixture();
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		List<org.skyve.metadata.user.User> users = new ArrayList<>();
		org.skyve.metadata.user.User[] signedIn = {fixture.testUser};
		when(persistence.getUser()).thenAnswer(i -> signedIn[0]);
		doAnswer(i -> {
			signedIn[0] = i.getArgument(0);
			users.add(signedIn[0]);
			return null;
		}).when(persistence).setUser(any());
		java.lang.reflect.Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		ThreadLocal<AbstractPersistence> local = (ThreadLocal<AbstractPersistence>) field.get(null);
		AbstractPersistence previous = local.get();
		local.set(persistence);
		try {
			java.lang.reflect.Method execute = SailScenario.class.getDeclaredMethod("execute", Automation.class, Selenide.class, RunState.class, SailSettings.class);
			execute.setAccessible(true);
			SailScenario scenario = new SailScenario(new SailViewRoles());
			SailSettings settings = SailSettings.resolve(SailSettings.Environment.none(), List.of());
			SmartClientSelenide smartClient = mock(SmartClientSelenide.class);
			PrimeFacesSelenide primeFaces = mock(PrimeFacesSelenide.class);
			execute.invoke(scenario, XMLMetaData.unmarshalSAILString(SMART_CLIENT_AUTOMATION), smartClient, new RunState(), settings);
			execute.invoke(scenario, XMLMetaData.unmarshalSAILString(AUTOMATION), primeFaces, new RunState(), settings);
			assertAll(() -> verify(smartClient).trace("a step"),
						() -> verify(primeFaces).trace("a step"),
						() -> assertEquals(4, users.size(), "every role in, the test user back, twice"),
						() -> assertSame(fixture.testUser, users.get(1)),
						() -> assertSame(fixture.testUser, users.get(3)),
						() -> assertNotSame(fixture.testUser, users.get(0)));
		}
		finally {
			if (previous == null) {
				local.remove();
			}
			else {
				local.set(previous);
			}
		}
	}
}
