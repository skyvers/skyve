package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.opentest4j.MultipleFailuresError;
import org.opentest4j.TestAbortedException;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Suite;
import org.skyve.metadata.sail.language.Suite.Evidence;
import org.skyve.metadata.sail.language.Scenario;

import org.skyve.sail.SailSuite.Outcome;
import org.skyve.sail.SailSuite.Summary;

/**
 * Tests the suite engine without a browser: each member is run by a recording runner that fails the members a test
 * names. Settings resolve from given sources only.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // test-only assertions
class SailSuiteTest {
	/** A suite like the admin suite: a bracket, renderer folders, a genuine requirement, a locked member. */
	private static final String SUITE = """
			<suite xmlns="http://www.skyve.org/xml/sail" testStrategy="Verify" evidence="failures">
				<viewRoles user="sail{run}">
					<role>admin.BasicUser</role>
				</viewRoles>
				<setUp file="00-precondition.xml"/>
				<setUp file="00-backup.xml"/>
				<member file="pf/01-session.xml"/>
				<member file="pf/02-users.xml"/>
				<member file="pf/03-uses-users.xml" requires="pf/02-users.xml"/>
				<member file="pf/04-after-03.xml" requires="pf/03-uses-users.xml"/>
				<member file="sc/01-session.xml" lockTestStrategy="true"/>
				<member file="sc/03-security.xml"/>
				<restore file="99-restore.xml" requires="00-precondition.xml 00-backup.xml"/>
			</suite>
			""";

	private final List<String> ran = new ArrayList<>();
	private final List<String> locks = new ArrayList<>();

	/** Returns where a test strategy came from, or "default". */
	private static String strategySource(SailSettings settings) {
		return source(settings, SailSettings.TEST_STRATEGY);
	}

	private static String source(SailSettings settings, String key) {
		SailSettings.Setting setting = settings.setting(key);
		return (setting == null) ? "default" : setting.source().toString();
	}

	private Summary run(Map<String, String> systemProperties, String... failing) {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString(SUITE, "s.suite.xml");
		Set<String> fail = Set.of(failing);
		return SailSuite.of(suite, "s.suite.xml", member -> {
			ran.add(member.path());
			locks.add(member.member().getFile() + '=' + member.lock());
			if (fail.contains(member.path())) {
				throw new AssertionError(member.path() + " failed its step");
			}
		})
		.environment(new SailSettings.Environment(systemProperties, Map.of(), null, Path.of("").toAbsolutePath()))
		.execute();
	}

	@Test
	void everyMemberRunsInOrderWhenAllPass() {
		Summary summary = run(Map.of());
		assertAll(() -> assertEquals(List.of("00-precondition.xml", "00-backup.xml", "pf/01-session.xml", "pf/02-users.xml",
												"pf/03-uses-users.xml", "pf/04-after-03.xml", "sc/01-session.xml",
												"sc/03-security.xml", "99-restore.xml"), ran),
					() -> assertEquals(9, summary.members(Outcome.PASSED).size()),
					() -> assertTrue(summary.describe("s").startsWith("SAIL suite s: 9 passed, 0 failed, 0 skipped\n"), summary.describe("s")));
	}

	/**
	 * A suite's description is printed, a line per paragraph, when it starts and again just before its summary, and its
	 * members' runs see it (for their media pages) while they run, and not after.
	 */
	@Test
	void aSuitesDescriptionIsPrintedAndItsMembersSeeIt() {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString("""
				<suite xmlns="http://www.skyve.org/xml/sail">
					<description>
						The admin module.

						End to end.
					</description>
					<member file="a.xml"/>
				</suite>
				""", "d.suite.xml");
		List<SailMedia.Story> stories = new ArrayList<>();
		PrintStream original = System.out;
		ByteArrayOutputStream captured = new ByteArrayOutputStream();
		try (PrintStream capture = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
			System.setOut(capture);
			SailSuite.of(suite, "d.suite.xml", member -> stories.add(SailMedia.story(new Automation())))
						.environment(new SailSettings.Environment(Map.of(), Map.of(), null, Path.of("").toAbsolutePath()))
						.execute();
		}
		finally {
			System.setOut(original);
		}
		String out = captured.toString(StandardCharsets.UTF_8);
		String lines = "SAIL suite d.suite.xml description: The admin module.\nSAIL suite d.suite.xml description: End to end.\n";
		assertAll(() -> assertTrue(out.startsWith(lines), out),
					() -> assertTrue(out.contains(lines + "SAIL suite d.suite.xml: 1 passed"), "again, just before the summary: " + out),
					() -> assertEquals(List.of(new SailMedia.Story("d.suite.xml", "The admin module.\n\nEnd to end.", null, null)), stories),
					() -> assertNull(SailMedia.story(new Automation()).suite(), "cleared when the suite ends"));
	}

	/** A failed ordinary member does not stop the others; those that require it, directly or not, are skipped. */
	@Test
	void aFailedMemberSkipsOnlyTheMembersThatRequireIt() {
		Summary summary = run(Map.of(), "pf/02-users.xml");
		assertAll(() -> assertEquals(List.of("00-precondition.xml", "00-backup.xml", "pf/01-session.xml", "pf/02-users.xml",
												"sc/01-session.xml", "sc/03-security.xml", "99-restore.xml"), ran),
					() -> assertEquals(List.of("pf/02-users.xml"), summary.members(Outcome.FAILED)),
					() -> assertEquals(List.of("pf/03-uses-users.xml", "pf/04-after-03.xml"), summary.members(Outcome.SKIPPED)),
					() -> assertEquals("requires pf/02-users.xml, which failed", summary.skips().get("pf/03-uses-users.xml")),
					() -> assertEquals("requires pf/03-uses-users.xml, which was skipped", summary.skips().get("pf/04-after-03.xml")),
					() -> assertTrue(summary.describe("s").contains("\n  skipped: pf/04-after-03.xml: requires pf/03-uses-users.xml, which was skipped"),
										summary.describe("s")));
	}

	/**
	 * A failed set-up skips the later set-ups and every ordinary member, and the restore that requires it: there is
	 * nothing of this run's to restore.
	 */
	@Test
	void aFailedSetUpSkipsTheRestOfTheBracketAndTheRestore() {
		Summary summary = run(Map.of(), "00-precondition.xml");
		assertAll(() -> assertEquals(List.of("00-precondition.xml"), ran),
					() -> assertEquals("requires 00-precondition.xml, which failed", summary.skips().get("00-backup.xml")),
					() -> assertEquals("requires 00-precondition.xml, which failed", summary.skips().get("pf/01-session.xml")),
					() -> assertEquals("requires 00-precondition.xml, which failed", summary.skips().get("99-restore.xml")));
	}

	/** The restore runs after failed ordinary members, as long as the bracket passed. */
	@Test
	void theRestoreRunsAfterFailedMembers() {
		Summary summary = run(Map.of(), "pf/01-session.xml", "sc/03-security.xml");
		assertAll(() -> assertEquals("99-restore.xml", ran.get(ran.size() - 1)),
					() -> assertEquals(Outcome.PASSED, summary.outcomes().get("99-restore.xml")),
					() -> assertEquals(List.of("pf/01-session.xml", "sc/03-security.xml"), summary.members(Outcome.FAILED)));
	}

	/** run() fails with every failed member, not only the first. */
	@Test
	void theTestFailsWithEveryFailedMember() {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString(SUITE, "s.suite.xml");
		SailSuite sailSuite = SailSuite.of(suite, "s.suite.xml", member -> {
			if (member.path().endsWith("01-session.xml")) {
				throw new IllegalArgumentException("not a valid script");
			}
		}).environment(SailSettings.Environment.none());
		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, sailSuite::run);
		String eMessage = e.getMessage();
		assertAll(() -> assertEquals(2, e.getFailures().size()),
					() -> assertEquals("SAIL suite s.suite.xml: pf/01-session.xml failed: not a valid script", e.getFailures().get(0).getMessage()),
					() -> assertEquals("SAIL suite s.suite.xml: sc/01-session.xml failed: not a valid script", e.getFailures().get(1).getMessage()),
					() -> assertTrue(eMessage.startsWith("SAIL suite s.suite.xml: 7 passed, 2 failed, 0 skipped"), eMessage));
	}

	/** Runs the suite with members that a step skips or that fail. */
	private static SailSuite skippingSuite(String skipped, String failed) {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString(SUITE, "s.suite.xml");
		return SailSuite.of(suite, "s.suite.xml", member -> {
			if (member.path().equals(skipped)) {
				throw new TestAbortedException("SAIL scenario: " + skipped + " skipped: Offline needs NETWORK_CONDITIONS, which firefox doesn't support");
			}
			if (member.path().equals(failed)) {
				throw new AssertionError(failed + " failed its step");
			}
		}).environment(SailSettings.Environment.none());
	}

	/**
	 * A member that a step skips is skipped, as are the members that require it, and when nothing failed the suite is
	 * skipped too, headed by the summary.
	 */
	@Test
	void aSkippedMemberWithOnlyPassedMembersSkipsTheSuite() {
		SailSuite sailSuite = skippingSuite("pf/02-users.xml", null);
		TestAbortedException e = assertThrows(TestAbortedException.class, sailSuite::run);
		String message = e.getMessage();
		assertAll(() -> assertTrue(message.startsWith("SAIL suite s.suite.xml: 6 passed, 0 failed, 3 skipped\n"), message),
					() -> assertTrue(message.contains("\n  skipped: pf/02-users.xml: SAIL scenario: pf/02-users.xml skipped: Offline needs NETWORK_CONDITIONS"),
										message),
					() -> assertTrue(message.contains("\n  skipped: pf/03-uses-users.xml: requires pf/02-users.xml, which was skipped"), message),
					() -> assertTrue(e.getCause() instanceof TestAbortedException, "the member's skip is the cause"));
	}

	/** A member that a step skips doesn't hide a failed one: the suite fails with the failed member only. */
	@Test
	void aSkippedMemberWithAFailedMemberFailsTheSuite() {
		SailSuite sailSuite = skippingSuite("pf/02-users.xml", "sc/03-security.xml");
		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, sailSuite::run);
		String eMessage = e.getMessage();
		assertAll(() -> assertEquals(1, e.getFailures().size()),
					() -> assertEquals("SAIL suite s.suite.xml: sc/03-security.xml failed: sc/03-security.xml failed its step", e.getFailures().get(0).getMessage()),
					() -> assertTrue(eMessage.startsWith("SAIL suite s.suite.xml: 5 passed, 1 failed, 3 skipped"), eMessage),
					() -> assertTrue(eMessage.contains("\n  skipped: pf/02-users.xml: SAIL scenario: pf/02-users.xml skipped: "), eMessage));
	}

	/**
	 * A choice by path prefix runs those members and the members they require, transitively; the bracket always runs,
	 * and the rest are reported as not chosen.
	 */
	@Test
	void onlyChoosesByPathAndPullsInRequirements() {
		Summary summary = run(Map.of(SailSettings.SUITE_ONLY, "pf/04"));
		assertAll(() -> assertEquals(List.of("00-precondition.xml", "00-backup.xml", "pf/02-users.xml", "pf/03-uses-users.xml",
												"pf/04-after-03.xml", "99-restore.xml"), ran),
					() -> assertEquals(List.of("pf/01-session.xml", "sc/01-session.xml", "sc/03-security.xml"), summary.members(Outcome.NOT_SELECTED)),
					() -> assertEquals(List.of("only [pf/04] chooses [pf/04-after-03.xml], with the members they require: " +
												"[pf/03-uses-users.xml (required by pf/04-after-03.xml), pf/02-users.xml (required by pf/03-uses-users.xml)]"),
										summary.notes()));
	}

	/** A prefix of a member's name chooses it in any folder; a renderer folder chooses all of its members. */
	@Test
	void onlyChoosesByNameOrFolder() {
		run(Map.of(SailSettings.SUITE_ONLY, "01"));
		List<String> byName = new ArrayList<>(ran);
		ran.clear();
		run(Map.of(SailSettings.SUITE_ONLY, "sc/"));
		assertAll(() -> assertEquals(List.of("00-precondition.xml", "00-backup.xml", "pf/01-session.xml", "sc/01-session.xml", "99-restore.xml"), byName),
					() -> assertEquals(List.of("00-precondition.xml", "00-backup.xml", "sc/01-session.xml", "sc/03-security.xml", "99-restore.xml"), ran));
	}

	@Test
	void aChoiceOfNoMemberFails() {
		Map<String, String> only = Map.of(SailSettings.SUITE_ONLY, "07");
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> run(only));
		assertEquals("suite.only=07 (-Dsail.suite.only) chooses no member of SAIL suite s.suite.xml: its members are " +
						"[pf/01-session.xml, pf/02-users.xml, pf/03-uses-users.xml, pf/04-after-03.xml, sc/01-session.xml, sc/03-security.xml]",
						e.getMessage());
	}

	/**
	 * A run's test strategy override is not applied to the locked members (the set-ups, the restore and a member with
	 * lockTestStrategy), and the summary says so for each, naming the override's source.
	 */
	@Test
	void lockedMembersIgnoreAnOverrideAndSaySo() {
		Summary summary = run(Map.of(SailSettings.TEST_STRATEGY, "None"));
		assertAll(() -> assertEquals(List.of("override None from -Dsail.testStrategy not applied to 00-precondition.xml: locked (set-up)",
												"override None from -Dsail.testStrategy not applied to 00-backup.xml: locked (set-up)",
												"override None from -Dsail.testStrategy not applied to sc/01-session.xml: locked (lockTestStrategy)",
												"override None from -Dsail.testStrategy not applied to 99-restore.xml: locked (restore)"),
										summary.notes()),
					() -> assertEquals(List.of("00-precondition.xml=set-up", "00-backup.xml=set-up", "pf/01-session.xml=null",
												"pf/02-users.xml=null", "pf/03-uses-users.xml=null", "pf/04-after-03.xml=null",
												"sc/01-session.xml=lockTestStrategy", "sc/03-security.xml=null", "99-restore.xml=restore"),
										locks));
	}

	/**
	 * A leg's settings: an unlocked member takes the run's override; without one, the suite's default; a locked member
	 * keeps its own strategy (else Assert) and notes the override; the suite's evidence request applies to all.
	 */
	@Test
	void aLegsSettingsTakeTheSuiteDefaultTheOverrideAndTheLock() {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString(SUITE, "s.suite.xml");
		Scenario scenario = new Scenario();
		Automation automation = new Automation();
		scenario.getAutomations().add(automation);
		SailSettings.Environment override = new SailSettings.Environment(Map.of(SailSettings.TEST_STRATEGY, "None"), Map.of(), null,
																		Path.of("").toAbsolutePath());
		SailSettings.Environment none = SailSettings.Environment.none();
		SailScenario.Member ordinary = new SailScenario.Member(suite, "s.suite.xml", suite.getMembers().get(0), null);
		SailScenario.Member locked = new SailScenario.Member(suite, "s.suite.xml", suite.getSetUps().get(0), "set-up");

		SailSettings suiteDefault = SailScenario.legSettings(SailSettings.resolve(none, List.of()), "pf/01-session.xml", scenario, automation, ordinary);
		SailSettings overridden = SailScenario.legSettings(SailSettings.resolve(override, List.of()), "pf/01-session.xml", scenario, automation, ordinary);
		SailSettings kept = SailScenario.legSettings(SailSettings.resolve(override, List.of()), "00-precondition.xml", scenario, automation, locked);
		scenario.setTestStrategy(TestStrategy.Verify);
		SailSettings scenarioDefault = SailScenario.legSettings(SailSettings.resolve(override, List.of()), "00-precondition.xml", scenario, automation, locked)
											.with(SailSettings.automation(null, null));
		assertAll(() -> assertEquals(TestStrategy.Verify, suiteDefault.testStrategy()),
					() -> assertEquals("suite s.suite.xml", strategySource(suiteDefault)),
					() -> assertEquals(Evidence.failures, suiteDefault.evidence()),
					() -> assertEquals(TestStrategy.None, overridden.testStrategy()),
					() -> assertEquals(TestStrategy.Assert, kept.testStrategy()),
					() -> assertEquals("suite s.suite.xml (locked: set-up)", strategySource(kept)),
					() -> assertEquals("suite s.suite.xml", source(kept, SailSettings.EVIDENCE), "only the strategy is locked"),
					() -> assertEquals("testStrategy override None from -Dsail.testStrategy not applied: locked (set-up)",
										kept.describe().get(kept.describe().size() - 1)),
					() -> assertEquals(TestStrategy.Verify, scenarioDefault.testStrategy(), "the lock survives with(): the scenario's own default"),
					() -> assertNull(SailScenario.lockOf(suite, suite.getMembers().get(0))));
	}

	/** Only the locked members that run are noted: a choice leaves out an unchosen locked member's note. */
	@Test
	void onlyTheChosenLockedMembersAreNoted() {
		Summary summary = run(Map.of(SailSettings.TEST_STRATEGY, "None", SailSettings.SUITE_ONLY, "pf/01"));
		assertEquals(List.of("only [pf/01] chooses [pf/01-session.xml]",
								"override None from -Dsail.testStrategy not applied to 00-precondition.xml: locked (set-up)",
								"override None from -Dsail.testStrategy not applied to 00-backup.xml: locked (set-up)",
								"override None from -Dsail.testStrategy not applied to 99-restore.xml: locked (restore)"),
						summary.notes());
	}

	/** A suite loaded with an engine checks that its member files exist before anything runs. */
	@Test
	void aSuiteNamingAMissingMemberFileFailsBeforeAnythingRuns(@TempDir Path folder) throws IOException {
		Files.writeString(folder.resolve("01-here.xml"), "<automation/>");
		Path file = Files.writeString(folder.resolve("s.suite.xml"), """
				<suite xmlns="http://www.skyve.org/xml/sail">
					<member file="01-here.xml"/>
					<member file="pf/02-gone.xml"/>
					<restore file="99-gone.xml"/>
				</suite>
				""");
		SailScenario engine = new SailScenario(new SailViewRoles());
		String path = file.toString();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> SailSuite.file(path, engine));
		assertEquals("SAIL suite " + path + " names member files that do not exist: [pf/02-gone.xml, 99-gone.xml]", e.getMessage());
	}

	/** A test's settings given to an engine-loaded suite are the engine's too, which runs the members. */
	@Test
	void aSuitesSettingsAreItsEnginesToo() {
		SailScenario engine = new SailScenario(new SailViewRoles());
		SailSettings.Code code = SailSettings.code();
		SailSuite.resource("org/skyve/sail/fixtures/plain.suite.xml", engine).settings(code);
		assertSame(code, engine.settings());
	}

	@Test
	void anEntryThatIsNeitherAFileNorAResourceSaysSo() {
		SailScenario engine = new SailScenario(new SailViewRoles());
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> SailSuite.runEntry("no/such/entry.xml", engine));
		assertEquals("no/such/entry.xml is neither a file nor a resource on the test classpath", e.getMessage());
	}

	@AfterEach
	void releaseServer() {
		SailServerLock.releaseAll();
	}

	/**
	 * Gives an engine that starts mock browsers and only records the automations it runs, with the given
	 * registered users' roles, so that suites can be run from files and resources.
	 */
	private static SailScenario engine(List<String> legs) {
		return new SailScenario(new SailViewRoles(),
								(smartClient, configuration, resolved) -> mock(PrimeFacesSelenide.class),
								(automation, browser, run, settings) -> legs.add(automation.getInteractions().get(0).getName()),
								new SailSettings.Environment(Map.of(SailSettings.BASE_URL, "http://localhost:1/sail-suite-test/"), Map.of(), null,
																Path.of("").toAbsolutePath()));
	}

	private static final String MEMBER = "<automation uxui=\"tablet\" userAgentType=\"tablet\" xmlns=\"http://www.skyve.org/xml/sail\">" +
											"<interaction name=\"%s\"><method><comment>a step</comment></method></interaction></automation>";

	/** A user home with no properties file, for the tests that resolve settings from this JVM. */
	@TempDir
	Path emptyHome;

	/**
	 * Runs an entry resolving its settings from this JVM's sources, isolated from the developer's (see {@link JvmSettings}).
	 *
	 * @param entry	the entry
	 * @param engine	the engine that runs it
	 */
	private void runEntry(String entry, SailScenario engine) {
		JvmSettings.isolated(emptyHome, () -> {
			SailSuite.runEntry(entry, engine);
			return null;
		});
	}

	/** A suite file runs its member files, relative to its own folder, and registers its view roles with the engine. */
	@Test
	void anEntryThatIsASuiteFileRunsItsMemberFiles(@TempDir Path folder) throws IOException {
		Files.writeString(folder.resolve("a.xml"), MEMBER.formatted("first"));
		Files.writeString(folder.resolve("b.xml"), MEMBER.formatted("second"));
		Path suite = Files.writeString(folder.resolve("s.suite.xml"), """
				<suite xmlns="http://www.skyve.org/xml/sail">
					<viewRoles user="sail-user"><role>admin.BasicUser</role><role>admin.Other</role></viewRoles>
					<member file="a.xml"/>
					<member file="b.xml"/>
				</suite>
				""");
		List<String> legs = new ArrayList<>();
		SailScenario engine = engine(legs);

		runEntry(suite.toString(), engine);

		assertAll(() -> assertEquals(List.of("first", "second"), legs),
					() -> assertEquals(List.of("admin.BasicUser", "admin.Other"), engine.viewRoles().roleNames("sail-user", "sail-user")));
	}

	@Test
	void anEntryThatIsAScenarioFileRunsItsAutomations(@TempDir Path folder) throws IOException {
		Path scenario = Files.writeString(folder.resolve("w.xml"), "<scenario xmlns=\"http://www.skyve.org/xml/sail\">" +
																		MEMBER.formatted("one").replace(" xmlns=\"http://www.skyve.org/xml/sail\"", "") + "</scenario>");
		List<String> legs = new ArrayList<>();
		runEntry(scenario.toString(), engine(legs));
		assertEquals(List.of("one"), legs);
	}

	/** An entry on the classpath is a suite (its members found in its own folder) or a scenario. */
	@Test
	void anEntryThatIsAResourceRunsAsASuiteOrAsAScenario() {
		List<String> suiteLegs = new ArrayList<>();
		List<String> scenarioLegs = new ArrayList<>();
		runEntry("org/skyve/sail/fixtures/plain.suite.xml", engine(suiteLegs));
		runEntry("org/skyve/sail/fixtures/scenario.xml", engine(scenarioLegs));
		assertAll(() -> assertEquals(5, suiteLegs.size(), suiteLegs.toString()),
					() -> assertEquals(List.of("i"), scenarioLegs));
	}

	/** A suite resource at the top of the classpath finds its members at the top too. */
	@Test
	void aSuiteResourceAtTheTopOfTheClasspathFindsItsMembersThere(@TempDir Path folder) throws IOException {
		Files.writeString(folder.resolve("a.xml"), MEMBER.formatted("top member"));
		Files.writeString(folder.resolve("top.suite.xml"), "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"a.xml\"/></suite>");
		Thread thread = Thread.currentThread();
		ClassLoader original = thread.getContextClassLoader();
		List<String> legs = new ArrayList<>();
		try (java.net.URLClassLoader top = new java.net.URLClassLoader(new java.net.URL[] {folder.toUri().toURL()}, original)) {
			thread.setContextClassLoader(top);
			runEntry("top.suite.xml", engine(legs));
		}
		finally {
			thread.setContextClassLoader(original);
		}
		assertEquals(List.of("top member"), legs);
	}

	/** Two members that a step skips skip the suite, naming the first skip as its cause, when none failed. */
	@Test
	void severalSkippedMembersSkipTheSuiteWithTheFirstSkipAsItsCause() {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString(
				"<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"a.xml\"/><member file=\"b.xml\"/></suite>", "s.suite.xml");
		SailSuite skipping = SailSuite.of(suite, "s.suite.xml", member -> {
			throw new TestAbortedException(member.path() + " skipped");
		}).environment(new SailSettings.Environment(Map.of(), Map.of(), null, Path.of("").toAbsolutePath()));
		TestAbortedException e = assertThrows(TestAbortedException.class, skipping::run);
		assertEquals("a.xml skipped", e.getCause().getMessage());
	}

	/** A member that requires a set-up pulls nothing in for it (the set-ups run anyway), and one already chosen is pulled once. */
	@Test
	void aChosenMembersRequirementsAreAddedOnceAndOnlyWhenTheyAreOrdinaryMembers() {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString("""
				<suite xmlns="http://www.skyve.org/xml/sail">
					<setUp file="00.xml"/>
					<member file="a.xml" requires="00.xml"/>
					<member file="b.xml" requires="a.xml"/>
					<member file="c.xml" requires="a.xml b.xml"/>
					<member file="d.xml"/>
				</suite>
				""", "s.suite.xml");
		List<String> started = new ArrayList<>();
		SailSuite.of(suite, "s.suite.xml", member -> started.add(member.path()))
					.environment(new SailSettings.Environment(Map.of(SailSettings.SUITE_ONLY, "b,c"), Map.of(), null, Path.of("").toAbsolutePath()))
					.execute();
		assertEquals(List.of("00.xml", "a.xml", "b.xml", "c.xml"), started);
	}

	/**
	 * Without a given environment, a suite and the strategy check resolve their settings from this JVM's own sources:
	 * its {@code -D} properties, its environment and the properties file in its home directory. The properties and the
	 * home are isolated here (see {@link JvmSettings}) so that the developer's own are never read.
	 */
	@Test
	void aSuiteWithoutAnEnvironmentResolvesFromThisJvm(@TempDir Path home) throws IOException {
		Suite suite = XMLMetaData.unmarshalSAILSuiteString("<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"a.xml\"/><member file=\"b.xml\"/></suite>", "s.suite.xml");
		Files.writeString(Files.createDirectories(home.resolve(".skyve")).resolve("sail.properties"), "sail.suite.only=b\n");
		List<String> started = new ArrayList<>();
		Summary summary = JvmSettings.isolated(home, () -> SailSuite.of(suite, "s.suite.xml", member -> started.add(member.path())).execute());
		assertAll(() -> assertEquals(List.of("b.xml"), started, "the file's choice applies"),
					() -> assertEquals(1, summary.members(Outcome.PASSED).size()),
					// no test strategy is overridden here, so none is refused
					() -> assertDoesNotThrow(() -> JvmSettings.isolated(home, () -> {
						SailSuite.refuseTestStrategyOverride("The suite");
						return null;
					})));
	}
}
