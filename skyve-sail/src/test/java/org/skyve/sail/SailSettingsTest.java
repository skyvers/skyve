package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Suite.Evidence;

import org.skyve.sail.BrowserConfiguration.Browsers;
import org.skyve.sail.SailSettings.Environment;
import org.skyve.sail.SailSettings.KeepMedia;
import org.skyve.sail.SailSettings.Layer;
import org.skyve.sail.SailSettings.Level;
import org.skyve.sail.SailSettings.Setting;

/**
 * Tests the resolution of SAIL settings: the precedence of every level, environment variable names, the properties
 * file, validation, masking and the code level. The system properties, environment and home directory are given to
 * each resolution, so no test changes the JVM's own.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // test-only assertions
class SailSettingsTest {
	@TempDir
	Path directory;

	private final Map<String, String> system = new HashMap<>();
	private final Map<String, String> env = new HashMap<>();

	private SailSettings resolve(Layer... layers) {
		return SailSettings.resolve(new Environment(system, env, directory.resolve("home"), directory), List.of(layers));
	}

	private Path userFile(String content) throws IOException {
		Path file = directory.resolve("home").resolve(".skyve").resolve("sail.properties");
		Files.createDirectories(file.getParent());
		return Files.writeString(file, content);
	}

	/** Returns where a setting came from, or "default". */
	private static String source(SailSettings settings, String key) {
		Setting setting = settings.setting(key);
		return (setting == null) ? "default" : setting.source().toString();
	}

	/** Returns the level a setting came from. */
	private static Level level(SailSettings settings, String key) {
		Setting setting = settings.setting(key);
		return (setting == null) ? Level.DEFAULT : setting.source().level();
	}

	/** Returns the level a run override came from, or null if there is none. */
	private static Level overrideLevel(SailSettings settings, String key) {
		Setting setting = settings.runOverride(key);
		return (setting == null) ? null : setting.source().level();
	}

	@Test
	void theDefaultsApplyWhenNothingIsSet() {
		SailSettings settings = resolve();
		assertAll(() -> assertNull(settings.baseUrl()),
					() -> assertTrue(settings.headless()),
					() -> assertEquals(Browsers.chrome, settings.browser()),
					() -> assertEquals(Duration.ofSeconds(30), settings.timeout()),
					() -> assertNull(settings.testStrategy()),
					() -> assertNull(settings.failureDir()),
					() -> assertNull(settings.snapshotDir()),
					() -> assertFalse(settings.snapshotSource()),
					() -> assertNull(settings.videoDir()),
					() -> assertEquals(Evidence.none, settings.evidence()),
					() -> assertEquals(KeepMedia.ALL, settings.keepMedia()),
					() -> assertEquals(List.of(), settings.suiteOnly()),
					() -> assertEquals(List.of(), settings.run()),
					() -> assertEquals(Map.of(), settings.variables()),
					() -> assertEquals(List.of(), settings.ignored()),
					() -> assertEquals(List.of(), settings.describe()));
	}

	/**
	 * Each run level is set, then the highest is taken away in turn: -D, then the environment, then code, then the
	 * properties file, then the default.
	 */
	@Test
	void theRunLevelsTakePrecedenceInOrder() throws IOException {
		userFile("sail.timeoutSeconds=4\n");
		SailSettings.Code code = SailSettings.code().timeoutSeconds(3);
		env.put("SAIL_TIMEOUT_SECONDS", "2");
		system.put(SailSettings.TIMEOUT_SECONDS, "1");
		List<String> sources = new ArrayList<>();
		List<Long> seconds = new ArrayList<>();
		for (int i = 0; i < 5; i++) {
			SailSettings settings = resolve(code.layer());
			sources.add(source(settings, SailSettings.TIMEOUT_SECONDS));
			seconds.add(Long.valueOf(settings.timeout().toSeconds()));
			switch (i) {
				case 0 -> system.clear();
				case 1 -> env.clear();
				case 2 -> code.set(SailSettings.TIMEOUT_SECONDS, null);
				case 3 -> Files.delete(directory.resolve("home/.skyve/sail.properties"));
				default -> {
					// the default is left
				}
			}
		}
		String file = directory.resolve("home/.skyve/sail.properties").toString();
		assertAll(() -> assertEquals(List.of("-Dsail.timeoutSeconds", "SAIL_TIMEOUT_SECONDS", "code", file, "default"), sources),
					() -> assertEquals(List.of(Long.valueOf(1), Long.valueOf(2), Long.valueOf(3), Long.valueOf(4), Long.valueOf(30)), seconds));
	}

	/**
	 * Of the script levels, the automation's own strategy beats its workflow's default, which beats its suite's; the
	 * properties file (a run level) beats them all.
	 */
	@Test
	void theInnermostScriptLevelWinsAndTheRunBeatsTheScripts() throws IOException {
		Layer suite = SailSettings.suite("s.xml", TestStrategy.None, Evidence.video);
		Layer workflow = SailSettings.workflow("w.xml", TestStrategy.Verify);
		Layer automation = SailSettings.automation("a.xml", TestStrategy.Assert);
		SailSettings all = resolve(suite, workflow, automation);
		SailSettings noAutomation = resolve(suite, workflow, SailSettings.automation("a.xml", null));
		SailSettings suiteOnly = resolve(suite);
		userFile("sail.testStrategy=verify\nsail.evidence=snapshots\n");
		SailSettings file = resolve(suite, workflow, automation);
		assertAll(() -> assertEquals(TestStrategy.Assert, all.testStrategy()),
					() -> assertEquals("automation a.xml", source(all, SailSettings.TEST_STRATEGY)),
					() -> assertEquals(Level.AUTOMATION, level(all, SailSettings.TEST_STRATEGY)),
					() -> assertNull(all.runOverride(SailSettings.TEST_STRATEGY), "a script's strategy is not an override"),
					() -> assertEquals(Evidence.video, all.evidence()),
					() -> assertEquals(TestStrategy.Verify, noAutomation.testStrategy()),
					() -> assertEquals("workflow w.xml", source(noAutomation, SailSettings.TEST_STRATEGY)),
					() -> assertEquals(TestStrategy.None, suiteOnly.testStrategy()),
					() -> assertEquals("suite s.xml", source(suiteOnly, SailSettings.TEST_STRATEGY)),
					() -> assertEquals(TestStrategy.Verify, file.testStrategy()),
					() -> assertEquals(Level.FILE, overrideLevel(file, SailSettings.TEST_STRATEGY)),
					() -> assertEquals(Evidence.snapshots, file.evidence()));
	}

	/**
	 * The test's code beats the properties file, which beats a browser configuration's own values (an IT's boilerplate),
	 * so that the file and a test's settings() can both choose the browser.
	 */
	@Test
	void aTestsCodeAndTheFileBeatABrowserConfigurationsOwnValues() throws IOException {
		userFile("sail.headless=true\n");
		SailSettings.Code test = SailSettings.code().browser(Browsers.firefox);
		SailSettings.Code configuration = SailSettings.code().browser(Browsers.edge).headless(false).timeoutSeconds(7);
		SailSettings settings = resolve(test.layer(), configuration.layer(Level.CONFIGURATION, "BrowserConfiguration"));
		String file = directory.resolve("home/.skyve/sail.properties").toString();
		assertAll(() -> assertEquals(Browsers.firefox, settings.browser()),
					() -> assertEquals("code", source(settings, SailSettings.BROWSER)),
					() -> assertTrue(settings.headless()),
					() -> assertEquals(file, source(settings, SailSettings.HEADLESS)),
					() -> assertEquals(Duration.ofSeconds(7), settings.timeout()),
					() -> assertEquals(Level.CONFIGURATION, level(settings, SailSettings.TIMEOUT_SECONDS)));
	}

	@Test
	void aBrowserConfigurationResolvesTheTestsSettingsBeforeItsOwn() {
		BrowserConfiguration configuration = new BrowserConfiguration().browser(Browsers.edge);
		Environment sources = new Environment(system, env, null, directory);
		Browsers own = configuration.resolve(sources).browser();
		configuration.settings(SailSettings.code().browser(Browsers.safari));
		assertAll(() -> assertEquals(Browsers.edge, own),
					() -> assertEquals(Browsers.safari, configuration.resolve(sources).browser()));
	}

	/** A fixed configuration (a deployed-environment test's browser) resolves only its own values: no SAIL setting moves it. */
	@Test
	void aFixedBrowserConfigurationIgnoresEverySailSetting() throws IOException {
		userFile("sail.baseUrl=http://file.test/skyve/\nsail.headless=false\n");
		env.put("SAIL_BASE_URL", "http://env.test/skyve/");
		system.put(SailSettings.BROWSER, "firefox");
		BrowserConfiguration configuration = new BrowserConfiguration().fixed().baseUrl("https://deployed.test/app/")
										.settings(SailSettings.code().baseUrl("http://code.test/skyve/"));
		SailSettings settings = configuration.resolve(new Environment(system, env, directory.resolve("home"), directory));
		assertAll(() -> assertEquals("https://deployed.test/app/", settings.baseUrl()),
					() -> assertEquals("BrowserConfiguration", source(settings, SailSettings.BASE_URL)),
					() -> assertTrue(settings.headless()),
					() -> assertEquals(Browsers.chrome, settings.browser()),
					() -> assertEquals(List.of(), settings.describe().stream().filter(line -> ! line.startsWith("baseUrl=")).toList()));
	}

	@Test
	void environmentVariablesAreSailAndTheUpperSnakeCaseOfTheKey() {
		assertAll(() -> assertEquals("SAIL_BASE_URL", SailSettings.environmentName(SailSettings.BASE_URL)),
					() -> assertEquals("SAIL_TIMEOUT_SECONDS", SailSettings.environmentName(SailSettings.TIMEOUT_SECONDS)),
					() -> assertEquals("SAIL_SUITE_ONLY", SailSettings.environmentName(SailSettings.SUITE_ONLY)),
					() -> assertEquals("SAIL_KEEP_MEDIA", SailSettings.environmentName(SailSettings.KEEP_MEDIA)),
					() -> assertEquals("SAIL_PROPERTIES", SailSettings.environmentName(SailSettings.PROPERTIES)),
					() -> assertEquals("SAIL_VAR_PASSWORD", SailSettings.environmentName(SailSettings.VAR_PREFIX + "password")),
					() -> assertEquals("SAIL_VAR_ADMIN_PASSWORD", SailSettings.environmentName(SailSettings.VAR_PREFIX + "adminPassword")),
					() -> assertEquals("SAIL_THING2_NEXT", SailSettings.environmentName("sail.thing2Next"), "a capital after a digit starts a word"),
					() -> assertEquals("SAIL_URL", SailSettings.environmentName("sail.URL"), "capitals together are one word"));
	}

	/**
	 * An environment variable sets its key; a variable's name comes from another source that names it, or else is the
	 * lower camel case of the environment variable's.
	 */
	@Test
	void environmentVariablesSetTheirKeysAndVariables() {
		env.put("SAIL_BASE_URL", "http://localhost:8520/skyve/");
		env.put("SAIL_SUITE_ONLY", "03, 04");
		env.put("SAIL_VAR_ADMIN_PASSWORD", "camel");
		env.put("SAIL_VAR_USER_NAME", "snake");
		env.put("SAIL_UNKNOWN", "ignored");
		env.put("PATH", "/bin");
		SailSettings settings = resolve(SailSettings.code().variable("user_name", "code").layer());
		assertAll(() -> assertEquals("http://localhost:8520/skyve/", settings.baseUrl()),
					() -> assertEquals("SAIL_BASE_URL", source(settings, SailSettings.BASE_URL)),
					() -> assertEquals(List.of("03", "04"), settings.suiteOnly()),
					() -> assertEquals(Map.of("adminPassword", "camel", "user_name", "snake"), settings.variables()),
					() -> assertEquals("SAIL_VAR_USER_NAME", source(settings, SailSettings.VAR_PREFIX + "user_name")));
	}

	/** sail.* and SAIL_* names that are not settings are ignored, and listed, except those other SAIL code reads. */
	@Test
	void namesThatAreNotSettingsAreIgnoredAndListed() {
		system.put("sail.recording", "true");
		system.put("sail.personas", "/tmp/p.tsv");
		system.put("sail.timeoutSecs", "5");
		env.put("SAIL_PERSONA_PASSWORD", "x");
		env.put("SAIL_HEADLES", "false");
		SailSettings settings = resolve();
		assertAll(() -> assertEquals(List.of(), settings.describe()),
					() -> assertEquals(List.of("-Dsail.timeoutSecs", "SAIL_HEADLES"), settings.ignored()));
	}

	/** A blank value counts as not set, for variables too: a lower level's value stays. */
	@Test
	void blankValuesCountAsNotSet() {
		system.put(SailSettings.VAR_PREFIX + "password", "");
		system.put(SailSettings.HEADLESS, " ");
		SailSettings settings = resolve(SailSettings.code().variable("password", "from-code").headless(false).layer());
		assertAll(() -> assertEquals(Map.of("password", "from-code"), settings.variables()),
					() -> assertEquals("code", source(settings, SailSettings.VAR_PREFIX + "password")),
					() -> assertFalse(settings.headless()));
	}

	/** An environment variable binds to a variable that only the properties file names. */
	@Test
	void anEnvironmentVariableBindsToAVariableTheFileNames() throws IOException {
		userFile("sail.var.admin_password=from-file\n");
		env.put("SAIL_VAR_ADMIN_PASSWORD", "from-env");
		SailSettings settings = resolve();
		assertAll(() -> assertEquals(Map.of("admin_password", "from-env"), settings.variables()),
					() -> assertEquals("SAIL_VAR_ADMIN_PASSWORD", source(settings, SailSettings.VAR_PREFIX + "admin_password")));
	}

	@Test
	void anEnvironmentHidesItsVariablesWhenShown() {
		system.put(SailSettings.VAR_PREFIX + "password", "secret-d");
		env.put("SAIL_VAR_TOKEN", "secret-env");
		env.put("SAIL_HEADLESS", "false");
		String shown = new Environment(system, env, null, directory).toString();
		assertAll(() -> assertFalse(shown.contains("secret"), shown),
					() -> assertTrue(shown.contains("SAIL_HEADLESS=false"), shown),
					() -> assertTrue(shown.contains("sail.var.password=********"), shown));
	}

	@Test
	void directoriesAreNormalisedAgainstTheWorkingDirectory() {
		SailSettings settings = resolve(SailSettings.code().failureDir(Path.of("a/../b/./c")).layer());
		assertEquals(directory.resolve("b/c"), settings.failureDir());
	}

	/** Device profiles go under target/sail-profiles unless sail.profiles names another folder. */
	@Test
	void theProfilesFolderDefaultsUnderTheWorkingDirectory() {
		SailSettings defaulted = resolve();
		SailSettings set = resolve(SailSettings.code().profiles(Path.of("p/../profiles")).layer());
		env.put("SAIL_PROFILES", "/tmp/lane2");
		SailSettings fromEnvironment = resolve();
		assertAll(() -> assertEquals(directory.resolve("target/sail-profiles"), defaulted.profiles(), "the default"),
					() -> assertEquals(directory.resolve("profiles"), set.profiles(), "set in code, normalised"),
					() -> assertEquals(Path.of("/tmp/lane2"), fromEnvironment.profiles(), "SAIL_PROFILES"));
	}

	/** A failed run keeps its device profiles and a later run sweeps them after 12 hours, unless set otherwise. */
	@Test
	void theProfilesAreKeptForFailedRunsForTwelveHoursUnlessSet() {
		SailSettings defaulted = resolve();
		SailSettings set = resolve(SailSettings.code().profilesKeep(SailSettings.KeepProfiles.ALL).profilesKeepHours(2).layer());
		env.put("SAIL_PROFILES_KEEP", "None");
		env.put("SAIL_PROFILES_KEEP_HOURS", "48");
		SailSettings fromEnvironment = resolve();
		env.clear();
		Layer invalid = SailSettings.code().set(SailSettings.PROFILES_KEEP, "passed").set(SailSettings.PROFILES_KEEP_HOURS, "0").layer();
		String message = assertThrows(IllegalArgumentException.class, () -> resolve(invalid)).getMessage();
		assertAll(() -> assertEquals(SailSettings.KeepProfiles.FAILED, defaulted.profilesKeep(), "the default keep"),
					() -> assertEquals(12, defaulted.profilesKeepHours(), "the default hours"),
					() -> assertEquals(SailSettings.KeepProfiles.ALL, set.profilesKeep(), "keep set in code"),
					() -> assertEquals(2, set.profilesKeepHours(), "hours set in code"),
					() -> assertEquals(SailSettings.KeepProfiles.NONE, fromEnvironment.profilesKeep(), "SAIL_PROFILES_KEEP, in any case"),
					() -> assertEquals(48, fromEnvironment.profilesKeepHours(), "SAIL_PROFILES_KEEP_HOURS"),
					() -> assertTrue(message.contains("sail.profiles.keep=passed (code): use one of failed, all, none"), message),
					() -> assertTrue(message.contains("sail.profiles.keepHours=0 (code): use a whole number above 0"), message));
	}

	@Test
	void theUserPropertiesFileIsReadFromTheHomeDirectory() throws IOException {
		Path file = userFile("sail.headless=false\nsail.var.password=secret\n");
		SailSettings settings = resolve();
		assertAll(() -> assertFalse(settings.headless()),
					() -> assertEquals(file.toString(), source(settings, SailSettings.HEADLESS)),
					() -> assertEquals(Map.of("password", "secret"), settings.variables()));
	}

	/** -D, the environment or code can name another file, which replaces the one in the home directory. */
	@Test
	void aNamedPropertiesFileReplacesTheUsersOne() throws IOException {
		userFile("sail.headless=false\n");
		Path named = Files.writeString(directory.resolve("ci.properties"), "sail.timeoutSeconds=90\n");
		SailSettings fromCode = resolve(SailSettings.code().properties(Path.of("ci.properties")).layer());
		env.put("SAIL_PROPERTIES", named.toString());
		SailSettings fromEnvironment = resolve();
		assertAll(() -> assertEquals(named.toString(), source(fromCode, SailSettings.TIMEOUT_SECONDS)),
					() -> assertEquals(Duration.ofSeconds(90), fromCode.timeout()),
					() -> assertTrue(fromCode.headless(), "the user's file is not read"),
					() -> assertEquals(named.toString(), source(fromEnvironment, SailSettings.TIMEOUT_SECONDS)),
					() -> assertEquals("SAIL_PROPERTIES", source(fromEnvironment, SailSettings.PROPERTIES)));
	}

	@Test
	void aMissingNamedPropertiesFileFails() {
		system.put(SailSettings.PROPERTIES, "no-such.properties");
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve);
		assertEquals("Invalid SAIL setting: sail.properties=no-such.properties (-Dsail.properties): there is no such file", e.getMessage());
	}

	@Test
	void aPropertiesFileWithAKeyThatIsNotASettingFails() throws IOException {
		Path file = userFile("sail.timeoutSecs=5\nsail.headless=true\nsail.properties=other\n");
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve);
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.startsWith("The SAIL properties file " + file +
																" has keys that are not SAIL settings: [sail.properties, sail.timeoutSecs]"), eMessage),
					() -> assertTrue(eMessage.contains("sail.timeoutSeconds"), "lists the valid keys: " + eMessage));
	}

	/** Every invalid value is listed, each with its key, value, source and the valid values. */
	@Test
	void invalidValuesFailWithTheirKeySourceAndValidValues() throws IOException {
		system.put(SailSettings.TIMEOUT_SECONDS, "soon");
		env.put("SAIL_HEADLESS", "yes");
		userFile("sail.browser=opera\n");
		SailSettings.Code code = SailSettings.code().set(SailSettings.TEST_STRATEGY, "Check").set(SailSettings.EVIDENCE, "some")
										.set(SailSettings.KEEP_MEDIA, "passed").baseUrl("localhost:8080").set(SailSettings.SUITE_ONLY, " , ");
		Layer layer = code.layer();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> resolve(layer));
		String file = directory.resolve("home/.skyve/sail.properties").toString();
		assertEquals("Invalid SAIL settings:\n" +
						"  sail.baseUrl=localhost:8080 (code): use an http or https URL ending in /, such as http://localhost:8080/skyve/\n" +
						"  sail.headless=yes (SAIL_HEADLESS): use true or false\n" +
						"  sail.browser=opera (" + file + "): use one of chrome, firefox, safari, edge (in any case)\n" +
						"  sail.timeoutSeconds=soon (-Dsail.timeoutSeconds): use a whole number of seconds above 0\n" +
						"  sail.testStrategy=Check (code): use one of Assert, Verify, None (in any case)\n" +
						"  sail.evidence=some (code): use one of none, failures, snapshots, video, all (in any case)\n" +
						"  sail.keepMedia=passed (code): use one of all, failed (in any case)\n" +
						"  sail.suite.only=, (code): use a comma-separated list",
						e.getMessage());
	}

	@Test
	void oneInvalidValueFailsOnOneLine() {
		system.put(SailSettings.TIMEOUT_SECONDS, "0");
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve);
		assertEquals("Invalid SAIL setting: sail.timeoutSeconds=0 (-Dsail.timeoutSeconds): use a whole number of seconds above 0", e.getMessage());
	}

	@Test
	void valuesIgnoreCaseAndSpaces() {
		system.put(SailSettings.TEST_STRATEGY, " verify ");
		system.put(SailSettings.BROWSER, "FireFox");
		system.put(SailSettings.HEADLESS, "FALSE");
		system.put(SailSettings.EVIDENCE, "Video");
		SailSettings settings = resolve();
		assertAll(() -> assertEquals(TestStrategy.Verify, settings.testStrategy()),
					() -> assertEquals(Browsers.firefox, settings.browser()),
					() -> assertFalse(settings.headless()),
					() -> assertEquals(Evidence.video, settings.evidence()));
	}

	@Test
	void codeCanSetEveryOption() {
		SailSettings settings = resolve(SailSettings.code()
												.baseUrl("https://example.test/skyve/")
												.headless(false)
												.browser(Browsers.edge)
												.timeoutSeconds(60)
												.testStrategy(TestStrategy.None)
												.failureDir(Path.of("f"))
												.snapshotDir(Path.of("s"))
												.snapshotSource(true)
												.videoDir(Path.of("/v"))
												.evidence(Evidence.all)
												.keepMedia(KeepMedia.FAILED)
												.suiteOnly("03", "04")
												.run("a.xml", "b.xml")
												.variable("password", "x")
												.layer());
		assertAll(() -> assertEquals("https://example.test/skyve/", settings.baseUrl()),
					() -> assertFalse(settings.headless()),
					() -> assertEquals(Browsers.edge, settings.browser()),
					() -> assertEquals(Duration.ofSeconds(60), settings.timeout()),
					() -> assertEquals(TestStrategy.None, settings.testStrategy()),
					() -> assertEquals(Level.CODE, overrideLevel(settings, SailSettings.TEST_STRATEGY)),
					() -> assertEquals(directory.resolve("f"), settings.failureDir()),
					() -> assertEquals(directory.resolve("s"), settings.snapshotDir()),
					() -> assertTrue(settings.snapshotSource()),
					() -> assertEquals(Path.of("/v"), settings.videoDir()),
					() -> assertEquals(Evidence.all, settings.evidence()),
					() -> assertEquals(KeepMedia.FAILED, settings.keepMedia()),
					() -> assertEquals(List.of("03", "04"), settings.suiteOnly()),
					() -> assertEquals(List.of("a.xml", "b.xml"), settings.run()),
					() -> assertEquals(Map.of("password", "x"), settings.variables()));
	}

	@Test
	void codeRefusesAKeyThatIsNotASetting() {
		SailSettings.Code code = SailSettings.code();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> code.set("sail.timeoutSecs", "5"));
		String eMessage = e.getMessage();
		assertTrue(eMessage.startsWith("sail.timeoutSecs is not a SAIL setting: use one of [sail.baseUrl,"), eMessage);
	}

	/** A variable set in code is overridden by -D, and the description hides every variable's value. */
	@Test
	void variablesFollowThePrecedenceAndAreMasked() {
		system.put(SailSettings.VAR_PREFIX + "password", "from-d");
		SailSettings settings = resolve(SailSettings.code().variable("password", "from-code").variable("user", "u").layer());
		List<String> described = settings.describe();
		assertAll(() -> assertEquals(Map.of("password", "from-d", "user", "u"), settings.variables()),
					() -> assertEquals(List.of("var.password=******** (-Dsail.var.password)", "var.user=******** (code)"), described),
					() -> assertFalse(described.toString().contains("from-d"), described.toString()),
					() -> assertEquals("var.user=******** (code)", String.valueOf(settings.setting(SailSettings.VAR_PREFIX + "user"))));
	}

	/** The description lists only what does not come from a default, with each source, in key order. */
	@Test
	void theDescriptionListsTheSettingsThatAreNotDefaultsWithTheirSources() {
		system.put(SailSettings.TEST_STRATEGY, "Verify");
		env.put("SAIL_BASE_URL", "http://localhost:8520/skyve/");
		SailSettings settings = resolve(SailSettings.code().headless(false).layer(), SailSettings.automation(null, TestStrategy.Assert));
		assertEquals(List.of("baseUrl=http://localhost:8520/skyve/ (SAIL_BASE_URL)",
								"headless=false (code)",
								"testStrategy=Verify (-Dsail.testStrategy)"),
						settings.describe());
	}

	/** An evidence request turns on the kinds it names in target/sail; a directory that is set wins, and turns its kind on. */
	@Test
	void anEvidenceRequestUsesTheDefaultDirectoriesUnlessOneIsSet() {
		SailSettings all = resolve(SailSettings.suite("s.xml", null, Evidence.all));
		SailSettings failures = resolve(SailSettings.code().evidence(Evidence.failures).videoDir(Path.of("v")).layer());
		SailSettings snapshots = resolve(SailSettings.code().evidence(Evidence.snapshots).layer());
		Path media = directory.resolve("target/sail/media");
		assertAll(() -> assertEquals(directory.resolve("target/sail/failures"), all.failureDir()),
					() -> assertEquals(media, all.snapshotDir()),
					() -> assertEquals(media, all.videoDir()),
					() -> assertEquals(List.of("evidence=all (suite s.xml)",
												"failureDir=" + directory.resolve("target/sail/failures") + " (evidence, suite s.xml)",
												"snapshotDir=" + media + " (evidence, suite s.xml)",
												"videoDir=" + media + " (evidence, suite s.xml)"),
										all.describe()),
					() -> assertEquals(directory.resolve("target/sail/failures"), failures.failureDir()),
					() -> assertNull(failures.snapshotDir()),
					() -> assertEquals(directory.resolve("v"), failures.videoDir(), "a directory that is set turns its kind on"),
					() -> assertEquals(media, snapshots.snapshotDir()),
					() -> assertNull(snapshots.videoDir()));
	}

	/** The default media directory's list of runs is in target/sail, above it; a directory that is set keeps its own. */
	@Test
	void theDefaultMediaDirectorysListIsInTheFolderAboveIt() {
		SailSettings all = resolve(SailSettings.suite("s.xml", null, Evidence.all));
		SailSettings set = resolve(SailSettings.code().snapshotDir(Path.of("shots")).layer());
		assertAll(() -> assertEquals(directory.resolve("target/sail"), all.runsListDir(all.snapshotDir())),
					() -> assertEquals(directory.resolve("shots"), set.runsListDir(set.snapshotDir())),
					() -> assertEquals(directory.resolve("target/sail"), set.runsListDir(directory.resolve("target/sail/media")),
										"set to the default directory, it is the default directory"));
	}

	@Test
	void withAddsLayersToTheSameSources() {
		system.put(SailSettings.TIMEOUT_SECONDS, "5");
		SailSettings settings = resolve().with(SailSettings.automation("a.xml", TestStrategy.Verify));
		assertAll(() -> assertEquals(TestStrategy.Verify, settings.testStrategy()),
					() -> assertEquals(Duration.ofSeconds(5), settings.timeout()));
	}

	@Test
	void aSuiteRefusesACodeOverrideOfTheTestStrategyNamingItsSource() {
		SailSettings settings = resolve(SailSettings.code().testStrategy(TestStrategy.None).layer());
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> SailSuite.refuseTestStrategyOverride("The suite", settings));
		assertEquals("The suite runs with its scripts' own test strategies: unset sail.testStrategy (it is None, from code)", e.getMessage());
	}

	@Test
	void aSuiteAcceptsAScriptsOwnTestStrategy() {
		SailSettings settings = resolve(SailSettings.automation("a.xml", TestStrategy.None));
		assertDoesNotThrow(() -> SailSuite.refuseTestStrategyOverride("The suite", settings));
	}

	/**
	 * The lock that keeps a suite's set-ups on their scripts' own test strategy keeps the run's override that it did
	 * not apply, and the description says so.
	 */
	@Test
	void aLockedStrategyKeepsTheOverrideItDidNotApply() {
		SailSettings settings = resolve(SailSettings.code().testStrategy(TestStrategy.None).layer());
		SailSettings locked = settings.lockTestStrategy("set-up");
		Setting ignored = java.util.Objects.requireNonNull(locked.ignoredOverride());
		assertAll(() -> assertNull(settings.ignoredOverride(), "not locked: nothing was ignored"),
					() -> assertEquals("None", ignored.value()),
					() -> assertEquals(Level.CODE, ignored.source().level()),
					() -> assertNull(locked.setting(SailSettings.TEST_STRATEGY), "the run's override does not apply"),
					() -> assertTrue(locked.describe().contains("testStrategy override None from code not applied: locked (set-up)"), locked.describe().toString()));
	}

	@Test
	void anEnvironmentNameCanComeFromAShortKeyAndSplitsBeforeALetterAfterADigit() {
		assertAll(() -> assertEquals("SAIL_TIMEOUT", SailSettings.environmentName("timeout")),
					() -> assertEquals("SAIL_MAX2_PAGES", SailSettings.environmentName("sail.max2Pages")),
					() -> assertEquals("SAIL_LOAD_MAX_P95", SailSettings.environmentName(SailSettings.LOAD_MAX_P95)));
	}

	/** A variable's name from its environment variable ignores a leading underscore and capitalises after others. */
	@Test
	void anEnvironmentVariablesNameIsTheLowerCamelCaseOfItsSuffix() {
		env.put("SAIL_VAR__LEADING", "a");
		env.put("SAIL_VAR_SOME__WORD_X", "b");
		env.put("SAIL_VAR_", "nothing after the prefix");
		SailSettings settings = resolve();
		assertEquals(Map.of("leading", "a", "someWordX", "b"), settings.variables());
	}

	@Test
	void aKeyIsASettingOrAVariableWithAName() {
		assertAll(() -> assertTrue(SailSettings.isSettingKey(SailSettings.BASE_URL)),
					() -> assertTrue(SailSettings.isSettingKey(SailSettings.VAR_PREFIX + "password")),
					() -> assertFalse(SailSettings.isSettingKey(SailSettings.VAR_PREFIX)),
					() -> assertFalse(SailSettings.isSettingKey("sail.timeoutSecs")),
					() -> assertFalse(SailSettings.isSettingKey("other")));
	}

	@Test
	void aNamedPropertiesFileThatIsNotAPathFails() {
		system.put(SailSettings.PROPERTIES, "a\0b");
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve);
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("sail.properties=a\0b") && eMessage.contains("use a file path (Nul character not allowed"), eMessage);
	}

	/** A properties file that cannot be read (here, it is not UTF-8, which the reader refuses) fails naming it, whoever runs the test. */
	@Test
	void aPropertiesFileThatCannotBeReadFailsNamingIt() throws IOException {
		Path file = userFile("");
		Files.write(file, new byte[] {(byte) 0xFF, (byte) 0xFE, '=', (byte) 0xC3});
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve);
		assertAll(() -> assertEquals("Could not read the SAIL properties file " + file, e.getMessage()),
					() -> assertTrue(e.getCause() instanceof IOException));
	}

	@Test
	void aBaseUrlWithAnInvalidHostOrNoHostFails() {
		for (String value : List.of("http://exa mple/skyve/", "http:///skyve/", "ftp://host/skyve/", "host/skyve/")) {
			system.put(SailSettings.BASE_URL, value);
			IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve, value);
			assertEquals("Invalid SAIL setting: sail.baseUrl=" + value + " (-Dsail.baseUrl): use an http or https URL ending in /, such as http://localhost:8080/skyve/",
							e.getMessage());
		}
	}

	@Test
	void aPercentageMustBeANumberFromZeroToOneHundred() {
		for (String value : List.of("lots", "101", "-1")) {
			system.put(SailSettings.LOAD_MAX_FAILURE_RATE, value);
			IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve, value);
			String eMessage = e.getMessage();
			assertTrue(eMessage.endsWith("use a percentage from 0 to 100, such as 2.5"), eMessage);
		}
		system.put(SailSettings.LOAD_MAX_FAILURE_RATE, "2.5");
		assertEquals(2.5, resolve().loadMaxFailureRate());
	}

	@Test
	void aDirectoryThatIsNotAPathFails() {
		system.put(SailSettings.FAILURE_DIR, "a\0b");
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, this::resolve);
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("sail.failureDir=a\0b") && eMessage.contains("use a directory path (Nul character not allowed"), eMessage);
	}

	@Test
	void theBaseUrlIsRequiredAndTheErrorNamesEverywhereItCanBeSet() {
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> resolve().requireBaseUrl());
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("-Dsail.baseUrl="), eMessage),
					() -> assertTrue(eMessage.contains("SAIL_BASE_URL"), eMessage),
					() -> assertTrue(eMessage.contains("disposable server"), eMessage));
	}

	/** Directories that are set are described as set, not as the defaults an evidence request would use. */
	@Test
	void anEvidenceRequestWithEveryDirectorySetDescribesThemAsSet() {
		SailSettings settings = resolve(SailSettings.code().evidence(Evidence.all).failureDir(Path.of("f")).snapshotDir(Path.of("s")).videoDir(Path.of("v")).layer());
		List<String> described = settings.describe();
		assertAll(() -> assertTrue(described.contains("evidence=all (code)"), described.toString()),
					() -> assertTrue(described.contains("failureDir=f (code)"), described.toString()),
					() -> assertTrue(described.contains("snapshotDir=s (code)"), described.toString()),
					() -> assertTrue(described.contains("videoDir=v (code)"), described.toString()),
					() -> assertEquals(4, described.size(), described.toString()));
	}

	/**
	 * The real sources of a JVM: its {@code -D} properties, its environment variables and its home directory's properties
	 * file, with a {@code -D} beating the environment, and the environment beating the file. Run in a JVM of its own,
	 * so that this one's sources are not touched.
	 */
	@Test
	void aJvmsOwnSourcesResolveInPrecedenceOrder() throws Exception {
		Path home = Files.createDirectories(directory.resolve("probe-home").resolve(".skyve"));
		Files.writeString(home.resolve("sail.properties"), "sail.baseUrl=http://file/skyve/\nsail.browser=firefox\nsail.headless=false\nsail.var.fromFile=f\n");
		String java = Path.of(System.getProperty("java.home"), "bin", "java").toString();
		ProcessBuilder builder = new ProcessBuilder(java, "-Duser.home=" + directory.resolve("probe-home"), "-Dsail.headless=true", "-Dsail.var.fromProperty=p",
														"-cp", System.getProperty("java.class.path"), SailSettingsEnvironmentProbe.class.getName());
		builder.environment().keySet().removeIf(name -> name.startsWith("SAIL_"));
		builder.environment().put("SAIL_BASE_URL", "http://env/skyve/");
		builder.environment().put("SAIL_VAR_FROM_ENV", "e");
		builder.environment().put("SAIL_HEADLESS", "false");
		builder.redirectErrorStream(true);
		Process process = builder.start();
		String output;
		try (BufferedReader reader = new BufferedReader(new InputStreamReader(process.getInputStream(), StandardCharsets.UTF_8))) {
			output = String.join("\n", reader.lines().toList());
		}
		assertTrue(process.waitFor(60, TimeUnit.SECONDS), "the probe JVM did not finish: " + output);
		assertAll(() -> assertEquals(0, process.exitValue(), output),
					() -> assertTrue(output.contains("baseUrl=http://env/skyve/"), "the environment beats the file: " + output),
					() -> assertTrue(output.contains("headless=true"), "-D beats the environment: " + output),
					() -> assertTrue(output.contains("browser=firefox"), "the file applies when nothing above sets it: " + output),
					() -> assertTrue(output.contains("variables={fromEnv=e, fromFile=f, fromProperty=p}"), output));
	}

	/** A negative duration, and a zero one where zero is not allowed, are refused, and blanks in a list are left out. */
	@Test
	void aNegativeDurationIsRefusedAndTheBlanksOfAListAreLeftOut() {
		Layer negative = SailSettings.code().set(SailSettings.LOAD_RAMP_UP, "PT-5S").layer();
		Layer zero = SailSettings.code().set(SailSettings.LOAD_DURATION, "0s").layer();
		IllegalArgumentException refused = assertThrows(IllegalArgumentException.class, () -> resolve(negative));
		String refusedMessage = refused.getMessage();
		IllegalArgumentException none = assertThrows(IllegalArgumentException.class, () -> resolve(zero));
		String noneMessage = none.getMessage();
		SailSettings listed = resolve(SailSettings.code().set(SailSettings.SUITE_ONLY, " a.xml, ,b.xml ").layer());
		assertAll(() -> assertTrue(refusedMessage.contains("use a duration of 0 or more such as 30s"), refusedMessage),
					() -> assertTrue(noneMessage.contains("use a duration above 0 such as 30s"), noneMessage),
					() -> assertEquals(List.of("a.xml", "b.xml"), listed.suiteOnly()));
	}

	/** An evidence request keeps snapshots, or video, or both. */
	@Test
	void anEvidenceRequestKeepsSnapshotsVideoOrBoth() {
		assertAll(() -> assertTrue(SailSettings.keepsSnapshots(Evidence.snapshots)),
					() -> assertTrue(SailSettings.keepsSnapshots(Evidence.all)),
					() -> assertFalse(SailSettings.keepsSnapshots(Evidence.video)),
					() -> assertTrue(SailSettings.keepsVideo(Evidence.video)),
					() -> assertTrue(SailSettings.keepsVideo(Evidence.all)),
					() -> assertFalse(SailSettings.keepsVideo(Evidence.snapshots)),
					() -> assertFalse(SailSettings.keepsVideo(Evidence.none)));
	}
}
