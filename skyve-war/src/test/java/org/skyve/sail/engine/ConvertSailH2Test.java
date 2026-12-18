package org.skyve.sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.io.UncheckedIOException;
import java.lang.management.ManagementFactory;
import java.net.URISyntaxException;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.CORE;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Interaction;
import org.skyve.metadata.sail.language.Procedure;
import org.skyve.metadata.sail.language.Scenario;

import jakarta.annotation.Nullable;
import util.AbstractH2Test;

/**
 * Tests the SAIL-to-task conversion outside a server (decision 181), which the command line ({@link ConvertSail#main})
 * and the {@code convertSail} goal run: over the kitchen-sink and converters suites it writes each part's task draft and
 * a report of every step; it refuses a missing script and a script that does not parse, naming the file and the line,
 * before writing anything; and the command line refuses bad arguments with its exit code, and converts in a JVM of its
 * own, booting the repository and a user.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class ConvertSailH2Test extends AbstractH2Test {
	/** A report line of a step: two spaces, the procedure and step number, the step's name, its result. */
	private static final Pattern REPORT_STEP = Pattern.compile("  [^#]+#[0-9]+ [a-zA-Z]+: .*");
	private static final String KITCHEN_SINK = "sail/kitchenSink/kitchensink.suite.xml";
	private static final String CONVERTERS = "sail/kitchenSink/converters.suite.xml";
	/** A short member of the kitchen sink suite, whose draft validates. */
	private static final String FIND = "sail/kitchenSink/sc/sc-kitchensink-sail-find.xml";
	/** A script whose fourth line holds a step SAIL does not have. */
	private static final String UNKNOWN_STEP = """
			<?xml version="1.0" encoding="UTF-8"?>
			<automation uxui="desktop" userAgentType="desktop" testStrategy="Assert" xmlns="http://www.skyve.org/xml/sail">
				<interaction name="Broken">
					<method><noSuchStep /></method>
				</interaction>
			</automation>
			""";

	@TempDir
	Path tempDir;

	private ProvidedRepository repository;

	/**
	 * Remembers the repository, which the command line sets for the JVM once it has read its scripts.
	 */
	@BeforeEach
	void rememberRepository() {
		repository = ProvidedRepositoryFactory.get();
	}

	/**
	 * Puts back the repository.
	 */
	@AfterEach
	void restoreRepository() {
		ProvidedRepositoryFactory.set(repository);
	}

	/**
	 * Over the kitchen-sink and converters suites, each member gets a folder named after its suite and file, holding a
	 * draft for each part that has one, numbered across the member's automations and named after its task, with the
	 * draft's XML, and a report with a line for every step of the script; the summary counts what was written.
	 */
	@Test
	void eachPartOfBothSuitesHasItsDraftAndEveryStepIsReported() throws Exception {
		List<ConvertSail.Script> scripts = ConvertSail.read(List.of(file(KITCHEN_SINK), file(CONVERTERS)));
		Customer customer = CORE.getCustomer();
		ConvertSail.Summary summary = ConvertSail.write(customer, scripts, tempDir);

		List<Executable> checks = new ArrayList<>();
		int parts = 0;
		int drafts = 0;
		int validated = 0;
		for (ConvertSail.Script script : scripts) {
			Path folder = tempDir.resolve(script.folder());
			Scenario scenario = script.scenario();
			List<String> expected = new ArrayList<>();
			int part = 0;
			for (Automation automation : scenario.getAutomations()) {
				for (SailConversion conversion : SailTaskConverter.convert(customer, automation)) {
					part++;
					if (conversion.draft() != null) {
						String name = String.format("%02d-%s.xml", Integer.valueOf(part), Objects.requireNonNull(conversion.draft()).task().getName());
						expected.add(name);
						String xml = Files.readString(folder.resolve(name));
						checks.add(() -> assertEquals(name.substring(3, name.length() - 4), XMLMetaData.unmarshalTaskString(xml).getName(), folder + "/" + name + " is the part's task"));
					}
				}
			}
			parts += part;
			drafts += expected.size();
			String report = Files.readString(folder.resolve(ConvertSail.REPORT));
			validated += count(report, "  Validates as a saved task of ");
			int steps = steps(scenario);
			int reported = (int) report.lines().filter(line -> REPORT_STEP.matcher(line).matches()).count();
			List<String> written = xmlFiles(folder);
			checks.add(() -> assertEquals(expected, written, script.folder() + ": one draft for each part that has one"));
			checks.add(() -> assertEquals(steps, reported, script.folder() + ": a report line for every step of the script"));
		}
		int partCount = parts;
		int draftCount = drafts;
		int validatedCount = validated;
		int members = XMLMetaData.unmarshalSAILSuiteFile(file(KITCHEN_SINK).toString()).getAllMembers().size();
		int allMembers = members + XMLMetaData.unmarshalSAILSuiteFile(file(CONVERTERS).toString()).getAllMembers().size();
		checks.add(() -> assertEquals(List.of(Path.of("kitchensink/pf/pf-kitchensink-sail"), Path.of("converters/pf/pf-converters-dates")),
										List.of(scripts.get(0).folder(), scripts.get(members).folder()),
										"each member's folder is its suite's and its file's"));
		checks.add(() -> assertEquals(allMembers, scripts.size(), "every member of both suites"));
		checks.add(() -> assertEquals(List.of(Integer.valueOf(allMembers), Integer.valueOf(partCount), Integer.valueOf(draftCount), Integer.valueOf(validatedCount)),
										List.of(Integer.valueOf(summary.scripts()), Integer.valueOf(summary.parts()), Integer.valueOf(summary.drafts()), Integer.valueOf(summary.validated())),
										"the summary counts what was written"));
		checks.add(() -> assertTrue(validatedCount >= 18, validatedCount + " drafts validate as saved tasks, as the oracle has at least 18"));
		checks.add(() -> assertTrue(summary.cannotCross() > 0, "steps that cannot cross are reported, not refused"));
		assertAll(checks);
	}

	/**
	 * A part's draft that holds an unresolved step is not validated, and the report says so; one with none is, and the
	 * report gives its result; each draft's decisions are listed.
	 */
	@Test
	void aDraftIsValidatedOnlyWhenNothingIsUnresolved() throws Exception {
		List<ConvertSail.Script> scripts = ConvertSail.read(List.of(file(KITCHEN_SINK)));
		ConvertSail.write(CORE.getCustomer(), scripts, tempDir);
		String report = Files.readString(tempDir.resolve(scripts.get(2).folder()).resolve(ConvertSail.REPORT));

		assertAll(() -> assertTrue(report.contains(" unresolved step(s) to write or remove first."), report),
					() -> assertTrue(report.contains("  Validates as a saved task of kitchensink."), report),
					() -> assertTrue(report.contains("  Decision "), report),
					() -> assertTrue(report.contains("  No draft: no call of the part names a module."), report));
	}

	/**
	 * A missing script, folder or suite member is refused with its path, and nothing is read further.
	 */
	@Test
	void aMissingScriptOrFolderIsRefusedWithItsReason() throws Exception {
		Path missing = tempDir.resolve("nowhere");
		Path suite = tempDir.resolve("broken.suite.xml");
		Files.writeString(suite, """
				<?xml version="1.0" encoding="UTF-8"?>
				<suite xmlns="http://www.skyve.org/xml/sail"><member file="gone.xml"/></suite>
				""");

		String folder = refusal(IllegalArgumentException.class, missing);
		String member = refusal(IllegalArgumentException.class, suite);
		String none = refusal(IllegalArgumentException.class);

		assertAll(() -> assertEquals("The SAIL suite, script or folder " + missing + " does not exist", folder),
					() -> assertEquals("The SAIL suite " + suite + " has the member gone.xml, which does not exist at " + tempDir.resolve("gone.xml"), member),
					() -> assertEquals("Name the SAIL suites, scripts or folders to convert", none));
	}

	/**
	 * A script that does not parse is refused with its file and line, whether it is named, a suite's member or in a
	 * folder: an unknown step, and XML that is not well formed.
	 */
	@Test
	void aScriptThatDoesNotParseIsRefusedWithItsFileAndLine() throws Exception {
		Path folder = Files.createDirectories(tempDir.resolve("scripts"));
		Path unknown = folder.resolve("unknown.xml");
		Files.writeString(unknown, UNKNOWN_STEP);
		Path malformed = tempDir.resolve("malformed.xml");
		Files.writeString(malformed, "<?xml version=\"1.0\"?>\n<automation uxui=\"desktop\" userAgentType=\"desktop\" xmlns=\"http://www.skyve.org/xml/sail\">\n<interaction name=\"x\">\n</automation>\n");
		Path suite = tempDir.resolve("members.suite.xml");
		Files.writeString(suite, "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"scripts/unknown.xml\"/></suite>");

		String named = refusal(IllegalArgumentException.class, unknown);
		String inFolder = refusal(IllegalArgumentException.class, folder);
		String member = refusal(IllegalArgumentException.class, suite);
		String notWellFormed = refusal(IllegalArgumentException.class, malformed);

		assertAll(() -> assertTrue(named.startsWith(unknown + ":4:"), named),
					() -> assertTrue(named.contains("noSuchStep"), named),
					() -> assertTrue(inFolder.startsWith(unknown + ":4:"), inFolder),
					() -> assertTrue(member.startsWith(unknown + ":4:"), member),
					() -> assertTrue(notWellFormed.startsWith(malformed + ":4:"), notWellFormed));
	}

	/**
	 * Two scripts that would write to the same folder are refused, rather than one's drafts replacing the other's.
	 */
	@Test
	void twoScriptsOfOneFolderAreRefused() throws Exception {
		Path one = Files.createDirectories(tempDir.resolve("one")).resolve("same.xml");
		Path two = Files.createDirectories(tempDir.resolve("two")).resolve("same.xml");
		Files.copy(file(FIND), one);
		Files.copy(file(FIND), two);

		String message = refusal(IllegalArgumentException.class, one, two);

		assertEquals("Two SAIL scripts would write to same, the second " + two + ": name them apart", message);
	}

	/**
	 * A folder's scripts are read from it and below it, in file order, each to a folder named by the folder and its path
	 * in it; a suite in the folder is skipped, as its members are already there.
	 */
	@Test
	void aFolderIsReadBelowItSkippingItsSuites() throws Exception {
		Path folder = Files.createDirectories(tempDir.resolve("scripts"));
		Path script = Files.createDirectories(folder.resolve("sc")).resolve("find.xml");
		Files.copy(file(FIND), script);
		Files.writeString(folder.resolve("all.suite.xml"), "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"sc/find.xml\"/></suite>");

		List<ConvertSail.Script> scripts = ConvertSail.read(List.of(folder));

		assertAll(() -> assertEquals(1, scripts.size()),
					() -> assertEquals(script, scripts.get(0).file()),
					() -> assertEquals(Path.of("scripts", "sc", "find"), scripts.get(0).folder()));
	}

	/**
	 * A suite that does not parse is refused with its file and line, a file that is not XML with its file and the
	 * parser's reason (the root's reader gives no SAX line), and a folder that cannot be listed with its path.
	 */
	@Test
	void aSuiteOrFileThatCannotBeReadIsRefused() throws Exception {
		Path suite = tempDir.resolve("broken.suite.xml");
		Files.writeString(suite, "<suite xmlns=\"http://www.skyve.org/xml/sail\">\n<nonsense/>\n</suite>");
		Path text = tempDir.resolve("notes.xml");
		Files.writeString(text, "not XML at all");
		Path locked = Files.createDirectories(tempDir.resolve("locked"));
		Set<PosixFilePermission> permissions = Files.getPosixFilePermissions(locked);

		String suiteMessage = refusal(IllegalArgumentException.class, suite);
		String textMessage = refusal(IllegalArgumentException.class, text);
		Files.setPosixFilePermissions(locked, Set.of());
		String lockedMessage;
		try {
			lockedMessage = refusal(UncheckedIOException.class, locked);
		}
		finally {
			Files.setPosixFilePermissions(locked, permissions);
		}

		String lockedText = lockedMessage;
		assertAll(() -> assertTrue(suiteMessage.startsWith(suite + ":2:"), suiteMessage),
					() -> assertTrue(suiteMessage.contains("nonsense"), suiteMessage),
					() -> assertTrue(textMessage.startsWith(text + ": "), textMessage),
					() -> assertFalse(textMessage.startsWith(text + ":1:"), textMessage),
					() -> assertEquals("Could not list the SAIL folder " + locked, lockedText));
	}

	/**
	 * A draft with nothing unresolved that does not validate is reported with each problem, and not counted as
	 * validating; a part with a draft but no call that names a module is a broken invariant, not a guess at one.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aDraftThatDoesNotValidateIsReportedWithItsProblems() throws Exception {
		Customer customer = CORE.getCustomer();
		SailConversion validating = null;
		for (Automation automation : XMLMetaData.unmarshalSAILScenarioFile(file(FIND).toString()).getAutomations()) {
			for (SailConversion conversion : SailTaskConverter.convert(customer, automation)) {
				TaskDraft draft = conversion.draft();
				if ((validating == null) && (draft != null) && draft.unresolved().isEmpty() && draft.xml().contains("binding=\"")) {
					validating = conversion;
				}
			}
		}
		SailConversion part = Objects.requireNonNull(validating, "a part of the find script whose draft validates and sets a binding");
		TaskDraft draft = Objects.requireNonNull(part.draft());
		String xml = draft.xml().replaceFirst("binding=\"[^\"]+\"", "binding=\"noSuchBinding\"");
		TaskDraft broken = new TaskDraft(draft.task(), xml, draft.decisions(), draft.unresolved());
		StringBuilder good = new StringBuilder();
		StringBuilder bad = new StringBuilder();

		boolean goodValidates = ConvertSail.draft(good, "01-Good.xml", customer, part, draft);
		boolean badValidates = ConvertSail.draft(bad, "01-Bad.xml", customer, part, broken);
		DraftCall moduleless = new DraftCall(1, false, null, null, null, null, "query", Map.of(), null, false, null, Map.of(), Map.of(), List.of());
		SailConversion noModule = new SailConversion(part.name(), List.of(moduleless), part.report(), draft);
		String invariant = assertThrows(IllegalStateException.class, () -> ConvertSail.module(noModule)).getMessage();

		String module = ConvertSail.module(part);
		String report = bad.toString();
		assertAll(() -> assertTrue(goodValidates, good.toString()),
					() -> assertFalse(badValidates, report),
					() -> assertTrue(report.startsWith("  Draft: 01-Bad.xml\n"), report),
					() -> assertTrue(report.contains("  Does not validate as a saved task of " + module + ":\n    "), report),
					() -> assertTrue(report.contains("noSuchBinding"), report),
					() -> assertEquals("The part " + part.name() + " has a draft but no call that names a module", invariant));
	}

	/**
	 * A draft or report that cannot be written fails with the file, rather than being left out.
	 */
	@Test
	void aFileThatCannotBeWrittenFails() throws Exception {
		Path output = Files.writeString(tempDir.resolve("output"), "a file, not a folder");
		List<ConvertSail.Script> scripts = ConvertSail.read(List.of(file(FIND)));
		Customer customer = CORE.getCustomer();

		String message = assertThrows(UncheckedIOException.class, () -> ConvertSail.write(customer, scripts, output)).getMessage();

		assertTrue(message.startsWith("Could not write " + output.resolve("sc-kitchensink-sail-find")), message);
	}

	/**
	 * The command line refuses too few arguments with its usage, and an unknown customer, a missing script and a script
	 * that does not parse each with the reason, writing nothing.
	 */
	@Test
	void theMainRefusesBadArguments() throws Exception {
		Path out = tempDir.resolve("out");
		Path broken = tempDir.resolve("broken.xml");
		Files.writeString(broken, UNKNOWN_STEP);
		String find = file(FIND).toString();

		Run none = run();
		Run noScript = run(CUSTOMER, out.toString());
		Run customer = run("nosuchcustomer", out.toString(), find);
		Run missing = run(CUSTOMER, out.toString(), tempDir.resolve("gone.xml").toString());
		Run unparsable = run(CUSTOMER, out.toString(), broken.toString());

		String usage = "Usage: ConvertSail <customer> <output folder> <suite, script or folder>...\n";
		assertAll(() -> assertEquals(new Run(ConvertSail.USAGE, "", usage), none, "no arguments"),
					() -> assertEquals(new Run(ConvertSail.USAGE, "", usage), noScript, "no script"),
					() -> assertEquals(new Run(ConvertSail.REFUSED, "", "Customer nosuchcustomer does not exist\n"), customer, "an unknown customer"),
					() -> assertEquals(new Run(ConvertSail.REFUSED, "", "The SAIL suite, script or folder " + tempDir.resolve("gone.xml") + " does not exist\n"), missing, "a missing script"),
					() -> assertEquals(ConvertSail.REFUSED, unparsable.code(), "a script that does not parse"),
					() -> assertTrue(unparsable.err().startsWith(broken + ":4:"), unparsable.err()),
					() -> assertFalse(Files.exists(out), "nothing is written"));
	}

	/**
	 * The command line converts in a JVM of its own, where nothing has booted Skyve, as a shell or build runs it: it
	 * boots the repository from the classpath, CDI and a user on an in-memory database, converts the kitchen-sink suite
	 * as this JVM does (a Bizlet that CDI injects into included), and exits 0. The JVM gets this one's Java agents, so
	 * that a coverage agent counts what it runs.
	 */
	@Test
	void theMainConvertsInAJvmOfItsOwn() throws Exception {
		Path out = tempDir.resolve("out");
		Path log = tempDir.resolve("log.txt");
		Path suite = file(KITCHEN_SINK);
		List<String> command = new ArrayList<>();
		command.add(Path.of(System.getProperty("java.home"), "bin", "java").toString());
		for (String argument : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
			if (argument.startsWith("-javaagent:")) {
				command.add(argument);
			}
		}
		command.addAll(List.of("-cp", classpath(), ConvertSail.class.getName(), CUSTOMER, out.toString(), suite.toString()));
		Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(log.toFile()).start();
		// a bound, not a pause: the JVM boots Hibernate over the whole metadata, which takes seconds, and ends itself
		boolean ended = process.waitFor(5, TimeUnit.MINUTES);
		if (! ended) {
			process.destroyForcibly();
		}
		String output = Files.readString(log);

		Path here = tempDir.resolve("here");
		ConvertSail.Summary summary = ConvertSail.write(CORE.getCustomer(), ConvertSail.read(List.of(suite)), here);
		Path find = Path.of("kitchensink", "sc", "sc-kitchensink-sail-find", ConvertSail.REPORT);
		assertAll(() -> assertTrue(ended, "ended"),
					() -> assertEquals(0, process.exitValue(), output),
					() -> assertTrue(output.contains(summary.text(out)), output),
					() -> assertEquals("", firstDifference(Files.readAllLines(here.resolve(find)), Files.readAllLines(out.resolve(find))), "the same report as this JVM's"));
	}

	/** Returns where two texts' lines first differ, or nothing when they are the same. */
	private static String firstDifference(List<String> expected, List<String> actual) {
		int expectedSize = expected.size();
		int actualSize = actual.size();
		for (int i = 0, l = Math.min(expectedSize, actualSize); i < l; i++) {
			String expectedLine = expected.get(i);
			String actualLine = actual.get(i);
			if (! expectedLine.equals(actualLine)) {
				return "line " + (i + 1) + ": expected\n" + expectedLine + "\nbut was\n" + actualLine;
			}
		}
		return (expectedSize == actualSize) ? "" : expectedSize + " lines expected but " + actualSize + " were written";
	}

	/** What a run of the command line gave. */
	private record Run(int code, String out, String err) {
		// a value
	}

	/** Runs the command line in this JVM. */
	private static Run run(String... args) {
		ByteArrayOutputStream out = new ByteArrayOutputStream();
		ByteArrayOutputStream err = new ByteArrayOutputStream();
		int code;
		try (PrintStream o = new PrintStream(out, true, StandardCharsets.UTF_8); PrintStream e = new PrintStream(err, true, StandardCharsets.UTF_8)) {
			code = ConvertSail.run(args, o, e);
		}
		return new Run(code, out.toString(StandardCharsets.UTF_8), err.toString(StandardCharsets.UTF_8));
	}

	/** Returns the test classpath, as surefire gives it to the forked JVM. */
	private static String classpath() {
		String surefire = System.getProperty("surefire.test.class.path");
		return (surefire == null) ? System.getProperty("java.class.path") : surefire;
	}

	/**
	 * Returns why reading scripts failed.
	 *
	 * @param type the failure expected
	 * @param paths what is read
	 * @return the failure's message
	 */
	private static String refusal(Class<? extends RuntimeException> type, Path... paths) {
		List<Path> list = List.of(paths);
		return assertThrows(type, () -> ConvertSail.read(list)).getMessage();
	}

	/** Returns a test classpath resource as a file. */
	private static Path file(String resource) throws URISyntaxException {
		URL url = Thread.currentThread().getContextClassLoader().getResource(resource);
		assertNotNull(url, resource + " is on the test classpath");
		return Path.of(Objects.requireNonNull(url).toURI());
	}

	/** Returns the names of the XML files in a folder, sorted. */
	private static List<String> xmlFiles(Path folder) throws IOException {
		try (Stream<Path> files = Files.list(folder)) {
			return files.map(file -> file.getFileName().toString()).filter(name -> name.endsWith(".xml")).sorted().toList();
		}
	}

	/** Returns the number of times a text holds another. */
	private static int count(String text, String part) {
		int result = 0;
		for (int i = text.indexOf(part); i >= 0; i = text.indexOf(part, i + 1)) {
			result++;
		}
		return result;
	}

	/** Returns the number of steps of a scenario, counted from the script, not the converter. */
	private static int steps(Scenario scenario) {
		int result = 0;
		for (Automation automation : scenario.getAutomations()) {
			result += steps(automation.getBefore()) + steps(automation.getAfter());
			for (Interaction interaction : automation.getInteractions()) {
				result += steps(interaction.getBefore()) + interaction.getSteps().size() + steps(interaction.getAfter());
			}
		}
		return result;
	}

	/** Returns the number of steps of a procedure, if there is one. */
	private static int steps(@Nullable Procedure procedure) {
		return (procedure == null) ? 0 : procedure.getSteps().size();
	}
}
