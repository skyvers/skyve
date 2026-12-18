package org.skyve.sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.assumeFalse;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.PrintStream;
import java.io.UncheckedIOException;
import java.lang.management.ManagementFactory;
import java.net.URISyntaxException;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileSystemLoopException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.CORE;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Interaction;
import org.skyve.metadata.sail.language.Procedure;
import org.skyve.metadata.sail.language.Scenario;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DataStore;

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
	/**
	 * The jars that skyve-maven-plugin's pom.xml leaves out of its dependency on skyve-sail, by the folder of each in
	 * the Maven repository.
	 */
	private static final List<String> EXCLUDED_FROM_THE_PLUGIN = List.of("/com/codeborne/selenide/",
																		"/org/seleniumhq/selenium/",
																		"/org/glassfish/jakarta.faces/",
																		"/org/primefaces/primefaces/",
																		"/org/primefaces/extensions/",
																		"/org/primefaces/themes/",
																		"/org/omnifaces/",
																		"/net/sf/jasperreports/jasperreports-servlets/",
																		"/org/springframework/security/spring-security-config/",
																		"/org/springframework/security/spring-security-oauth2-client/",
																		"/org/springframework/spring-test/",
																		"/org/junit/vintage/");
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
			Path named = script.folder();
			Path folder = tempDir.resolve(named);
			Scenario scenario = script.scenario();
			List<String> expected = new ArrayList<>();
			int part = 0;
			for (Automation automation : scenario.getAutomations()) {
				for (SailConversion conversion : SailTaskConverter.convert(customer, automation)) {
					part++;
					TaskDraft draft = conversion.draft();
					if (draft != null) {
						String name = String.format("%02d-%s.xml", Integer.valueOf(part), draft.task().getName());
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
			checks.add(() -> assertEquals(expected, written, named + ": one draft for each part that has one"));
			checks.add(() -> assertEquals(steps, reported, named + ": a report line for every step of the script"));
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
	 * A suite that does not parse is refused with its file and line, and a file that is not XML with its file and the
	 * parser's reason (the root's reader gives no SAX line).
	 */
	@Test
	void aSuiteOrFileThatCannotBeReadIsRefused() throws Exception {
		Path suite = tempDir.resolve("broken.suite.xml");
		Files.writeString(suite, "<suite xmlns=\"http://www.skyve.org/xml/sail\">\n<nonsense/>\n</suite>");
		Path text = tempDir.resolve("notes.xml");
		Files.writeString(text, "not XML at all");

		String suiteMessage = refusal(IllegalArgumentException.class, suite);
		String textMessage = refusal(IllegalArgumentException.class, text);

		assertAll(() -> assertTrue(suiteMessage.startsWith(suite + ":2:"), suiteMessage),
					() -> assertTrue(suiteMessage.contains("nonsense"), suiteMessage),
					() -> assertTrue(textMessage.startsWith(text + ": "), textMessage),
					() -> assertFalse(textMessage.startsWith(text + ":1:"), textMessage));
	}

	/**
	 * A folder that cannot be listed fails with its path, rather than being read as empty. Where the user reads every
	 * folder (root, say), no folder can be locked, and the test does not apply.
	 */
	@Test
	void aFolderThatCannotBeListedFails() throws Exception {
		Path locked = Files.createDirectories(tempDir.resolve("locked"));
		Set<PosixFilePermission> permissions = Files.getPosixFilePermissions(locked);
		Files.setPosixFilePermissions(locked, Set.of());
		String message;
		try {
			assumeFalse(Files.isReadable(locked), "the folder can still be read");
			message = refusal(UncheckedIOException.class, locked);
		}
		finally {
			Files.setPosixFilePermissions(locked, permissions);
		}

		assertEquals("Could not list the SAIL folder " + locked, message);
	}

	/**
	 * A draft with nothing unresolved that does not validate as a saved task is reported with each of its problems,
	 * and is not counted as validating: a part that enters a password, a secret attribute that a stored task never binds.
	 */
	@Test
	void aDraftThatDoesNotValidateIsReportedWithItsProblems() throws Exception {
		Path script = tempDir.resolve("password.xml");
		Files.writeString(script, """
				<?xml version="1.0" encoding="UTF-8"?>
				<automation uxui="desktop" userAgentType="desktop" testStrategy="Assert" xmlns="http://www.skyve.org/xml/sail">
					<interaction name="Password">
						<method>
							<navigateEdit module="admin" document="User" />
							<dataEnter binding="newPassword" value="Secret-123" />
							<save />
						</method>
					</interaction>
				</automation>
				""");
		Path output = tempDir.resolve("out");

		ConvertSail.Summary summary = ConvertSail.write(CORE.getCustomer(), ConvertSail.read(List.of(script)), output);

		String report = Files.readString(output.resolve("password").resolve(ConvertSail.REPORT));
		assertAll(() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(0)), List.of(Integer.valueOf(summary.drafts()), Integer.valueOf(summary.validated())), "a draft, not validating"),
					() -> assertTrue(report.contains("  Draft: 01-Password.xml\n"), report),
					() -> assertTrue(report.contains("  Does not validate as a saved task of admin:\n    "), report),
					() -> assertTrue(report.contains("newPassword is secret"), report),
					() -> assertFalse(report.contains("Validates as a saved task"), report));
	}

	/**
	 * A suite's member that would write outside the output folder is refused as the suite is read, by a path that
	 * climbs out of the suite's folder or an absolute one; so is a member naming another member's file by a different
	 * path, whose folder would be the other's, as a member's path must be normalised.
	 */
	@Test
	void aSuitesMemberIsKeptInsideTheOutputFolder() throws Exception {
		Path suites = Files.createDirectories(tempDir.resolve("a/b"));
		Path outside = tempDir.resolve("x.xml");
		Files.copy(file(FIND), outside);
		Files.copy(file(FIND), suites.resolve("x.xml"));
		Files.createDirectories(suites.resolve("c"));
		Path climbing = suites.resolve("climbing.suite.xml");
		Files.writeString(climbing, "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"../../x.xml\"/></suite>");
		Path absolute = suites.resolve("absolute.suite.xml");
		Files.writeString(absolute, "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"" + outside + "\"/></suite>");
		Path aliases = suites.resolve("aliases.suite.xml");
		Files.writeString(aliases, "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"x.xml\"/><member file=\"c/../x.xml\"/></suite>");

		String climbs = refusal(IllegalArgumentException.class, climbing);
		String absolutely = refusal(IllegalArgumentException.class, absolute);
		String aliased = refusal(IllegalArgumentException.class, aliases);

		String notNormalised = " has an empty, . or .. segment; it must be a normalised path within the suite's folder";
		assertAll(() -> assertEquals(climbing + ": SAIL suite " + climbing + ": <member> file ../../x.xml" + notNormalised, climbs),
					() -> assertEquals(absolute + ": SAIL suite " + absolute + ": <member> file " + outside + " is absolute; it must be relative to the suite's folder", absolutely),
					() -> assertEquals(aliases + ": SAIL suite " + aliases + ": <member> file c/../x.xml" + notNormalised, aliased));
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
	 * as this JVM does (a Bizlet that CDI injects into included), and exits 0. Its classpath has none of the jars that
	 * skyve-maven-plugin leaves out of its dependency on skyve-sail, as the goal's has none.
	 */
	@Test
	void theMainConvertsInAJvmOfItsOwn() throws Exception {
		Path out = tempDir.resolve("out");
		Path suite = file(KITCHEN_SINK);

		Jvm jvm = jvm(ConvertSail.class, CUSTOMER, out.toString(), suite.toString());

		Path here = tempDir.resolve("here");
		ConvertSail.Summary summary = ConvertSail.write(CORE.getCustomer(), ConvertSail.read(List.of(suite)), here);
		Path find = Path.of("kitchensink", "sc", "sc-kitchensink-sail-find", ConvertSail.REPORT);
		String output = jvm.output();
		assertAll(() -> assertEquals(0, jvm.code(), output),
					() -> assertTrue(output.contains(summary.text(out)), output),
					() -> assertEquals("", firstDifference(Files.readAllLines(here.resolve(find)), Files.readAllLines(out.resolve(find))), "the same report as this JVM's"));
	}

	/**
	 * Converting leaves nothing behind in a JVM that goes on, as Maven's does after the goal: no persistence bound to the
	 * thread, no session factory built, and the data store and persistence classes it found; so a second conversion in
	 * the JVM builds its factory again and converts as the first did. An output that cannot be written leaves nothing behind either, and exits
	 * {@value ConvertSail#FAILED}, not as a refusal.
	 */
	@Test
	void twoConversionsInOneJvmLeaveNothingBehind() throws Exception {
		Path first = tempDir.resolve("first");
		Path second = tempDir.resolve("second");
		Path unwritable = Files.writeString(tempDir.resolve("unwritable"), "a file, not a folder");
		Path script = file(FIND);

		Jvm jvm = jvm(ConvertSailRuns.class, CUSTOMER, first.toString(), second.toString(), unwritable.toString(), script.toString());

		String output = jvm.output();
		List<String> lines = output.lines().filter(line -> line.startsWith("before: ") || line.startsWith("run ") || line.startsWith("unwritable: ")).toList();
		String before = (lines.isEmpty()) ? "" : lines.get(0).substring("before: ".length());
		Path report = Path.of("sc-kitchensink-sail-find", ConvertSail.REPORT);
		assertAll(() -> assertEquals(0, jvm.code(), output),
					() -> assertEquals(List.of("before: " + before, "run 1: 0 " + before, "run 2: 0 " + before, "unwritable: 3 " + before), lines, output),
					() -> assertTrue(before.startsWith("persistence false, factory false, "), "no persistence and no session factory, before and after each: " + before),
					() -> assertEquals("", firstDifference(Files.readAllLines(first.resolve(report)), Files.readAllLines(second.resolve(report))), "the second run as the first"),
					() -> assertTrue(output.contains("Could not write " + unwritable.resolve("sc-kitchensink-sail-find")), output));
	}

	/**
	 * A conversion refuses a thread with a Skyve persistence bound, as this test's thread has, rather than convert
	 * against it, replace its user and commit it: the command line exits {@value ConvertSail#FAILED} naming why, and the
	 * thread's persistence, its user and the data store are as they were, with nothing written.
	 */
	@Test
	void aThreadWithAPersistenceBoundIsRefused() throws Exception {
		AbstractPersistence bound = AbstractPersistence.get();
		User user = bound.getUser();
		DataStore dataStore = UtilImpl.DATA_STORE;
		Path out = tempDir.resolve("out");
		Customer customer = CORE.getCustomer();
		Path find = file(FIND);
		List<Path> paths = List.of(find);

		String message = assertThrows(IllegalStateException.class, () -> ConvertSail.convert(customer, paths, out)).getMessage();
		Run run = run(CUSTOMER, out.toString(), find.toString());

		assertAll(() -> assertTrue(message.startsWith("A SAIL conversion boots a Skyve persistence of its own"), message),
					() -> assertEquals(new Run(ConvertSail.FAILED, "", IllegalStateException.class.getName() + ": " + message + "\n"), run, "the command line"),
					() -> assertSame(bound, AbstractPersistence.get(), "the thread's persistence"),
					() -> assertSame(user, bound.getUser(), "its user"),
					() -> assertSame(dataStore, UtilImpl.DATA_STORE, "the data store"),
					() -> assertFalse(Files.exists(out), "nothing is written"));
	}

	/**
	 * The command line exits {@value ConvertSail#FAILED}, not as a refusal, when Skyve cannot boot, naming the failure
	 * and its causes: here, in a JVM with no H2 driver for the converter's in-memory database, Skyve's persistence
	 * fails as its class is initialised.
	 */
	@Test
	void aBootThatFailsExitsAsAFailure() throws Exception {
		Path out = tempDir.resolve("out");
		String classpath = Stream.of(pluginClasspath().split(File.pathSeparator))
									.filter(entry -> ! entry.replace('\\', '/').contains("/com/h2database/"))
									.collect(Collectors.joining(File.pathSeparator));

		Jvm jvm = jvm(classpath, ConvertSail.class, CUSTOMER, out.toString(), file(FIND).toString());

		String output = jvm.output();
		assertAll(() -> assertEquals(ConvertSail.FAILED, jvm.code(), output),
					() -> assertTrue(output.contains("\n" + ExceptionInInitializerError.class.getName() + "\n  caused by "), output));
	}

	/**
	 * A script whose folder, named after its file or its suite's, would not be a folder inside the output folder is
	 * refused: a script named {@code ...xml} (its folder {@code ..}), {@code ..xml} (its folder {@code .}) or {@code .xml}
	 * (the output folder itself), a suite named {@code ...suite.xml}, and a member {@code a/...xml} (its suite's own
	 * folder).
	 */
	@Test
	void aFolderNamedAfterAFileIsKeptInsideTheOutputFolder() throws Exception {
		Path named = Files.createDirectories(tempDir.resolve("named"));
		Path dots = Files.copy(file(FIND), named.resolve("...xml"));
		Path empty = Files.copy(file(FIND), named.resolve(".xml"));
		Path dot = Files.copy(file(FIND), named.resolve("..xml"));
		Path suites = Files.createDirectories(tempDir.resolve("suites"));
		Path member = Files.copy(file(FIND), suites.resolve("x.xml"));
		Path aliasing = Files.copy(file(FIND), Files.createDirectories(suites.resolve("a")).resolve("...xml"));
		Path dotsSuite = suites.resolve("...suite.xml");
		Files.writeString(dotsSuite, "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"x.xml\"/></suite>");
		Path aliasingSuite = suites.resolve("s.suite.xml");
		Files.writeString(aliasingSuite, "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"a/...xml\"/></suite>");

		String dotsMessage = refusal(IllegalArgumentException.class, dots);
		String emptyMessage = refusal(IllegalArgumentException.class, empty);
		String dotMessage = refusal(IllegalArgumentException.class, dot);
		String dotsSuiteMessage = refusal(IllegalArgumentException.class, dotsSuite);
		String aliasingMessage = refusal(IllegalArgumentException.class, aliasingSuite);

		assertAll(() -> assertEquals(notInside(dots, Path.of("..")), dotsMessage),
					() -> assertEquals(notInside(empty, Path.of("")), emptyMessage),
					() -> assertEquals(notInside(dot, Path.of(".")), dotMessage),
					() -> assertEquals(notInside(member, Path.of("..", "x")), dotsSuiteMessage),
					() -> assertEquals(notInside(aliasing, Path.of("s", "a", "..")), aliasingMessage));
	}

	/**
	 * A folder's linked folder is read as the folders below it are, rather than skipped; a link that loops back fails
	 * naming the folder, rather than being walked for ever.
	 */
	@Test
	void aFoldersLinkedFolderIsRead() throws Exception {
		Path real = Files.createDirectories(tempDir.resolve("real"));
		Files.copy(file(FIND), real.resolve("x.xml"));
		Path scripts = Files.createDirectories(tempDir.resolve("scripts"));
		Files.createSymbolicLink(scripts.resolve("linked"), real);
		Path looping = Files.createDirectories(tempDir.resolve("looping"));
		Files.createSymbolicLink(looping.resolve("back"), looping);
		List<Path> loops = List.of(looping);

		List<Path> folders = ConvertSail.read(List.of(scripts)).stream().map(ConvertSail.Script::folder).toList();
		UncheckedIOException loop = assertThrows(UncheckedIOException.class, () -> ConvertSail.read(loops));
		String loopMessage = loop.getMessage();
		Throwable loopCause = loop.getCause();

		assertAll(() -> assertEquals(List.of(Path.of("scripts", "linked", "x")), folders, "the linked folder's script"),
					() -> assertEquals("Could not list the SAIL folder " + looping, loopMessage),
					() -> assertInstanceOf(FileSystemLoopException.class, loopCause));
	}

	/**
	 * A conversion is refused in a JVM where a Skyve session factory is already built, as an earlier goal of a build can
	 * leave one, rather than convert against its database: the command line exits {@value ConvertSail#FAILED} naming
	 * why, and the factory is left as it was. Once that factory is closed, the conversion runs. Asking whether a factory
	 * is built never builds one; building one twice builds it once, and closing it twice, or before it was built, is
	 * harmless. After a conversion, a later goal of the build gets a persistence, which builds a factory over the data
	 * store that goal set; and a persistence whose factory was closed under it is disposed of, which builds one again.
	 */
	@Test
	void aConversionBesideABuiltFactoryIsRefused() throws Exception {
		Path out = tempDir.resolve("out");

		Jvm jvm = jvm(ConvertSailBesideAFactory.class, CUSTOMER, out.toString(), file(FIND).toString());

		String output = jvm.output();
		List<String> lines = output.lines().filter(line -> line.matches("[a-z ]+: .*factory (true|false)")).toList();
		assertAll(() -> assertEquals(0, jvm.code(), output),
					() -> assertEquals(List.of("start: factory false",
												"closed before built: factory false",
												"built twice: factory true",
												"beside: " + ConvertSail.FAILED + " factory true",
												"closed twice: factory false",
												"after: " + ConvertSail.CONVERTED + " factory false",
												"later goal: factory true",
												"disposed after a close: persistence false factory true",
												"end: factory false"), lines, output),
					() -> assertTrue(output.contains(IllegalStateException.class.getName() + ": A SAIL conversion builds Skyve's session factory over an empty in-memory database of its own"), output),
					() -> assertTrue(Files.exists(out.resolve("sc-kitchensink-sail-find").resolve(ConvertSail.REPORT)), "converted once the factory was closed"));
	}

	/** What a JVM of its own gave: its exit code and its output. */
	private record Jvm(int code, String output) {
		// a value
	}

	/**
	 * Runs a main class in a JVM of its own, with this JVM's Java agents (so that a coverage agent counts what it runs)
	 * and this JVM's classpath without the jars that skyve-maven-plugin leaves out of its dependency on skyve-sail.
	 *
	 * @param main the main class
	 * @param args its arguments
	 * @return its exit code and output, once it has ended
	 */
	private Jvm jvm(Class<?> main, String... args) throws IOException, InterruptedException {
		return jvm(pluginClasspath(), main, args);
	}

	/**
	 * Runs a main class in a JVM of its own on a classpath, with this JVM's Java agents.
	 *
	 * @param classpath the classpath
	 * @param main the main class
	 * @param args its arguments
	 * @return its exit code and output, once it has ended
	 */
	private Jvm jvm(String classpath, Class<?> main, String... args) throws IOException, InterruptedException {
		Path log = Files.createTempFile(tempDir, "jvm", ".txt");
		List<String> command = new ArrayList<>();
		command.add(Path.of(System.getProperty("java.home"), "bin", "java").toString());
		for (String argument : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
			if (argument.startsWith("-javaagent:")) {
				command.add(argument);
			}
		}
		command.addAll(List.of("-cp", classpath, main.getName()));
		command.addAll(List.of(args));
		Process process = new ProcessBuilder(command).redirectErrorStream(true).redirectOutput(log.toFile()).start();
		// a bound, not a pause: the JVM boots Hibernate over the whole metadata, which takes seconds, and ends itself
		boolean ended = process.waitFor(5, TimeUnit.MINUTES);
		if (! ended) {
			process.destroyForcibly();
		}
		assertTrue(ended, main.getName() + " ended");
		return new Jvm(process.exitValue(), Files.readString(log));
	}

	/**
	 * Returns this JVM's classpath without the jars that skyve-maven-plugin's pom.xml leaves out of its dependency on
	 * skyve-sail (the browser driver, Faces and its component libraries, the web tier's security, the test engines and
	 * mocks), failing if there were none to leave out, so that a JVM on it converts as the goal's would.
	 *
	 * @return the classpath
	 */
	private static String pluginClasspath() {
		List<String> kept = new ArrayList<>();
		Set<String> leftOut = new TreeSet<>();
		for (String entry : classpath().split(File.pathSeparator)) {
			String path = entry.replace('\\', '/');
			List<String> matched = EXCLUDED_FROM_THE_PLUGIN.stream().filter(path::contains).toList();
			if (matched.isEmpty()) {
				kept.add(entry);
			}
			else {
				leftOut.addAll(matched);
			}
		}
		assertEquals(new TreeSet<>(EXCLUDED_FROM_THE_PLUGIN), leftOut, "each excluded jar was on the classpath, and is left out");
		return String.join(File.pathSeparator, kept);
	}

	/** Returns the refusal of a script whose folder would not be a folder inside the output folder. */
	private static String notInside(Path file, Path folder) {
		return "The SAIL script " + file + " would write to the folder '" + folder +
				"', which is not a folder inside the output folder: rename it, or its suite, so that no name without .xml is empty, . or ..";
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
