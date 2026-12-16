package org.skyve.impl.metadata.repository.task;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.abort;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;

import java.io.File;
import java.io.IOException;
import java.net.URISyntaxException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.stream.Stream;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.impl.generate.DomainGenerator;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;

import jakarta.annotation.Nonnull;
import util.AbstractH2Test;

/**
 * Runs {@code generateDomain}'s validation ({@link DomainGenerator#validate(String)}) over a metadata tree that is the
 * application's own plus the fixture customer {@code taskfix}, whose kitchen sink overrides hold the bad task files
 * and behaviour action files of {@code src/test/resources/taskvalidation/taskfix}: one per check, one with several
 * problems, one nothing names, one that cannot be read, and three behaviour action files no view or privilege names
 * (one of which cannot be read). The validation fails once, naming every problem of every file. A second fixture
 * customer, {@code taskfresh}, has a module of its own whose documents are new (no class is generated for them) and a
 * task that uses them, which validates on the first generate. The kitchen sink's own fixture tasks, which the fixture
 * customer has too, validate with no problem.
 *
 * <p>The tree is read by a {@link LocalDesignRepository}, as {@code generateDomain} reads the application's.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; JUnit runs instance test methods
class TaskValidationTreeH2Test extends AbstractH2Test {
	/** The fixture customer of bad files. */
	private static final String CUSTOMER_NAME = "taskfix";
	/** The fixture customer whose module of its own has new documents and a task that uses them. */
	private static final String FRESH_CUSTOMER_NAME = "taskfresh";
	/** The fixture customer's task files, under the tree. */
	private static final String TASKS = "customers/" + CUSTOMER_NAME + "/modules/kitchensink/tasks";
	/** The fixture customer's behaviour action files, under the tree. */
	private static final String ACTIONS = "customers/" + CUSTOMER_NAME + "/modules/kitchensink/AgentGridFixture/actions";

	@TempDir
	static Path temp;

	/** The validation's exception, run once for every test. */
	private static String message;
	/** The repository over the tree. */
	private static ProvidedRepository tree;

	/**
	 * Assembles the tree and runs the validation over it once.
	 *
	 * @throws Exception if the tree cannot be made
	 */
	@BeforeAll
	static void validateTheTree() throws Exception {
		internalBefore();
		makeTheTree(Path.of(Objects.requireNonNull(UtilImpl.getAbsoluteBasePath())));
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		tree = new LocalDesignRepository(temp.toString() + '/');
		ProvidedRepositoryFactory.set(tree);
		try {
			MetaDataException e = assertThrows(MetaDataException.class, () -> DomainGenerator.validate(CUSTOMER_NAME));
			message = e.getMessage();
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * Every fixture file is in the tree, and every one is named in the validation's exception: none was missed.
	 */
	@Test
	void everyFixtureFileIsValidated() {
		List<Executable> checks = new ArrayList<>();
		for (String task : fileNames(TASKS)) {
			checks.add(() -> assertTrue(message.contains("\nTask kitchensink." + task + ' '), task + " is not named in " + message));
		}
		for (String action : fileNames(ACTIONS)) {
			checks.add(() -> assertTrue(message.contains("\nAction kitchensink.AgentGridFixture." + action + ' '), action + " is not named in " + message));
		}
		checks.add(() -> assertEquals(18, fileNames(TASKS).size(), "the task fixtures in the tree"));
		checks.add(() -> assertEquals(3, fileNames(ACTIONS).size(), "the action fixtures in the tree"));
		assertAll(checks);
	}

	/**
	 * The kitchen sink's own fixture tasks, which the fixture customer has with its own, validate with no problem.
	 *
	 * @throws IOException if the kitchen sink's tasks cannot be listed
	 */
	@Test
	void theKitchenSinksOwnTasksValidateClean() throws IOException {
		List<String> own;
		try (Stream<Path> paths = Files.list(temp.resolve("modules/kitchensink/tasks"))) {
			own = paths.map(path -> path.getFileName().toString().replace(".xml", "")).sorted().toList();
		}
		List<Executable> checks = new ArrayList<>();
		checks.add(() -> assertEquals(14, own.size(), "the kitchen sink's own tasks, with the runner's Make Claim and Java Claim, the waits' Ask, Preview and Human fixtures and the Surfaced Claim tool"));
		for (String task : own) {
			checks.add(() -> assertFalse(message.contains("\nTask kitchensink." + task + ' '), task + " has a problem in " + message));
		}
		assertAll(checks);
	}

	/**
	 * The validation fails once, for the fixture customer, counting the problems it lists, each on a line of its own.
	 */
	@Test
	void theValidationFailsOnceNamingTheCountOfProblems() {
		int lines = problems().values().stream().mapToInt(Set::size).sum();
		assertTrue(message.startsWith("Customer " + CUSTOMER_NAME + " has " + lines + " problem(s) in its tasks and behaviour action files:\n"), message);
	}

	/**
	 * Each per-check fixture fails with exactly its problem: the head of each line (the file, the path and the code).
	 */
	@Test
	void eachCheckFixtureFailsWithItsProblem() {
		Map<String, Set<String>> problems = problems();
		assertAll(expect(problems, "Task kitchensink.MissingDocument", "steps[0].new@document [document]"),
					expect(problems, "Task kitchensink.MissingBinding", "steps[1].set@binding [binding]"),
					expect(problems, "Task kitchensink.MissingAction", "steps[1].action@name [action]"),
					expect(problems, "Task kitchensink.UnknownRole", "roles[0]@name [role]"),
					expect(problems, "Task kitchensink.UndeclaredInput", "steps[1].forEach@input [input]"),
					expect(problems, "Task kitchensink.UndeclaredVariable", "steps[1].forEach@variable [variable]"),
					expect(problems, "Task kitchensink.RefusedExpression", "steps[1].set@expression [expressionRefused]"),
					expect(problems, "Task kitchensink.UndeclaredName", "steps[1].set@expression [expressionRefused]"),
					expect(problems, "Task kitchensink.UnderstatedEffect", "task@effect [effect]"),
					expect(problems, "Task kitchensink.BothStepsAndJava", "task [implementation]"),
					expect(problems, "Task kitchensink.NeitherStepsNorJava", "task [implementation]"),
					expect(problems, "Task kitchensink.CallCycleA", "steps[0].call@task [callCycle]"),
					expect(problems, "Task kitchensink.CallCycleB", "steps[0].call@task [callCycle]"),
					expect(problems, "Task kitchensink.Unreferenced", "task@confirm [confirm]"),
					expect(problems, "Task kitchensink.WrongName", "task [load]"),
					expect(problems, "Task kitchensink.Malformed", "task [load]"),
					expect(problems, "Task kitchensink.Unresolved", "steps[1].unresolved [unresolved]"),
					expect(problems, "Action kitchensink.AgentGridFixture.Malformed", "action [load]"),
					expect(problems, "Action kitchensink.AgentGridFixture.BadBinding", "statements[0].set@binding [binding]"),
					expect(problems, "Action kitchensink.AgentGridFixture.BadExpression", "statements[0].if@condition [expression]"));
	}

	/**
	 * The fixture with several problems has every one of them listed, not only the first.
	 */
	@Test
	void everyProblemOfAFileIsListedNotTheFirstOnly() {
		Map<String, Set<String>> problems = problems();
		assertAll(expect(problems, "Task kitchensink.SeveralProblems",
							"roles[0]@name [role]",
							"steps[1].set@binding [binding]",
							"steps[2].action@name [action]",
							"task@effect [effect]"));
	}

	/**
	 * The messages name what is wrong: the cycle's tasks in order, the missing names, and the effects.
	 */
	@Test
	void theMessagesNameWhatIsWrong() {
		assertAll(() -> assertContains("CallCycleA steps[0].call@task [callCycle] The call comes back to a task already running: kitchensink.CallCycleA -> kitchensink.CallCycleB -> kitchensink.CallCycleA"),
					() -> assertContains("MissingDocument steps[0].new@document [document] "),
					() -> assertContains("NoSuchDocument"),
					() -> assertContains("noSuchAttribute"),
					() -> assertContains("NoSuchAction"),
					() -> assertContains("noSuchRole"),
					() -> assertContains("UnderstatedEffect task@effect [effect] The steps can have the effect creates, more than the declared reads"),
					() -> assertContains("WrongName task [load] cannot be read: Task is defined with file name of "),
					() -> assertContains(" but the name attribute is RightName"),
					() -> assertContains("A task has <steps> or <java>, and this one has both"),
					() -> assertContains("A task has <steps> or <java>, and this one has neither"),
					() -> assertContains("Malformed task [load] cannot be read: Could not unmarshal task at "),
					() -> assertContains("Malformed action [load] cannot be read: Could not unmarshal action at "));
	}

	/**
	 * A task added with new documents validates on the first generate, before any class is generated for them: the
	 * validator reads only their metadata (fact 3).
	 *
	 * @throws Exception if the tree's metadata cannot be read
	 */
	@Test
	void aTaskAddedWithNewDocumentsValidatesOnTheFirstGenerate() throws Exception {
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(tree);
		try {
			Customer customer = Objects.requireNonNull(tree.getCustomer(FRESH_CUSTOMER_NAME));
			Module fresh = customer.getModule("fresh");
			TaskMetaData task = Objects.requireNonNull(tree.getTask(customer, fresh, "MakeFresh"));
			ClassLoader loader = Thread.currentThread().getContextClassLoader();
			assertAll(() -> assertThrows(ClassNotFoundException.class, () -> loader.loadClass("modules.fresh.domain.Fresh")),
						() -> assertThrows(ClassNotFoundException.class, () -> loader.loadClass("modules.fresh.domain.FreshLine")),
						() -> assertDoesNotThrow(() -> DomainGenerator.validate(FRESH_CUSTOMER_NAME)),
						() -> assertEquals(List.of(), TaskValidator.validate(customer, fresh, task, TaskStore.file)),
						() -> assertEquals(TaskEffect.creates, TaskValidator.scan(customer, fresh, task, false).effect()));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A task or behaviour action file whose validation throws is a problem of its own, naming the exception, and the
	 * other files' problems are still listed: no exception loses the customer's list.
	 */
	@Test
	void aFileWhoseValidationThrowsIsAProblemAndTheOthersAreStillListed() {
		LocalDesignRepository repository = spy(new LocalDesignRepository(temp.toString() + '/'));
		Customer customer = Objects.requireNonNull(repository.getCustomer(CUSTOMER_NAME));
		TaskMetaData brokenTask = mock(TaskMetaData.class, i -> {
			throw new IllegalStateException("a broken task model");
		});
		ActionMetaData brokenAction = mock(ActionMetaData.class, i -> {
			throw new IllegalStateException("a broken action model");
		});
		doReturn(brokenTask).when(repository).getTask(any(), any(), eq("MissingDocument"));
		doReturn(brokenAction).when(repository).getMetaDataAction(any(), argThat(d -> (d != null) && "AgentGridFixture".equals(d.getName())), eq("BadBinding"));
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(repository);
		try {
			String failed = assertThrows(MetaDataException.class, () -> repository.validateTasksForGenerateDomain(customer)).getMessage();
			assertAll(() -> assertTrue(failed.contains("\nTask kitchensink.MissingDocument task [failed] could not be validated: java.lang.IllegalStateException: a broken task model"), failed),
						() -> assertTrue(failed.contains("\nAction kitchensink.AgentGridFixture.BadBinding action [failed] could not be validated: java.lang.IllegalStateException: a broken action model"), failed),
						() -> assertTrue(failed.contains("\nTask kitchensink.MissingBinding steps[1].set@binding [binding] "), failed),
						() -> assertTrue(failed.contains("\nAction kitchensink.AgentGridFixture.BadExpression statements[0].if@condition [expression] "), failed));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * Asserts the message has a text.
	 *
	 * @param text the text
	 */
	private static void assertContains(@Nonnull String text) {
		assertTrue(message.contains(text), () -> "No \"" + text + "\" in " + message);
	}

	/**
	 * Makes a check that a file's problems are exactly the heads given.
	 *
	 * @param problems the problems by file
	 * @param file the file, as the lines name it
	 * @param heads the path and code of each problem expected
	 * @return the check
	 */
	private static @Nonnull Executable expect(@Nonnull Map<String, Set<String>> problems, @Nonnull String file, @Nonnull String... heads) {
		return () -> assertEquals(new TreeSet<>(Arrays.asList(heads)), problems.get(file), file);
	}

	/**
	 * Parses the message's lines into the heads of the problems (the path and the code) of each file.
	 *
	 * @return the heads by file, sorted
	 */
	private static @Nonnull Map<String, Set<String>> problems() {
		Map<String, Set<String>> result = new TreeMap<>();
		String[] lines = message.split("\n");
		for (int i = 1; i < lines.length; i++) {
			String[] words = lines[i].split(" ", 4);
			String head = words[3].substring(0, words[3].indexOf(']') + 1);
			result.computeIfAbsent(words[0] + ' ' + words[1], k -> new TreeSet<>()).add(words[2] + ' ' + head);
		}
		return result;
	}

	/**
	 * Lists the XML files of a folder of the tree, without their suffix.
	 *
	 * @param folder the folder, under the tree
	 * @return the names, sorted
	 */
	private static @Nonnull Set<String> fileNames(@Nonnull String folder) {
		Set<String> result = new TreeSet<>();
		for (String name : Objects.requireNonNull(temp.resolve(folder).toFile().list())) {
			if (name.endsWith(".xml")) {
				result.add(name.substring(0, name.length() - 4));
			}
		}
		return result;
	}

	/**
	 * Links the application's metadata into the temporary tree, and copies the fixture customers in beside its
	 * customers.
	 *
	 * @param real the application's metadata
	 * @throws IOException if the tree cannot be made
	 * @throws URISyntaxException if a fixture cannot be found
	 */
	private static void makeTheTree(@Nonnull Path real) throws IOException, URISyntaxException {
		try {
			for (File file : Objects.requireNonNull(real.toFile().listFiles())) {
				if (! "customers".equals(file.getName())) {
					Files.createSymbolicLink(temp.resolve(file.getName()), file.toPath());
				}
			}
			Path customers = Files.createDirectory(temp.resolve("customers"));
			for (File customer : Objects.requireNonNull(real.resolve("customers").toFile().listFiles())) {
				Files.createSymbolicLink(customers.resolve(customer.getName()), customer.toPath());
			}
			for (String customerName : List.of(CUSTOMER_NAME, FRESH_CUSTOMER_NAME)) {
				Path fixture = Path.of(Objects.requireNonNull(TaskValidationTreeH2Test.class.getResource("/taskvalidation/" + customerName + '/' + customerName + ".xml")).toURI()).getParent();
				Path to = customers.resolve(customerName);
				try (Stream<Path> paths = Files.walk(fixture)) {
					for (Path path : paths.toList()) {
						Files.copy(path, to.resolve(fixture.relativize(path).toString()));
					}
				}
			}
		}
		catch (@SuppressWarnings("unused") UnsupportedOperationException e) {
			abort("no symbolic links on this file system");
		}
	}
}
