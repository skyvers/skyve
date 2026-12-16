package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.stream.Stream;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskInputType;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.task.TaskActionStatement;
import org.skyve.impl.metadata.task.TaskAddStatement;
import org.skyve.impl.metadata.task.TaskAskStatement;
import org.skyve.impl.metadata.task.TaskCallStatement;
import org.skyve.impl.metadata.task.TaskCancelStatement;
import org.skyve.impl.metadata.task.TaskDeleteStatement;
import org.skyve.impl.metadata.task.TaskFailStatement;
import org.skyve.impl.metadata.task.TaskFindStatement;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskGetStatement;
import org.skyve.impl.metadata.task.TaskIfStatement;
import org.skyve.impl.metadata.task.TaskNewStatement;
import org.skyve.impl.metadata.task.TaskOkStatement;
import org.skyve.impl.metadata.task.TaskOpenStatement;
import org.skyve.impl.metadata.task.TaskRemoveStatement;
import org.skyve.impl.metadata.task.TaskSaveStatement;
import org.skyve.impl.metadata.task.TaskSelectStatement;
import org.skyve.impl.metadata.task.TaskSetStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskStatementVisitor;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.metadata.task.TaskUnresolvedStatement;
import org.skyve.impl.metadata.task.TaskZoomInStatement;
import org.skyve.impl.metadata.task.TaskZoomOutStatement;
import org.skyve.metadata.module.Module;

/**
 * Loads every kitchen-sink fixture task through the repository, from the application's metadata as the tests see it
 * ({@code target/classes}), and checks that between them they use every task statement.
 *
 * <p>The task files in the source folder are counted, so that a fixture missing from {@code target/classes} (a stale
 * copy) fails here rather than passing for the wrong reason.
 */
@SuppressWarnings("static-method")
class KitchenSinkTaskFixturesTest {
	private static final String MODULE = "kitchensink";
	/** The fixture tasks that use the statements; other fixture tasks sit beside them. */
	private static final Set<String> FIXTURES = Set.of("AgentGridRows", "ApproveAgentFixture", "AttachUploadContent",
														"DeleteAgentFixture", "NewAgentFixture", "RenameFrameRows",
														"RunActionsFixture", "AskApproval", "AskCategory", "PreviewClaim",
														"HumanGridActions");
	/** Where the module's task files are written. */
	private static final Path SOURCE = Path.of("src", "main", "java", "modules", MODULE, "tasks");
	/** Where the tests' metadata is read from: the build's copy. */
	private static final Path METADATA = Path.of("target", "classes");

	private static LocalDesignRepository repository;
	private static Module module;

	@BeforeAll
	static void setUp() {
		assertTrue(Files.isDirectory(METADATA.resolve("modules").resolve(MODULE)), METADATA.toAbsolutePath() + " has the module");
		repository = new LocalDesignRepository(METADATA.toAbsolutePath().toString() + '/');
		module = mock(Module.class);
		when(module.getName()).thenReturn(MODULE);
	}

	@Test
	void theRepositoryNamesEveryTaskFileOfTheModule() throws IOException {
		Set<String> files = new TreeSet<>();
		try (Stream<Path> paths = Files.list(SOURCE)) {
			paths.map(path -> path.getFileName().toString())
					.filter(name -> name.endsWith(".xml"))
					.forEach(name -> files.add(name.substring(0, name.length() - 4)));
		}
		List<String> names = repository.getTaskNames(null, module);

		assertAll(() -> assertTrue(files.containsAll(FIXTURES), "every fixture is in " + SOURCE + ": " + files),
					() -> assertEquals(List.copyOf(files), names, "the repository sees every task file in " + SOURCE));
	}

	@Test
	void everyTaskOfTheModuleLoadsThroughTheRepository() {
		List<String> names = repository.getTaskNames(null, module);
		assertTrue(names.size() >= FIXTURES.size(), "at least the fixtures: " + names);

		List<Executable> checks = new ArrayList<>(names.size());
		for (String name : names) {
			checks.add(() -> {
				TaskMetaData task = repository.getTask(null, module, name);
				assertNotNull(task, name);
				assertEquals(name, task.getName());
				assertNotNull(task.getDocumentation(), name + " says in its documentation what it exercises");
			});
		}
		assertAll(checks);
	}

	@Test
	void theFixturesUseEveryStatementOf3aAnd3b() {
		Uses uses = new Uses();
		for (String name : FIXTURES) {
			TaskMetaData task = repository.getTask(null, module, name);
			assertNotNull(task, name);
			uses.task(task);
		}

		Set<String> expected = new TreeSet<>(List.of("new", "open", "zoomIn", "zoomOut", "add", "remove", "select",
														"set on a field", "set on an inline cell", "set on a content input",
														"get", "find in a lookup", "find in a list", "action", "save",
														"ok", "cancel", "delete", "if", "forEach over an input",
														"forEach over a grid", "call by name", "call by module and name",
														"fail", "onFailure", "ask"));
		assertEquals(expected, uses.used);
	}

	/** Collects the statements, and the forms of them, that tasks use. */
	private static final class Uses implements TaskStatementVisitor {
		private final Set<String> used = new TreeSet<>();
		private final Set<String> contentInputs = new TreeSet<>();

		private void task(TaskMetaData task) {
			contentInputs.clear();
			for (TaskInput input : task.getInputs()) {
				if (input.getType() == TaskInputType.content) {
					contentInputs.add("{el:" + input.getName() + '}');
				}
			}
			statements(task.getSteps());
			TaskStatements onFailure = task.getOnFailure();
			if (onFailure != null) {
				used.add("onFailure");
				statements(onFailure);
			}
		}

		private void statements(TaskStatements statements) {
			if (statements != null) {
				statements(statements.getStatements());
			}
		}

		private void statements(List<TaskStatement> statements) {
			for (TaskStatement statement : statements) {
				statement.accept(this);
			}
		}

		@Override
		public void visit(TaskNewStatement statement) {
			used.add("new");
		}

		@Override
		public void visit(TaskOpenStatement statement) {
			used.add("open");
		}

		@Override
		public void visit(TaskZoomInStatement statement) {
			used.add("zoomIn");
		}

		@Override
		public void visit(TaskZoomOutStatement statement) {
			used.add("zoomOut");
		}

		@Override
		public void visit(TaskOkStatement statement) {
			used.add("ok");
		}

		@Override
		public void visit(TaskCancelStatement statement) {
			used.add("cancel");
		}

		@Override
		public void visit(TaskSaveStatement statement) {
			used.add("save");
		}

		@Override
		public void visit(TaskDeleteStatement statement) {
			used.add("delete");
		}

		@Override
		public void visit(TaskAddStatement statement) {
			used.add("add");
		}

		@Override
		public void visit(TaskRemoveStatement statement) {
			used.add("remove");
		}

		@Override
		public void visit(TaskSelectStatement statement) {
			used.add("select");
		}

		@Override
		public void visit(TaskSetStatement statement) {
			if (statement.getGrid() != null) {
				used.add("set on an inline cell");
			}
			else if (contentInputs.contains(statement.getExpression())) {
				used.add("set on a content input");
			}
			else {
				used.add("set on a field");
			}
		}

		@Override
		public void visit(TaskGetStatement statement) {
			used.add("get");
		}

		@Override
		public void visit(TaskFindStatement statement) {
			used.add((statement.getBinding() == null) ? "find in a list" : "find in a lookup");
		}

		@Override
		public void visit(TaskActionStatement statement) {
			used.add("action");
		}

		@Override
		public void visit(TaskIfStatement statement) {
			used.add("if");
			statements(statement.getThen());
			statements(statement.getElse());
		}

		@Override
		public void visit(TaskForEachStatement statement) {
			if (statement.getInput() != null) {
				used.add("forEach over an input");
			}
			else if (statement.getBinding() != null) {
				used.add("forEach over a grid");
			}
			else {
				used.add("forEach over a variable");
			}
			statements(statement.getStatements());
		}

		@Override
		public void visit(TaskCallStatement statement) {
			used.add((statement.getTask().indexOf('.') < 0) ? "call by name" : "call by module and name");
		}

		@Override
		public void visit(TaskFailStatement statement) {
			used.add("fail");
		}

		@Override
		public void visit(TaskAskStatement statement) {
			used.add("ask");
		}

		@Override
		public void visit(TaskUnresolvedStatement statement) {
			// no runnable fixture holds one: the validator refuses it, so seeing one here fails the expected set
			used.add("unresolved");
		}
	}
}
