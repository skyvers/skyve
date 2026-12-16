package org.skyve.impl.metadata.repository.task;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;

import java.io.File;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.CORE;
import org.skyve.impl.bind.TaskExpressionEvaluator;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.metadata.repository.task.TaskHold.Kind;
import org.skyve.impl.metadata.task.TaskActionStatement;
import org.skyve.impl.metadata.task.TaskAddStatement;
import org.skyve.impl.metadata.task.TaskAskOption;
import org.skyve.impl.metadata.task.TaskAskStatement;
import org.skyve.impl.metadata.task.TaskCallResult;
import org.skyve.impl.metadata.task.TaskCallStatement;
import org.skyve.impl.metadata.task.TaskCallWith;
import org.skyve.impl.metadata.task.TaskCancelStatement;
import org.skyve.impl.metadata.task.TaskFailStatement;
import org.skyve.impl.metadata.task.TaskFindStatement;
import org.skyve.impl.metadata.task.TaskGetStatement;
import org.skyve.impl.metadata.task.TaskIfStatement;
import org.skyve.impl.metadata.task.TaskNewStatement;
import org.skyve.impl.metadata.task.TaskOpenStatement;
import org.skyve.impl.metadata.task.TaskRemoveStatement;
import org.skyve.impl.metadata.task.TaskSelectStatement;
import org.skyve.impl.metadata.task.TaskSetStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.metadata.task.TaskWhere;
import org.skyve.impl.metadata.task.TaskZoomInStatement;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;

import jakarta.annotation.Nonnull;
import util.AbstractH2Test;

/**
 * Validates and scans tasks unmarshalled from XML against the kitchen sink's agent fixtures and the test module's
 * documents: each check's problem (its path and code, in the order found), every problem of a task rather than the
 * first, the derived effect, the view confirm texts and the holds, {@code call}s through a spy of the repository that
 * answers the callees, and the rules of a stored task (P18).
 */
@SuppressWarnings({"java:S5960", "java:S1192"}) // assertions are test-only; the tasks' XML repeats its statements
class TaskValidatorH2Test extends AbstractH2Test {
	private static final String KITCHEN_SINK = "kitchensink";
	private static final String GRID = "AgentGridFixture";
	private static final String NEW_GRID = "<new document=\"AgentGridFixture\" />";
	private static final String A_BIZ_ID = "4f1c2e1a-0b6d-4c1e-9a3f-2d5e6f7a8b9c";

	@TempDir
	Path temp;

	private Customer c;
	private Module kitchenSink;
	private ProvidedRepository original;
	private ProvidedRepository repository;
	/** The callees the spy answers, by {@code <module>.<Name>}. */
	private final Map<String, TaskMetaData> callees = new HashMap<>();

	/**
	 * Reads the customer and its modules, and puts a spy of the repository in place that answers the callees.
	 */
	@BeforeEach
	void spyTheRepository() {
		c = CORE.getPersistence().getUser().getCustomer();
		kitchenSink = c.getModule(KITCHEN_SINK);
		original = ProvidedRepositoryFactory.get();
		repository = spy(original);
		ProvidedRepositoryFactory.set(repository);
		doAnswer(i -> callees.get(((Module) i.getArgument(1)).getName() + '.' + i.getArgument(2))).when(repository).getTask(any(), any(), anyString());
	}

	/**
	 * Puts the repository back.
	 */
	@AfterEach
	void restoreTheRepository() {
		ProvidedRepositoryFactory.set(original);
	}

	// ======== the root ========

	@Test
	void aTaskThatUsesEveryStatementWellHasNoProblems() {
		TaskMetaData task = task("Sink", "effect=\"updates\"",
									"<inputs>" +
										"<input name=\"label\" type=\"text\" />" +
										"<input name=\"rowsIn\" document=\"AgentGridFixture\" attribute=\"rows\" max=\"3\">" +
											"<input name=\"name\" attribute=\"name\" />" +
											"<input name=\"amount\" document=\"AgentGridFixtureRow\" attribute=\"amount\" default=\"1.50\" />" +
										"</input>" +
									"</inputs>" +
									"<outputs><output name=\"categoryId\" type=\"text\" /><output name=\"rowName\" document=\"AgentGridFixtureRow\" attribute=\"name\" /></outputs>" +
									"<roles><role name=\"dev\" /></roles>",
									NEW_GRID +
									"<set binding=\"name\" expression=\"{el:label}\" />" +
									"<add binding=\"rows\" />" +
									"<set binding=\"name\" expression=\"Row one\" />" +
									"<get binding=\"name\" variable=\"rowName\" />" +
									"<zoomOut />" +
									"<add binding=\"lines\" variable=\"lineId\" />" +
									"<set grid=\"lines\" row=\"{el:lineId}\" binding=\"code\" expression=\"L1\" />" +
									"<select binding=\"lines\" row=\"{el:lineId}\" />" +
									"<remove binding=\"lines\" row=\"{el:lineId}\" />" +
									"<find binding=\"category\" search=\"Office\" variable=\"categoryId\" />" +
									"<set binding=\"category\" expression=\"{el:categoryId}\" />" +
									"<zoomIn binding=\"category\" />" +
									"<get binding=\"name\" variable=\"categoryName\" />" +
									"<zoomOut />" +
									"<find document=\"AgentFixtureCategory\" variable=\"anyCategory\">" +
										"<where column=\"name\" op=\"equals\" expression=\"{el:categoryName}\" />" +
										"<where column=\"kind\" op=\"notNull\" />" +
									"</find>" +
									"<find module=\"kitchensink\" query=\"qAgentFixtureCategories\" variable=\"queried\">" +
										"<where column=\"taxable\" op=\"null\" />" +
									"</find>" +
									"<forEach binding=\"rows\" var=\"rowId\" max=\"5\"><select binding=\"rows\" row=\"{el:rowId}\" /></forEach>" +
									"<forEach input=\"rowsIn\" var=\"item\" />" +
									"<forEach binding=\"qAgentFixtureCategories\" var=\"listedId\" />" +
									"<get binding=\"lockRows\" variable=\"locked\" />" +
									"<if condition=\"{el:locked}\"><then><set binding=\"name\" expression=\"Locked\" /></then>" +
										"<else><fail message=\"Not locked\" /></else></if>" +
									"<save />" +
									"<action name=\"MetaAllow\" />" +
									"<action name=\"HumanAction\" />" +
									"<ok />");
		TaskScan scan = TaskValidator.scan(c, kitchenSink, task, false);
		assertAll(() -> assertEquals(List.of(), heads(validate(task))),
					() -> assertEquals(TaskEffect.updates, scan.effect()),
					() -> assertEquals(List.of(), scan.confirms()),
					() -> assertEquals(List.of(), scan.holds()),
					() -> assertTrue(scan.scanned()));
	}

	/**
	 * A task built in code, where no schema refuses a missing attribute, is validated with each required attribute it
	 * lacks reported as a problem, never thrown over.
	 */
	@Test
	@SuppressWarnings("null") // the model is built with its required attributes left null, which only code can do
	void aTaskBuiltInCodeWithoutItsRequiredAttributesHasProblemsNotAnException() {
		TaskMetaData task = new TaskMetaData();
		task.setDescription("Built in code.");
		task.getRoles().add(new TaskRole());
		task.getInputs().add(new TaskInput());
		task.getOutputs().add(new TaskOutput());
		TaskStatements steps = new TaskStatements();
		List<TaskStatement> statements = steps.getStatements();
		statements.add(new TaskOpenStatement());
		statements.add(new TaskCancelStatement());
		statements.add(new TaskNewStatement());
		statements.add(new TaskSetStatement());
		statements.add(new TaskGetStatement());
		statements.add(new TaskAddStatement());
		statements.add(new TaskRemoveStatement());
		statements.add(new TaskSelectStatement());
		statements.add(new TaskActionStatement());
		TaskFindStatement find = new TaskFindStatement();
		find.setDocument("AgentFixtureCategory");
		find.getWhere().add(new TaskWhere());
		statements.add(find);
		TaskIfStatement ifStatement = new TaskIfStatement();
		ifStatement.setThen(null);
		statements.add(ifStatement);
		TaskCallStatement call = new TaskCallStatement();
		call.getWith().add(new TaskCallWith());
		call.getResults().add(new TaskCallResult());
		statements.add(call);
		statements.add(new TaskZoomInStatement());
		statements.add(new TaskFailStatement());
		task.setSteps(steps);
		TaskMetaData java = new TaskMetaData();
		java.setName("JavaTask");
		java.setEffect(TaskEffect.reads);
		java.setDescription("Built in code.");
		java.setJava(new TaskJava());
		assertAll(() -> assertEquals(List.of("task@name [required]",
												"roles[0]@name [required]",
												"inputs[0]@name [required]",
												"inputs[0] [input]",
												"outputs[0]@name [required]",
												"outputs[0] [output]",
												"steps[0].open@document [required]",
												"steps[0].open@bizId [required]",
												"steps[2].new@document [required]",
												"steps[3].set@binding [required]",
												"steps[3].set@expression [required]",
												"steps[4].get@binding [required]",
												"steps[4].get@variable [required]",
												"steps[5].add@binding [required]",
												"steps[6].remove@binding [required]",
												"steps[6].remove@row [required]",
												"steps[7].select@binding [required]",
												"steps[8].action@name [required]",
												"steps[9].find.where[0]@column [required]",
												"steps[9].find.where[0]@op [required]",
												"steps[9].find@variable [required]",
												"steps[10].if@condition [required]",
												"steps[10].if@then [required]",
												"steps[11].call@task [required]",
												"steps[11].call.with[0]@input [required]",
												"steps[11].call.with[0]@expression [required]",
												"steps[11].call.results[0]@output [required]",
												"steps[11].call.results[0]@variable [required]",
												"steps[12].zoomIn@binding [required]",
												"steps[13].fail@message [required]",
												"task@effect [required]"),
										heads(validate(task))),
					() -> assertEquals(List.of("java@className [required]"), heads(validate(java))));
	}

	@Test
	void aTaskHasStepsOrJavaButNotBothOrNeither() {
		String java = "<java className=\"" + FixtureTaskImplementation.class.getName() + "\" />";
		assertAll(() -> assertEquals(List.of("task [implementation]"), heads(validate(task("Neither", "effect=\"reads\"", "", null)))),
					() -> assertEquals(List.of("task [implementation]"), heads(validate(task("Both", "effect=\"reads\"", "", NEW_GRID + "<cancel />", java, null)))),
					() -> assertEquals(List.of(), heads(validate(task("Java", "effect=\"reads\"", "", null, java, null)))));
	}

	@Test
	void aJavaTasksClassLoadsAndImplementsTheContract() throws Exception {
		Files.createDirectories(temp.resolve("uncompiled"));
		Files.writeString(temp.resolve("uncompiled/Task.java"), "package uncompiled;");
		String basePath = UtilImpl.getAbsoluteBasePath();
		Field field = UtilImpl.class.getDeclaredField("absoluteBasePath");
		field.setAccessible(true);
		try {
			field.set(null, temp.toString() + File.separator);
			assertAll(() -> assertEquals(List.of("java@className [java]"), heads(validate(java("no.such.Task")))),
						() -> assertEquals(List.of("java@className [java]"), heads(validate(java(String.class.getName())))),
						() -> assertEquals(List.of("java@className [java]"), heads(validate(java(org.skyve.metadata.task.TaskImplementation.class.getName())))),
						() -> assertEquals(List.of(), heads(validate(java("uncompiled.Task")))),
						() -> assertEquals(List.of("java [storedJava]"), heads(TaskValidator.validate(c, kitchenSink, java("no.such.Task"), TaskStore.saved))));
		}
		finally {
			field.set(null, basePath);
		}
	}

	@Test
	void aJavaTaskWithNoBasePathNeedsItsClass() throws Exception {
		String basePath = UtilImpl.getAbsoluteBasePath();
		Field field = UtilImpl.class.getDeclaredField("absoluteBasePath");
		field.setAccessible(true);
		try {
			field.set(null, null);
			assertEquals(List.of("java@className [java]"), heads(validate(java("uncompiled.Task"))));
		}
		finally {
			field.set(null, basePath);
		}
	}

	@Test
	void theRolesAreTheModules() {
		assertEquals(List.of("roles[1]@name [role]"),
						heads(validate(task("Roles", "effect=\"reads\"", "<roles><role name=\"dev\" /><role name=\"noSuchRole\" /></roles>", NEW_GRID + "<cancel />"))));
	}

	@Test
	void theDeclaredEffectIsAtLeastTheDerivedOne() {
		assertAll(() -> assertEquals(List.of("task@effect [effect]"), heads(validate(steps("reads", NEW_GRID + "<save />")))),
					() -> assertEquals(List.of(), heads(validate(steps("creates", NEW_GRID + "<save />")))),
					() -> assertEquals(List.of(), heads(validate(steps("external", NEW_GRID + "<cancel />", " confirm=\"human\"")))));
	}

	@Test
	void deletesAndExternalNeedAPersonToConfirm() {
		assertAll(() -> assertEquals(List.of("task@confirm [confirm]"), heads(validate(steps("external", NEW_GRID + "<cancel />")))),
					() -> assertEquals(List.of("task@confirm [confirm]"), heads(validate(steps("deletes", NEW_GRID + "<cancel />", " confirm=\"preview\"")))),
					() -> assertEquals(List.of("task@effect [effect]", "task@confirm [confirm]"), heads(validate(steps("reads", NEW_GRID + "<save /><delete />")))));
	}

	/**
	 * Every problem of a task is listed, in the order of the file, not only the first.
	 */
	@Test
	void everyProblemIsListedNotTheFirstOnly() {
		TaskMetaData task = task("Several", "effect=\"reads\"",
									"<inputs><input name=\"bean\" type=\"text\" /></inputs><roles><role name=\"noSuchRole\" /></roles>",
									"<new document=\"NoSuchDocument\" /><cancel />" +
									NEW_GRID + "<set binding=\"noSuch\" expression=\"x\" /><action name=\"NoSuchAction\" /><save />");
		assertEquals(List.of("roles[0]@name [role]",
								"inputs[0]@name [reserved]",
								"steps[0].new@document [document]",
								"steps[3].set@binding [binding]",
								"steps[4].action@name [action]",
								"task@effect [effect]"),
						heads(validate(task)));
	}

	// ======== inputs and outputs ========

	@Test
	void inputsAreNamedOnceAndBoundOrTyped() {
		TaskMetaData task = task("Inputs", "effect=\"reads\"",
									"<inputs>" +
										"<input name=\"user\" type=\"text\" />" +
										"<input name=\"twice\" type=\"text\" />" +
										"<input name=\"twice\" type=\"integer\" />" +
										"<input name=\"both\" type=\"text\" document=\"AgentGridFixture\" attribute=\"name\" />" +
										"<input name=\"neither\" />" +
										"<input name=\"noAttribute\" document=\"AgentGridFixture\" />" +
										"<input name=\"noDocument\" attribute=\"name\" />" +
										"<input name=\"noModule\" module=\"noSuchModule\" document=\"AgentGridFixture\" attribute=\"name\" />" +
										"<input name=\"otherModule\" module=\"test\" document=\"AllAttributesPersistent\" attribute=\"text\" />" +
										"<input name=\"noSuchDocument\" document=\"NoSuchDocument\" attribute=\"name\" />" +
										"<input name=\"noSuchAttribute\" document=\"AgentGridFixture\" attribute=\"noSuch\" />" +
										"<input name=\"implicit\" document=\"AgentGridFixture\" attribute=\"bizId\" />" +
									"</inputs>" +
									"<outputs>" +
										"<output name=\"twice\" type=\"text\" />" +
										"<output name=\"bothOut\" type=\"text\" document=\"AgentGridFixture\" attribute=\"name\" />" +
										"<output name=\"neitherOut\" />" +
										"<output name=\"badOut\" document=\"AgentGridFixture\" attribute=\"noSuch\" />" +
										"<output name=\"assigned\" document=\"AgentGridFixture\" attribute=\"name\" />" +
									"</outputs>",
									NEW_GRID + "<get binding=\"name\" variable=\"assigned\" /><cancel />");
		assertEquals(List.of("inputs[0]@name [reserved]",
								"inputs[2]@name [duplicate]",
								"inputs[3] [input]",
								"inputs[4] [input]",
								"inputs[5] [input]",
								"inputs[6] [input]",
								"inputs[7]@module [module]",
								"inputs[9]@document [document]",
								"inputs[10]@attribute [binding]",
								"inputs[11]@attribute [binding]",
								"outputs[0]@name [duplicate]",
								"outputs[1] [output]",
								"outputs[2] [output]",
								"outputs[3]@attribute [binding]",
								"outputs[0]@name [output]",
								"outputs[1]@name [output]",
								"outputs[2]@name [output]",
								"outputs[3]@name [output]"),
						heads(validate(task)));
	}

	/**
	 * An input bound to an inverse (one or many) is a type problem, as no value of a run sets an inverse, with nothing
	 * else said of it; a collection input and an association input are not.
	 */
	@Test
	void anInputIsNotAnInverse() {
		TaskMetaData task = task("Inputs", "effect=\"reads\"",
									"<inputs>" +
										"<input name=\"one\" module=\"test\" document=\"InverseOneToOnePersistent\" attribute=\"invAggAssociation\" />" +
										"<input name=\"many\" module=\"test\" document=\"InverseOneToManyPersistent\" attribute=\"invAggAssociation\" max=\"2\">" +
											"<input name=\"text\" attribute=\"text\" />" +
										"</input>" +
										"<input name=\"rows\" document=\"AgentGridFixture\" attribute=\"rows\" max=\"2\"><input name=\"name\" attribute=\"name\" /></input>" +
										"<input name=\"category\" document=\"AgentGridFixture\" attribute=\"category\" />" +
									"</inputs>",
									NEW_GRID + "<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("inputs[0]@attribute [type]", "inputs[1]@attribute [type]"), heads(problems)),
					() -> assertEquals("invAggAssociation is an inverse, which an input cannot be: an input sets a field, an association or a collection",
										problems.get(0).message()));
	}

	/**
	 * A bound output is one value a run can return: an output bound to a collection or an inverse is a type problem
	 * (the runner cannot return one), and one bound to a field or an association is not.
	 */
	@Test
	void anOutputIsNotACollectionOrAnInverse() {
		TaskMetaData task = task("Outputs", "effect=\"reads\"",
									"<outputs>" +
										"<output name=\"lines\" document=\"AgentGridFixture\" attribute=\"lines\" />" +
										"<output name=\"one\" module=\"test\" document=\"InverseOneToOnePersistent\" attribute=\"invAggAssociation\" />" +
										"<output name=\"many\" module=\"test\" document=\"InverseOneToManyPersistent\" attribute=\"invAggAssociation\" />" +
										"<output name=\"named\" document=\"AgentGridFixture\" attribute=\"name\" />" +
										"<output name=\"category\" document=\"AgentGridFixture\" attribute=\"category\" />" +
									"</outputs>",
									NEW_GRID +
									"<get binding=\"lines\" variable=\"lines\" />" +
									"<get binding=\"name\" variable=\"named\" />" +
									"<get binding=\"category\" variable=\"category\" />" +
									"<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("outputs[0]@attribute [type]",
												"outputs[1]@attribute [type]",
												"outputs[2]@attribute [type]",
												"steps[1].get@binding [binding]",
												"outputs[1]@name [output]",
												"outputs[2]@name [output]"),
										heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("lines is a collection, which an output cannot be"), problems.get(0).message()),
					() -> assertTrue(problems.get(1).message().contains("invAggAssociation is an inverse, which an output cannot be"), problems.get(1).message()));
	}

	@Test
	void onlyACollectionInputHasNestedInputsAndAMax() {
		TaskMetaData task = task("Collections", "effect=\"reads\"",
									"<inputs>" +
										"<input name=\"nestedText\" type=\"text\"><input name=\"x\" type=\"text\" /></input>" +
										"<input name=\"maxText\" type=\"text\" max=\"2\" />" +
										"<input name=\"noNested\" document=\"AgentGridFixture\" attribute=\"rows\" />" +
										"<input name=\"zeroMax\" document=\"AgentGridFixture\" attribute=\"rows\" max=\"0\"><input name=\"name\" attribute=\"name\" /></input>" +
										"<input name=\"nested\" document=\"AgentGridFixture\" attribute=\"rows\">" +
											"<input name=\"wrongDocument\" document=\"AgentGridFixture\" attribute=\"name\" />" +
											"<input name=\"missing\" attribute=\"noSuch\" />" +
											"<input name=\"noAttribute\" />" +
										"</input>" +
										"<input name=\"unresolved\" document=\"AgentGridFixture\" attribute=\"noSuch\" max=\"2\"><input name=\"x\" type=\"text\" /></input>" +
									"</inputs>",
									NEW_GRID + "<cancel />");
		assertEquals(List.of("inputs[0] [input]",
								"inputs[1]@max [input]",
								"inputs[2] [input]",
								"inputs[3]@max [input]",
								"inputs[4].inputs[0]@document [document]",
								"inputs[4].inputs[1]@attribute [binding]",
								"inputs[4].inputs[2] [input]",
								"inputs[5]@attribute [binding]"),
						heads(validate(task)));
	}

	@Test
	void aDefaultIsALiteralOfItsInputsType() {
		TaskMetaData task = task("Defaults", "effect=\"reads\"",
									"<inputs>" +
										"<input name=\"text\" type=\"text\" default=\"x\" />" +
										"<input name=\"integer\" type=\"integer\" default=\"12\" />" +
										"<input name=\"badInteger\" type=\"integer\" default=\"1.5\" />" +
										"<input name=\"longInteger\" type=\"longInteger\" default=\"12\" />" +
										"<input name=\"decimal2\" type=\"decimal2\" default=\"-12.50\" />" +
										"<input name=\"badDecimal\" type=\"decimal5\" default=\"1e3\" />" +
										"<input name=\"bool\" type=\"bool\" default=\"false\" />" +
										"<input name=\"badBool\" type=\"bool\" default=\"yes\" />" +
										"<input name=\"date\" type=\"date\" default=\"2026-12-31\" />" +
										"<input name=\"badDate\" type=\"date\" default=\"2026-02-30\" />" +
										"<input name=\"time\" type=\"time\" default=\"13:45:00\" />" +
										"<input name=\"dateTime\" type=\"dateTime\" default=\"2026-12-31T13:45:00\" />" +
										"<input name=\"content\" type=\"content\" default=\"x\" />" +
										"<input name=\"code\" document=\"AgentGridFixture\" attribute=\"kind\" default=\"Office\" />" +
										"<input name=\"badCode\" document=\"AgentGridFixture\" attribute=\"kind\" default=\"Home\" />" +
										"<input name=\"timestamp\" module=\"test\" document=\"AllAttributesPersistent\" attribute=\"timestamp\" default=\"2026-12-31T13:45:00\" />" +
										"<input name=\"association\" document=\"AgentGridFixture\" attribute=\"category\" default=\"x\" />" +
										"<input name=\"unresolved\" document=\"AgentGridFixture\" attribute=\"noSuch\" default=\"x\" />" +
										// as the runner reads them: no more places than the type keeps, and geometry as WKT
										"<input name=\"tooPrecise\" type=\"decimal2\" default=\"1.505\" />" +
										"<input name=\"geometry\" document=\"KitchenSink\" attribute=\"geometry\" default=\"POINT (1 2)\" />" +
										"<input name=\"badGeometry\" document=\"KitchenSink\" attribute=\"geometry\" default=\"POINT\" />" +
									"</inputs>",
									NEW_GRID + "<cancel />");
		assertEquals(List.of("inputs[2]@default [default]",
								"inputs[5]@default [default]",
								"inputs[7]@default [default]",
								"inputs[9]@default [default]",
								"inputs[12]@default [default]",
								"inputs[14]@default [default]",
								"inputs[16]@default [default]",
								"inputs[17]@attribute [binding]",
								"inputs[18]@default [default]",
								"inputs[20]@default [default]"),
						heads(validate(task)));
	}

	// ======== where the steps are ========

	@Test
	void aStatementOnARecordNeedsOneOpen() {
		TaskMetaData task = steps("updates",
									"<set binding=\"name\" expression=\"x\" />" +
									"<ok />" +
									"<save />" +
									"<delete />" +
									"<zoomIn binding=\"category\" />" +
									"<add binding=\"rows\" />" +
									"<select binding=\"rows\" />" +
									"<remove binding=\"rows\" row=\"r1\" />" +
									"<get binding=\"name\" variable=\"v\" />" +
									"<action name=\"MetaAllow\" />" +
									"<zoomOut />" +
									"<cancel />" +
									"<find binding=\"category\" search=\"x\" variable=\"found\" />" +
									"<forEach binding=\"rows\" />");
		assertEquals(List.of("steps[0].set [noRecord]",
								"steps[1].ok [noRecord]",
								"steps[2].save [noRecord]",
								"steps[3].delete [noRecord]",
								"steps[4].zoomIn [noRecord]",
								"steps[5].add [noRecord]",
								"steps[6].select [noRecord]",
								"steps[7].remove [noRecord]",
								"steps[8].get [noRecord]",
								"steps[9].action [noRecord]",
								"steps[10].zoomOut [noRecord]",
								"steps[11].cancel [noRecord]",
								"steps[12].find [noRecord]",
								"steps[13].forEach [noRecord]"),
						heads(validate(task)));
	}

	@Test
	void saveOkAndDeleteAreOnlyAtTheRecord() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<zoomOut />" +
									"<zoomIn binding=\"category\" />" +
									"<save />" +
									"<ok />" +
									NEW_GRID +
									"<zoomIn binding=\"rows\" row=\"r1\" />" +
									"<delete />");
		assertEquals(List.of("steps[1].zoomOut [zoomOut]",
								"steps[3].save [zoomedIn]",
								"steps[4].ok [zoomedIn]",
								"steps[7].delete [zoomedIn]"),
						heads(validate(task)));
	}

	@Test
	void zoomInNamesARelationOrAListGridOfAQuery() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<zoomIn binding=\"name\" />" +
									"<zoomOut />" +
									"<zoomIn binding=\"noSuch\" />" +
									"<zoomOut />" +
									"<zoomIn binding=\"qAgentFixtureCategories\" row=\"r1\" />" +
									"<set binding=\"taxable\" expression=\"x\" />" +
									"<cancel />" +
									"<set binding=\"name\" expression=\"Back on the grid fixture\" />" +
									"<cancel />" +
									"<new document=\"ModelLookupFixture\" />" +
									"<zoomIn binding=\"LookupValuesModel\" />" +
									"<zoomOut />" +
									"<add binding=\"LookupValuesModel\" />" +
									"<cancel />");
		assertEquals(List.of("steps[1].zoomIn@binding [binding]",
								"steps[3].zoomIn@binding [binding]",
								"steps[6].set@expression [type]",
								"steps[11].zoomIn@binding [binding]",
								"steps[13].add@binding [binding]"),
						heads(validate(task)));
	}

	/**
	 * A {@code zoomIn} and a {@code remove} are refused as the engine refuses them: a grid or list grid zoomed into
	 * without a row, an association zoomed into with one, and a remove of a list grid. (A remove without a row fails
	 * the schema at load; one built in code is a {@code required} problem.)
	 */
	@Test
	void zoomInAndRemoveNameTheRowsTheEngineNeeds() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<zoomIn binding=\"rows\" />" +
									"<zoomOut />" +
									"<zoomIn binding=\"category\" row=\"r1\" />" +
									"<zoomOut />" +
									"<zoomIn binding=\"qAgentFixtureCategories\" />" +
									"<cancel />" +
									"<remove binding=\"qAgentFixtureCategories\" row=\"r1\" />" +
									"<zoomIn binding=\"rows\" row=\"r1\" />" +
									"<zoomOut />" +
									"<zoomIn binding=\"category\" />" +
									"<zoomOut />" +
									"<cancel />");
		assertEquals(List.of("steps[1].zoomIn@row [binding]",
								"steps[3].zoomIn@row [binding]",
								"steps[5].zoomIn@row [binding]",
								"steps[7].remove@binding [binding]"),
						heads(validate(task)));
	}

	@Test
	void addNamesAGridACollectionALookupOrAListGrid() {
		TaskMetaData task = steps("creates",
									NEW_GRID +
									"<add binding=\"name\" />" +
									"<zoomOut />" +
									"<add binding=\"noSuch\" />" +
									"<zoomOut />" +
									"<add binding=\"category\" variable=\"categoryId\" />" +
									"<set binding=\"name\" expression=\"New category\" />" +
									"<zoomOut />" +
									"<add binding=\"qAgentFixtureCategories\" />" +
									"<set binding=\"name\" expression=\"Listed category\" />" +
									"<ok />" +
									"<add binding=\"lines\" />" +
									"<ok />");
		assertEquals(List.of("steps[1].add@binding [binding]",
								"steps[3].add@binding [binding]"),
						heads(validate(task)));
	}

	@Test
	void setNamesAFieldThatTakesTheExpressionsType() {
		TaskMetaData task = task("Sets", "effect=\"reads\"", "<inputs><input name=\"label\" type=\"text\" /></inputs>",
									NEW_GRID +
									"<set grid=\"lines\" binding=\"code\" expression=\"x\" />" +
									"<set binding=\"name\" row=\"r1\" expression=\"x\" />" +
									"<set grid=\"name\" row=\"r1\" binding=\"code\" expression=\"x\" />" +
									"<set grid=\"noSuch\" row=\"r1\" binding=\"code\" expression=\"x\" />" +
									"<set binding=\"bizId\" expression=\"x\" />" +
									"<set binding=\"rows\" expression=\"x\" />" +
									"<set binding=\"lockRows\" expression=\"{el:label}\" />" +
									"<set binding=\"name.x\" expression=\"x\" />" +
									"<set grid=\"lines\" row=\"r1\" binding=\"noSuch\" expression=\"x\" />" +
									"<cancel />" +
									"<new module=\"test\" document=\"InverseOneToOnePersistent\" />" +
									"<set binding=\"invAggAssociation\" expression=\"x\" />" +
									"<cancel />");
		assertEquals(List.of("steps[1].set@row [binding]",
								"steps[2].set@row [binding]",
								"steps[3].set@grid [binding]",
								"steps[4].set@grid [binding]",
								"steps[5].set@binding [binding]",
								"steps[6].set@binding [binding]",
								"steps[7].set@expression [type]",
								"steps[8].set@binding [binding]",
								"steps[9].set@binding [binding]",
								"steps[12].set@binding [binding]"),
						heads(validate(task)));
	}

	@Test
	void getNamesAFieldAndDefinesAVariableOfItsType() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<get binding=\"noSuch\" variable=\"v\" />" +
									"<get binding=\"name\" variable=\"bean\" />" +
									"<get binding=\"lockRows\" variable=\"locked\" />" +
									"<forEach variable=\"locked\" />" +
									"<get binding=\"rows\" variable=\"rowIds\" />" +
									"<forEach variable=\"rowIds\" />" +
									"<forEach variable=\"v\" />" +
									"<cancel />");
		// the agent view has no grid that a get can read rows of (D-C)
		assertEquals(List.of("steps[1].get@binding [binding]",
								"steps[2].get@variable [reserved]",
								"steps[4].forEach@variable [forEach]",
								"steps[5].get@binding [binding]"),
						heads(validate(task)));
	}

	@Test
	void findIsALookupOrAList() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<find variable=\"neither\" />" +
									"<find binding=\"category\" search=\"x\" document=\"AgentFixtureCategory\" variable=\"both\" />" +
									"<find binding=\"name\" search=\"x\" variable=\"notALookup\" />" +
									"<find binding=\"noSuch\" search=\"x\" variable=\"noBinding\" />" +
									"<find document=\"NoSuchDocument\" variable=\"noDocument\"><where column=\"name\" op=\"equals\" expression=\"x\" /></find>" +
									"<find query=\"noSuchQuery\" variable=\"noQuery\"><where column=\"name\" op=\"equals\" expression=\"x\" /></find>" +
									"<find module=\"noSuchModule\" query=\"qAgentFixtureCategories\" variable=\"noModule\" />" +
									"<find document=\"AgentFixtureCategory\" variable=\"wheres\">" +
										"<where column=\"name\" op=\"null\" expression=\"x\" />" +
										"<where column=\"name\" op=\"equals\" />" +
										"<where column=\"noSuch\" op=\"in\" expression=\"x\" />" +
									"</find>" +
									"<find query=\"qAgentFixtureCategories\" variable=\"columns\">" +
										"<where column=\"name\" op=\"startsWith\" expression=\"x\" />" +
										"<where column=\"active\" op=\"equals\" expression=\"x\" />" +
									"</find>" +
									"<cancel />");
		assertEquals(List.of("steps[1].find [find]",
								"steps[2].find [find]",
								"steps[3].find@binding [find]",
								"steps[4].find@binding [binding]",
								"steps[5].find@document [document]",
								"steps[6].find@query [find]",
								"steps[7].find@module [module]",
								"steps[8].find.where[0]@expression [find]",
								"steps[8].find.where[1]@expression [find]",
								"steps[8].find.where[2]@column [binding]",
								"steps[9].find.where[1]@column [find]"),
						heads(validate(task)));
	}

	/**
	 * A {@code where}'s values are counted for its operator: {@code in} needs one or more, another operator takes one,
	 * {@code notNull} takes none, the expression attribute and value children do not mix, and a value is an expression
	 * or plain text.
	 */
	@Test
	void whereValuesAreCountedForTheOperator() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<find document=\"AgentFixtureCategory\" variable=\"counts\">" +
										"<where column=\"name\" op=\"in\" />" +
										"<where column=\"name\" op=\"equals\"><value>a</value><value>b</value></where>" +
										"<where column=\"name\" op=\"equals\" expression=\"a\"><value>b</value></where>" +
										"<where column=\"name\" op=\"notNull\"><value>a</value></where>" +
										"<where column=\"name\" op=\"in\"><value expression=\"a\">b</value><value /></where>" +
										"<where column=\"name\" op=\"in\"><value>a</value><value>b</value><value expression=\"{el:'c'}\" /></where>" +
										"<where column=\"name\" op=\"equals\"><value>a</value></where>" +
									"</find>" +
									"<cancel />");
		assertEquals(List.of("steps[1].find.where[0]@expression [find]",
								"steps[1].find.where[1].value[1] [find]",
								"steps[1].find.where[2]@expression [find]",
								"steps[1].find.where[3].value[0] [find]",
								"steps[1].find.where[4].value[0] [find]",
								"steps[1].find.where[4].value[1] [find]"),
						heads(validate(task)));
	}

	/**
	 * Each value of a {@code where} is typed in the task mode and checked against the column's type, of a document or
	 * of a query, and a value the column cannot take is reported at its position. A query's column without a binding,
	 * such as an expression, is no attribute, so its type is not known and its value is not checked.
	 */
	@Test
	void whereValuesAreTypedAgainstTheColumn() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<find document=\"AgentFixtureCategory\" variable=\"types\">" +
										"<where column=\"name\" op=\"in\"><value>Plain</value><value expression=\"{el:'Typed'}\" /><value expression=\"{el:1}\" /></where>" +
										"<where column=\"taxable\" op=\"in\"><value expression=\"{el:true}\" /><value>true</value></where>" +
										"<where column=\"taxRate\" op=\"in\"><value>1.5</value><value>abc</value></where>" +
										"<where column=\"taxable\" op=\"equals\" expression=\"{el:'yes'}\" />" +
										"<where column=\"name\" op=\"in\"><value expression=\"{el:[1, 2]}\" /></where>" +
									"</find>" +
									"<find query=\"qAgentFixtureCategories\" variable=\"queried\">" +
										"<where column=\"kind\" op=\"in\"><value>a</value><value expression=\"{el:2}\" /></where>" +
										"<where column=\"taxRate\" op=\"in\" expression=\"1.25\" />" +
									"</find>" +
									"<find query=\"qVueListGridRows\" variable=\"doubled\">" +
										"<where column=\"doubled\" op=\"equals\" expression=\"{el:'x'}\" />" +
									"</find>" +
									"<cancel />");
		assertEquals(List.of("steps[1].find.where[0].value[2]@expression [type]",
								"steps[1].find.where[1].value[1] [type]",
								"steps[1].find.where[2].value[1] [type]",
								"steps[1].find.where[3]@expression [type]",
								"steps[1].find.where[4].value[0]@expression [expressionRefused]",
								"steps[2].find.where[0].value[1]@expression [type]"),
						heads(validate(task)));
	}

	@Test
	void anActionExistsOnTheDocumentAndAnAgentMayRunIt() {
		TaskMetaData task = steps("external",
									NEW_GRID +
									"<action name=\"NoSuchAction\" />" +
									"<action name=\"MetaNever\" />" +
									"<action name=\"MetaHuman\" />" +
									"<set binding=\"runMetaNever\" expression=\"x\" />" +
									"<cancel />" +
									"<new document=\"NoSuchDocument\" />" +
									"<action name=\"Unknowable\" />" +
									"<cancel />",
									" confirm=\"human\"");
		TaskScan scan = TaskValidator.scan(c, kitchenSink, task, false);
		assertAll(() -> assertEquals(List.of("steps[1].action@name [action]",
												"steps[2].action@name [action]",
												"steps[4].set [action]",
												"steps[4].set@expression [type]",
												"steps[6].new@document [document]"),
										heads(validate(task))),
					() -> assertEquals(TaskEffect.external, scan.effect()),
					() -> assertEquals(List.of(new TaskHold(Kind.action, "kitchensink.AgentGridFixture.MetaHuman")), scan.holds()));
	}

	@Test
	void removeAndSelectNameAGridsCollectionOrAListGrid() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<select binding=\"name\" />" +
									"<remove binding=\"noSuch\" row=\"r1\" />" +
									"<select binding=\"qAgentFixtureCategories\" row=\"r1\" />" +
									"<cancel />");
		assertEquals(List.of("steps[1].select@binding [binding]", "steps[2].remove@binding [binding]"), heads(validate(task)));
	}

	@Test
	void aBindingGoesThroughRelationsAndParentsToAField() {
		TaskMetaData task = steps("reads",
									NEW_GRID +
									"<set binding=\"parent.name\" expression=\"x\" />" +
									"<set binding=\".\" expression=\"x\" />" +
									"<set binding=\"rows[0].name\" expression=\"x\" />" +
									"<set binding=\"noSuch.name\" expression=\"x\" />" +
									"<add binding=\"rows\" />" +
									"<set binding=\"parent\" expression=\"x\" />" +
									"<zoomOut />" +
									"<cancel />" +
									"<new module=\"test\" document=\"MappedExtensionSingleStrategy\" />" +
									"<zoomIn binding=\"composedAssociation\" />" +
									"<get binding=\"bizKey\" variable=\"key\" />" +
									"<zoomOut />" +
									"<set binding=\"text.\" expression=\"x\" />" +
									"<set binding=\"composedAssociation..text\" expression=\"x\" />" +
									"<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].set@binding [binding]",
												"steps[2].set@binding [binding]",
												"steps[3].set@binding [binding]",
												"steps[4].set@binding [binding]",
												"steps[6].set@binding [binding]",
												"steps[11].get@binding [binding]",
												"steps[13].set@binding [binding]",
												"steps[14].set@binding [binding]"),
										heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("is not a child document"), problems.get(0).message()),
					() -> assertEquals("The binding is empty", problems.get(1).message()),
					() -> assertTrue(problems.get(2).message().contains("names a row inside the binding"), problems.get(2).message()),
					() -> assertTrue(problems.get(3).message().contains("has no attribute noSuch"), problems.get(3).message()),
					() -> assertTrue(problems.get(4).message().contains("ends at parent"), problems.get(4).message()),
					() -> assertTrue(problems.get(5).message().contains("has no widget for bizKey that a get can use"), problems.get(5).message()),
					() -> assertTrue(problems.get(6).message().contains("text. has an empty part"), problems.get(6).message()),
					() -> assertTrue(problems.get(7).message().contains("has an empty part"), problems.get(7).message()));
	}

	@Test
	void aDocumentIsInAModuleOfTheCustomer() {
		TaskMetaData task = task("Modules", "effect=\"reads\"", "<inputs><input name=\"flag\" type=\"bool\" /></inputs>",
									"<new module=\"noSuchModule\" document=\"AgentGridFixture\" />" +
									"<zoomIn binding=\"rows\" />" +
									"<zoomOut />" +
									"<cancel />" +
									"<open document=\"AgentGridFixture\" bizId=\"{el:flag}\" />" +
									"<cancel />");
		assertEquals(List.of("steps[0].new@module [module]", "steps[4].open@bizId [type]"), heads(validate(task)));
	}

	/**
	 * The task mode's refusals are expression problems: a decimal literal, a {@code Double} result (a division or a
	 * remainder of whole numbers), more than its length or its nesting, a name the task does not have, a decimal made
	 * from text that is not a literal (with its function as the fix), an input named like a fixed function; and what it
	 * types is checked: {@code newDecimal2FromString(text)} is a decimal, and a row of a grid by index types from the
	 * row's document.
	 */
	@Test
	void anExpressionTheTaskModeRefusesOrCannotTypeIsAProblem() {
		String inputs = "<inputs><input name=\"quantity\" type=\"integer\" /><input name=\"amount\" type=\"decimal2\" />" +
							"<input name=\"label\" type=\"text\" /></inputs>";
		String nested = "(".repeat(70) + "label" + ")".repeat(70);
		TaskMetaData task = task("Expressions", "effect=\"reads\"", inputs,
									NEW_GRID +
									"<set binding=\"humanCount\" expression=\"{el:quantity * 1.5}\" />" +
									"<set binding=\"humanCount\" expression=\"{el:quantity / 2}\" />" +
									"<set binding=\"humanCount\" expression=\"{el:amount mod 3}\" />" +
									"<set binding=\"name\" expression=\"{el:'" + "x".repeat(4100) + "'}\" />" +
									"<set binding=\"name\" expression=\"{el:" + nested + "}\" />" +
									"<set binding=\"name\" expression=\"{el:noSuchName}\" />" +
									"<add binding=\"rows\" />" +
									"<set binding=\"amount\" expression=\"{el:Decimal2(label)}\" />" +
									"<set binding=\"amount\" expression=\"{el:newDecimal2FromString(label)}\" />" +
									"<zoomOut />" +
									"<set binding=\"lockRows\" expression=\"{el:bean.rows[0].name}\" />" +
									"<set binding=\"name\" expression=\"{el:bean.rows[0].name}\" />" +
									"<cancel />");
		TaskMetaData named = task("Named", "effect=\"reads\"", "<inputs><input name=\"newDecimal2\" type=\"text\" /></inputs>",
									NEW_GRID + "<set binding=\"name\" expression=\"{el:newDecimal2}\" /><cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].set@expression [expressionRefused]",
												"steps[2].set@expression [expressionRefused]",
												"steps[3].set@expression [expressionRefused]",
												"steps[4].set@expression [expressionRefused]",
												"steps[5].set@expression [expressionRefused]",
												"steps[6].set@expression [expressionRefused]",
												"steps[8].set@expression [expressionRefused]",
												"steps[11].set@expression [type]"),
										heads(problems)),
					() -> assertTrue(problems.get(6).message().contains("Write `newDecimal2FromString(label)`"), problems.get(6).message()),
					() -> assertTrue(problems.get(7).message().contains("is a String"), problems.get(7).message()),
					// the name is reported at its declaration; its use is the refused newDecimal2 function
					() -> assertEquals(List.of("inputs[0]@name [reserved]", "steps[1].set@expression [expressionRefused]"), heads(validate(named))));
	}

	/**
	 * A decimal operator is refused when the task is validated, not on every run, for an input and for a variable that
	 * a {@code get} reads from a decimal field, which are typed as Skyve decimals; the decimal's method, with a wider
	 * argument narrowed explicitly, is not.
	 */
	@Test
	void aDecimalOperatorIsAProblemAndItsMethodIsNot() {
		String inputs = "<inputs><input name=\"rate\" type=\"decimal10\" /><input name=\"amount\" type=\"decimal2\" /></inputs>";
		TaskMetaData task = task("Products", "effect=\"reads\"", inputs,
									NEW_GRID +
									"<add binding=\"rows\" />" +
									"<set binding=\"amount\" expression=\"{el:rate * amount}\" />" +
									"<set binding=\"amount\" expression=\"{el:amount / 3}\" />" +
									"<get binding=\"amount\" variable=\"rowAmount\" />" +
									"<set binding=\"amount\" expression=\"{el:rowAmount * rate}\" />" +
									"<set binding=\"amount\" expression=\"{el:amount.multiply(newDecimal2FromDecimal(rate))}\" />" +
									"<set binding=\"amount\" expression=\"{el:amount.divide(newDecimal2(3))}\" />" +
									"<set binding=\"amount\" expression=\"{el:rowAmount.multiply(newDecimal2FromDecimal(rate))}\" />" +
									"<zoomOut />" +
									"<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[2].set@expression [expressionRefused]",
												"steps[3].set@expression [expressionRefused]",
												"steps[5].set@expression [expressionRefused]"),
										heads(problems), problems::toString),
					() -> assertTrue(problems.get(0).message().contains("Write `rate.multiply(amount)`"), problems.get(0).message()));
	}

	@Test
	void aContentFieldTakesAContentInput() {
		TaskMetaData task = task("Contents", "effect=\"reads\"", "<inputs><input name=\"file\" type=\"content\" /><input name=\"flag\" type=\"bool\" /></inputs>",
									"<new document=\"ConditionsFixture\" />" +
									"<set binding=\"content1\" expression=\"{el:file}\" />" +
									"<set binding=\"content1\" expression=\"{el:flag}\" />" +
									"<cancel />");
		assertEquals(List.of("steps[2].set@expression [type]"), heads(validate(task)));
	}

	@Test
	void theViewsDeleteConfirmTextIsTheOneTheEngineShows() {
		substituteView("AgentFixtureCategory",
								"<form><column /><row><item><textField binding=\"name\" /></item></row></form>" +
								"<actions><delete confirm=\"Really delete this category?\" /></actions>");
		TaskMetaData task = steps("deletes",
									"<new document=\"AgentFixtureCategory\" /><save /><delete />" +
									"<new document=\"AgentFrameFixture\" /><set binding=\"name\" expression=\"x\" /><save /><delete />",
									" confirm=\"human\"");
		TaskScan scan = TaskValidator.scan(c, kitchenSink, task, false);
		assertAll(() -> assertEquals(List.of(), heads(validate(task))),
					() -> assertEquals("Really delete this category?", scan.confirms().get(0)),
					() -> assertEquals(2, scan.confirms().size(), scan.confirms().toString()),
					() -> assertEquals(List.of(new TaskHold(Kind.delete, "kitchensink.AgentFixtureCategory"), new TaskHold(Kind.delete, "kitchensink.AgentFrameFixture")),
										scan.holds()));
	}

	/**
	 * A view that cannot be read is a problem at the first statement that reads it, once for each view, never passed
	 * over as a view with no widgets.
	 */
	@Test
	void aViewThatCannotBeReadIsAProblem() {
		doThrow(new MetaDataException("no view")).when(repository).getView(anyString(), any(), argThat(named("AgentFrameFixture")), anyString());
		TaskMetaData task = steps("deletes",
									"<new document=\"AgentFrameFixture\" /><set binding=\"name\" expression=\"x\" /><set binding=\"name\" expression=\"y\" />" +
									"<save /><set binding=\"name\" expression=\"z\" /><delete />",
									" confirm=\"human\"");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].set [view]", "steps[4].set [view]"), heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("cannot be read: no view"), problems.get(0).message()));
	}

	/**
	 * A grid's selected handler that runs a transfer or built-in action is a problem at a {@code select} of the grid
	 * only, as the engine runs selected handlers for nothing else: adding a row and setting it are not refused.
	 */
	@Test
	void aGridsSelectedUnsupportedActionIsAProblemOnlyForASelect() {
		substituteView("AgentGridFixture",
								"<dataGrid binding=\"rows\" inline=\"true\"><boundColumn binding=\"name\" />" +
									"<onSelectedHandlers><server action=\"Exporting\" /><server action=\"Saving\" /></onSelectedHandlers></dataGrid>" +
								"<actions><download className=\"RowsDownload\" name=\"Exporting\" displayName=\"Export\" />" +
								"<save name=\"Saving\" displayName=\"Save\" /></actions>");
		List<TaskProblem> sets = validate(steps("reads",
												"<new document=\"AgentGridFixture\" /><add binding=\"rows\" variable=\"row\" />" +
												"<set grid=\"rows\" row=\"{el:row}\" binding=\"name\" expression=\"x\" /><cancel />"));
		List<TaskProblem> selects = validate(steps("reads",
													"<new document=\"AgentGridFixture\" /><add binding=\"rows\" variable=\"row\" />" +
													"<select binding=\"rows\" row=\"{el:row}\" /><cancel />"));

		assertAll(() -> assertEquals(List.of(), sets, sets.toString()),
					() -> assertEquals(List.of("rows's handler runs Exporting (a download action), which agents cannot run",
												"rows's handler runs Saving (a built-in action), which agents cannot run"),
										selects.stream().map(TaskProblem::message).toList()),
					() -> assertEquals(List.of("steps[2].select [action]", "steps[2].select [action]"), heads(selects)));
	}

	/**
	 * A handler action the engine refuses as unsupported (a transfer action or a built-in one), or one whose action file
	 * cannot be read, is a problem at the statement that fires it, and so is an action statement naming an action that
	 * cannot be read.
	 */
	@Test
	void aHandlerActionAnAgentCannotRunIsAProblem() {
		substituteView("AgentFixtureCategory",
								"<form><column /><row><item><textField binding=\"name\"><onChangedHandlers>" +
									"<server action=\"Exporting\" /><server action=\"Saving\" /><server action=\"Uploading\" />" +
								"</onChangedHandlers></textField></item></row>" +
								"<row><item><checkBox binding=\"taxable\" triState=\"false\"><onChangedHandlers><server action=\"Broken\" /></onChangedHandlers></checkBox></item></row>" +
								"<row><item><checkBox binding=\"active\" triState=\"false\"><onChangedHandlers>" +
									"<server action=\"BizExporting\" /><server action=\"BizImporting\" /><server action=\"Reporting\" /><server action=\"Printing\" />" +
								"</onChangedHandlers></checkBox></item></row></form>" +
								"<actions><download className=\"CategoryDownload\" name=\"Exporting\" displayName=\"Export\" />" +
								"<export className=\"CategoryExport\" name=\"BizExporting\" displayName=\"BizPort export\" />" +
								"<import className=\"CategoryImport\" name=\"BizImporting\" displayName=\"BizPort import\" />" +
								"<report name=\"Reporting\" displayName=\"Report\" moduleName=\"kitchensink\" documentName=\"AgentFixtureCategory\" reportName=\"Categories\" />" +
								"<print name=\"Printing\" displayName=\"Print\" />" +
								"<upload className=\"CategoryUpload\" name=\"Uploading\" displayName=\"Upload\" />" +
								"<save name=\"Saving\" displayName=\"Save\" />" +
								"<action className=\"Broken\" displayName=\"Broken\" /></actions>");
		doThrow(new MetaDataException("bad action file")).when(repository).getMetaDataAction(any(), argThat(named("AgentFixtureCategory")), eq("Broken"));
		TaskMetaData task = task("Handlers", "effect=\"updates\"", "<inputs><input name=\"flag\" type=\"bool\" /></inputs>",
									"<new document=\"AgentFixtureCategory\" />" +
									"<set binding=\"name\" expression=\"x\" />" +
									"<set binding=\"taxable\" expression=\"{el:flag}\" />" +
									"<set binding=\"active\" expression=\"{el:flag}\" />" +
									"<action name=\"Broken\" />" +
									"<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].set [action]",
												"steps[1].set [action]",
												"steps[1].set [action]",
												"steps[2].set [action]",
												"steps[3].set [action]",
												"steps[3].set [action]",
												"steps[3].set [action]",
												"steps[3].set [action]",
												"steps[4].action@name [action]"),
										heads(problems)),
					() -> assertEquals(List.of("name's handler runs Exporting (a download action), which agents cannot run",
												"name's handler runs Saving (a built-in action), which agents cannot run",
												"name's handler runs Uploading (an upload action), which agents cannot run"),
										problems.subList(0, 3).stream().map(TaskProblem::message).toList()),
					() -> assertTrue(problems.get(3).message().contains("Broken, which cannot be read: bad action file"), problems.get(3).message()),
					() -> assertEquals(List.of("active's handler runs BizExporting (a BizPort export action), which agents cannot run",
												"active's handler runs BizImporting (a BizPort import action), which agents cannot run",
												"active's handler runs Reporting (a report action), which agents cannot run",
												"active's handler runs Printing (a print action), which agents cannot run"),
										problems.subList(4, 8).stream().map(TaskProblem::message).toList()),
					() -> assertTrue(problems.get(8).message().contains("cannot be read: bad action file"), problems.get(8).message()));
	}

	@Test
	void anActionIsOneTheAgentViewOffers() {
		substituteView("AgentFixture", "<form><column /><row><item><textField binding=\"reference\" /></item></row></form><actions><defaults /></actions>");
		TaskMetaData task = steps("updates", "<new document=\"AgentFixture\" /><action name=\"Approve\" /><cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].action@name [action]"), heads(problems)),
					() -> assertEquals("The agent view of kitchensink.AgentFixture does not offer Approve, so an agent cannot run it", problems.get(0).message()));
	}

	@Test
	void theBranchesMessageNamesWhereEachEnds() {
		TaskMetaData task = task("Where", "effect=\"reads\"", "<inputs><input name=\"flag\" type=\"bool\" /></inputs>",
									NEW_GRID +
									"<if condition=\"{el:flag}\"><then><new document=\"AgentFixture\" /><zoomIn binding=\"category\" /></then></if>" +
									"<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].if [branches]"), heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("kitchensink.AgentGridFixture | kitchensink.AgentFixture > kitchensink.AgentFixtureCategory and kitchensink.AgentGridFixture"),
										problems.get(0).message()));
	}

	// ======== branches and loops ========

	@Test
	void ifsConditionIsABooleanAndItsBranchesEndAtTheSameDocument() {
		TaskMetaData task = task("Ifs", "effect=\"creates\"", "<inputs><input name=\"label\" type=\"text\" /><input name=\"flag\" type=\"bool\" /></inputs>",
									NEW_GRID +
									"<if condition=\"{el:label}\"><then /></if>" +
									"<if condition=\"{el:flag}\"><then><add binding=\"rows\" /></then></if>" +
									"<zoomOut />" +
									"<if condition=\"{el:flag}\"><then><fail message=\"Stop\" /></then><else><get binding=\"rows\" variable=\"onlyElse\" /></else></if>" +
									"<forEach variable=\"onlyElse\" />" +
									"<if condition=\"{el:flag}\"><then><get binding=\"name\" variable=\"mixed\" /><get binding=\"rows\" variable=\"onlyThen\" /></then>" +
										"<else><get binding=\"lockRows\" variable=\"mixed\" /><fail message=\"Stop\" /></else></if>" +
									"<forEach variable=\"onlyThen\" />" +
									"<if condition=\"{el:flag}\"><then><get binding=\"name\" variable=\"mixed2\" /></then>" +
										"<else><get binding=\"lockRows\" variable=\"mixed2\" /></else></if>" +
									"<forEach variable=\"mixed2\" />" +
									"<if condition=\"{el:flag}\"><then><get binding=\"name\" variable=\"thenOnly\" /></then></if>" +
									"<forEach variable=\"thenOnly\" />" +
									"<if condition=\"{el:flag}\"><then><save /></then></if>" +
									"<ok />");
		// the agent view has no grid that a get can read rows of (D-C)
		assertEquals(List.of("steps[1].if@condition [type]",
								"steps[2].if [branches]",
								"steps[4].if.else[0].get@binding [binding]",
								"steps[6].if.then[1].get@binding [binding]",
								"steps[11].forEach@variable [variable]"),
						heads(validate(task)));
	}

	/**
	 * After an {@code if}, a record counts as saved only when both branches saved it: the statements after it read the
	 * record's edit view then (here, one whose name handler runs a print action), and its create view otherwise.
	 */
	@Test
	void aRecordIsSavedAfterAnIfOnlyWhenBothBranchesSavedIt() {
		String form = "<form><column /><row><item><textField binding=\"name\">%s</textField></item></row></form>";
		ViewImpl create = view("AgentFixtureCategory", "create", String.format(form, ""));
		ViewImpl edit = view("AgentFixtureCategory", "edit",
								String.format(form, "<onChangedHandlers><server action=\"Printing\" /></onChangedHandlers>") +
								"<actions><print name=\"Printing\" displayName=\"Print\" /></actions>");
		doAnswer(i -> "edit".equals(i.getArgument(3)) ? edit : create).when(repository).getView(anyString(), any(), argThat(named("AgentFixtureCategory")), anyString());
		String inputs = "<inputs><input name=\"flag\" type=\"bool\" /></inputs>";
		String after = "<set binding=\"name\" expression=\"x\" /><cancel />";
		TaskMetaData oneBranch = task("OneBranch", "effect=\"creates\"", inputs,
										"<new document=\"AgentFixtureCategory\" /><if condition=\"{el:flag}\"><then><save /></then></if>" + after);
		TaskMetaData bothBranches = task("BothBranches", "effect=\"creates\"", inputs,
											"<new document=\"AgentFixtureCategory\" /><if condition=\"{el:flag}\"><then><save /></then><else><save /></else></if>" + after);
		assertAll(() -> assertEquals(List.of(), heads(validate(oneBranch))),
					() -> assertEquals(List.of("steps[2].set [action]"), heads(validate(bothBranches))));
	}

	/**
	 * A record a {@code new} or {@code add} made creates when it is saved, however often and on whichever branch, and
	 * one {@code open} read updates (M10).
	 */
	@Test
	void aMadeRecordCreatesHoweverItIsSavedAndAnOpenedOneUpdates() {
		String inputs = "<inputs><input name=\"flag\" type=\"bool\" /><input name=\"id\" type=\"text\" /></inputs>";
		TaskMetaData oneBranch = task("OneBranch", "effect=\"creates\"", inputs, NEW_GRID + "<if condition=\"{el:flag}\"><then><save /></then></if><ok />");
		TaskMetaData bothBranches = task("BothBranches", "effect=\"creates\"", inputs, NEW_GRID + "<if condition=\"{el:flag}\"><then><save /></then><else><save /></else></if><ok />");
		TaskMetaData savedTwice = task("SavedTwice", "effect=\"creates\"", inputs, NEW_GRID + "<save /><set binding=\"name\" expression=\"x\" /><ok />");
		TaskMetaData added = task("Added", "effect=\"creates\"", inputs,
									"<open document=\"AgentGridFixture\" bizId=\"{el:id}\" /><add binding=\"rows\" /><set binding=\"name\" expression=\"x\" /><zoomOut /><save /><cancel />");
		TaskMetaData opened = task("Opened", "effect=\"updates\"", inputs, "<open document=\"AgentGridFixture\" bizId=\"{el:id}\" /><save /><ok />");
		assertAll(() -> assertEquals(TaskEffect.creates, TaskValidator.scan(c, kitchenSink, oneBranch, false).effect()),
					() -> assertEquals(TaskEffect.creates, TaskValidator.scan(c, kitchenSink, bothBranches, false).effect()),
					() -> assertEquals(TaskEffect.creates, TaskValidator.scan(c, kitchenSink, savedTwice, false).effect()),
					() -> assertEquals(TaskEffect.updates, TaskValidator.scan(c, kitchenSink, added, false).effect()),
					() -> assertEquals(TaskEffect.updates, TaskValidator.scan(c, kitchenSink, opened, false).effect()),
					() -> assertEquals(List.of(), heads(validate(savedTwice))),
					() -> assertEquals(List.of(), heads(validate(opened))));
	}

	@Test
	void forEachNamesOneListAndItsBodyEndsWhereItStarts() {
		TaskMetaData task = task("Loops", "effect=\"reads\"", "<inputs><input name=\"label\" type=\"text\" /></inputs>",
									NEW_GRID +
									"<forEach />" +
									"<forEach binding=\"rows\" input=\"label\" />" +
									"<forEach input=\"label\" />" +
									"<forEach input=\"noSuch\" />" +
									"<forEach variable=\"noSuch\" />" +
									"<forEach binding=\"name\" />" +
									"<forEach binding=\"noSuch\" />" +
									"<forEach binding=\"rows\" max=\"0\" />" +
									"<forEach binding=\"rows\" var=\"user\" />" +
									"<forEach binding=\"rows\" var=\"rowId\"><zoomIn binding=\"rows\" row=\"{el:rowId}\" /></forEach>" +
									"<forEach binding=\"rows\"><fail message=\"Stop\" /></forEach>" +
									"<cancel />");
		assertEquals(List.of("steps[1].forEach [forEach]",
								"steps[2].forEach [forEach]",
								"steps[3].forEach@input [forEach]",
								"steps[4].forEach@input [input]",
								"steps[5].forEach@variable [variable]",
								"steps[6].forEach@binding [forEach]",
								"steps[7].forEach@binding [binding]",
								"steps[8].forEach@max [forEach]",
								"steps[9].forEach@var [reserved]",
								"steps[10].forEach [branches]"),
						heads(validate(task)));
	}

	@Test
	void onFailureStartsWhereNothingIsKnown() {
		TaskMetaData task = task("Failure", "effect=\"creates\"", "", null, null,
									"<onFailure>" +
										"<set binding=\"name\" expression=\"{el:failureMessage}\" />" +
										"<zoomIn binding=\"rows\" />" +
										"<add binding=\"rows\" />" +
										"<zoomOut />" +
										"<save />" +
										"<cancel />" +
										"<get binding=\"name\" variable=\"v\" />" +
										"<forEach variable=\"v\" />" +
										"<find binding=\"category\" search=\"{el:failedStep}\" variable=\"found\" />" +
										"<new document=\"AgentGridFixture\" />" +
										"<set binding=\"name\" expression=\"{el:failureCode}\" />" +
										"<save />" +
									"</onFailure>");
		TaskMetaData withSteps = task("FailureWithSteps", "effect=\"deletes\" confirm=\"human\"", "", NEW_GRID + "<cancel />", null,
										"<onFailure><zoomOut /><ok /><delete confirmed=\"false\" /></onFailure>");
		assertAll(() -> assertEquals(List.of("task [implementation]"), heads(validate(task))),
					() -> assertEquals(List.of(), heads(validate(withSteps))));
	}

	/**
	 * A {@code save}, {@code ok} or {@code delete} where the walk does not know the place ({@code onFailure} before a
	 * {@code new} or {@code open}) still counts: it saves the record open there, created if the steps make one, and a
	 * delete there is a hold, so the task declares the effect and a person confirms.
	 */
	@Test
	void aSaveOrDeleteInOnFailureCounts() {
		String inputs = "<inputs><input name=\"id\" type=\"text\" /></inputs>";
		String open = "<open document=\"AgentGridFixture\" bizId=\"{el:id}\" /><cancel />";
		TaskMetaData deletes = task("Deletes", "effect=\"creates\"", "", NEW_GRID + "<cancel />", null, "<onFailure><delete /></onFailure>");
		TaskMetaData creates = task("Creates", "effect=\"reads\"", "", NEW_GRID + "<cancel />", null, "<onFailure><save /></onFailure>");
		TaskMetaData updates = task("Updates", "effect=\"reads\"", inputs, open, null, "<onFailure><ok /></onFailure>");
		TaskMetaData declared = task("Declared", "effect=\"deletes\" confirm=\"human\"", inputs, open, null, "<onFailure><ok /><delete /></onFailure>");
		TaskScan scan = TaskValidator.scan(c, kitchenSink, declared, false);
		assertAll(() -> assertEquals(List.of("task@effect [effect]", "task@confirm [confirm]"), heads(validate(deletes))),
					() -> assertEquals(List.of("task@effect [effect]"), heads(validate(creates))),
					() -> assertEquals(TaskEffect.creates, TaskValidator.scan(c, kitchenSink, creates, false).effect()),
					() -> assertEquals(List.of("task@effect [effect]"), heads(validate(updates))),
					() -> assertEquals(TaskEffect.updates, TaskValidator.scan(c, kitchenSink, updates, false).effect()),
					() -> assertEquals(List.of(), heads(validate(declared))),
					() -> assertEquals(TaskEffect.deletes, scan.effect()),
					() -> assertEquals(List.of(new TaskHold(Kind.delete, TaskWalker.UNKNOWN_RECORD)), scan.holds()));
	}

	// ======== calls ========

	@Test
	void aCalleeExistsAndItsContractMatchesTheCall() {
		callees.put("kitchensink.Callee", task("Callee", "effect=\"creates\"",
												"<inputs>" +
													"<input name=\"quantity\" type=\"integer\" />" +
													"<input name=\"needed\" type=\"text\" required=\"true\" />" +
													"<input name=\"rowName\" document=\"AgentGridFixtureRow\" attribute=\"name\" />" +
													"<input name=\"optional\" type=\"text\" />" +
													"<input name=\"defaulted\" type=\"text\" required=\"true\" default=\"x\" />" +
												"</inputs>" +
												"<outputs><output name=\"made\" type=\"text\" /><output name=\"madeName\" document=\"AgentGridFixture\" attribute=\"name\" /></outputs>",
												NEW_GRID + "<get binding=\"bizId\" variable=\"made\" /><get binding=\"name\" variable=\"madeName\" /><save />"));
		doThrow(new MetaDataException("unreadable")).when(repository).getTask(any(), any(), eq("Unreadable"));
		TaskMetaData task = task("Caller", "effect=\"creates\"", "<inputs><input name=\"label\" type=\"text\" /></inputs><outputs><output name=\"made\" type=\"text\" /></outputs>",
									"<call task=\"NoSuchTask\" />" +
									"<call task=\"noSuchModule.Callee\" />" +
									"<call task=\"Unreadable\" />" +
									"<call task=\"kitchensink.Callee\">" +
										"<with input=\"quantity\" expression=\"{el:label}\" />" +
										"<with input=\"noSuch\" expression=\"x\" />" +
										"<with input=\"optional\" expression=\"x\" />" +
										"<with input=\"optional\" expression=\"y\" />" +
										"<result output=\"made\" variable=\"made\" />" +
										"<result output=\"madeName\" variable=\"madeName\" />" +
										"<result output=\"noSuch\" variable=\"other\" />" +
									"</call>" +
									"<call task=\"NoSuchTask\"><with input=\"x\" expression=\"x\" /><result output=\"x\" variable=\"y\" /></call>");
		assertEquals(List.of("steps[0].call@task [call]",
								"steps[1].call@task [module]",
								"steps[2].call@task [call]",
								"steps[3].call.with[0]@expression [type]",
								"steps[3].call.with[1]@input [call]",
								"steps[3].call.with[3]@input [duplicate]",
								"steps[3].call [call]",
								"steps[3].call [call]",
								"steps[3].call.results[2]@output [call]",
								"steps[4].call@task [call]"),
						heads(validate(task)));
	}

	@Test
	void aCallsCycleIsReportedAtTheOutermostCall() {
		callees.put("kitchensink.Self", task("Self", "effect=\"reads\"", "", "<call task=\"Self\" />"));
		callees.put("kitchensink.Ping", task("Ping", "effect=\"reads\"", "", "<call task=\"Pong\" />"));
		callees.put("kitchensink.Pong", task("Pong", "effect=\"reads\"", "", "<call task=\"Ping\" />"));
		List<TaskProblem> self = validate(callees.get("kitchensink.Self"));
		List<TaskProblem> ping = validate(callees.get("kitchensink.Ping"));
		assertAll(() -> assertEquals(List.of("steps[0].call@task [callCycle]"), heads(self)),
					() -> assertEquals("The call comes back to a task already running: kitchensink.Self -> kitchensink.Self", self.get(0).message()),
					() -> assertEquals(List.of("steps[0].call@task [callCycle]"), heads(ping)),
					() -> assertEquals("The call comes back to a task already running: kitchensink.Ping -> kitchensink.Pong -> kitchensink.Ping", ping.get(0).message()));
	}

	@Test
	void callsNestNoDeeperThanTheLimit() {
		int last = TaskValidator.MAX_CALL_DEPTH + 2;
		for (int i = 1; i < last; i++) {
			callees.put("kitchensink.Deep" + i, task("Deep" + i, "effect=\"reads\"", "", "<call task=\"Deep" + (i + 1) + "\" />"));
		}
		callees.put("kitchensink.Deep" + last, task("Deep" + last, "effect=\"reads\"", "", NEW_GRID + "<cancel />"));
		callees.put("kitchensink.Shallow", task("Shallow", "effect=\"reads\"", "", "<call task=\"Deep3\" />"));
		assertAll(() -> assertEquals(List.of("steps[0].call@task [callDepth]"), heads(validate(callees.get("kitchensink.Deep1")))),
					() -> assertEquals(List.of(), heads(validate(callees.get("kitchensink.Shallow")))));
	}

	@Test
	void aCallersScanHasItsCalleesAndAJavaCalleeIsNotScanned() {
		callees.put("kitchensink.Deleter", task("Deleter", "effect=\"deletes\" confirm=\"human\"", "", NEW_GRID + "<save /><delete />"));
		callees.put("kitchensink.Java", task("Java", "effect=\"external\" confirm=\"human\"", "", null,
												"<java className=\"" + FixtureTaskImplementation.class.getName() + "\" />", null));
		TaskMetaData deleting = task("CallsDeleter", "effect=\"reads\"", "", "<call task=\"Deleter\" />");
		TaskMetaData java = task("CallsJava", "effect=\"creates\"", "", "<call task=\"Java\" />" + NEW_GRID + "<save />");
		TaskMetaData understated = task("CallsJavaDeclared", "effect=\"external\" confirm=\"human\"", "", NEW_GRID + "<save /><call task=\"Java\" />");
		TaskScan deletingScan = TaskValidator.scan(c, kitchenSink, deleting, false);
		TaskScan javaScan = TaskValidator.scan(c, kitchenSink, java, false);
		TaskScan javaTaskScan = TaskValidator.scan(c, kitchenSink, callees.get("kitchensink.Java"), true);
		assertAll(() -> assertEquals(List.of("task@effect [effect]", "task@confirm [confirm]"), heads(validate(deleting))),
					() -> assertEquals(TaskEffect.deletes, deletingScan.effect()),
					() -> assertEquals(List.of(new TaskHold(Kind.delete, "kitchensink.AgentGridFixture")), deletingScan.holds()),
					() -> assertEquals(1, deletingScan.confirms().size()),
					() -> assertTrue(deletingScan.confirms().get(0).contains("Agent Grid Fixture"), deletingScan.confirms().toString()),
					() -> assertTrue(deletingScan.scanned()),
					() -> assertEquals(List.of("task@effect [effect]", "task@confirm [confirm]"), heads(validate(java))),
					() -> assertEquals(TaskEffect.external, javaScan.effect()),
					() -> assertFalse(javaScan.scanned()),
					() -> assertEquals(new TaskScan(TaskEffect.external, List.of(), List.of(), false, false), javaTaskScan),
					() -> assertEquals(List.of(), heads(validate(understated))),
					() -> assertEquals(TaskEffect.external, TaskValidator.scan(c, kitchenSink, understated, false).effect()));
	}

	@Test
	void aScanThatCallsAJavaTaskTakesItsDeclaredEffect() {
		callees.put("kitchensink.ReadsJava", task("ReadsJava", "effect=\"reads\"", "", null,
													"<java className=\"" + FixtureTaskImplementation.class.getName() + "\" />", null));
		TaskMetaData task = task("DeclaresDeletes", "effect=\"deletes\" confirm=\"human\"", "", "<call task=\"ReadsJava\" />");
		TaskScan scan = TaskValidator.scan(c, kitchenSink, task, false);
		assertAll(() -> assertEquals(TaskEffect.deletes, scan.effect()),
					() -> assertFalse(scan.scanned()));
	}

	// ======== scans ========

	@Test
	void theScanHasTheViewsConfirmTexts() {
		TaskMetaData task = steps("updates",
									"<new document=\"AgentFixture\" /><action name=\"Approve\" /><cancel />" +
									"<new document=\"EscapingFixture\" /><save /><cancel />");
		TaskScan scan = TaskValidator.scan(c, kitchenSink, task, false);
		List<String> confirms = scan.confirms();
		assertAll(() -> assertEquals(2, confirms.size(), confirms.toString()),
					() -> assertEquals("Approve this claim?", confirms.get(0)),
					() -> assertTrue(confirms.get(1).contains("save confirm"), confirms.toString()),
					// a file task with confirm="none" confirms each text itself
					() -> assertEquals(List.of("steps[1].action [confirm]", "steps[4].save [confirm]"), heads(validate(task))),
					() -> assertEquals(List.of("task@confirm [confirm]"), heads(TaskValidator.validate(c, kitchenSink, task, TaskStore.saved))));
	}

	@Test
	void aScanWithJavaActionsReadsTheirPoliciesAndHoldsOneItCannotRead() {
		doThrow(new MetaDataException("cannot instantiate")).when(repository).getServerSideAction(any(), argThat(named(GRID)), eq("LookupEdited"), anyBoolean());
		TaskMetaData task = steps("external",
									NEW_GRID +
									"<set binding=\"runHuman\" expression=\"x\" />" +
									"<set binding=\"runNever\" expression=\"x\" />" +
									"<set binding=\"category\" expression=\"x\" />" +
									"<select binding=\"rows\" />" +
									"<cancel />" +
									"<new document=\"ConditionsFixture\" /><save />",
									" confirm=\"human\"");
		TaskScan withJava = TaskValidator.scan(c, kitchenSink, task, true);
		TaskScan withoutJava = TaskValidator.scan(c, kitchenSink, task, false);
		assertAll(() -> assertEquals(List.of(new TaskHold(Kind.action, "kitchensink.AgentGridFixture.HumanAction"),
												new TaskHold(Kind.action, "kitchensink.AgentGridFixture.LookupEdited")),
										withJava.holds()),
					() -> assertEquals(List.of(), withoutJava.holds()),
					() -> assertEquals(TaskEffect.external, withJava.effect()),
					() -> assertEquals(TaskEffect.creates, withoutJava.effect()));
	}

	// ======== surfaced tool names ========

	/**
	 * A surfaced task's tool name, the module's name, an underscore, then the task's, is valid at most 128 characters
	 * long, of ASCII letters, digits and underscores only, the task's name having no underscore (MCP's tool name rule,
	 * the same in 2025-11-25 and 2026-07-28, without the hyphen and dot): each other name is refused
	 * {@value TaskProblem#SURFACE_NAME}, and a task that is not surfaced is not checked.
	 */
	@Test
	void aSurfacedTasksToolNameMustBeAValidMcpName() {
		// "kitchensink_" is 12 characters
		String longest = "S" + "x".repeat(115);
		String tooLong = longest + "x";
		TaskMetaData notSurfaced = task("Not_Surfaced$", "effect=\"reads\"", "", null,
										"<java className=\"" + FixtureTaskImplementation.class.getName() + "\" />", null);
		assertAll(() -> assertEquals(List.of(), heads(validate(surfaced("Surfaced1"))), "letters and digits"),
					() -> assertEquals(List.of(), heads(validate(surfaced(longest))), "128 characters"),
					() -> assertEquals(List.of("task@surface [surfaceName]"), heads(validate(surfaced(tooLong))), "129 characters"),
					() -> assertEquals(List.of("task@surface [surfaceName]"), heads(validate(surfaced("Surfaced_Claim"))), "an underscore"),
					() -> assertEquals(List.of("task@surface [surfaceName]"), heads(validate(surfaced("Surfaced$"))), "a dollar"),
					() -> assertEquals(List.of("task@surface [surfaceName]"), heads(validate(surfaced("Surfaced-Claim"))), "a hyphen"),
					() -> assertEquals(List.of("task@surface [surfaceName]"), heads(validate(surfaced("Surfac\u00e9d"))), "not ASCII"),
					() -> assertEquals(List.of(), heads(validate(notSurfaced)), "not surfaced"));
	}

	/**
	 * The module's name is part of the tool name: one with an underscore is valid (the task's name may not have one),
	 * and one with a character MCP does not allow makes every surfaced task of the module refused.
	 */
	@Test
	void aSurfacedTasksModuleNameIsPartOfItsToolName() {
		Module underscored = spy(kitchenSink);
		doReturn("kitchen_sink").when(underscored).getName();
		Module dollar = spy(kitchenSink);
		doReturn("kitchen$sink").when(dollar).getName();
		TaskMetaData task = surfaced("Surfaced");
		assertAll(() -> assertEquals(List.of(), heads(TaskValidator.validate(c, underscored, task, TaskStore.file))),
					() -> assertEquals(List.of("task@surface [surfaceName]"), heads(TaskValidator.validate(c, dollar, task, TaskStore.file))));
	}

	/**
	 * A surfaced task with no name is refused as having none, and its tool name, which it does not have, is not
	 * checked.
	 */
	@Test
	void aSurfacedTaskWithNoNameIsRefusedOnlyAsUnnamed() {
		TaskMetaData task = new TaskMetaData();
		task.setEffect(TaskEffect.reads);
		task.setDescription("Built in code.");
		task.setSurface(TaskSurface.tool);
		TaskJava java = new TaskJava();
		java.setClassName(FixtureTaskImplementation.class.getName());
		task.setJava(java);
		assertEquals(List.of("task@name [required]"), heads(validate(task)));
	}

	/**
	 * A stored task's surface is refused as stored, not again for its name.
	 */
	@Test
	void aStoredSurfacedTaskIsRefusedOnlyAsStored() {
		assertEquals(List.of("task@surface [storedSurface]"),
						heads(TaskValidator.validate(c, kitchenSink,
														task("Stored_Surfaced", "effect=\"creates\" surface=\"tool\"", "", NEW_GRID + "<cancel />"),
														TaskStore.system)));
	}

	// ======== stored tasks (P18) ========

	@Test
	void aStoredTaskFollowsTheRulesOfP18() {
		TaskMetaData task = task("Stored", "effect=\"deletes\" confirm=\"human\" surface=\"tool\"", "",
									"<open document=\"AgentGridFixture\" bizId=\"" + A_BIZ_ID + "\" />" +
									"<set binding=\"name\" expression=\"Named " + A_BIZ_ID + "\" />" +
									"<set binding=\"category\" expression=\"x\" />" +
									"<zoomIn binding=\"rows\" row=\"r1\" />" +
									"<zoomOut />" +
									"<set grid=\"lines\" row=\"r1\" binding=\"code\" expression=\"x\" />" +
									"<select binding=\"rows\" row=\"r1\" />" +
									"<action name=\"MetaAllow\" confirmed=\"true\" />" +
									"<save confirmed=\"true\" />" +
									"<ok confirmed=\"true\" />" +
									"<open document=\"AgentGridFixture\" bizId=\"x\" />" +
									"<delete confirmed=\"true\" />");
		assertAll(() -> assertEquals(List.of("task@surface [storedSurface]",
												"steps[0].open@bizId [storedBizId]",
												"steps[1].set@expression [storedBizId]",
												"steps[2].set@expression [storedBizId]",
												"steps[3].zoomIn@row [storedBizId]",
												"steps[5].set@row [storedBizId]",
												"steps[6].select@row [storedBizId]",
												"steps[7].action@confirmed [storedConfirmed]",
												"steps[8].save@confirmed [storedConfirmed]",
												"steps[9].ok@confirmed [storedConfirmed]",
												"steps[10].open@bizId [storedBizId]",
												"steps[11].delete@confirmed [storedConfirmed]"),
										heads(TaskValidator.validate(c, kitchenSink, task, TaskStore.system))),
					() -> assertEquals(List.of(), heads(validate(task))));
	}

	/**
	 * An {@code ask} needs an option (which only code can leave out, the schema needing one), each option a code and a
	 * label (also left out only in code), and each option's code once, as an answer names its option by its code; a stored task's option code may not hold a bizId, as its other
	 * attributes may not, where a task file's may.
	 */
	@Test
	void anAsksOptionsAreOnePerCodeAndAStoredOnesHoldNoBizId() {
		TaskMetaData none = steps("reads", "<ask variable=\"choice\" message=\"Which one?\"><option code=\"a\" label=\"The first\" /></ask>");
		((TaskAskStatement) Objects.requireNonNull(none.getSteps()).getStatements().get(0)).getOptions().clear();
		TaskMetaData unnamed = steps("reads", "<ask variable=\"choice\" message=\"Which one?\"><option code=\"a\" label=\"The first\" /></ask>");
		((TaskAskStatement) Objects.requireNonNull(unnamed.getSteps()).getStatements().get(0)).getOptions().add(new TaskAskOption());
		TaskMetaData twice = steps("reads", "<ask variable=\"choice\" message=\"Which one?\">" +
												"<option code=\"a\" label=\"The first\" /><option code=\"a\" label=\"The first again\" />" +
											"</ask>");
		TaskMetaData bizId = steps("reads", "<ask variable=\"choice\" message=\"Which one?\">" +
												"<option code=\"" + A_BIZ_ID + "\" label=\"That one\" />" +
											"</ask>");

		assertAll(() -> assertEquals(List.of("steps[0].ask [ask]"), heads(validate(none))),
					() -> assertEquals(List.of("steps[0].ask.option[1]@code [required]", "steps[0].ask.option[1]@label [required]"), heads(validate(unnamed))),
					() -> assertEquals(List.of("steps[0].ask.option[1]@code [ask]"), heads(validate(twice))),
					() -> assertEquals(List.of("steps[0].ask.option[0]@code [storedBizId]"), heads(TaskValidator.validate(c, kitchenSink, bizId, TaskStore.system))),
					() -> assertEquals(List.of(), heads(validate(bizId))));
	}

	/**
	 * An {@code ask}'s title and each option's label are at most {@value TaskValidator#MAX_ASK_LABEL} characters and
	 * its message at most {@value TaskValidator#MAX_ASK_MESSAGE}, in a task file as in a stored task; at the caps they
	 * are valid. An ask built in code without its message and variable has them as required problems, not an
	 * exception.
	 */
	@Test
	void anAsksTextIsCapped() {
		String label = "l".repeat(TaskValidator.MAX_ASK_LABEL);
		String message = "m".repeat(TaskValidator.MAX_ASK_MESSAGE);
		TaskMetaData atTheCaps = steps("reads", "<ask variable=\"choice\" title=\"" + label + "\" message=\"" + message + "\">" +
													"<option code=\"a\" label=\"" + label + "\" /></ask>");
		TaskMetaData overTheCaps = steps("reads", "<ask variable=\"choice\" title=\"" + label + "t\" message=\"" + message + "m\">" +
													"<option code=\"a\" label=\"" + label + "\" /><option code=\"b\" label=\"" + label + "l\" /></ask>");
		List<String> over = List.of("steps[0].ask@message [ask]", "steps[0].ask@title [ask]", "steps[0].ask.option[1]@label [ask]");
		TaskMetaData unwritten = steps("reads", "<ask variable=\"choice\" message=\"Which one?\"><option code=\"a\" label=\"The first\" /></ask>");
		List<TaskStatement> statements = Objects.requireNonNull(unwritten.getSteps()).getStatements();
		TaskAskStatement bare = new TaskAskStatement();
		bare.getOptions().addAll(((TaskAskStatement) statements.get(0)).getOptions());
		statements.set(0, bare);

		assertAll(() -> assertEquals(List.of(), heads(validate(atTheCaps))),
					() -> assertEquals(List.of("steps[0].ask@message [required]", "steps[0].ask@variable [required]"), heads(validate(unwritten)),
										"an ask built in code without its message and variable"),
					() -> assertEquals(over, heads(validate(overTheCaps))),
					() -> assertEquals(over, heads(TaskValidator.validate(c, kitchenSink, overTheCaps, TaskStore.saved))));
	}

	/**
	 * Nothing waits inside an {@code onFailure}, so an {@code ask} it reaches is refused at validation: directly, in an
	 * {@code if}, in a {@code forEach}, and through a {@code call} of a task whose steps ask (reported at the call). The
	 * same {@code ask} and {@code call} in the steps are valid.
	 */
	@Test
	void anOnFailureMayNotAskNorCallATaskThatAsks() {
		String ask = "<ask variable=\"choice\" message=\"Which one?\"><option code=\"a\" label=\"The first\" /></ask>";
		String names = "<inputs><input name=\"names\" document=\"AgentGridFixture\" attribute=\"lines\" max=\"2\">" +
							"<input name=\"name\" document=\"AgentGridFixtureLine\" attribute=\"name\" />" +
						"</input></inputs>";
		callees.put("kitchensink.Asker", task("Asker", "effect=\"reads\"", "", ask));
		TaskMetaData direct = task("Direct", "effect=\"reads\"", "", "<fail message=\"x\" />", null, "<onFailure>" + ask + "</onFailure>");
		TaskMetaData inIf = task("InIf", "effect=\"reads\"", "", "<fail message=\"x\" />", null,
									"<onFailure><if condition=\"{el:true}\"><then>" + ask + "</then></if></onFailure>");
		TaskMetaData inLoop = task("InLoop", "effect=\"reads\"", names, "<fail message=\"x\" />", null,
									"<onFailure><forEach input=\"names\" var=\"each\">" + ask + "</forEach></onFailure>");
		TaskMetaData viaCall = task("ViaCall", "effect=\"reads\"", "", "<fail message=\"x\" />", null, "<onFailure><call task=\"Asker\" /></onFailure>");
		TaskMetaData inSteps = task("InSteps", "effect=\"reads\"", "", ask + "<call task=\"Asker\" />", null, "<onFailure><fail message=\"y\" /></onFailure>");

		assertAll(() -> assertEquals(List.of("onFailure[0].ask [ask]"), heads(validate(direct))),
					() -> assertEquals(List.of("onFailure[0].if.then[0].ask [ask]"), heads(validate(inIf))),
					() -> assertEquals(1, heads(validate(inLoop)).size(), () -> heads(validate(inLoop)).toString()),
					() -> assertTrue(heads(validate(inLoop)).get(0).endsWith(".ask [ask]"), () -> heads(validate(inLoop)).toString()),
					() -> assertEquals(List.of("onFailure[0].call@task [ask]"), heads(validate(viaCall))),
					() -> assertEquals(List.of(), heads(validate(inSteps))));
	}

	/**
	 * A stored task's plain {@code where} value may not hold a bizId, or anything shaped like one, as its other
	 * attributes may not; a task file's may.
	 */
	@Test
	void aStoredTasksWhereValueMayNotHoldABizId() {
		TaskMetaData task = task("StoredWhere", "effect=\"reads\"", "",
									"<find document=\"AgentFixtureCategory\" variable=\"category\">" +
										"<where column=\"name\" op=\"in\"><value>Plain</value><value>" + A_BIZ_ID + "</value></where>" +
									"</find>");
		assertAll(() -> assertEquals(List.of("steps[0].find.where[0].value[1] [storedBizId]"),
										heads(TaskValidator.validate(c, kitchenSink, task, TaskStore.system))),
					() -> assertEquals(List.of(), heads(validate(task))));
	}

	// ======== behaviour action files (P6) ========

	@Test
	void anActionFilesBindingsAndExpressionsAreValidated() {
		Document grid = kitchenSink.getDocument(c, GRID);
		String good = action("<if condition=\"{el:bean.lockRows}\"><then><set binding=\"rows[0].name\" expression=\"{el:bean.name}\" /></then>" +
								"<else><set binding=\"name\" expression=\"{el:bean.name}\" /></else></if>" +
								"<invoke method=\"toString\"><arguments><argument typeName=\"java.lang.String\" expression=\"{el:bean.name}\" /></arguments></invoke>");
		String bad = action("<if condition=\"{el:bean.name}\"><then><set binding=\"noSuch\" expression=\"{el:bean.name}\" /></then>" +
								"<else><set binding=\"name\" expression=\"{el:bean.}\" /></else></if>" +
								"<invoke method=\"toString\"><arguments><argument typeName=\"java.lang.String\" expression=\"{el:bean.}\" /></arguments></invoke>" +
								"<invokeStatic className=\"java.lang.String\" method=\"valueOf\"><arguments><argument typeName=\"java.lang.Object\" expression=\"{el:bean.}\" /></arguments></invokeStatic>");
		assertAll(() -> assertEquals(List.of(), heads(TaskValidator.validateAction(c, grid, XMLMetaData.unmarshalActionString(good)))),
					() -> assertEquals(List.of("statements[0].if@condition [expression]",
												"statements[0].if.then[0].set@binding [binding]",
												"statements[0].if.else[0].set@expression [expression]",
												"statements[1].invoke.arguments[0]@expression [expression]",
												"statements[2].invokeStatic.arguments[0]@expression [expression]"),
										heads(TaskValidator.validateAction(c, grid, XMLMetaData.unmarshalActionString(bad)))));
	}

	/**
	 * A behaviour statement the validator has no check for (a kind added to behaviour.xsd and not to the validator)
	 * fails loudly rather than passing unchecked.
	 */
	@Test
	void anActionFilesStatementWithNoCheckThrows() {
		Document grid = kitchenSink.getDocument(c, GRID);
		ActionMetaData unknown = XMLMetaData.unmarshalActionString(action("<set binding=\"name\" expression=\"{el:bean.name}\" />"));
		unknown.getStatements().add(mock(StatementMetaData.class));
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> TaskValidator.validateAction(c, grid, unknown));
		String message = e.getMessage();
		assertTrue(message.contains("No validation for the behaviour statement"), message);
	}

	/**
	 * A behaviour {@code forEach} is over a collection of the action's document (a collection or an inverse many), and
	 * its body is validated against the element document with its {@code var}, and an enclosing one's, defined.
	 */
	@Test
	void anActionFilesForEachIsOverACollectionAndItsBodyOverItsElement() {
		Document all = c.getModule("test").getDocument(c, "AllAttributesPersistent");
		String good = action("<forEach binding=\"aggregatedCollection\" var=\"outer\">" +
								"<set binding=\"text\" expression=\"{el:outer.text}\" />" +
								"<forEach binding=\"inverseAggregatedAssociation\" var=\"inner\">" +
								"<if condition=\"{el:inner.booleanFlag}\"><then><set binding=\"text\" expression=\"{el:outer.text}\" /></then></if>" +
								"</forEach>" +
								"</forEach>" +
								"<forEach binding=\"composedCollection\"><set binding=\"text\" expression=\"{el:bean.text}\" /></forEach>");
		String bad = action("<forEach binding=\"text\"><set binding=\"text\" expression=\"{el:bean.text}\" /></forEach>" +
								"<forEach binding=\"noSuch\"><set binding=\"text\" expression=\"{el:bean.text}\" /></forEach>" +
								"<forEach binding=\"aggregatedCollection\" var=\"row\">" +
								"<set binding=\"noSuch\" expression=\"{el:row.text}\" />" +
								"<set binding=\"text\" expression=\"{el:row.noSuch}\" />" +
								"<if condition=\"{el:row.text}\"><then><set binding=\"text\" expression=\"{el:bean.text}\" /></then></if>" +
								"<invoke method=\"toString\"><arguments><argument typeName=\"java.lang.String\" expression=\"{el:row.}\" /></arguments></invoke>" +
								"</forEach>");
		assertAll(() -> assertEquals(List.of(), heads(TaskValidator.validateAction(c, all, XMLMetaData.unmarshalActionString(good)))),
					() -> assertEquals(List.of("statements[0].forEach@binding [forEach]",
												"statements[1].forEach@binding [binding]",
												"statements[2].forEach[0].set@binding [binding]",
												"statements[2].forEach[1].set@expression [expression]",
												"statements[2].forEach[2].if@condition [expression]",
												"statements[2].forEach[3].invoke.arguments[0]@expression [expression]"),
										heads(TaskValidator.validateAction(c, all, XMLMetaData.unmarshalActionString(bad)))));
	}

	// ======== phase gate fix round 1 ========

	/**
	 * An input, output or variable named like the expression context ({@code bean}, {@code user}, {@code stash}) or
	 * like an expression function is one problem, at its declaration; the expressions after it are typed without it,
	 * so that no use of another name is a problem too.
	 */
	@Test
	void aReservedOrFunctionNameIsOneProblemAtItsDeclaration() {
		TaskMetaData task = task("Names", "effect=\"reads\"",
									"<inputs><input name=\"label\" type=\"text\" /><input name=\"newDateOnly\" type=\"text\" /></inputs>" +
									"<outputs><output name=\"stash\" type=\"text\" /></outputs>",
									NEW_GRID +
									"<get binding=\"name\" variable=\"newDateTime\" />" +
									"<get binding=\"name\" variable=\"stash\" />" +
									"<set binding=\"name\" expression=\"{el:label}\" />" +
									"<forEach binding=\"rows\" var=\"user\" />" +
									"<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("inputs[1]@name [reserved]",
												"outputs[0]@name [reserved]",
												"steps[1].get@variable [reserved]",
												"steps[2].get@variable [reserved]",
												"steps[4].forEach@var [reserved]"),
										heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("an expression function"), problems.get(0).message()),
					() -> assertTrue(problems.get(1).message().contains("reserved for expressions"), problems.get(1).message()),
					() -> assertEquals(TaskExpressionEvaluator.RESERVED_NAMES, Set.of("bean", "user", "stash")),
					() -> assertTrue(TaskExpressionEvaluator.isFunctionName("newDateOnly"), "newDateOnly"));
	}

	/**
	 * In a file task with {@code confirm="none"}, a statement that meets a view's confirmation text without
	 * {@code confirmed="true"} is a {@code confirm} problem (probe R3), as no person answers it and every run would be
	 * refused there; {@code confirmed="true"} or {@code confirm="human"} answers it.
	 */
	@Test
	void aConfirmationTextNoPersonAnswersIsAProblem() {
		substituteView("AgentFrameFixture",
							"<form><column /><row><item><textField binding=\"name\" /></item></row></form>" +
							"<actions><save confirm=\"Save it?\" /><ok confirm=\"Finish it?\" /></actions>");
		String unconfirmed = "<new document=\"AgentFixture\" /><action name=\"Approve\" /><cancel />" +
								"<new document=\"AgentFrameFixture\" /><save /><ok />";
		String confirmed = "<new document=\"AgentFixture\" /><action name=\"Approve\" confirmed=\"true\" /><cancel />" +
								"<new document=\"AgentFrameFixture\" /><save confirmed=\"true\" /><ok confirmed=\"true\" />";
		List<TaskProblem> problems = validate(steps("updates", unconfirmed));
		assertAll(() -> assertEquals(List.of("steps[1].action [confirm]", "steps[4].save [confirm]", "steps[5].ok [confirm]"), heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("Approve this claim?"), problems.get(0).message()),
					() -> assertEquals(List.of(), heads(validate(steps("updates", confirmed)))),
					() -> assertEquals(List.of(), heads(validate(steps("updates", unconfirmed, " confirm=\"human\"")))),
					() -> assertEquals(List.of("task@confirm [confirm]"),
										heads(TaskValidator.validate(c, kitchenSink, steps("updates", unconfirmed), TaskStore.saved))));
	}

	/**
	 * A binding on no widget of the agent view that the statement can use is a problem (D-C), as the engine refuses it
	 * {@code notOnView} on every run; a widget a condition may hide stays a run-time check.
	 */
	@Test
	void aBindingOnNoWidgetOfTheAgentViewIsAProblem() {
		substituteView(GRID,
							"<form><column /><row><item><label binding=\"name\" /></item></row>" +
							"<row><item><textField binding=\"lockRows\" invisible=\"true\" /></item></row></form>" +
							"<dataGrid binding=\"lines\" inline=\"true\"><boundColumn binding=\"name\" /></dataGrid>");
		TaskMetaData task = steps("creates",
									NEW_GRID +
									"<set binding=\"name\" expression=\"x\" />" +
									"<set binding=\"kind\" expression=\"one\" />" +
									"<get binding=\"name\" variable=\"shown\" />" +
									"<get binding=\"kind\" variable=\"hidden\" />" +
									"<set binding=\"lockRows\" expression=\"{el:true}\" />" +
									"<find binding=\"category\" search=\"Office\" variable=\"found\" />" +
									"<forEach binding=\"rows\" var=\"rowId\" />" +
									"<select binding=\"rows\" row=\"{el:found}\" />" +
									"<remove binding=\"rows\" row=\"{el:found}\" />" +
									"<add binding=\"lines\" variable=\"lineId\" />" +
									"<set grid=\"lines\" row=\"{el:lineId}\" binding=\"name\" expression=\"n\" />" +
									"<set grid=\"lines\" row=\"{el:lineId}\" binding=\"code\" expression=\"c\" />" +
									"<add binding=\"category\" />" +
									"<zoomOut />" +
									"<zoomIn binding=\"category\" />" +
									"<zoomOut />" +
									"<add binding=\"rows\" />" +
									"<zoomOut />" +
									"<zoomIn binding=\"rows\" row=\"{el:found}\" />" +
									"<zoomOut />" +
									"<save />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].set@binding [binding]",
												"steps[2].set@binding [binding]",
												"steps[4].get@binding [binding]",
												"steps[6].find@binding [binding]",
												"steps[7].forEach@binding [binding]",
												"steps[8].select@binding [binding]",
												"steps[9].remove@binding [binding]",
												"steps[12].set@binding [binding]",
												"steps[13].add@binding [binding]",
												"steps[15].zoomIn@binding [binding]",
												"steps[17].add@binding [binding]",
												"steps[19].zoomIn@binding [binding]"),
										heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("shown read-only"), problems.get(0).message()),
					() -> assertTrue(problems.get(1).message().contains("has no widget for kind that a set can use"), problems.get(1).message()),
					() -> assertTrue(problems.get(7).message().contains("has no column code"), problems.get(7).message()));
	}

	/**
	 * A plain literal (no {@code {el:}}) for a decimal, date, time, date-time, timestamp or geometry field is accepted
	 * when the runner's converter reads it, and a {@code type} problem when it does not (D-D); a braced string and a
	 * plain literal for a whole number stay strict.
	 */
	@Test
	void aPlainLiteralThatConvertsIsAccepted() {
		substituteView("KitchenSink",
							"<form><column /><row><item><textField binding=\"decimal2\" /></item></row>" +
							"<row><item><textField binding=\"date\" /></item></row>" +
							"<row><item><textField binding=\"time\" /></item></row>" +
							"<row><item><textField binding=\"dateTime\" /></item></row>" +
							"<row><item><textField binding=\"timestamp\" /></item></row>" +
							"<row><item><geometry binding=\"geometry\" /></item></row>" +
							"<row><item><textField binding=\"normalInteger\" /></item></row></form>");
		String good = "<new document=\"KitchenSink\" />" +
						"<set binding=\"decimal2\" expression=\"22.50\" />" +
						"<set binding=\"date\" expression=\"2026-12-31\" />" +
						"<set binding=\"time\" expression=\"13:45:00\" />" +
						"<set binding=\"dateTime\" expression=\"2026-12-31T13:45:00\" />" +
						"<set binding=\"timestamp\" expression=\"2026-12-31T13:45:00\" />" +
						"<set binding=\"geometry\" expression=\"POINT (1 2)\" />" +
						"<cancel />";
		String bad = "<new document=\"KitchenSink\" />" +
						"<set binding=\"decimal2\" expression=\"22.505\" />" +
						"<set binding=\"date\" expression=\"2026-02-30\" />" +
						"<set binding=\"geometry\" expression=\"POINT\" />" +
						"<set binding=\"date\" expression=\"{el:'2026-12-31'}\" />" +
						"<set binding=\"normalInteger\" expression=\"5\" />" +
						"<cancel />";
		List<TaskProblem> problems = validate(steps("reads", bad));
		assertAll(() -> assertEquals(List.of(), heads(validate(steps("reads", good)))),
					() -> assertEquals(List.of("steps[1].set@expression [type]",
												"steps[2].set@expression [type]",
												"steps[3].set@expression [type]",
												"steps[4].set@expression [type]",
												"steps[5].set@expression [type]"),
										heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("is not a literal decimal2"), problems.get(0).message()));
	}

	/**
	 * An input or output bound to an attribute an agent is never told of, a {@code secret} one or one whose usage is
	 * {@code view}, is a {@code hidden} problem, nested inputs included.
	 */
	@Test
	void anInputOrOutputBoundToASecretOrViewOnlyAttributeIsAProblem() {
		TaskMetaData task = task("Hidden", "effect=\"reads\"",
									"<inputs>" +
										"<input name=\"pin\" document=\"AgentGridFixtureLine\" attribute=\"pin\" />" +
										"<input name=\"nested\" document=\"ConditionsFixture\" attribute=\"nested\" />" +
										"<input name=\"linesIn\" document=\"AgentGridFixture\" attribute=\"lines\">" +
											"<input name=\"pin\" attribute=\"pin\" />" +
										"</input>" +
									"</inputs>" +
									"<outputs>" +
										"<output name=\"pinOut\" document=\"AgentGridFixtureLine\" attribute=\"pin\" />" +
										"<output name=\"nestedOut\" document=\"ConditionsFixture\" attribute=\"nested\" />" +
									"</outputs>",
									NEW_GRID + "<get binding=\"name\" variable=\"pinOut\" /><get binding=\"name\" variable=\"nestedOut\" /><cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("inputs[0]@attribute [hidden]",
												"inputs[1]@attribute [hidden]",
												"inputs[2].inputs[0]@attribute [hidden]",
												"outputs[0]@attribute [hidden]",
												"outputs[1]@attribute [hidden]"),
										heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("pin is secret"), problems.get(0).message()),
					() -> assertTrue(problems.get(1).message().contains("usage view"), problems.get(1).message()));
	}

	/**
	 * A list grid of a view whose query its module does not have is a problem, not an exception, as a view read only
	 * here is not validated first.
	 */
	@Test
	void aListGridOfAQueryTheModuleDoesNotHaveIsAProblem() {
		substituteView(GRID,
							"<form><column /><row><item><textField binding=\"name\" /></item></row></form>" +
							"<listGrid query=\"qAgentFixtureCategories\" continueConversation=\"false\" />");
		ViewImpl view = view(GRID, "edit", "<form><column /><row><item><textField binding=\"name\" /></item></row></form>" +
												"<listGrid query=\"qAgentFixtureCategories\" continueConversation=\"false\" />");
		for (Object widget : view.getContained()) {
			if (widget instanceof ListGrid grid) {
				grid.setQueryName("qNoSuchQuery");
			}
		}
		doReturn(view).when(repository).getView(anyString(), any(), argThat(named(GRID)), anyString());
		List<TaskProblem> problems = validate(steps("reads", NEW_GRID + "<forEach binding=\"qNoSuchQuery\" var=\"listedId\" /><cancel />"));
		assertAll(() -> assertEquals(List.of("steps[1].forEach@binding [binding]"), heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("qNoSuchQuery, which is not a query of module kitchensink"), problems.get(0).message()));
	}

	// ======== drafts (3c) ========

	/**
	 * A draft's {@code <unresolved>} placeholder is read wherever a statement goes (the steps, an if's branch, the
	 * onFailure statements), written back by the marshaller, and refused at its place in every store, naming its step.
	 */
	@Test
	void anUnresolvedStepIsReadAnywhereAndRefusedInEveryStore() {
		String unresolved = "<unresolved step=\"listGridZoom\" reason=\"row found by text\" />";
		TaskMetaData task = task("Unresolved", "effect=\"reads\"", "",
									unresolved + "<if condition=\"{el:true}\"><then>" + unresolved + "</then></if>",
									null, "<onFailure>" + unresolved + "</onFailure>");
		String xml = XMLMetaData.marshalTask(task, false);
		List<Executable> checks = new ArrayList<>();
		for (TaskStore store : TaskStore.values()) {
			List<TaskProblem> problems = TaskValidator.validate(c, kitchenSink, task, store);
			List<TaskProblem> placeholders = problems.stream().filter(p -> TaskProblem.UNRESOLVED.equals(p.code())).toList();
			checks.add(() -> assertEquals(3, placeholders.size(), store + ": " + heads(problems)));
			checks.add(() -> assertTrue(placeholders.stream().allMatch(p -> p.message().contains("listGridZoom")), store + ": " + placeholders));
		}
		checks.add(() -> assertEquals(3, xml.split("<unresolved step=\"listGridZoom\" reason=\"row found by text\"", -1).length - 1, xml));
		assertAll(checks);
	}

	// ======== helpers ========

	/**
	 * Validates a task of the kitchen sink as a file.
	 *
	 * @param task the task
	 * @return its problems
	 */
	private @Nonnull List<TaskProblem> validate(@Nonnull TaskMetaData task) {
		return TaskValidator.validate(c, kitchenSink, task, TaskStore.file);
	}

	/**
	 * Returns each problem's head: its path and its code.
	 *
	 * @param problems the problems
	 * @return the heads, in order
	 */
	private static @Nonnull List<String> heads(@Nonnull List<TaskProblem> problems) {
		return problems.stream().map(p -> p.path() + " [" + p.code() + ']').toList();
	}

	/**
	 * Makes the spy answer a view, written in view XML (the body inside the {@code view} element) and resolved for
	 * agents, for every view of a kitchen sink document.
	 *
	 * @param documentName the document
	 * @param body the view's widgets and actions
	 */
	private void substituteView(@Nonnull String documentName, @Nonnull String body) {
		doReturn(view(documentName, "edit", body)).when(repository).getView(anyString(), any(), argThat(named(documentName)), anyString());
	}

	/**
	 * Makes a view, written in view XML (the body inside the {@code view} element) and resolved for agents, of a kitchen
	 * sink document.
	 *
	 * @param documentName the document
	 * @param name the view's name
	 * @param body the view's widgets and actions
	 * @return the view
	 */
	private @Nonnull ViewImpl view(@Nonnull String documentName, @Nonnull String name, @Nonnull String body) {
		String xml = "<view name=\"" + name + "\" title=\"" + documentName + "\" xmlns=\"http://www.skyve.org/xml/view\">" + body + "</view>";
		ViewImpl result = XMLMetaData.unmarshalViewString(xml).convert(documentName + "'s view in a test");
		result.resolve(UxUi.AGENT_NAME, c, kitchenSink, kitchenSink.getDocument(c, documentName), false);
		return result;
	}

	/**
	 * Matches a document by name.
	 *
	 * @param name the name
	 * @return the matcher
	 */
	private static @Nonnull org.mockito.ArgumentMatcher<Document> named(@Nonnull String name) {
		return d -> (d != null) && name.equals(d.getName());
	}

	/**
	 * Makes a Java task.
	 *
	 * @param className its class
	 * @return the task
	 */
	private static @Nonnull TaskMetaData java(@Nonnull String className) {
		return task("JavaTask", "effect=\"reads\"", "", null, "<java className=\"" + className + "\" />", null);
	}

	/**
	 * Makes a task of steps only.
	 *
	 * @param effect its effect
	 * @param steps its steps' statements
	 * @return the task
	 */
	private static @Nonnull TaskMetaData steps(@Nonnull String effect, @Nonnull String steps) {
		return steps(effect, steps, "");
	}

	/**
	 * Makes a task of steps only.
	 *
	 * @param effect its effect
	 * @param steps its steps' statements
	 * @param attributes more attributes of the root, each with a leading space
	 * @return the task
	 */
	private static @Nonnull TaskMetaData steps(@Nonnull String effect, @Nonnull String steps, @Nonnull String attributes) {
		return task("Steps", "effect=\"" + effect + '"' + attributes, "", steps);
	}

	/**
	 * Makes a surfaced Java task.
	 *
	 * @param name its name
	 * @return the task
	 */
	private static @Nonnull TaskMetaData surfaced(@Nonnull String name) {
		return task(name, "effect=\"reads\" surface=\"tool\"", "", null, "<java className=\"" + FixtureTaskImplementation.class.getName() + "\" />", null);
	}

	/**
	 * Makes a task of steps.
	 *
	 * @param name its name
	 * @param attributes its root's attributes
	 * @param contract its inputs, outputs and roles
	 * @param steps its steps' statements, or {@code null} for none
	 * @return the task
	 */
	private static @Nonnull TaskMetaData task(@Nonnull String name, @Nonnull String attributes, @Nonnull String contract, String steps) {
		return task(name, attributes, contract, steps, null, null);
	}

	/**
	 * Makes a task.
	 *
	 * @param name its name
	 * @param attributes its root's attributes
	 * @param contract its inputs, outputs and roles
	 * @param steps its steps' statements, or {@code null} for none
	 * @param java its java element, or {@code null}
	 * @param onFailure its onFailure element, or {@code null}
	 * @return the task
	 */
	private static @Nonnull TaskMetaData task(@Nonnull String name, @Nonnull String attributes, @Nonnull String contract, String steps, String java, String onFailure) {
		return XMLMetaData.unmarshalTaskString("<task xmlns=\"http://www.skyve.org/xml/task\" name=\"" + name + "\" " + attributes + ">" +
												"<description>A test task.</description>" +
												contract +
												((steps == null) ? "" : "<steps>" + steps + "</steps>") +
												((java == null) ? "" : java) +
												((onFailure == null) ? "" : onFailure) +
												"</task>");
	}

	/**
	 * Makes a behaviour action's XML.
	 *
	 * @param statements its statements
	 * @return the XML
	 */
	private static @Nonnull String action(@Nonnull String statements) {
		return "<action xmlns=\"http://www.skyve.org/xml/behaviour\" name=\"Test\">" + statements + "</action>";
	}
}
