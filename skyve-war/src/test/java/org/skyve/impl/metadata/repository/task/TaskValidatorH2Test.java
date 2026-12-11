package org.skyve.impl.metadata.repository.task;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.spy;

import java.io.File;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.CORE;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskHold.Kind;
import org.skyve.impl.metadata.view.ViewImpl;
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
 *
 * <p>Until the task expression rules merge (stream S2), the expression evaluator types a literal as text and
 * {@code {el:<variable>}} as the variable's type only, so these tasks use no other expression.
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
									"<set binding=\"parent.name\" expression=\"Through the parent\" />" +
									"<get binding=\"name\" variable=\"rowName\" />" +
									"<zoomOut />" +
									"<add binding=\"lines\" variable=\"lineId\" />" +
									"<set grid=\"lines\" row=\"{el:lineId}\" binding=\"code\" expression=\"L1\" />" +
									"<select binding=\"lines\" row=\"{el:lineId}\" />" +
									"<remove binding=\"lines\" row=\"{el:lineId}\" />" +
									"<find binding=\"category\" search=\"Office\" variable=\"categoryId\" />" +
									"<set binding=\"category\" expression=\"{el:categoryId}\" />" +
									"<set binding=\"category.name\" expression=\"Renamed\" />" +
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
									"</inputs>",
									NEW_GRID + "<cancel />");
		assertEquals(List.of("inputs[2]@default [default]",
								"inputs[5]@default [default]",
								"inputs[7]@default [default]",
								"inputs[9]@default [default]",
								"inputs[12]@default [default]",
								"inputs[14]@default [default]",
								"inputs[16]@default [default]",
								"inputs[17]@attribute [binding]"),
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
									"<zoomIn binding=\"qAgentFixtureCategories\" />" +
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
		assertEquals(List.of("steps[1].get@binding [binding]",
								"steps[2].get@variable [reserved]",
								"steps[4].forEach@variable [forEach]"),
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
									"<cancel />");
		List<TaskProblem> problems = validate(task);
		assertAll(() -> assertEquals(List.of("steps[1].set@binding [binding]",
												"steps[2].set@binding [binding]",
												"steps[3].set@binding [binding]",
												"steps[4].set@binding [binding]",
												"steps[6].set@binding [binding]"),
										heads(problems)),
					() -> assertTrue(problems.get(0).message().contains("is not a child document"), problems.get(0).message()),
					() -> assertEquals("The binding is empty", problems.get(1).message()),
					() -> assertTrue(problems.get(2).message().contains("names a row inside the binding"), problems.get(2).message()),
					() -> assertTrue(problems.get(3).message().contains("has no attribute noSuch"), problems.get(3).message()),
					() -> assertTrue(problems.get(4).message().contains("ends at parent"), problems.get(4).message()));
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
		doThrow(new MetaDataException("no view")).when(repository).getView(anyString(), any(), argThat(named("AgentFrameFixture")), anyString());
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
		assertEquals(List.of("steps[1].if@condition [type]",
								"steps[2].if [branches]",
								"steps[11].forEach@variable [variable]"),
						heads(validate(task)));
	}

	@Test
	void aRecordIsSavedAfterAnIfOnlyWhenBothBranchesSavedIt() {
		String inputs = "<inputs><input name=\"flag\" type=\"bool\" /></inputs>";
		TaskMetaData oneBranch = task("OneBranch", "effect=\"creates\"", inputs, NEW_GRID + "<if condition=\"{el:flag}\"><then><save /></then></if><ok />");
		TaskMetaData bothBranches = task("BothBranches", "effect=\"creates\"", inputs, NEW_GRID + "<if condition=\"{el:flag}\"><then><save /></then><else><save /></else></if><ok />");
		assertAll(() -> assertEquals(TaskEffect.creates, TaskValidator.scan(c, kitchenSink, oneBranch, false).effect()),
					() -> assertEquals(TaskEffect.updates, TaskValidator.scan(c, kitchenSink, bothBranches, false).effect()));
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
		TaskMetaData withSteps = task("FailureWithSteps", "effect=\"creates\"", "", NEW_GRID + "<cancel />", null,
										"<onFailure><zoomOut /><ok /><delete confirmed=\"false\" /></onFailure>");
		assertAll(() -> assertEquals(List.of("task [implementation]"), heads(validate(task))),
					() -> assertEquals(List.of(), heads(validate(withSteps))));
	}

	// ======== calls ========

	@Test
	void aCalleeExistsAndItsContractMatchesTheCall() {
		callees.put("kitchensink.Callee", task("Callee", "effect=\"creates\"",
												"<inputs>" +
													"<input name=\"count\" type=\"integer\" />" +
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
										"<with input=\"count\" expression=\"{el:label}\" />" +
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
					() -> assertEquals(new TaskScan(TaskEffect.external, List.of(), List.of(), false), javaTaskScan),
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
		assertAll(() -> assertEquals(2, scan.confirms().size(), scan.confirms().toString()),
					() -> assertEquals("Approve this claim?", scan.confirms().get(0)),
					() -> assertTrue(scan.confirms().get(1).contains("save confirm"), scan.confirms().toString()),
					() -> assertEquals(List.of(), heads(validate(task))),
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
		String xml = "<view name=\"edit\" title=\"" + documentName + "\" xmlns=\"http://www.skyve.org/xml/view\">" + body + "</view>";
		ViewImpl view = XMLMetaData.unmarshalViewString(xml).convert(documentName + "'s view in a test");
		view.resolve(UxUi.AGENT_NAME, c, kitchenSink, kitchenSink.getDocument(c, documentName), false);
		doReturn(view).when(repository).getView(anyString(), any(), argThat(named(documentName)), anyString());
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
