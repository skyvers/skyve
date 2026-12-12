package org.skyve.impl.metadata.repository.task;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Proxy;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.impl.metadata.task.TaskCallResult;
import org.skyve.impl.metadata.task.TaskCallStatement;
import org.skyve.impl.metadata.task.TaskCallWith;
import org.skyve.impl.metadata.task.TaskFindStatement;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskIfStatement;
import org.skyve.impl.metadata.task.TaskSetStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.metadata.task.TaskStatementVisitor;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.metadata.task.TaskWhere;
import org.skyve.impl.metadata.task.TaskWhereOperator;
import org.skyve.impl.metadata.task.TaskWhereValue;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.DelegatingProvidedRepositoryChain;
import org.skyve.metadata.repository.NoOpProvidedRepository;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.repository.SessionScopedDelegatingProvidedRepository;
import org.skyve.metadata.task.TaskStepException;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlElementRef;
import jakarta.xml.bind.annotation.XmlElementRefs;

/**
 * Tests the task file model: unmarshalling every element and attribute through {@code task.xsd}, marshalling back,
 * {@link TaskMetaData#convert(String)}, the model's small types, and the delegating repositories' task methods.
 */
@SuppressWarnings("static-method")
class TaskModelTest {
	/** A task with every element and attribute of task.xsd that a steps task can have. */
	private static final String EVERYTHING = """
			<task xmlns="http://www.skyve.org/xml/task" name="Everything" effect="deletes" confirm="human" surface="tool">
				<documentation>Every element.</documentation>
				<description>Does everything.</description>
				<examples><example>One</example><example>Two</example></examples>
				<inputs>
					<input name="amount" type="decimal2" default="1.00" label="Amount" help="How much" group="Money" required="true"/>
					<input name="lines" module="kitchensink" document="AgentGridFixture" attribute="lines" max="5">
						<input name="text" document="AgentGridFixtureLine" attribute="name"/>
					</input>
				</inputs>
				<outputs>
					<output name="tax" module="kitchensink" document="AgentFixture" attribute="amountTax" label="Tax" help="The tax"/>
					<output name="total" type="decimal2"/>
				</outputs>
				<roles><role name="dev"/></roles>
				<steps>
					<new module="kitchensink" document="AgentFixture"/>
					<open module="kitchensink" document="AgentFixture" bizId="{el:id}"/>
					<zoomIn binding="rows" row="{el:row}"/>
					<zoomOut/>
					<ok confirmed="true"/>
					<cancel/>
					<save confirmed="true"/>
					<delete confirmed="true"/>
					<add binding="rows" variable="row"/>
					<remove binding="rows" row="{el:row}"/>
					<select binding="rows" row="{el:row}"/>
					<set binding="amount" expression="{el:amount}"/>
					<set grid="rows" row="{el:row}" binding="name" expression="x"/>
					<get binding="amountTax" variable="tax"/>
					<find binding="category" search="Taxi" variable="category"/>
					<find module="kitchensink" document="AgentFixtureCategory" query="qAgentFixtureCategories" variable="found">
						<where column="name" op="equals" expression="x"/>
						<where column="taxRate" op="notNull"/>
						<where column="kind" op="in"><value>travel</value><value expression="{el:kind}"/></where>
					</find>
					<action name="Approve" confirmed="true"/>
					<if condition="{el:not empty amount}">
						<then><set binding="a" expression="b"/></then>
						<else><fail message="no"/></else>
					</if>
					<if condition="{el:true}"><then><cancel/></then></if>
					<forEach input="lines" var="line" max="10"><set binding="x" expression="{el:line.text}"/></forEach>
					<forEach variable="found" var="each"><cancel/></forEach>
					<forEach binding="rows" var="row"><zoomOut/></forEach>
					<call task="kitchensink.Other"><with input="a" expression="b"/><result output="o" variable="v"/></call>
					<fail message="done"/>
				</steps>
				<onFailure><cancel/></onFailure>
				<properties><c:property xmlns:c="http://www.skyve.org/xml/common" key="k">v</c:property></properties>
			</task>
			""";

	@Test
	void theTasksAttributesAndElementsUnmarshal() {
		TaskMetaData task = XMLMetaData.unmarshalTaskString(EVERYTHING);

		TaskStatements onFailure = task.getOnFailure();
		assertNotNull(onFailure);
		assertAll(() -> assertEquals("Everything", task.getName()),
					() -> assertEquals(TaskEffect.deletes, task.getEffect()),
					() -> assertEquals(TaskConfirm.human, task.getConfirm()),
					() -> assertEquals(TaskSurface.tool, task.getSurface()),
					() -> assertEquals("Every element.", task.getDocumentation()),
					() -> assertEquals("Does everything.", task.getDescription()),
					() -> assertEquals(List.of("One", "Two"), task.getExamples()),
					() -> assertEquals("dev", task.getRoles().get(0).getName()),
					() -> assertEquals(24, steps(task).size()),
					() -> assertNull(task.getJava()),
					() -> assertEquals(1, onFailure.getStatements().size()),
					() -> assertEquals(Map.of("k", "v"), task.getProperties()));
	}

	@Test
	void theInputsUnmarshal() {
		TaskMetaData task = XMLMetaData.unmarshalTaskString(EVERYTHING);

		List<TaskInput> inputs = task.getInputs();
		TaskInput amount = inputs.get(0);
		TaskInput lines = inputs.get(1);
		TaskInput text = lines.getInputs().get(0);
		assertAll(() -> assertEquals("amount", amount.getName()),
					() -> assertEquals(TaskInputType.decimal2, amount.getType()),
					() -> assertEquals("1.00", amount.getDefault()),
					() -> assertEquals("Amount", amount.getLabel()),
					() -> assertEquals("How much", amount.getHelp()),
					() -> assertEquals("Money", amount.getGroup()),
					() -> assertEquals(Boolean.TRUE, amount.getRequired()),
					() -> assertEquals("kitchensink", lines.getModule()),
					() -> assertEquals("AgentGridFixture", lines.getDocument()),
					() -> assertEquals("lines", lines.getAttribute()),
					() -> assertEquals(Integer.valueOf(5), lines.getMax()),
					() -> assertEquals("name", text.getAttribute()));
	}

	@Test
	void theOutputsUnmarshal() {
		TaskMetaData task = XMLMetaData.unmarshalTaskString(EVERYTHING);

		List<TaskOutput> outputs = task.getOutputs();
		TaskOutput tax = outputs.get(0);
		TaskOutput total = outputs.get(1);
		assertAll(() -> assertEquals("tax", tax.getName()),
					() -> assertEquals("kitchensink", tax.getModule()),
					() -> assertEquals("AgentFixture", tax.getDocument()),
					() -> assertEquals("amountTax", tax.getAttribute()),
					() -> assertEquals("Tax", tax.getLabel()),
					() -> assertEquals("The tax", tax.getHelp()),
					() -> assertEquals(TaskInputType.decimal2, total.getType()));
	}

	@Test
	void aCellSetAndAListFindKeepTheirAttributes() {
		List<TaskStatement> statements = steps(XMLMetaData.unmarshalTaskString(EVERYTHING));

		TaskSetStatement cell = assertInstanceOf(TaskSetStatement.class, statements.get(12));
		TaskFindStatement list = assertInstanceOf(TaskFindStatement.class, statements.get(15));
		List<TaskWhere> where = list.getWhere();
		TaskWhere name = where.get(0);
		TaskWhere notNull = where.get(1);
		List<TaskWhereValue> values = where.get(2).getValues();
		TaskWhereValue plain = values.get(0);
		TaskWhereValue evaluated = values.get(1);
		assertAll(() -> assertEquals("rows", cell.getGrid()),
					() -> assertEquals("{el:row}", cell.getRow()),
					() -> assertEquals("kitchensink", list.getModule()),
					() -> assertEquals("AgentFixtureCategory", list.getDocument()),
					() -> assertEquals("qAgentFixtureCategories", list.getQuery()),
					() -> assertEquals("found", list.getVariable()),
					() -> assertNull(list.getBinding()),
					() -> assertNull(list.getSearch()),
					() -> assertEquals("name", name.getColumn()),
					() -> assertEquals(TaskWhereOperator.EQUALS, name.getOp()),
					() -> assertEquals("x", name.getExpression()),
					() -> assertEquals(TaskWhereOperator.NOT_NULL, notNull.getOp()),
					() -> assertNull(notNull.getExpression()),
					() -> assertTrue(name.getValues().isEmpty()),
					() -> assertEquals(2, values.size()),
					() -> assertEquals("travel", plain.getText()),
					() -> assertNull(plain.getExpression()),
					() -> assertEquals("{el:kind}", evaluated.getExpression()),
					() -> assertNull(evaluated.getText()));
	}

	@Test
	void ifForEachAndCallKeepTheirAttributesAndChildren() {
		List<TaskStatement> statements = steps(XMLMetaData.unmarshalTaskString(EVERYTHING));

		TaskIfStatement ifStatement = assertInstanceOf(TaskIfStatement.class, statements.get(17));
		TaskStatements otherwise = ifStatement.getElse();
		TaskIfStatement withoutElse = assertInstanceOf(TaskIfStatement.class, statements.get(18));
		TaskForEachStatement overInput = assertInstanceOf(TaskForEachStatement.class, statements.get(19));
		TaskForEachStatement overVariable = assertInstanceOf(TaskForEachStatement.class, statements.get(20));
		TaskCallStatement call = assertInstanceOf(TaskCallStatement.class, statements.get(22));
		TaskCallWith with = call.getWith().get(0);
		TaskCallResult result = call.getResults().get(0);
		assertAll(() -> assertEquals("{el:not empty amount}", ifStatement.getCondition()),
					() -> assertEquals(1, ifStatement.getThen().getStatements().size()),
					() -> assertEquals(1, (otherwise == null) ? 0 : otherwise.getStatements().size()),
					() -> assertNull(withoutElse.getElse()),
					() -> assertEquals("lines", overInput.getInput()),
					() -> assertEquals("line", overInput.getVar()),
					() -> assertEquals(Integer.valueOf(10), overInput.getMax()),
					() -> assertEquals("found", overVariable.getVariable()),
					() -> assertNull(overVariable.getBinding()),
					() -> assertEquals("kitchensink.Other", call.getTask()),
					() -> assertEquals("a", with.getInput()),
					() -> assertEquals("b", with.getExpression()),
					() -> assertEquals("o", result.getOutput()),
					() -> assertEquals("v", result.getVariable()));
	}

	/**
	 * Returns a task's steps, failing when it has none.
	 *
	 * @param task the task
	 * @return its steps' statements
	 */
	private static List<TaskStatement> steps(TaskMetaData task) {
		TaskStatements steps = task.getSteps();
		assertNotNull(steps);
		return steps.getStatements();
	}

	@Test
	void bothTaskStatementListsHoldTheVisitorsStatementsInOneOrder() throws Exception {
		List<Class<?>> steps = elementRefTypes(TaskStatements.class);
		List<Class<?>> body = elementRefTypes(TaskForEachStatement.class);
		Set<Class<?>> visited = visitedTypes();

		assertAll(() -> assertEquals(steps, body, "a forEach body admits what steps admit, in the same order"),
					() -> assertEquals(visited, new HashSet<>(steps), "the lists hold the visitor's statements"),
					() -> assertEquals(visited.size(), steps.size(), "no statement is listed twice"));
	}

	@Test
	void everyTaskStatementAcceptsThroughItsOwnVisitOverload() throws Exception {
		List<Executable> checks = new ArrayList<>();
		for (Class<?> type : visitedTypes()) {
			TaskStatement statement = (TaskStatement) type.getDeclaredConstructor().newInstance();
			List<Class<?>> visits = new ArrayList<>();
			TaskStatementVisitor visitor = (TaskStatementVisitor) Proxy.newProxyInstance(TaskStatementVisitor.class.getClassLoader(),
																							new Class<?>[] { TaskStatementVisitor.class },
																							(proxy, method, args) -> {
																								visits.add(method.getParameterTypes()[0]);
																								return null;
																							});
			statement.accept(visitor);
			checks.add(() -> assertEquals(List.of(type), visits, type.getSimpleName()));
		}

		assertAll(checks);
	}

	@Test
	void aTaskMarshalsAsItUnmarshals() {
		TaskMetaData task = XMLMetaData.unmarshalTaskString(EVERYTHING);

		String xml = XMLMetaData.marshalTask(task, false);
		String again = XMLMetaData.marshalTask(XMLMetaData.unmarshalTaskString(xml), false);
		String overridden = XMLMetaData.marshalTask(task, true);

		assertAll(() -> assertEquals(xml, again),
					() -> assertTrue(xml.contains(" xmlns=\"http://www.skyve.org/xml/task\""), xml),
					() -> assertTrue(xml.contains(" ../../../schemas/task.xsd\""), xml),
					() -> assertTrue(xml.contains("name=\"Everything\" effect=\"deletes\" confirm=\"human\" surface=\"tool\""), xml),
					() -> assertTrue(xml.contains("<set grid=\"rows\" row=\"{el:row}\" binding=\"name\" expression=\"x\"/>"), xml),
					() -> assertTrue(overridden.contains(" ../../../../../schemas/task.xsd\""), overridden));
	}

	@Test
	void aMarshalledTaskDropsEmptyListsAndTheDefaultConfirm() {
		TaskMetaData task = new TaskMetaData();
		task.setName("Small");
		task.setEffect(TaskEffect.reads);
		task.setDescription("Reads.");
		task.setConfirm(TaskConfirm.none);
		TaskJava java = new TaskJava();
		java.setClassName("modules.kitchensink.tasks.Small");
		task.setJava(java);

		String xml = XMLMetaData.marshalTask(task, false);
		TaskMetaData unmarshalled = XMLMetaData.unmarshalTaskString(xml);
		TaskJava unmarshalledJava = unmarshalled.getJava();

		assertAll(() -> assertFalse(xml.contains("confirm"), xml),
					() -> assertFalse(xml.contains("<examples"), xml),
					() -> assertFalse(xml.contains("<inputs"), xml),
					() -> assertFalse(xml.contains("<outputs"), xml),
					() -> assertFalse(xml.contains("<roles"), xml),
					() -> assertEquals(TaskConfirm.none, unmarshalled.getConfirm()),
					() -> assertNull(unmarshalled.getSteps()),
					() -> assertEquals("modules.kitchensink.tasks.Small",
										(unmarshalledJava == null) ? null : unmarshalledJava.getClassName()));
	}

	@Test
	void aTaskThatIsNotValidFailsToUnmarshal() {
		assertAll(() -> assertThrows(MetaDataException.class,
										() -> XMLMetaData.unmarshalTaskString("<task xmlns='http://www.skyve.org/xml/task' name='T'/>")),
					() -> assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalTaskString("<task")));
	}

	@Test
	void aBlankRequiredAttributeFailsWithEveryProblemNamed() {
		String xml = """
				<task xmlns="http://www.skyve.org/xml/task" name="Blank" effect="updates">
					<description>Blank attributes.</description>
					<steps>
						<set binding="" expression="x"/>
						<get binding="  " variable="v"/>
					</steps>
				</task>
				""";

		MetaDataException e = assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalTaskString(xml));

		String message = e.getMessage();
		assertAll(() -> assertTrue(message.contains("line 4, column "), message),
					() -> assertTrue(message.contains("The value '' of attribute 'binding' on element 'set' is not valid"), message),
					() -> assertTrue(message.contains("line 5, column "), message),
					() -> assertTrue(message.contains("The value '  ' of attribute 'binding' on element 'get' is not valid"), message));
	}

	@Test
	void aRemoveWithoutARowIsRefusedByTheSchema() {
		String xml = """
				<task xmlns="http://www.skyve.org/xml/task" name="Remove" effect="updates">
					<description>Removes.</description>
					<steps><remove binding="rows"/></steps>
				</task>
				""";

		MetaDataException e = assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalTaskString(xml));

		String message = e.getMessage();
		assertTrue(message.contains("Attribute 'row' must appear on element 'remove'"), message);
	}

	@Test
	void aTaskThatCannotBeMarshalledFailsLoudly() {
		TaskMetaData task = new TaskMetaData();
		task.setName("Broken");
		task.setEffect(TaskEffect.reads);
		task.setDescription("Has a statement the JAXB context does not know.");
		TaskStatements steps = new TaskStatements();
		steps.getStatements().add(new UnknownStatement());
		task.setSteps(steps);

		MetaDataException e = assertThrows(MetaDataException.class, () -> XMLMetaData.marshalTask(task, false));

		String message = e.getMessage();
		assertTrue(message.contains("Could not marshal Broken task"), message);
	}

	@Test
	void convertChecksTheNameEffectAndDescription() {
		TaskMetaData unnamed = new TaskMetaData();
		TaskMetaData noEffect = new TaskMetaData();
		noEffect.setName("T");
		TaskMetaData noDescription = new TaskMetaData();
		noDescription.setName("T");
		noDescription.setEffect(TaskEffect.reads);
		TaskMetaData valid = new TaskMetaData();
		valid.setName("T");
		valid.setEffect(TaskEffect.reads);
		valid.setDescription("D");

		assertAll(() -> assertTrue(assertThrows(MetaDataException.class, () -> unnamed.convert("m.T")).getMessage().contains("[name]")),
					() -> assertTrue(assertThrows(MetaDataException.class, () -> noEffect.convert("m.T")).getMessage().contains("[effect]")),
					() -> assertTrue(assertThrows(MetaDataException.class, () -> noDescription.convert("m.T")).getMessage().contains("<description>")),
					() -> assertSame(valid, valid.convert("m.T")));
	}

	@Test
	void theTimestampsRoundTrip() {
		TaskMetaData task = new TaskMetaData();
		task.setLastModifiedMillis(5L);
		task.setLastCheckedMillis(7L);

		assertAll(() -> assertEquals(5L, task.getLastModifiedMillis()),
					() -> assertEquals(7L, task.getLastCheckedMillis()));
	}

	@Test
	void everyInputTypeHasAnAttributeType() {
		assertAll(() -> assertEquals(AttributeType.decimal2, TaskInputType.decimal2.attributeType()),
					() -> assertEquals(AttributeType.bool, TaskInputType.bool.attributeType()),
					() -> assertEquals(AttributeType.content, TaskInputType.content.attributeType()),
					() -> assertEquals(TaskInputType.values().length,
										Arrays.stream(TaskInputType.values()).map(TaskInputType::attributeType).distinct().count()));
	}

	@Test
	void everyWhereOperatorHasItsQueryCode() {
		assertAll(() -> assertEquals("equals", TaskWhereOperator.EQUALS.code()),
					() -> assertEquals("null", TaskWhereOperator.NULL.code()),
					() -> assertEquals("in", TaskWhereOperator.IN.code()));
	}

	@Test
	void theValidatorsSmallTypesHoldWhatTheyAreGiven() {
		TaskHold hold = new TaskHold(TaskHold.Kind.delete, "kitchensink.AgentFixture");
		TaskProblem problem = new TaskProblem("steps[0]", "unknownBinding", "No such binding");

		assertAll(() -> assertEquals(TaskHold.Kind.delete, hold.kind()),
					() -> assertEquals("kitchensink.AgentFixture", hold.name()),
					() -> assertEquals(List.of(TaskHold.Kind.action, TaskHold.Kind.delete), List.of(TaskHold.Kind.values())),
					() -> assertEquals("unknownBinding", problem.code()),
					() -> assertEquals(List.of(TaskStore.file, TaskStore.saved, TaskStore.system), List.of(TaskStore.values())));
	}

	@Test
	void aStepExceptionCarriesItsCodeAndDetail() {
		TaskStepException e = new TaskStepException("noMatch", "No category matched", Map.of("search", "Taxi"));
		TaskStepException bare = new TaskStepException("taskFailed", "Failed", null);

		assertAll(() -> assertEquals("noMatch", e.getCode()),
					() -> assertEquals("No category matched", e.getMessage()),
					() -> assertEquals(Map.of("search", "Taxi"), e.getDetail()),
					() -> assertNull(bare.getDetail()));
	}

	@Test
	void theChainAndTheNoOpRepositoryAnswerTasks() {
		Module module = mock(Module.class);
		TaskMetaData first = new TaskMetaData();
		TaskMetaData second = new TaskMetaData();
		ProvidedRepository one = mock(ProvidedRepository.class);
		ProvidedRepository two = mock(ProvidedRepository.class);
		when(one.getTaskNames(null, module)).thenReturn(List.of("A", "B"));
		when(two.getTaskNames(null, module)).thenReturn(List.of("B", "C"));
		when(one.getTask(null, module, "A")).thenReturn(first);
		when(two.getTask(null, module, "A")).thenReturn(second);
		when(two.getTask(null, module, "C")).thenReturn(second);
		DelegatingProvidedRepositoryChain chain = new DelegatingProvidedRepositoryChain(one, two);
		NoOpProvidedRepository noOp = new NoOpProvidedRepository();

		assertAll(() -> assertEquals(List.of("A", "B", "C"), chain.getTaskNames(null, module)),
					() -> assertSame(first, chain.getTask(null, module, "A")),
					() -> assertSame(second, chain.getTask(null, module, "C")),
					() -> assertNull(chain.getTask(null, module, "D")),
					() -> assertEquals(List.of(), noOp.getTaskNames(null, module)),
					() -> assertNull(noOp.getTask(null, module, "A")));
	}

	@Test
	void theSessionRepositoryHasNoTasksWithoutASessionDelegate() {
		Module module = mock(Module.class);
		SessionScopedDelegatingProvidedRepository session = new SessionScopedDelegatingProvidedRepository();

		assertAll(() -> assertEquals(List.of(), session.getTaskNames(null, module)),
					() -> assertNull(session.getTask(null, module, "A")));
	}

	@Test
	void theSessionRepositoryAnswersFromItsSessionDelegate() throws Exception {
		Module module = mock(Module.class);
		TaskMetaData first = new TaskMetaData();
		ProvidedRepository one = mock(ProvidedRepository.class);
		when(one.getTaskNames(null, module)).thenReturn(List.of("A", "B"));
		when(one.getTask(null, module, "A")).thenReturn(first);
		SessionScopedDelegatingProvidedRepository session = new SessionScopedDelegatingProvidedRepository();
		User user = mock(User.class);
		when(user.getSessionId()).thenReturn("S1");
		when(user.getName()).thenReturn("test.user");
		AbstractPersistence persistence = mock(AbstractPersistence.class, withSettings().defaultAnswer(CALLS_REAL_METHODS));
		persistence.setUser(user);
		persistence.setForThread();
		try {
			session.setSessionDelegate(user, one);
			assertAll(() -> assertEquals(List.of("A", "B"), session.getTaskNames(null, module)),
						() -> assertSame(first, session.getTask(null, module, "A")));
		}
		finally {
			session.removeSessionDelegate(user);
			clearThreadPersistence();
		}
	}

	/**
	 * A statement the task JAXB context does not know, so marshalling a task holding it fails.
	 */
	private static final class UnknownStatement extends TaskStatement {
		private static final long serialVersionUID = 1L;

		@Override
		public void accept(@Nonnull TaskStatementVisitor visitor) {
			// never visited
		}
	}

	/**
	 * Returns the statement types a statement list admits, in its {@code @XmlElementRefs} order.
	 *
	 * @param owner	the class whose {@code statements} field holds the list
	 * @return	the types
	 */
	private static List<Class<?>> elementRefTypes(Class<?> owner) throws NoSuchFieldException {
		XmlElementRefs refs = owner.getDeclaredField("statements").getAnnotation(XmlElementRefs.class);
		assertNotNull(refs, owner.getSimpleName());
		List<Class<?>> result = new ArrayList<>();
		for (XmlElementRef ref : refs.value()) {
			result.add(ref.type());
		}
		return result;
	}

	/**
	 * Returns the statement types {@link TaskStatementVisitor} has a {@code visit} overload for.
	 *
	 * @return	the types
	 */
	private static Set<Class<?>> visitedTypes() {
		Set<Class<?>> result = new LinkedHashSet<>();
		for (Method method : TaskStatementVisitor.class.getMethods()) {
			if ("visit".equals(method.getName()) && (method.getParameterCount() == 1)) {
				result.add(method.getParameterTypes()[0]);
			}
		}
		return result;
	}

	@SuppressWarnings("unchecked")
	private static void clearThreadPersistence() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		((ThreadLocal<Object>) field.get(null)).remove();
	}
}
