package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.TaskFixtures.task;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.invocation.InvocationOnMock;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentService;
import org.skyve.domain.Bean;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.task.TaskContext;
import org.skyve.metadata.task.TaskImplementation;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * Runs the paths of a task run that the claim and grid tasks do not take: inputs left to their defaults and outputs
 * wired by type; {@code if}'s {@code else} and a {@code forEach} over nothing; a record opened from a list grid in a
 * conversation of its own, and the record below it carried on with once that one is cancelled; a {@code call} that
 * passes a collection on; a {@code forEach} over more grid rows than a page; {@code find} over a named query; the
 * values a step cannot take; Java tasks that fail, cannot be made, reach a limit or read their user; and an engine call
 * that throws, or a cancel that fails, while a run ends.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentTaskPathsH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String TASK_FAILED = DefaultTaskRunner.TASK_FAILED;
	private static final String TASK_EXPRESSION = DefaultTaskRunner.TASK_EXPRESSION;
	private static final String CAUSE = DefaultTaskRunner.CAUSE_KEY;
	private static final String CODE = AgentToolNames.CODE_KEY;
	private static final String STEP = DefaultTaskRunner.STEP_KEY;
	private static final String NAME = "name";

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private int originalMaxSteps;
	private int originalMaxOpenConversations;
	private int originalMaxIterations;
	private int originalMaxStatements;

	/**
	 * Lets the customer's users use agents, switches access control off (no menu item of the agent's user reaches
	 * every fixture), installs a repository that answers the test's tasks (the H2 base installs the task runner), and
	 * makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		originalMaxSteps = UtilImpl.AGENT_TASK_MAX_STEPS;
		originalMaxOpenConversations = UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS;
		originalMaxIterations = UtilImpl.AGENT_TASK_MAX_ITERATIONS;
		originalMaxStatements = UtilImpl.AGENT_TASK_MAX_STATEMENTS;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		repository = TaskFixtures.stubTasks(tasks);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores the repository, the budget, access control, the customer's agent roles and the test user on the
	 * persistence.
	 */
	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.AGENT_TASK_MAX_STEPS = originalMaxSteps;
		UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS = originalMaxOpenConversations;
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = originalMaxIterations;
		UtilImpl.AGENT_TASK_MAX_STATEMENTS = originalMaxStatements;
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Inputs left out take their defaults (an integer, a decimal and a boolean), which set the kitchen sink's fields
	 * and are read back as outputs answered by type, with a content field never set answered as null; a
	 * {@code forEach} over a collection input left out runs nothing; a condition that is false runs the {@code else},
	 * and a run given the other value runs the {@code then}.
	 */
	@Test
	void defaultsElseAndAnEmptyForEach() {
		tasks.put("Defaults", task("Defaults", "creates", null, """
				<description>Runs on its defaults.</description>
				<inputs>
					<input name="quantity" type="integer" default="7" />
					<input name="price" type="decimal2" default="1.50" />
					<input name="flag" type="bool" default="false" />
					<input name="rows" document="AgentGridFixture" attribute="rows" required="false"><input name="name" attribute="name" /></input>
				</inputs>
				<outputs>
					<output name="number" type="integer" />
					<output name="amount" type="decimal2" />
					<output name="flagged" type="bool" />
					<output name="file" type="content" />
					<output name="branch" type="text" />
				</outputs>
				<steps>
					<new document="KitchenSink" />
					<forEach input="rows" var="row"><fail message="no rows were given" /></forEach>
					<set binding="normalInteger" expression="{el:quantity}" />
					<get binding="normalInteger" variable="number" />
					<set binding="decimal2" expression="{el:price}" />
					<get binding="decimal2" variable="amount" />
					<set binding="booleanFlag" expression="{el:flag}" />
					<get binding="booleanFlag" variable="flagged" />
					<get binding="contentLink" variable="file" />
					<if condition="{el:flag}">
						<then><get binding="text" variable="branch" /></then>
						<else>
							<set binding="text" expression="else" />
							<get binding="text" variable="branch" />
						</else>
					</if>
					<cancel />
				</steps>
				"""));

		Map<String, Object> defaults = outputs(done(run("Defaults", Map.of())));
		Map<String, Object> flagged = outputs(done(run("Defaults", Map.of("flag", Boolean.TRUE))));

		assertAll(() -> assertEquals(Long.valueOf(7), defaults.get("number"), defaults.toString()),
					() -> assertEquals(0, new BigDecimal("1.50").compareTo(new BigDecimal(String.valueOf(defaults.get("amount")))), defaults.toString()),
					() -> assertEquals(Boolean.FALSE, defaults.get("flagged")),
					() -> assertTrue(defaults.containsKey("file"), "a content field read"),
					() -> assertNull(defaults.get("file"), "a content field never set"),
					() -> assertEquals("else", defaults.get("branch"), "the else ran"),
					() -> assertNull(flagged.get("branch"), "the then ran, reading the new kitchen sink's empty text"),
					() -> assertEquals(Boolean.TRUE, flagged.get("flagged")));
	}

	/**
	 * A variable a {@code get} reads from a date, time, date-time, timestamp or geometry field holds a value of that
	 * type, as the validator types it, not its text on the wire: the task validates and runs a method of each type on
	 * it.
	 */
	@Test
	void aValueReadByAGetHasItsFieldsType() {
		tasks.put("ReadTypes", task("ReadTypes", "reads", null, """
				<description>Reads a value of each type and a part of each.</description>
				<outputs>
					<output name="month" type="integer" />
					<output name="timeHour" type="integer" />
					<output name="dateTimeHour" type="integer" />
					<output name="timestampMinute" type="integer" />
					<output name="points" type="integer" />
				</outputs>
				<steps>
					<new document="KitchenSink" />
					<set binding="date" expression="2026-01-31" />
					<set binding="time" expression="13:45:00" />
					<set binding="dateTime" expression="2026-01-31T23:15:00" />
					<set binding="timestamp" expression="2026-01-31T08:20:00" />
					<set binding="geometry" expression="LINESTRING (0 0, 1 1, 2 2)" />
					<get binding="date" variable="day" />
					<get binding="time" variable="clock" />
					<get binding="dateTime" variable="moment" />
					<get binding="timestamp" variable="stamp" />
					<get binding="geometry" variable="shape" />
					<set binding="normalInteger" expression="{el:day.toLocalDate().plusDays(1).getMonthValue()}" />
					<get binding="normalInteger" variable="month" />
					<set binding="normalInteger" expression="{el:clock.toLocalTime().getHour()}" />
					<get binding="normalInteger" variable="timeHour" />
					<set binding="normalInteger" expression="{el:moment.toLocalDateTime().plusHours(1).getHour()}" />
					<get binding="normalInteger" variable="dateTimeHour" />
					<set binding="normalInteger" expression="{el:stamp.toLocalDateTime().getMinute()}" />
					<get binding="normalInteger" variable="timestampMinute" />
					<set binding="normalInteger" expression="{el:shape.getNumPoints()}" />
					<get binding="normalInteger" variable="points" />
					<cancel />
				</steps>
				"""));

		Map<String, Object> outputs = outputs(done(run("ReadTypes", Map.of())));

		assertAll(() -> assertEquals(Long.valueOf(2), outputs.get("month"), outputs.toString()),
					() -> assertEquals(Long.valueOf(13), outputs.get("timeHour"), outputs.toString()),
					() -> assertEquals(Long.valueOf(0), outputs.get("dateTimeHour"), outputs.toString()),
					() -> assertEquals(Long.valueOf(20), outputs.get("timestampMinute"), outputs.toString()),
					() -> assertEquals(Long.valueOf(3), outputs.get("points"), outputs.toString()));
	}

	/**
	 * A category opened from the grid fixture's list grid opens in a conversation of its own, which the run carries
	 * on in; once it is cancelled the run carries on in the grid fixture below, read again. With at most one
	 * conversation open, the list grid's record is the run's limit.
	 */
	@Test
	void aRecordOpenedFromAListGridRunsInItsOwnConversation() {
		AgentFixtureCategory listed = category("Listed " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true);
		AgentGridFixture holder = AgentGridFixture.newInstance();
		holder.setName("Holder");
		holder.setKind(AgentGridFixture.Kind.travel);
		String holderId = AgentFixtures.commit(holder).getBizId();
		tasks.put("FromList", task("FromList", "reads", null, """
				<description>Reads a category from the grid fixture's list grid.</description>
				<inputs><input name="holder" type="text" /><input name="category" type="text" /></inputs>
				<outputs><output name="name" type="text" /><output name="holderName" type="text" /></outputs>
				<steps>
					<open document="AgentGridFixture" bizId="{el:holder}" />
					<zoomIn binding="qAgentFixtureCategories" row="{el:category}" />
					<get binding="name" variable="name" />
					<cancel />
					<set binding="name" expression="Renamed" />
					<get binding="name" variable="holderName" />
					<cancel />
				</steps>
				"""));
		Map<String, Object> inputs = Map.of("holder", holderId, "category", listed.getBizId());

		Map<String, Object> outputs = outputs(done(run("FromList", inputs)));
		UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS = 1;
		Map<String, Object> limited = assertRefused(run("FromList", inputs), DefaultTaskRunner.TASK_LIMIT);

		assertAll(() -> assertEquals(listed.getName(), outputs.get(NAME), outputs.toString()),
					() -> assertEquals("Renamed", outputs.get("holderName"), "set on the grid fixture below"),
					() -> assertEquals(TaskCaller.MAX_OPEN_CONVERSATIONS, limited.get(AgentToolNames.LIMIT_KEY), limited.toString()),
					() -> assertEquals(Integer.valueOf(1), limited.get(AgentToolNames.VALUE_KEY), limited.toString()));
	}

	/**
	 * A {@code call} passes a collection input on whole: the callee loops over the rows it was given and adds each to
	 * its grid fixture, and answers how many it added.
	 */
	@Test
	void aCallPassesACollectionOn() {
		tasks.put("Rows", task("Rows", "creates", null, """
				<description>Passes its rows on.</description>
				<inputs><input name="rows" document="AgentGridFixture" attribute="rows"><input name="name" attribute="name" /></input></inputs>
				<outputs><output name="name" type="text" /></outputs>
				<steps>
					<call task="AddRows">
						<with input="rows" expression="{el:rows}" />
						<result output="name" variable="name" />
					</call>
				</steps>
				"""));
		tasks.put("AddRows", task("AddRows", "creates", null, """
				<description>Adds its rows to a new grid fixture.</description>
				<inputs><input name="rows" document="AgentGridFixture" attribute="rows"><input name="name" attribute="name" /></input></inputs>
				<outputs><output name="name" type="text" /></outputs>
				<steps>
					<new document="AgentGridFixture" />
					<forEach input="rows" var="row">
						<add binding="rows" />
						<set binding="name" expression="Passed" />
						<get binding="name" variable="name" />
						<zoomOut />
					</forEach>
					<cancel />
				</steps>
				"""));

		Map<String, Object> outputs = outputs(done(run("Rows", Map.of("rows", List.of(Map.of(NAME, "One"), Map.of(NAME, "Two"))))));

		assertEquals("Passed", outputs.get(NAME), outputs.toString());
	}

	/**
	 * A {@code forEach} over a grid of more rows than a page reads the first page and stops at the iteration limit,
	 * before any iteration.
	 */
	@Test
	void aForEachOverMoreRowsThanAPageStopsAtItsLimit() {
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		fixture.setName("Many rows");
		for (int i = 0; i <= AgentToolNames.MAX_ROWS_LIMIT; i++) {
			AgentGridFixtureRow row = AgentGridFixtureRow.newInstance();
			row.setName("Row " + i);
			fixture.addRowsElement(row);
		}
		String fixtureId = AgentFixtures.commit(fixture).getBizId();
		tasks.put("ManyRows", task("ManyRows", "reads", null, """
				<description>Loops over a grid fixture's rows.</description>
				<inputs><input name="fixture" type="text" /></inputs>
				<steps>
					<open document="AgentGridFixture" bizId="{el:fixture}" />
					<forEach binding="rows" var="row"><fail message="no iteration" /></forEach>
				</steps>
				"""));
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = 100;

		Map<String, Object> limited = assertRefused(run("ManyRows", Map.of("fixture", fixtureId)), DefaultTaskRunner.TASK_LIMIT);

		assertAll(() -> assertEquals(TaskCaller.MAX_ITERATIONS, limited.get(AgentToolNames.LIMIT_KEY), limited.toString()),
					() -> assertEquals(Integer.valueOf(100), limited.get(AgentToolNames.VALUE_KEY), limited.toString()));
	}

	/**
	 * {@code find} over a named query with a {@code where} sets the one row it matches.
	 */
	@Test
	void findOverANamedQuery() {
		String name = "Queried " + System.nanoTime();
		String bizId = category(name, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		tasks.put("Queried", task("Queried", "reads", null, """
				<description>Finds a category through the categories query.</description>
				<inputs><input name="name" type="text" /></inputs>
				<outputs><output name="category" type="text" /></outputs>
				<steps>
					<find query="qAgentFixtureCategories" variable="category">
						<where column="name" op="equals" expression="{el:name}" />
					</find>
				</steps>
				"""));

		Map<String, Object> outputs = outputs(done(run("Queried", Map.of(NAME, name))));

		assertEquals(bizId, outputs.get("category"), outputs.toString());
	}

	/**
	 * The values a step or an output cannot take fail the run: a list input given text is refused before any step, and
	 * a default that is not a boolean, a {@code forEach} over text, an {@code open} by a number, a step with no record
	 * open, a set of a binding the document does not have and a {@code call} without its callee's required input are
	 * {@code taskInvalid}, as the validator refuses them;
	 * text a Java task answers as a file output, a file output that is not base64, an {@code open} by nothing and a
	 * failed expression inside a {@code then} answer {@code taskExpression} (the last at the statement inside), while
	 * a Java task's file of base64 is answered by its size; a set of a field the view does not show and an
	 * {@code add} to a binding the view shows no grid of fail {@code taskFailed}.
	 */
	@Test
	@SuppressWarnings("java:S5961") // each value a step cannot take, checked
	void theValuesAStepCannotTakeFailTheRun() {
		tasks.put("Listing", task("Listing", "reads", null, """
				<description>Takes a list.</description>
				<inputs><input name="rows" document="AgentGridFixture" attribute="rows"><input name="name" attribute="name" /></input></inputs>
				<steps><new document="AgentFixture" /></steps>
				"""));
		tasks.put("BadDefault", task("BadDefault", "reads", null, """
				<description>Has a default that is not a boolean.</description>
				<inputs><input name="flag" type="bool" default="yes" /></inputs>
				<steps><new document="AgentFixture" /></steps>
				"""));
		tasks.put("Filing", javaTask("Filing", FilingTask.class.getName(), """
				<inputs><input name="kind" type="text" /></inputs>
				<outputs><output name="f" type="content" /></outputs>
				"""));
		tasks.put("Looped", task("Looped", "reads", null, """
				<description>Loops over its text.</description>
				<inputs><input name="text" type="text" /></inputs>
				<steps><new document="AgentFixture" /><forEach input="text" var="item"><cancel /></forEach></steps>
				"""));
		tasks.put("OpenedByNumber", task("OpenedByNumber", "reads", null, """
				<description>Opens a claim by a number.</description>
				<inputs><input name="number" type="longInteger" /></inputs>
				<steps><open document="AgentFixture" bizId="{el:number}" /></steps>
				"""));
		tasks.put("OpenedByNothing", task("OpenedByNothing", "reads", null, """
				<description>Opens a claim by nothing.</description>
				<inputs><input name="claim" type="text" required="false" /></inputs>
				<steps><open document="AgentFixture" bizId="{el:claim}" /></steps>
				"""));
		tasks.put("Nested", task("Nested", "reads", null, """
				<description>Fails inside a then.</description>
				<inputs><input name="flag" type="bool" /></inputs>
				<steps>
					<new document="AgentFixture" />
					<if condition="{el:flag}"><then><set binding="reference" expression="{el:bean.internalCode}" /></then></if>
				</steps>
				"""));
		tasks.put("Unopened", task("Unopened", "reads", null, """
				<description>Sets with nothing open.</description>
				<steps><set binding="reference" expression="x" /></steps>
				"""));
		tasks.put("Unbound", task("Unbound", "reads", null, """
				<description>Sets what the claim does not have.</description>
				<steps><new document="AgentFixture" /><set binding="noSuchBinding" expression="x" /></steps>
				"""));
		tasks.put("Hidden", task("Hidden", "reads", null, """
				<description>Sets what the claim's view hides while Show Notes is off.</description>
				<steps><new document="AgentFixture" /><set binding="notes" expression="x" /></steps>
				"""));
		tasks.put("Ungridded", task("Ungridded", "creates", null, """
				<description>Adds to what the kitchen sink shows no grid of.</description>
				<steps><new document="KitchenSink" /><add binding="dataRepeater" variable="row" /></steps>
				"""));
		tasks.put("Callee", task("Callee", "reads", null, """
				<description>Needs its claim.</description>
				<inputs><input name="claim" type="text" required="true" /></inputs>
				<steps><open document="AgentFixture" bizId="{el:claim}" /><cancel /></steps>
				"""));
		tasks.put("CallsWithout", task("CallsWithout", "reads", null, """
				<description>Calls without the callee's input.</description>
				<steps><call task="Callee" /></steps>
				"""));
		AgentAnswer listing = run("Listing", Map.of("rows", "text"));
		Map<String, Object> badDefault = assertRefused(run("BadDefault", Map.of()), DefaultTaskRunner.TASK_INVALID);
		AgentAnswer filed = run("Filing", Map.of("kind", "text"));
		AgentAnswer refiled = run("Filing", Map.of("kind", "bad"));
		Map<String, Object> good = outputs(done(run("Filing", Map.of("kind", "good"))));
		Map<String, Object> looped = assertRefused(run("Looped", Map.of("text", "text")), DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> openedByNumber = assertRefused(run("OpenedByNumber", Map.of("number", Long.valueOf(1))), DefaultTaskRunner.TASK_INVALID);
		AgentAnswer openedByNothing = run("OpenedByNothing", Map.of());
		Map<String, Object> nested = assertRefused(run("Nested", Map.of("flag", Boolean.TRUE)), TASK_EXPRESSION);
		Map<String, Object> unopened = assertRefused(run("Unopened", Map.of()), DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> unbound = assertRefused(run("Unbound", Map.of()), DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> hidden = assertRefused(run("Hidden", Map.of()), TASK_FAILED);
		Map<String, Object> ungridded = assertRefused(run("Ungridded", Map.of()), TASK_FAILED);
		Map<String, Object> callsWithout = assertRefused(run("CallsWithout", Map.of()), DefaultTaskRunner.TASK_INVALID);

		String filedMessage = filed.message();
		String openedByNothingMessage = openedByNothing.message();
		String refiledMessage = refiled.message();
		assertAll(() -> assertRefused(listing, AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals("inputs[0]@default", problem(badDefault).get(AgentToolNames.PATH_KEY), badDefault.toString()),
					() -> assertRefused(filed, TASK_EXPRESSION),
					() -> assertTrue(Objects.requireNonNull(filedMessage).contains("cannot be given as a file"), filedMessage),
					() -> assertTrue(Objects.requireNonNull(refiledMessage).contains("not base64"), refiledMessage),
					() -> assertRefused(refiled, TASK_EXPRESSION),
					() -> assertEquals(Map.of("fileName", "good.txt", "contentType", "text/plain", "size", Long.valueOf(2)), good.get("f"), "the size, not the bytes"),
					() -> assertTrue(codes(looped).contains("forEach"), looped.toString()),
					() -> assertEquals(List.of("type"), codes(openedByNumber), openedByNumber.toString()),
					() -> assertRefused(openedByNothing, TASK_EXPRESSION),
					() -> assertTrue(Objects.requireNonNull(openedByNothingMessage).contains("is null"), openedByNothingMessage),
					() -> assertEquals("steps[1].then[0]", nested.get(STEP), "the statement inside, not the if"),
					() -> assertEquals(List.of("noRecord"), codes(unopened), unopened.toString()),
					() -> assertEquals(List.of("binding"), codes(unbound), unbound.toString()),
					() -> assertEquals("steps[1]", hidden.get(STEP), hidden.toString()),
					() -> assertEquals("invisible", map(hidden, CAUSE).get(CODE), hidden.toString()),
					() -> assertEquals("add", ungridded.get(DefaultTaskRunner.STATEMENT_KEY), ungridded.toString()),
					() -> assertEquals(List.of("call"), codes(callsWithout), callsWithout.toString()));
	}

	/**
	 * A Java task that throws fails the run with {@code exception} and the exception's class; one whose constructor
	 * throws, so that its class cannot be made, fails it saying so; one that reaches a limit answers {@code taskLimit}; and one reads the user it runs as.
	 */
	@Test
	void javaTasksFailReachALimitAndReadTheirUser() {
		tasks.put("Throwing", javaTask("Throwing", ThrowingTask.class.getName(), ""));
		tasks.put("Missing", javaTask("Missing", FailingConstructorTask.class.getName(), ""));
		tasks.put("Looping", javaTask("Looping", LoopingTask.class.getName(), ""));
		tasks.put("Whoami", javaTask("Whoami", WhoamiTask.class.getName(), "<outputs><output name=\"who\" type=\"text\" /></outputs>"));

		Map<String, Object> throwing = map(assertRefused(run("Throwing", Map.of()), TASK_FAILED), CAUSE);
		Map<String, Object> missing = map(assertRefused(run("Missing", Map.of()), TASK_FAILED), CAUSE);
		UtilImpl.AGENT_TASK_MAX_STEPS = 1;
		Map<String, Object> looping = assertRefused(run("Looping", Map.of()), DefaultTaskRunner.TASK_LIMIT);
		UtilImpl.AGENT_TASK_MAX_STEPS = originalMaxSteps;
		Map<String, Object> whoami = outputs(done(run("Whoami", Map.of())));

		assertAll(() -> assertEquals(DefaultTaskRunner.EXCEPTION_CODE, throwing.get(CODE), throwing.toString()),
					() -> assertTrue(((String) throwing.get(AgentToolNames.MESSAGE_KEY)).contains(IllegalStateException.class.getName()), throwing.toString()),
					() -> assertEquals(DefaultTaskRunner.EXCEPTION_CODE, missing.get(CODE), missing.toString()),
					() -> assertTrue(((String) missing.get(AgentToolNames.MESSAGE_KEY)).contains("cannot be made"), missing.toString()),
					() -> assertEquals(TaskCaller.MAX_STEPS, looping.get(AgentToolNames.LIMIT_KEY), looping.toString()),
					() -> assertEquals(client.principal().user().getName(), whoami.get("who")));
	}

	/**
	 * An engine call that throws fails the run at its step with {@code exception}; a cancel that is refused or throws
	 * as the run ends leaves the run's answer as it was.
	 */
	@Test
	void anEngineCallThatThrowsOrACancelThatFailsEndsTheRun() {
		tasks.put("Thrown", task("Thrown", "reads", null, """
				<description>Sets a reference.</description>
				<steps><new document="AgentFixture" /><set binding="reference" expression="x" /></steps>
				"""));
		tasks.put("Failing", task("Failing", "reads", null, """
				<description>Fails with a claim open.</description>
				<steps><new document="AgentFixture" /><fail message="Failed" /></steps>
				"""));
		List<String> cancels = new ArrayList<>();
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		boolean[] throwOnCancel = {false};
		doAnswer(invocation -> {
			String tool = invocation.getArgument(1);
			if (AgentToolNames.SET.equals(tool)) {
				throw new IllegalStateException("The engine broke");
			}
			if (AgentToolNames.CANCEL.equals(tool)) {
				return cancelThenFail(invocation, cancels, throwOnCancel[0]);
			}
			return invocation.callRealMethod();
		}).when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		Map<String, Object> thrown;
		Map<String, Object> refused;
		Map<String, Object> threw;
		try {
			thrown = map(assertRefused(run("Thrown", Map.of()), TASK_FAILED), CAUSE);
			refused = map(assertRefused(run("Failing", Map.of()), TASK_FAILED), CAUSE);
			throwOnCancel[0] = true;
			threw = map(assertRefused(run("Failing", Map.of()), TASK_FAILED), CAUSE);
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}

		assertAll(() -> assertEquals(DefaultTaskRunner.EXCEPTION_CODE, thrown.get(CODE), thrown.toString()),
					() -> assertTrue(((String) thrown.get(AgentToolNames.MESSAGE_KEY)).contains(IllegalStateException.class.getName()), thrown.toString()),
					() -> assertEquals(DefaultTaskRunner.FAIL_CODE, refused.get(CODE), refused.toString()),
					() -> assertEquals(DefaultTaskRunner.FAIL_CODE, threw.get(CODE), threw.toString()),
					() -> assertEquals(List.of("refused", "refused", "threw"), cancels, "each run's open claim cancelled once"));
	}

	/**
	 * A {@code where} whose expression is a list literal ({@code in}) is refused when the task is validated, as the EL
	 * gate refuses a list literal in every mode, so the task does not run.
	 */
	@Test
	void findWithAListLiteralIsInvalid() {
		tasks.put("InList", task("InList", "reads", null, """
				<description>Finds a category by one of two names.</description>
				<inputs><input name="name" type="text" /></inputs>
				<outputs><output name="category" type="text" /></outputs>
				<steps>
					<find query="qAgentFixtureCategories" variable="category">
						<where column="name" op="in" expression="{el:[name, 'No such category']}" />
					</find>
				</steps>
				"""));

		Map<String, Object> problem = problem(assertRefused(run("InList", Map.of(NAME, "Listed")), DefaultTaskRunner.TASK_INVALID));

		assertAll(() -> assertEquals("steps[0].find.where[0]@expression", problem.get(AgentToolNames.PATH_KEY), problem.toString()),
					() -> assertEquals("expressionRefused", problem.get(CODE), problem.toString()),
					() -> assertTrue(String.valueOf(problem.get(AgentToolNames.MESSAGE_KEY)).contains("starts a list literal"), problem.toString()));
	}

	/**
	 * A {@code where} with several values ({@code in}) finds the row any of them matches: a plain value that matches
	 * nothing, then an expression evaluated in the task mode; the values go to the query as a list. A value the
	 * column cannot take is refused at its position when the task is validated, so the task does not run.
	 */
	@Test
	void findWithSeveralValues() {
		String name = "Several " + System.nanoTime();
		String bizId = category(name, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		tasks.put("InValues", task("InValues", "reads", null, """
				<description>Finds a category by one of two names.</description>
				<inputs><input name="name" type="text" /></inputs>
				<outputs><output name="category" type="text" /></outputs>
				<steps>
					<find query="qAgentFixtureCategories" variable="category">
						<where column="name" op="in">
							<value>No such category</value>
							<value expression="{el:name}" />
						</where>
					</find>
				</steps>
				"""));
		tasks.put("InMistyped", task("InMistyped", "reads", null, """
				<description>Finds a category by a name or a number.</description>
				<inputs><input name="name" type="text" /></inputs>
				<outputs><output name="category" type="text" /></outputs>
				<steps>
					<find query="qAgentFixtureCategories" variable="category">
						<where column="name" op="in">
							<value expression="{el:name}" />
							<value expression="{el:42}" />
						</where>
					</find>
				</steps>
				"""));

		Map<String, Object> outputs = outputs(done(run("InValues", Map.of(NAME, name))));
		Map<String, Object> problem = problem(assertRefused(run("InMistyped", Map.of(NAME, name)), DefaultTaskRunner.TASK_INVALID));

		assertAll(() -> assertEquals(bizId, outputs.get("category"), outputs.toString()),
					() -> assertEquals("steps[0].find.where[0].value[1]@expression", problem.get(AgentToolNames.PATH_KEY), problem.toString()),
					() -> assertEquals("type", problem.get(CODE), problem.toString()));
	}

	/**
	 * An {@code add} with a variable on a lookup, whose view shows no grid, opens a new record of the lookup's document
	 * in a conversation of its own and keeps its bizId.
	 */
	@Test
	void anAddOnALookupKeepsTheNewRecordsBizId() {
		tasks.put("NewCategory", task("NewCategory", "creates", null, """
				<description>Adds a category from a claim's lookup.</description>
				<steps>
					<new document="AgentFixture" />
					<add binding="category" variable="made" />
				</steps>
				"""));

		done(run("NewCategory", Map.of()));
	}

	/**
	 * A run that would make the agent's token keep more conversations than it keeps open (so forget its oldest) is
	 * {@code taskLimit} at the {@code new} that would, and every conversation the agent had open stays open. The agent
	 * holds 14, one under the run store's cap at a run's start (15), so the run starts and meets the limit inside.
	 */
	@Test
	void aRunNeverMakesTheAgentForgetAConversation() {
		StringBuilder news = new StringBuilder();
		for (int i = 0; i < 10; i++) {
			news.append("<new document=\"AgentFixture\" />");
		}
		tasks.put("Many", task("Many", "creates", null, "<description>Opens ten claims.</description><steps>" + news + "</steps>"));
		List<String> mine = new ArrayList<>();
		for (int i = 0; i < TaskRuns.MAX_CONVERSATIONS_AT_START - 1; i++) {
			mine.add((String) Objects.requireNonNull(client.call(AgentToolNames.OPEN, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME)).result())
										.get(AgentToolNames.CONVERSATION_KEY));
		}
		Map<String, Object> limited;
		List<String> ended = new ArrayList<>();
		try {
			limited = assertRefused(run("Many", Map.of()), DefaultTaskRunner.TASK_LIMIT);
			for (String webId : mine) {
				if (client.call(AgentToolNames.OBSERVE, Map.of(AgentToolNames.CONVERSATION_KEY, webId)).code() != null) {
					ended.add(webId);
				}
			}
		}
		finally {
			for (String webId : mine) {
				client.call(AgentToolNames.CANCEL, Map.of(AgentToolNames.CONVERSATION_KEY, webId));
			}
		}

		assertAll(() -> assertEquals(TaskCaller.MAX_OPEN_CONVERSATIONS, limited.get(AgentToolNames.LIMIT_KEY), limited.toString()),
					() -> assertEquals(String.valueOf(AgentConversations.MAX_PER_PRINCIPAL), String.valueOf(limited.get("value")), limited.toString()),
					() -> assertEquals(List.of(), ended, "the agent's own conversations"));
	}

	/**
	 * Every failure after a save names the records saved, which stay saved, and the run's id.
	 */
	@Test
	void aFailedRunSaysWhatItSaved() {
		tasks.put("SavesThenFails", task("SavesThenFails", "creates", null, """
				<description>Saves a claim, then fails.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="kept" />
					<save />
					<set binding="notes" expression="x" />
				</steps>
				"""));

		Map<String, Object> failed = assertRefused(run("SavesThenFails", Map.of()), TASK_FAILED);
		@SuppressWarnings("unchecked")
		List<Map<String, Object>> saved = (List<Map<String, Object>>) Objects.requireNonNull(failed.get(AgentToolNames.SAVED_KEY), failed::toString);

		assertAll(() -> assertEquals(1, saved.size(), saved.toString()),
					() -> assertEquals(AgentFixture.DOCUMENT_NAME, saved.get(0).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals("kept", Objects.requireNonNull(AbstractPersistence.get().<AgentFixture> retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, (String) saved.get(0).get(Bean.DOCUMENT_ID))).getReference(), "it stays saved"),
					() -> assertTrue(failed.containsKey(AgentToolNames.RUN_KEY), failed.toString()));
	}

	/**
	 * A limit a Java task's call reaches ends the run {@code taskLimit} even when the task catches it, as every later
	 * call is refused with it too.
	 */
	@Test
	void aJavaTaskCannotSwallowALimit() {
		tasks.put("Swallows", javaTask("Swallows", SwallowingTask.class.getName(), "<outputs><output name=\"refused\" type=\"integer\" /></outputs>"));
		UtilImpl.AGENT_TASK_MAX_STEPS = 2;

		Map<String, Object> limited = assertRefused(run("Swallows", Map.of()), DefaultTaskRunner.TASK_LIMIT);

		assertEquals(TaskCaller.MAX_STEPS, limited.get(AgentToolNames.LIMIT_KEY), limited.toString());
	}

	/**
	 * An {@code add} with a variable to an inline grid that already shows a page of rows finds the new row beyond it.
	 */
	@Test
	void anInlineAddBeyondTheShownRowsFindsItsRow() {
		List<Map<String, Object>> fifty = new ArrayList<>();
		for (int i = 0; i < 50; i++) {
			fifty.add(Map.of(NAME, "n" + i));
		}
		tasks.put("Lines", task("Lines", "creates", null, """
				<description>Adds a line after fifty.</description>
				<inputs><input name="extra" document="AgentGridFixture" attribute="lines" max="60"><input name="name" attribute="name" /></input></inputs>
				<outputs><output name="last" type="text" /></outputs>
				<steps>
					<new document="AgentGridFixture" />
					<forEach input="extra" var="x"><add binding="lines" /></forEach>
					<add binding="lines" variable="added" />
					<set binding="name" expression="{el:added}" />
					<get binding="name" variable="last" />
					<cancel />
				</steps>
				"""));

		Map<String, Object> outputs = outputs(done(run("Lines", Map.of("extra", fifty))));

		assertTrue(String.valueOf(outputs.get("last")).length() > 10, "the 51st line's bizId: " + outputs);
	}

	/**
	 * A run that executes more statements than its budget, with no engine call among them, is {@code taskLimit}.
	 */
	@Test
	void loopsWithoutEngineCallsStopAtMaxStatements() {
		List<Map<String, Object>> fifty = new ArrayList<>();
		for (int i = 0; i < 50; i++) {
			fifty.add(Map.of(NAME, "n" + i));
		}
		tasks.put("Burn", task("Burn", "reads", null, """
				<description>Loops without calling the engine.</description>
				<inputs><input name="extra" document="AgentGridFixture" attribute="rows" max="50"><input name="name" attribute="name" /></input></inputs>
				<steps>
					<forEach input="extra" var="a"><forEach input="extra" var="b">
						<if condition="{el:false}"><then><fail message="never" /></then></if>
					</forEach></forEach>
				</steps>
				"""));
		UtilImpl.AGENT_TASK_MAX_STATEMENTS = 100;

		Map<String, Object> limited = assertRefused(run("Burn", Map.of("extra", fifty)), DefaultTaskRunner.TASK_LIMIT);

		assertAll(() -> assertEquals(TaskCaller.MAX_STATEMENTS, limited.get(AgentToolNames.LIMIT_KEY), limited.toString()),
					() -> assertEquals("100", String.valueOf(limited.get("value")), limited.toString()));
	}

	/**
	 * An exception the runner does not expect (here a conversation id the engine answers that names no conversation)
	 * answers {@code taskFailed} with the cause {@code exception}, the run's id and what it saved, and not the
	 * exception's message.
	 */
	@Test
	void anUnexpectedExceptionAnswersTaskFailed() {
		tasks.put("Odd", task("Odd", "creates", null, "<description>Opens a claim.</description><steps><new document=\"AgentFixture\" /></steps>"));
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		doAnswer(invocation -> AgentToolNames.OPEN.equals(invocation.getArgument(1)) ?
									new AgentAnswer(new LinkedHashMap<>(Map.of(AgentToolNames.CONVERSATION_KEY, "short")), null, null) :
									invocation.callRealMethod())
			.when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		AgentAnswer answer;
		try {
			answer = run("Odd", Map.of());
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}
		Map<String, Object> failed = assertRefused(answer, TASK_FAILED);

		assertAll(() -> assertEquals(DefaultTaskRunner.EXCEPTION_CODE, map(failed, CAUSE).get(CODE), failed.toString()),
					() -> assertEquals(List.of(), failed.get(AgentToolNames.SAVED_KEY), failed.toString()),
					() -> assertTrue(failed.containsKey(AgentToolNames.RUN_KEY), failed.toString()),
					() -> assertEquals("The task failed unexpectedly", answer.message()));
	}

	/**
	 * Cancels for real, so that nothing is left open, then answers a refusal or throws, as a cancel that failed would.
	 */
	private static AgentAnswer cancelThenFail(InvocationOnMock invocation, List<String> cancels, boolean throwIt) throws Throwable {
		invocation.callRealMethod();
		if (throwIt) {
			cancels.add("threw");
			throw new IllegalStateException("The cancel broke");
		}
		cancels.add("refused");
		return new AgentAnswer(null, AgentRefusal.CONVERSATION_ENDED, "The conversation has ended");
	}

	/**
	 * Builds a Java task of a class, with the XML of its contract.
	 */
	private static TaskMetaData javaTask(String name, String className, String contract) {
		return task(name, "reads", null, "<description>A Java task.</description>" + contract + "<java className=\"" + className + "\" />");
	}

	/**
	 * Runs a task of the kitchen sink through {@code runTask} as the client's agent.
	 */
	private AgentAnswer run(String name, Map<String, Object> inputs) {
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.TASK_KEY, KITCHEN_SINK + '.' + name);
		arguments.put(AgentToolNames.INPUTS_KEY, inputs);
		return client.call(AgentToolNames.RUN_TASK, arguments);
	}

	/**
	 * Asserts a run is done, checks its result against {@code runTask}'s output schema, and returns it.
	 */
	private static Map<String, Object> done(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(AgentToolNames.RUN_TASK)).outputSchema(), AgentToolNames.RUN_TASK);
		return result;
	}

	/**
	 * Returns a run's outputs.
	 */
	private static Map<String, Object> outputs(Map<String, Object> done) {
		return map(done, AgentToolNames.OUTPUTS_KEY);
	}

	/**
	 * Returns the one problem of a {@code taskInvalid} refusal's detail.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> problem(Map<String, Object> detail) {
		List<Map<String, Object>> problems = (List<Map<String, Object>>) Objects.requireNonNull(detail.get(DefaultTaskRunner.PROBLEMS_KEY), detail::toString);
		assertEquals(1, problems.size(), problems.toString());
		return problems.get(0);
	}

	/**
	 * Returns the codes of a {@code taskInvalid} refusal's problems, in order.
	 */
	@SuppressWarnings("unchecked")
	private static List<Object> codes(Map<String, Object> detail) {
		List<Map<String, Object>> problems = (List<Map<String, Object>>) Objects.requireNonNull(detail.get(DefaultTaskRunner.PROBLEMS_KEY), detail::toString);
		return problems.stream().map(problem -> problem.get(CODE)).toList();
	}

	/**
	 * Returns a map in a map.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * A Java task that throws.
	 */
	public static final class ThrowingTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			throw new IllegalStateException("Broken");
		}
	}

	/**
	 * A Java task that opens two claims, so that a budget of one step stops it.
	 */
	public static final class LoopingTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			Map<String, Object> open = new LinkedHashMap<>();
			open.put(AgentToolNames.MODULE_KEY, KITCHEN_SINK);
			open.put(AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME);
			context.call(AgentToolNames.OPEN, open);
			context.call(AgentToolNames.OPEN, open);
			return Map.of();
		}
	}

	/**
	 * A Java task whose constructor throws, so that its class cannot be made.
	 */
	public static final class FailingConstructorTask implements TaskImplementation {
		/**
		 * Throws.
		 */
		public FailingConstructorTask() {
			throw new IllegalStateException("Not made");
		}

		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			return Map.of();
		}
	}

	/**
	 * A Java task that answers its file output as its kind says: text, a file whose bytes are not base64, or a file
	 * of two bytes.
	 */
	public static final class FilingTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			String kind = (String) inputs.get("kind");
			if ("text".equals(kind)) {
				return Map.of("f", "text");
			}
			String base64 = "bad".equals(kind) ? "*** not base64 ***" : "aGk=";
			return Map.of("f", Map.of("fileName", kind + ".txt", "contentType", "text/plain", "base64", base64));
		}
	}

	/**
	 * A Java task that catches every refusal of its six calls, as a careless task might, and answers how many.
	 */
	public static final class SwallowingTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			long refused = 0;
			for (int i = 0; i < 6; i++) {
				try {
					context.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of());
				}
				catch (@SuppressWarnings("unused") RuntimeException e) {
					refused++;
				}
			}
			return Map.of("refused", Long.valueOf(refused));
		}
	}

	/**
	 * A Java task that answers the name of the user it runs as.
	 */
	public static final class WhoamiTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			return Map.of("who", context.getUser().getName());
		}
	}
}
