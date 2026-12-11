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
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.agent.TaskRunnerStaticSingleton;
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

	/**
	 * Lets the customer's users use agents, switches access control off (no menu item of the agent's user reaches
	 * every fixture), installs the task runner and a repository that answers the test's tasks, and makes a client for
	 * an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		originalMaxSteps = UtilImpl.AGENT_TASK_MAX_STEPS;
		originalMaxOpenConversations = UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS;
		originalMaxIterations = UtilImpl.AGENT_TASK_MAX_ITERATIONS;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		TaskRunnerStaticSingleton.set(new DefaultTaskRunner());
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
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Inputs left out take their defaults (an integer, a decimal and a boolean) and the outputs answer them by type,
	 * with a content input left out answered as null; a {@code forEach} over a collection input left out runs nothing;
	 * a condition that is false runs the {@code else}, and a run given the other value runs the {@code then}.
	 */
	@Test
	void defaultsElseAndAnEmptyForEach() {
		tasks.put("Defaults", task("Defaults", "reads", null, """
				<description>Runs on its defaults.</description>
				<inputs>
					<input name="count" type="integer" default="7" />
					<input name="price" type="decimal2" default="1.50" />
					<input name="flag" type="bool" default="false" />
					<input name="file" type="content" required="false" />
					<input name="rows" document="AgentGridFixture" attribute="rows" required="false"><input name="name" attribute="name" /></input>
				</inputs>
				<outputs>
					<output name="count" type="integer" />
					<output name="price" type="decimal2" />
					<output name="flag" type="bool" />
					<output name="file" type="content" />
					<output name="branch" type="text" />
				</outputs>
				<steps>
					<new document="AgentFixture" />
					<forEach input="rows" var="row"><fail message="no rows were given" /></forEach>
					<if condition="{el:flag}">
						<then><get binding="reference" variable="branch" /></then>
						<else>
							<set binding="reference" expression="else" />
							<get binding="reference" variable="branch" />
						</else>
					</if>
					<cancel />
				</steps>
				"""));

		Map<String, Object> defaults = outputs(done(run("Defaults", Map.of())));
		Map<String, Object> flagged = outputs(done(run("Defaults", Map.of("flag", Boolean.TRUE))));

		assertAll(() -> assertEquals(Long.valueOf(7), defaults.get("count"), defaults.toString()),
					() -> assertEquals(0, new BigDecimal("1.50").compareTo(new BigDecimal(String.valueOf(defaults.get("price")))), defaults.toString()),
					() -> assertEquals(Boolean.FALSE, defaults.get("flag")),
					() -> assertNull(defaults.get("file"), "a content input left out"),
					() -> assertEquals("else", defaults.get("branch"), "the else ran"),
					() -> assertNull(flagged.get("branch"), "the then ran, reading the new claim's empty reference"),
					() -> assertEquals(Boolean.TRUE, flagged.get("flag")));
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
	 * The values a step or an output cannot take fail the run: a list input given text and a default that is not a
	 * boolean are refused before any step; text given as a file output, a file output that is not base64, a
	 * {@code forEach} over text, an {@code open} by a number or by nothing, and a failed expression inside a
	 * {@code then} answer {@code taskExpression} (the last at the statement inside); a step with no record open, a set
	 * of a binding the document does not have, an {@code add} to a binding the view shows no grid of, and a
	 * {@code call} without its callee's required input fail {@code taskFailed}.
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
		tasks.put("Filed", task("Filed", "reads", null, """
				<description>Answers its text as a file.</description>
				<inputs><input name="f" type="text" /></inputs>
				<outputs><output name="f" type="content" /></outputs>
				<steps><new document="AgentFixture" /><cancel /></steps>
				"""));
		tasks.put("Refiled", task("Refiled", "reads", null, """
				<description>Answers its file.</description>
				<inputs><input name="f" type="content" /></inputs>
				<outputs><output name="f" type="content" /></outputs>
				<steps><new document="AgentFixture" /><cancel /></steps>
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
					<if condition="{el:flag}"><then><set binding="reference" expression="{el:nothing}" /></then></if>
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
		tasks.put("Ungridded", task("Ungridded", "reads", null, """
				<description>Adds to what the claim shows no grid of.</description>
				<steps><new document="AgentFixture" /><add binding="noSuchGrid" variable="row" /></steps>
				"""));
		tasks.put("Callee", task("Callee", "reads", null, """
				<description>Needs its claim.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<steps><open document="AgentFixture" bizId="{el:claim}" /><cancel /></steps>
				"""));
		tasks.put("CallsWithout", task("CallsWithout", "reads", null, """
				<description>Calls without the callee's input.</description>
				<steps><call task="Callee" /></steps>
				"""));
		Map<String, Object> notBase64 = Map.of("fileName", "bad.txt", "contentType", "text/plain", "base64", "*** not base64 ***");

		AgentAnswer listing = run("Listing", Map.of("rows", "text"));
		Map<String, Object> badDefault = assertRefused(run("BadDefault", Map.of()), DefaultTaskRunner.TASK_INVALID);
		AgentAnswer filed = run("Filed", Map.of("f", "text"));
		AgentAnswer refiled = run("Refiled", Map.of("f", notBase64));
		AgentAnswer looped = run("Looped", Map.of("text", "text"));
		AgentAnswer openedByNumber = run("OpenedByNumber", Map.of("number", Long.valueOf(1)));
		AgentAnswer openedByNothing = run("OpenedByNothing", Map.of());
		Map<String, Object> nested = assertRefused(run("Nested", Map.of("flag", Boolean.TRUE)), TASK_EXPRESSION);
		Map<String, Object> unopened = assertRefused(run("Unopened", Map.of()), TASK_FAILED);
		Map<String, Object> unbound = assertRefused(run("Unbound", Map.of()), TASK_FAILED);
		Map<String, Object> ungridded = assertRefused(run("Ungridded", Map.of()), TASK_FAILED);
		Map<String, Object> callsWithout = assertRefused(run("CallsWithout", Map.of()), TASK_FAILED);

		assertAll(() -> assertRefused(listing, AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals("inputs.flag", problem(badDefault).get(AgentToolNames.PATH_KEY), badDefault.toString()),
					() -> assertRefused(filed, TASK_EXPRESSION),
					() -> assertTrue(Objects.requireNonNull(refiled.message()).contains("not base64"), refiled.message()),
					() -> assertRefused(refiled, TASK_EXPRESSION),
					() -> assertRefused(looped, TASK_EXPRESSION),
					() -> assertTrue(Objects.requireNonNull(looped.message()).contains("not a list"), looped.message()),
					() -> assertRefused(openedByNumber, TASK_EXPRESSION),
					() -> assertTrue(Objects.requireNonNull(openedByNumber.message()).contains("not text"), openedByNumber.message()),
					() -> assertRefused(openedByNothing, TASK_EXPRESSION),
					() -> assertTrue(Objects.requireNonNull(openedByNothing.message()).contains("is null"), openedByNothing.message()),
					() -> assertEquals("steps[1].then[0]", nested.get(STEP), "the statement inside, not the if"),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, map(unopened, CAUSE).get(CODE), unopened.toString()),
					() -> assertEquals("steps[1]", unbound.get(STEP), unbound.toString()),
					() -> assertEquals("add", ungridded.get(DefaultTaskRunner.STATEMENT_KEY), ungridded.toString()),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, map(callsWithout, CAUSE).get(CODE), callsWithout.toString()),
					() -> assertEquals("call", callsWithout.get(DefaultTaskRunner.STATEMENT_KEY)));
	}

	/**
	 * A Java task that throws fails the run with {@code exception} and the exception's class; one whose class cannot be
	 * made fails it saying so; one that reaches a limit answers {@code taskLimit}; and one reads the user it runs as.
	 */
	@Test
	void javaTasksFailReachALimitAndReadTheirUser() {
		tasks.put("Throwing", javaTask("Throwing", ThrowingTask.class.getName(), ""));
		tasks.put("Missing", javaTask("Missing", "modules.kitchensink.NoSuchTask", ""));
		tasks.put("Looping", javaTask("Looping", LoopingTask.class.getName(), ""));
		tasks.put("Whoami", javaTask("Whoami", WhoamiTask.class.getName(), "<outputs><output name=\"user\" type=\"text\" /></outputs>"));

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
					() -> assertEquals(client.principal().user().getName(), whoami.get("user")));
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
	 * A Java task that answers the name of the user it runs as.
	 */
	public static final class WhoamiTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			return Map.of("user", context.getUser().getName());
		}
	}
}
