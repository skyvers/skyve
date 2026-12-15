package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.TaskFixtures.file;
import static org.skyve.impl.web.service.agent.TaskFixtures.task;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentService;
import org.skyve.agent.UnreadableTask;
import org.skyve.domain.Bean;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.task.TaskContext;
import org.skyve.metadata.task.TaskImplementation;
import org.skyve.metadata.task.TaskStepException;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * The rules a run keeps across its calls and checks: a called task leaves its caller's record current; a called task's
 * decimal inputs arrive at their declared types and scales, and one given more places is refused; the records a
 * Java task saves are listed; a limit a Java task swallowed is the answer whatever it threw after; the policies of
 * Java actions are read before a run, a call and in {@code describeTask}; a task file that cannot be read breaks
 * nothing else; a cancel in {@code onFailure} with nothing open does nothing; a typed input that says nothing is not
 * required; a variable a scope defines is assigned in that scope; a callee is checked once a run; a grid is paged to its
 * end; {@code describeTask} hides secret attributes and documents the caller cannot open; and the agent log names a
 * run's calls.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentTaskRunRulesH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String TASK_FAILED = DefaultTaskRunner.TASK_FAILED;
	private static final String CAUSE = DefaultTaskRunner.CAUSE_KEY;
	private static final String CODE = AgentToolNames.CODE_KEY;
	private static final String SAVED = AgentToolNames.SAVED_KEY;
	private static final String PROPERTIES = "properties";
	private static final String NEW_AGENT_FIXTURE = "NewAgentFixture";
	/** The tasks of the running test, which {@link FlipTask} changes. */
	private static Map<String, TaskMetaData> current;

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private int originalMaxSteps;
	private int originalMaxIterations;
	private int originalMaxSeconds;

	/**
	 * Lets the customer's users use agents, switches access control off, installs a repository that answers the test's
	 * tasks, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		originalMaxSteps = UtilImpl.AGENT_TASK_MAX_STEPS;
		originalMaxIterations = UtilImpl.AGENT_TASK_MAX_ITERATIONS;
		originalMaxSeconds = UtilImpl.AGENT_TASK_MAX_SECONDS;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		repository = TaskFixtures.stubTasks(tasks);
		current = tasks;
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores the repository, the budget, access control, the customer's agent roles and the test user.
	 */
	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		current = null;
		UtilImpl.AGENT_TASK_MAX_STEPS = originalMaxSteps;
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = originalMaxIterations;
		UtilImpl.AGENT_TASK_MAX_SECONDS = originalMaxSeconds;
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * After a call of {@code NewAgentFixture}, which saves its claim and leaves it open, the caller's {@code set} and
	 * {@code ok} act on the caller's own claim: each task's claim is saved with its own reference, and nothing is left
	 * open.
	 */
	@Test
	void aCalleeLeavesItsCallersRecordCurrent() throws Exception {
		tasks.put(NEW_AGENT_FIXTURE, file(NEW_AGENT_FIXTURE));
		tasks.put("CallerOfNew", task("CallerOfNew", "creates", null, """
				<description>Makes a claim, calls NewAgentFixture, then names and saves its own claim.</description>
				<steps>
					<new document="AgentFixture" />
					<call task="NewAgentFixture">
						<with input="kind" expression="Travel" />
						<with input="amount" expression="{el:Decimal2('10.00')}" />
						<with input="reference" expression="ruleCallee" />
					</call>
					<set binding="reference" expression="ruleCaller" />
					<ok />
				</steps>
				"""));

		Map<String, Object> done = done(run("CallerOfNew", Map.of()));
		List<AgentFixture> callee = claims("ruleCallee");
		List<AgentFixture> caller = claims("ruleCaller");

		assertAll(() -> assertEquals(1, callee.size(), "the callee's claim keeps its reference"),
					() -> assertEquals(1, caller.size(), "the caller's own claim is saved"),
					() -> assertNotEquals(callee.get(0).getBizId(), caller.get(0).getBizId()),
					() -> assertEquals(2, list(done, SAVED).size(), done.toString()),
					() -> assertEquals(0, openConversations(client.principal().key()), "nothing is left open"));
	}

	/**
	 * A called task's decimal inputs set from expressions of another scale arrive at their declared types and scales: a
	 * {@code decimal5} input given a {@code Decimal2} is a {@code Decimal5} at scale 5, so its arithmetic keeps 5 places
	 * (a third of 1.25 is 0.41667, where a {@code Decimal2} would give 0.42); and a {@code decimal10} input given a whole
	 * number is at scale 10. The callee reports what it was given in its failure message, the one text a callee hands
	 * back as it wrote it.
	 */
	@Test
	void aCalledTasksDecimalInputsArriveAtTheirDeclaredTypeAndScale() {
		tasks.put("ScaleProbe", task("ScaleProbe", "creates", null, """
				<description>Reports the scale and arithmetic of its decimal inputs.</description>
				<inputs>
					<input name="five" type="decimal5" required="true" />
					<input name="ten" type="decimal10" required="true" />
				</inputs>
				<steps>
					<fail message="five {el:five} at scale {el:five.scale()}, a third {el:five.divide(newDecimal5(3))}; ten {el:ten} at scale {el:ten.scale()}" />
				</steps>
				"""));
		tasks.put("CallsScaleProbe", task("CallsScaleProbe", "creates", null, """
				<description>Calls ScaleProbe with decimals of other scales.</description>
				<steps>
					<call task="ScaleProbe">
						<with input="five" expression="{el:newDecimal2FromString('1.25')}" />
						<with input="ten" expression="{el:3}" />
					</call>
				</steps>
				"""));

		Map<String, Object> failed = assertRefused(run("CallsScaleProbe", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals("steps[0].call(kitchensink.ScaleProbe).steps[0]", failed.get(DefaultTaskRunner.STEP_KEY), failed.toString()),
					() -> assertEquals("five 1.25000 at scale 5, a third 0.41667; ten 3.0000000000 at scale 10",
										map(failed, CAUSE).get(AgentToolNames.MESSAGE_KEY)));
	}

	/**
	 * A called task's {@code decimal2} input set from an expression of more places is refused at the call as a
	 * {@code typeMismatch}, not rounded: the value goes to the callee as a caller would send it, a {@code Decimal5} with
	 * its 5 places written, and a decimal input takes no more places than its type keeps, even zeros. So a
	 * {@code Decimal5} of 1.23456 is refused, and so is one of 1.2, written 1.20000.
	 */
	@Test
	void aCalledTasksDecimalInputRefusesAValueWithMorePlacesThanItKeeps() {
		tasks.put("TwoPlaces", task("TwoPlaces", "creates", null, """
				<description>Takes a decimal2.</description>
				<inputs><input name="two" type="decimal2" required="true" /></inputs>
				<steps><fail message="two {el:two}" /></steps>
				"""));
		tasks.put("CallsTwoPlaces", task("CallsTwoPlaces", "creates", null, """
				<description>Calls TwoPlaces with five places.</description>
				<steps>
					<call task="TwoPlaces">
						<with input="two" expression="{el:newDecimal5FromString('1.23456')}" />
					</call>
				</steps>
				"""));
		tasks.put("CallsTwoPlacesWithZeros", task("CallsTwoPlacesWithZeros", "creates", null, """
				<description>Calls TwoPlaces with five places, the last ones zeros.</description>
				<steps>
					<call task="TwoPlaces">
						<with input="two" expression="{el:newDecimal5FromString('1.2')}" />
					</call>
				</steps>
				"""));

		Map<String, Object> places = assertRefused(run("CallsTwoPlaces", Map.of()), TASK_FAILED);
		Map<String, Object> zeros = assertRefused(run("CallsTwoPlacesWithZeros", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals("steps[0]", places.get(DefaultTaskRunner.STEP_KEY), places.toString()),
					() -> assertEquals("call", places.get(DefaultTaskRunner.STATEMENT_KEY)),
					() -> assertEquals(AgentRefusal.TYPE_MISMATCH, map(places, CAUSE).get(CODE)),
					() -> assertEquals("two is a decimal2 and cannot take 1.23456", map(places, CAUSE).get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals(AgentRefusal.TYPE_MISMATCH, map(zeros, CAUSE).get(CODE), zeros.toString()),
					() -> assertEquals("two is a decimal2 and cannot take 1.20000", map(zeros, CAUSE).get(AgentToolNames.MESSAGE_KEY)));
	}

	/**
	 * The records a Java task saves through its context are listed in {@code saved}, when it is done and when it then
	 * fails; an OK that names no conversation, or one the run does not have open, saves nothing and lists nothing.
	 */
	@Test
	void aJavaTasksSavesAreListed() {
		tasks.put("JavaSaves", javaTask("JavaSaves", SavingTask.class));
		tasks.put("JavaSavesThenFails", javaTask("JavaSavesThenFails", SavingThenFailingTask.class));
		tasks.put("JavaBadOks", javaTask("JavaBadOks", BadOkTask.class));

		Map<String, Object> done = done(run("JavaSaves", Map.of()));
		Map<String, Object> failed = assertRefused(run("JavaSavesThenFails", Map.of()), TASK_FAILED);
		Map<String, Object> bad = done(run("JavaBadOks", Map.of()));
		List<Map<String, Object>> doneSaved = list(done, SAVED);
		List<Map<String, Object>> failedSaved = list(failed, SAVED);

		assertAll(() -> assertEquals(1, doneSaved.size(), done.toString()),
					() -> assertEquals(claims("ruleJava").get(0).getBizId(), doneSaved.get(0).get(Bean.DOCUMENT_ID)),
					() -> assertEquals(AgentFixture.DOCUMENT_NAME, doneSaved.get(0).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(KITCHEN_SINK, doneSaved.get(0).get(AgentToolNames.MODULE_KEY)),
					() -> assertEquals(1, failedSaved.size(), failed.toString()),
					() -> assertEquals(claims("ruleJavaFail").get(0).getBizId(), failedSaved.get(0).get(Bean.DOCUMENT_ID)),
					() -> assertEquals(List.of(), bad.get(SAVED), bad.toString()));
	}

	/**
	 * An OK on a record whose latest answer had no observation of it (a cancel of the record a list grid opened in a
	 * conversation of its own answers the record below so) observes the record first, so that the record it saves is
	 * listed in {@code saved}.
	 */
	@Test
	void anOkAfterAListedRecordIsCancelledListsTheRecordItSaves() {
		AgentFixtureCategory listed = AgentFixtures.category("Listed " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true);
		AgentGridFixture holder = AgentGridFixture.newInstance();
		holder.setName("Holder");
		holder.setKind(AgentGridFixture.Kind.travel);
		String holderId = AgentFixtures.commit(holder).getBizId();
		tasks.put("ListedThenOk", task("ListedThenOk", "updates", null, """
				<description>Reads a category from the grid fixture's list grid, then OKs the grid fixture.</description>
				<inputs><input name="holder" type="text" /><input name="category" type="text" /></inputs>
				<steps>
					<open document="AgentGridFixture" bizId="{el:holder}" />
					<zoomIn binding="qAgentFixtureCategories" row="{el:category}" />
					<cancel />
					<ok />
				</steps>
				"""));

		Map<String, Object> done = done(run("ListedThenOk", Map.of("holder", holderId, "category", listed.getBizId())));

		assertEquals(List.of(Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentGridFixture.DOCUMENT_NAME, Bean.DOCUMENT_ID, holderId)),
						done.get(SAVED),
						done.toString());
	}

	/**
	 * A Java task that swallows the limit its call reached, then throws (a {@link TaskStepException} of its own or any
	 * other exception), still answers {@code taskLimit}, not {@code taskFailed}.
	 */
	@Test
	void aSwallowedLimitIsTheAnswerWhateverTheTaskThrowsAfter() {
		tasks.put("SwallowThenThrow", javaTask("SwallowThenThrow", SwallowThenThrowTask.class));
		tasks.put("SwallowThenStep", javaTask("SwallowThenStep", SwallowThenStepTask.class));
		UtilImpl.AGENT_TASK_MAX_STEPS = 2;

		Map<String, Object> thrown = assertRefused(run("SwallowThenThrow", Map.of()), DefaultTaskRunner.TASK_LIMIT);
		Map<String, Object> stepped = assertRefused(run("SwallowThenStep", Map.of()), DefaultTaskRunner.TASK_LIMIT);

		assertAll(() -> assertEquals(TaskCaller.MAX_STEPS, thrown.get(AgentToolNames.LIMIT_KEY), thrown.toString()),
					() -> assertEquals(TaskCaller.MAX_STEPS, stepped.get(AgentToolNames.LIMIT_KEY), stepped.toString()));
	}

	/**
	 * A task confirmed none whose step runs a Java action with a human policy is refused {@code taskInvalid} before any
	 * step, with the effect and confirm problems its scan finds; {@code describeTask} lists them, with the hold; and a
	 * task that calls it is refused the same, as its scan reaches the action.
	 */
	@Test
	void aHumanJavaActionIsRefusedBeforeAnyStep() {
		tasks.put("GridHuman", task("GridHuman", "updates", null, """
				<description>Runs the grid fixture's human action.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="ruleHuman" />
					<action name="HumanAction" />
					<cancel />
				</steps>
				"""));
		tasks.put("CallsHuman", task("CallsHuman", "updates", null,
										"<description>Calls GridHuman.</description><steps><call task=\"GridHuman\" /></steps>"));

		Map<String, Object> invalid = assertRefused(run("GridHuman", Map.of()), DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> described = Objects.requireNonNull(client.call(AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".GridHuman")).result());
		Map<String, Object> called = assertRefused(run("CallsHuman", Map.of()), DefaultTaskRunner.TASK_INVALID);
		List<String> codes = codes(list(invalid, DefaultTaskRunner.PROBLEMS_KEY));

		assertAll(() -> assertEquals(List.of(TaskProblem.EFFECT, TaskProblem.CONFIRM), codes, invalid.toString()),
					() -> assertEquals(codes, codes(list(described, AgentToolNames.INVALID_KEY)), described.toString()),
					() -> assertEquals(1, list(described, AgentToolNames.HOLDS_KEY).size(), described.toString()),
					() -> assertEquals(Boolean.TRUE, described.get(AgentToolNames.SCANNED_KEY)),
					() -> assertEquals(codes, codes(list(called, DefaultTaskRunner.PROBLEMS_KEY)), called.toString()),
					() -> assertTrue(gridFixtures("ruleHuman").isEmpty(), "no step ran"));
	}

	/**
	 * A task file the repository cannot read breaks nothing else: {@code searchTasks} lists the module's other tasks
	 * and the bad one marked invalid, {@code describeTask} gives a problem saying only that its file cannot be read (the
	 * repository's error goes to the log), a run refuses it {@code taskInvalid}, and so does a run of a task that calls
	 * it.
	 */
	@Test
	void anUnreadableTaskFileBreaksNothingElse() {
		tasks.put("Readable", task("Readable", "creates", null, "<description>Makes a claim.</description><steps><new document=\"AgentFixture\" /><cancel /></steps>"));
		tasks.put("Broken", null);
		tasks.put("CallsBroken", task("CallsBroken", "reads", null, "<description>Calls Broken.</description><steps><call task=\"Broken\" /></steps>"));
		doThrow(new MetaDataException("Could not unmarshal task at /opt/app/modules/kitchensink/tasks/Broken.xml: line 3, column 7: not valid"))
			.when(ProvidedRepositoryFactory.get()).getTask(any(), any(), eq("Broken"));

		Map<String, Object> search = Objects.requireNonNull(client.call(AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK)).result());
		List<Map<String, Object>> listed = list(search, AgentToolNames.TASKS_KEY);
		Map<String, Object> described = Objects.requireNonNull(client.call(AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".Broken")).result());
		Map<String, Object> problem = list(described, AgentToolNames.INVALID_KEY).get(0);
		String message = (String) problem.get(AgentToolNames.MESSAGE_KEY);
		Map<String, Object> refused = assertRefused(run("Broken", Map.of()), DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> called = assertRefused(run("CallsBroken", Map.of()), DefaultTaskRunner.TASK_INVALID);

		assertAll(() -> assertEquals(List.of("kitchensink.Readable", "kitchensink.Broken", "kitchensink.CallsBroken"), keys(listed), search.toString()),
					() -> assertEquals(Boolean.TRUE, listed.get(1).get(AgentToolNames.INVALID_KEY), listed.toString()),
					() -> assertFalse(listed.get(0).containsKey(AgentToolNames.INVALID_KEY), listed.toString()),
					() -> assertEquals(TaskProblem.LOAD, problem.get(CODE), problem.toString()),
					() -> assertEquals(UnreadableTask.LOAD_PROBLEM, message, "what the repository said goes to the log only"),
					() -> assertEquals(TaskProblem.LOAD, codes(list(refused, DefaultTaskRunner.PROBLEMS_KEY)).get(0), refused.toString()),
					() -> assertFalse(list(called, DefaultTaskRunner.PROBLEMS_KEY).isEmpty(), called.toString()));
	}

	/**
	 * A {@code cancel} in {@code onFailure} with no record open (the task failed before it opened one) does nothing, so
	 * the cleanup goes on and the answer has no {@code cleanup}.
	 */
	@Test
	void aCancelInOnFailureWithNothingOpenDoesNothing() {
		tasks.put("FailsFirst", task("FailsFirst", "creates", null, """
				<description>Fails before it opens anything, then cleans up.</description>
				<steps>
					<fail message="ruleFirst" />
				</steps>
				<onFailure>
					<cancel />
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleCleaned" />
					<ok />
				</onFailure>
				"""));

		Map<String, Object> failed = assertRefused(run("FailsFirst", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals(DefaultTaskRunner.FAIL_CODE, map(failed, CAUSE).get(CODE), failed.toString()),
					() -> assertFalse(failed.containsKey(DefaultTaskRunner.CLEANUP_KEY), failed.toString()),
					() -> assertEquals(1, claims("ruleCleaned").size(), "onFailure went on past the cancel"));
	}

	/**
	 * {@code onFailure} reads the path of the step that failed ({@code failedStep}) and the failure's message
	 * ({@code failureMessage}).
	 */
	@Test
	void onFailureReadsTheFailedStepAndMessage() {
		tasks.put("Records", task("Records", "creates", null, """
				<description>Fails at its second step, then records where and why.</description>
				<steps>
					<new document="AgentFixture" />
					<fail message="ruleWhy" />
				</steps>
				<onFailure>
					<cancel />
					<new document="AgentFixture" />
					<set binding="reference" expression="{el:failedStep}" />
					<ok />
					<new document="AgentFixture" />
					<set binding="reference" expression="{el:failureMessage}" />
					<ok />
				</onFailure>
				"""));

		assertRefused(run("Records", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals(1, claims("steps[1]").size(), "failedStep"),
					() -> assertEquals(1, claims("ruleWhy").size(), "failureMessage"));
	}

	/**
	 * A callee that fails runs its own {@code onFailure}, then its caller's runs; a callee whose {@code onFailure}
	 * fails too ends the run {@code taskFailed} with the {@code cleanup}, and its caller's {@code onFailure} does not
	 * run, as a failed cleanup ends the run.
	 */
	@Test
	void aCalleesOnFailureRunsBeforeItsCallers() {
		String callerCleanup = """
				<onFailure>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleCallerCleanup" />
					<ok />
				</onFailure>
				""";
		tasks.put("CleanCallee", task("CleanCallee", "creates", null, """
				<description>Fails, then cleans up.</description>
				<steps><fail message="callee fails" /></steps>
				<onFailure>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleCalleeCleanup" />
					<ok />
				</onFailure>
				"""));
		tasks.put("DirtyCallee", task("DirtyCallee", "creates", null, """
				<description>Fails, then fails to clean up.</description>
				<steps><fail message="callee fails" /></steps>
				<onFailure><fail message="cleanup fails" /></onFailure>
				"""));
		tasks.put("CallsClean", task("CallsClean", "creates", null,
										"<description>Calls CleanCallee.</description><steps><call task=\"CleanCallee\" /></steps>" + callerCleanup));
		tasks.put("CallsDirty", task("CallsDirty", "creates", null,
										"<description>Calls DirtyCallee.</description><steps><call task=\"DirtyCallee\" /></steps>" + callerCleanup));

		assertRefused(run("CallsClean", Map.of()), TASK_FAILED);
		int afterClean = claims("ruleCallerCleanup").size();
		int calleeCleanups = claims("ruleCalleeCleanup").size();
		Map<String, Object> dirty = assertRefused(run("CallsDirty", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals(1, calleeCleanups, "the callee's onFailure ran"),
					() -> assertEquals(1, afterClean, "then the caller's"),
					() -> assertEquals(DefaultTaskRunner.FAIL_CODE, map(map(dirty, DefaultTaskRunner.CLEANUP_KEY), CAUSE).get(CODE), dirty.toString()),
					() -> assertEquals(1, claims("ruleCallerCleanup").size(), "the caller's onFailure did not run after a failed cleanup"));
	}

	/**
	 * A typed input that says nothing of {@code required} is not required, in {@code describeTask}'s schema and in a
	 * run alike; one that says so is required in both.
	 */
	@Test
	void aTypedInputThatSaysNothingIsNotRequired() {
		tasks.put("Typed", task("Typed", "creates", null, """
				<description>Takes a typed input that is optional and one that is required.</description>
				<inputs>
					<input name="note" type="text" />
					<input name="must" type="text" required="true" />
				</inputs>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="{el:must}" />
					<ok />
				</steps>
				"""));

		Map<String, Object> described = Objects.requireNonNull(client.call(AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".Typed")).result());
		AgentAnswer given = run("Typed", Map.of("must", "ruleTyped"));
		AgentAnswer missing = run("Typed", Map.of("note", "only the note"));

		assertAll(() -> assertEquals(List.of("must"), map(described, AgentToolNames.INPUTS_KEY).get(JsonSchemas.REQUIRED), described.toString()),
					() -> assertNull(given.code(), given::message),
					() -> assertRefused(missing, AgentRefusal.BAD_REQUEST),
					() -> assertEquals("The input must is required", missing.message()));
	}

	/**
	 * A {@code get} into a name that {@code onFailure} or a {@code forEach} defines assigns that name, so that what it
	 * read is what a later expression reads.
	 */
	@Test
	void aGetIntoAScopedNameIsReadBack() {
		tasks.put("Shadowed", task("Shadowed", "creates", null, """
				<description>Fails, then records what a get read in onFailure.</description>
				<steps>
					<fail message="ruleShadowMessage" />
				</steps>
				<onFailure>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleFromGet" />
					<get binding="reference" variable="failureMessage" />
					<set binding="reference" expression="{el:failureMessage}" />
					<ok />
				</onFailure>
				"""));
		tasks.put("LoopShadowed", task("LoopShadowed", "creates", null, """
				<description>Records what a get read into the loop's var.</description>
				<inputs><input name="rows" document="AgentGridFixture" attribute="rows"><input name="name" attribute="name" /></input></inputs>
				<steps>
					<forEach input="rows" var="row">
						<new document="AgentFixture" />
						<set binding="reference" expression="ruleLoopGet" />
						<get binding="reference" variable="row" />
						<set binding="reference" expression="{el:row}" />
						<ok />
					</forEach>
				</steps>
				"""));

		assertRefused(run("Shadowed", Map.of()), TASK_FAILED);
		done(run("LoopShadowed", Map.of("rows", List.of(Map.of("name", "One")))));

		assertAll(() -> assertEquals(1, claims("ruleFromGet").size(), "the set read what the get read"),
					() -> assertTrue(claims("ruleShadowMessage").isEmpty(), "not the failure's message"),
					() -> assertEquals(1, claims("ruleLoopGet").size(), "the loop's set read what the get read"));
	}

	/**
	 * A task called in a loop is checked once in the run: when the callee changes during the run (here into one that
	 * no longer validates), the later calls run it as the run first found it valid.
	 */
	@Test
	void aCalleeIsCheckedOncePerRun() {
		String steps = "<steps><new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"ruleChecked\" /><ok /></steps>";
		tasks.put("Checked", task("Checked", "creates", null, "<description>Makes a claim.</description>" + steps));
		tasks.put("Flip", javaTask("Flip", FlipTask.class));
		tasks.put("Loop", task("Loop", "creates", null, """
				<description>Calls Checked, then Flip, for each row.</description>
				<inputs><input name="rows" document="AgentGridFixture" attribute="rows"><input name="name" attribute="name" /></input></inputs>
				<steps>
					<forEach input="rows" var="row">
						<call task="Checked" />
						<call task="Flip" />
					</forEach>
				</steps>
				"""));

		done(run("Loop", Map.of("rows", List.of(Map.of("name", "One"), Map.of("name", "Two")))));

		assertEquals(2, claims("ruleChecked").size(), "the second call ran the callee the run had checked");
	}

	/**
	 * A grid whose pages give no {@code total} is paged until a page that is not full, so a {@code forEach} runs over
	 * every row; over its max, the limit says how many rows the grid has when a page gives its total, and that it has
	 * more than the max when none does.
	 */
	@Test
	void aGridIsPagedToItsEnd() {
		int rows = AgentToolNames.MAX_ROWS_LIMIT + 10;
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		fixture.setName("Paged rows");
		for (int i = 0; i < rows; i++) {
			AgentGridFixtureRow row = AgentGridFixtureRow.newInstance();
			row.setName("Row " + i);
			fixture.addRowsElement(row);
		}
		String fixtureId = AgentFixtures.commit(fixture).getBizId();
		tasks.put("Paged", task("Paged", "reads", null, """
				<description>Counts a grid fixture's rows.</description>
				<inputs><input name="fixture" type="text" /></inputs>
				<outputs><output name="last" type="text" /></outputs>
				<steps>
					<open document="AgentGridFixture" bizId="{el:fixture}" />
					<forEach binding="rows" var="row"><get binding="name" variable="last" /></forEach>
					<cancel />
				</steps>
				"""));
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = rows;
		UtilImpl.AGENT_TASK_MAX_STEPS = 2 * rows;
		// a run of over 200 gets is not about time: a loaded machine must not reach the time limit
		UtilImpl.AGENT_TASK_MAX_SECONDS = 600;
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		doAnswer(invocation -> retotalled(invocation.callRealMethod(), AgentToolNames.ROWS.equals(invocation.getArgument(1)), null))
			.when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		AgentAnswer untotalled;
		AgentAnswer untotalledLimit;
		try {
			untotalled = run("Paged", Map.of("fixture", fixtureId));
			UtilImpl.AGENT_TASK_MAX_ITERATIONS = rows - 5;
			untotalledLimit = run("Paged", Map.of("fixture", fixtureId));
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}
		AgentAnswer totalledLimit = run("Paged", Map.of("fixture", fixtureId));

		String totalledMessage = totalledLimit.message();
		String untotalledMessage = untotalledLimit.message();
		assertAll(() -> assertNull(untotalled.code(), untotalled::message),
					() -> assertTrue(untotalledMessage.contains("has more than " + (rows - 5) + " items"), untotalledMessage),
					() -> assertTrue(totalledMessage.contains("has " + rows + " items"), totalledMessage));
	}

	/**
	 * A grid page with no rows ends the snapshot, whatever total the grid says: a grid of three rows that says it has a
	 * million is read in two pages, and the loop runs over its three rows.
	 */
	@Test
	void anEmptyGridPageEndsTheSnapshot() {
		AgentGridFixture fixture = AgentGridFixture.newInstance();
		fixture.setName("Overstated rows");
		for (int i = 0; i < 3; i++) {
			AgentGridFixtureRow row = AgentGridFixtureRow.newInstance();
			row.setName("Row " + i);
			fixture.addRowsElement(row);
		}
		String fixtureId = AgentFixtures.commit(fixture).getBizId();
		tasks.put("Overstated", task("Overstated", "reads", null, """
				<description>Reads each row of a grid fixture.</description>
				<inputs><input name="fixture" type="text" /></inputs>
				<steps>
					<open document="AgentGridFixture" bizId="{el:fixture}" />
					<forEach binding="rows" var="row"><get binding="name" variable="last" /></forEach>
					<cancel />
				</steps>
				"""));
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		AtomicInteger pages = new AtomicInteger();
		doAnswer(invocation -> {
			boolean rows = AgentToolNames.ROWS.equals(invocation.getArgument(1));
			if (rows) {
				pages.incrementAndGet();
			}
			return retotalled(invocation.callRealMethod(), rows, Integer.valueOf(1_000_000));
		}).when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		AgentAnswer answer;
		try {
			answer = run("Overstated", Map.of("fixture", fixtureId));
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}

		assertAll(() -> assertNull(answer.code(), answer::message),
					() -> assertEquals(2, pages.get(), "a full page, then an empty one"));
	}

	/**
	 * A called task's {@code onFailure} sees no record of its caller's: an {@code ok} there, after the callee closed its
	 * own record, fails as a cleanup failure and saves nothing of the caller's.
	 */
	@Test
	void aCalleesOnFailureCannotSaveItsCallersRecord() {
		tasks.put("CalleeOkCleanup", task("CalleeOkCleanup", "updates", null, """
				<description>Saves a claim, then fails, then OKs on failure.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleQ1Callee" />
					<ok />
					<fail message="ruleQ1" />
				</steps>
				<onFailure><ok /></onFailure>
				"""));
		tasks.put("CallerHalf", task("CallerHalf", "updates", null, """
				<description>Starts a claim, calls CalleeOkCleanup, then finishes its claim.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleQ1CallerHalf" />
					<call task="CalleeOkCleanup" />
					<set binding="reference" expression="ruleQ1CallerDone" />
					<ok />
				</steps>
				"""));

		Map<String, Object> failed = assertRefused(run("CallerHalf", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals(1, claims("ruleQ1Callee").size(), "the callee's own claim is saved"),
					() -> assertEquals(0, claims("ruleQ1CallerHalf").size(), "the caller's claim is not the callee's to save"),
					() -> assertTrue(failed.containsKey(DefaultTaskRunner.CLEANUP_KEY), failed.toString()),
					() -> assertEquals(0, openConversations(client.principal().key()), "nothing is left open"));
	}

	/**
	 * A called task's {@code onFailure} {@code cancel}, with none of its own records open, does nothing, so its caller's
	 * record stays for the caller's own {@code onFailure} to save.
	 */
	@Test
	void aCalleesOnFailureCancelLeavesItsCallersRecord() {
		tasks.put("CalleeCancelCleanup", task("CalleeCancelCleanup", "creates", null, """
				<description>Saves a claim, then fails, then cancels on failure.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleQ2Callee" />
					<ok />
					<fail message="ruleQ2" />
				</steps>
				<onFailure><cancel /></onFailure>
				"""));
		tasks.put("CallerDraft", task("CallerDraft", "creates", null, """
				<description>Starts a claim, calls CalleeCancelCleanup; on failure saves its own claim as a draft.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleQ2CallerDraft" />
					<call task="CalleeCancelCleanup" />
					<ok />
				</steps>
				<onFailure><ok /></onFailure>
				"""));

		Map<String, Object> failed = assertRefused(run("CallerDraft", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals(1, claims("ruleQ2CallerDraft").size(), "the caller's onFailure saves its draft"),
					() -> assertFalse(failed.containsKey(DefaultTaskRunner.CLEANUP_KEY), failed.toString()));
	}

	/**
	 * Three levels: the innermost task's {@code onFailure} {@code cancel} does not end the middle task's record, and the
	 * middle task's {@code onFailure} {@code ok} saves its own record, not the outer task's.
	 */
	@Test
	void eachLevelsOnFailureActsOnItsOwnRecords() {
		tasks.put("Inner", task("Inner", "creates", null, """
				<description>Saves a claim, then fails, then cancels on failure.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleInner" />
					<ok />
					<fail message="ruleThree" />
				</steps>
				<onFailure><cancel /></onFailure>
				"""));
		tasks.put("Middle", task("Middle", "creates", null, """
				<description>Starts a claim, calls Inner, saves its claim; on failure saves it as a draft.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleMiddle" />
					<call task="Inner" />
					<ok />
				</steps>
				<onFailure><ok /></onFailure>
				"""));
		tasks.put("Outer", task("Outer", "creates", null, """
				<description>Starts a claim, calls Middle, saves its claim.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="ruleOuter" />
					<call task="Middle" />
					<ok />
				</steps>
				"""));

		Map<String, Object> failed = assertRefused(run("Outer", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals(1, claims("ruleInner").size(), "the inner claim is saved by its own ok"),
					() -> assertEquals(1, claims("ruleMiddle").size(), "the middle claim is saved by its own onFailure"),
					() -> assertEquals(0, claims("ruleOuter").size(), "the outer claim is not the middle task's to save"),
					() -> assertFalse(failed.containsKey(DefaultTaskRunner.CLEANUP_KEY), failed.toString()));
	}

	/**
	 * A grid's selected handlers count only for a {@code select}, as only a {@code select} runs them: adding and
	 * setting a line of the grid fixture (whose lines' selected handler is a human Java action) holds nothing and is
	 * valid; selecting a line holds for the action, which the task must declare.
	 */
	@Test
	void aGridsSelectedHandlersCountOnlyForASelect() {
		tasks.put("SetsALine", task("SetsALine", "creates", null, """
				<description>Adds and names a line.</description>
				<steps>
					<new document="AgentGridFixture" />
					<add binding="lines" variable="line" />
					<set grid="lines" row="{el:line}" binding="name" expression="Line" />
					<cancel />
				</steps>
				"""));
		tasks.put("SelectsALine", task("SelectsALine", "creates", null, """
				<description>Adds and selects a line.</description>
				<steps>
					<new document="AgentGridFixture" />
					<add binding="lines" variable="line" />
					<select binding="lines" row="{el:line}" />
					<cancel />
				</steps>
				"""));

		Map<String, Object> sets = Objects.requireNonNull(client.call(AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".SetsALine")).result());
		Map<String, Object> selects = Objects.requireNonNull(client.call(AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".SelectsALine")).result());

		assertAll(() -> assertFalse(sets.containsKey(AgentToolNames.INVALID_KEY), sets.toString()),
					() -> assertEquals(List.of(), sets.get(AgentToolNames.HOLDS_KEY), sets.toString()),
					() -> assertEquals(List.of(TaskProblem.EFFECT, TaskProblem.CONFIRM), codes(list(selects, AgentToolNames.INVALID_KEY)), selects.toString()),
					() -> assertEquals(1, list(selects, AgentToolNames.HOLDS_KEY).size(), selects.toString()));
	}

	/**
	 * {@code describeTask} draws an input or output bound to a secret attribute as an empty schema, with nothing of the
	 * attribute, whether or not the task is valid.
	 */
	@Test
	void describeTaskHidesASecretAttribute() {
		tasks.put("Secret", task("Secret", "reads", null, """
				<description>Names a secret attribute.</description>
				<inputs>
					<input name="lines" document="AgentGridFixture" attribute="lines" required="false">
						<input name="pin" attribute="pin" />
						<input name="name" attribute="name" />
					</input>
				</inputs>
				<outputs><output name="pin" document="AgentGridFixtureLine" attribute="pin" /></outputs>
				<steps><new document="AgentGridFixture" /><cancel /></steps>
				"""));

		Map<String, Object> described = Objects.requireNonNull(client.call(AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".Secret")).result());
		Map<String, Object> lineInputs = map(map(map(map(described, AgentToolNames.INPUTS_KEY), PROPERTIES), "lines"), "items");
		Map<String, Object> outputs = map(map(described, AgentToolNames.OUTPUTS_KEY), PROPERTIES);

		assertAll(() -> assertEquals(Map.of(), map(lineInputs, PROPERTIES).get("pin"), lineInputs.toString()),
					() -> assertFalse(map(map(lineInputs, PROPERTIES), "name").isEmpty(), lineInputs.toString()),
					() -> assertEquals(Map.of(), outputs.get("pin"), outputs.toString()));
	}

	/**
	 * A related document the user cannot open is not named in an input's schema: neither its description nor its
	 * {@code x-skyve} says which document the bizId is of; for a user who can open it, both do.
	 */
	@Test
	@SuppressWarnings("unchecked")
	void describeTaskNamesNoDocumentTheUserCannotOpen() {
		TaskMetaData task = task("Related", "creates", null, """
				<description>Takes a category.</description>
				<inputs><input name="category" document="AgentFixture" attribute="category" /></inputs>
				<steps><new document="AgentFixture" /><cancel /></steps>
				""");
		User user = client.principal().user();
		User blind = spy(user);
		doReturn(Boolean.FALSE).when(blind).canAccessDocument(argThat((Document document) -> "AgentFixtureCategory".equals(document.getName())));

		List<TaskInput> inputs = task.getInputs();
		Map<String, Object> seen = (Map<String, Object>) map(AttributeSchemas.inputs(user, KITCHEN_SINK, inputs, false), PROPERTIES).get("category");
		Map<String, Object> unseen = (Map<String, Object>) map(AttributeSchemas.inputs(blind, KITCHEN_SINK, inputs, false), PROPERTIES).get("category");

		assertAll(() -> assertEquals("kitchensink.AgentFixtureCategory", map(seen, AgentToolNames.X_SKYVE_KEY).get(AgentToolNames.DOCUMENT_KEY), seen.toString()),
					() -> assertTrue(((String) seen.get(JsonSchemas.DESCRIPTION)).contains("AgentFixtureCategory"), seen.toString()),
					() -> assertFalse(map(unseen, AgentToolNames.X_SKYVE_KEY).containsKey(AgentToolNames.DOCUMENT_KEY), unseen.toString()),
					() -> assertFalse(((String) unseen.get(JsonSchemas.DESCRIPTION)).contains("AgentFixtureCategory"), unseen.toString()));
	}

	/**
	 * The agent log line of a run's call names the run's id and task ({@code taskRun}); a direct call's names the user
	 * only.
	 */
	@Test
	void theLogNamesARunsCalls() {
		AgentPrincipal principal = client.principal();
		String user = principal.user().getName();

		assertAll(() -> assertEquals(user, DefaultAgentService.actor(principal)),
					() -> assertEquals(user + " in task run 1234 kitchensink.MakeClaim", DefaultAgentService.actor(principal.withTaskRun("1234 kitchensink.MakeClaim"))));
	}

	/**
	 * Returns an answer whose grids say another {@code total}, or none, when asked.
	 *
	 * @param answer the real answer
	 * @param change whether to change it
	 * @param total the total its grids say, or {@code null} for none
	 */
	@SuppressWarnings("unchecked")
	private static Object retotalled(Object answer, boolean change, Integer total) {
		Map<String, Object> answered = (answer instanceof AgentAnswer agentAnswer) ? agentAnswer.result() : null;
		if (change && (answered != null)) {
			Map<String, Object> result = new LinkedHashMap<>(answered);
			if (result.get(AgentToolNames.GRIDS_KEY) instanceof List<?> grids) {
				List<Object> copies = new ArrayList<>();
				for (Object grid : grids) {
					Map<String, Object> copy = new LinkedHashMap<>((Map<String, Object>) grid);
					if (total == null) {
						copy.remove(AgentToolNames.TOTAL_KEY);
					}
					else {
						copy.put(AgentToolNames.TOTAL_KEY, total);
					}
					copies.add(copy);
				}
				result.put(AgentToolNames.GRIDS_KEY, copies);
			}
			return new AgentAnswer(result, null, null);
		}
		return answer;
	}

	/**
	 * Builds a Java task of a class.
	 */
	private static TaskMetaData javaTask(String name, Class<? extends TaskImplementation> type) {
		return task(name, "creates", null, "<description>A Java task.</description><java className=\"" + type.getName() + "\" />");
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
	 * Asserts a run is done and returns its result.
	 */
	private static Map<String, Object> done(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/**
	 * Returns a map in a map.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * Returns a list of maps in a map.
	 */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> list(Map<String, Object> map, String key) {
		return (List<Map<String, Object>>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * Returns the codes of problems.
	 */
	private static List<String> codes(List<Map<String, Object>> problems) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> problem : problems) {
			result.add((String) problem.get(CODE));
		}
		return result;
	}

	/**
	 * Returns the keys of listed tasks.
	 */
	private static List<String> keys(List<Map<String, Object>> listed) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> task : listed) {
			result.add((String) task.get(AgentToolNames.TASK_KEY));
		}
		return result;
	}

	/**
	 * Returns how many conversations a principal key has open.
	 */
	private static int openConversations(String principalKey) {
		return AgentConversations.count(principalKey);
	}

	/**
	 * Returns the claims in the database with a reference, as committed.
	 */
	private static List<AgentFixture> claims(String reference) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentFixture.referencePropertyName, reference);
		return query.beanResults();
	}

	/**
	 * Returns the grid fixtures in the database with a name, as committed.
	 */
	private static List<AgentGridFixture> gridFixtures(String name) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentGridFixture.namePropertyName, name);
		return query.beanResults();
	}

	/**
	 * Opens, names and OKs a claim through a Java task's context.
	 */
	static void saveClaim(TaskContext context, String reference) {
		Map<String, Object> open = new LinkedHashMap<>();
		open.put(AgentToolNames.MODULE_KEY, KITCHEN_SINK);
		open.put(AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME);
		Object conversation = context.call(AgentToolNames.OPEN, open).get(AgentToolNames.CONVERSATION_KEY);
		Map<String, Object> set = new LinkedHashMap<>();
		set.put(AgentToolNames.CONVERSATION_KEY, conversation);
		set.put(AgentToolNames.BINDING_KEY, "reference");
		set.put(AgentToolNames.VALUE_KEY, reference);
		conversation = context.call(AgentToolNames.SET, set).get(AgentToolNames.CONVERSATION_KEY);
		context.call(AgentToolNames.OK, Map.of(AgentToolNames.CONVERSATION_KEY, Objects.requireNonNull(conversation)));
	}

	/** Saves a claim through its context. */
	public static final class SavingTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			saveClaim(context, "ruleJava");
			return Map.of();
		}
	}

	/** Saves a claim, then fails. */
	public static final class SavingThenFailingTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			saveClaim(context, "ruleJavaFail");
			throw new TaskStepException("rule", "The Java task fails after saving", null);
		}
	}

	/**
	 * OKs with no conversation, a web id too short to name one, and a conversation the run did not open, each refused.
	 */
	public static final class BadOkTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			for (Map<String, Object> arguments : List.<Map<String, Object>> of(Map.of(), Map.of(AgentToolNames.CONVERSATION_KEY, "noSuchConversation"),
																					Map.of(AgentToolNames.CONVERSATION_KEY, "00000000-0000-0000-0000-000000000000x"))) {
				try {
					context.call(AgentToolNames.OK, arguments);
				}
				catch (@SuppressWarnings("unused") TaskStepException e) {
					// refused, as the test expects
				}
			}
			return Map.of();
		}
	}

	/** Opens claims until a call is refused for a limit, swallows that, then throws. */
	public static final class SwallowThenThrowTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			swallowALimit(context);
			throw new IllegalStateException("thrown after the limit");
		}
	}

	/** Opens claims until a call is refused for a limit, swallows that, then fails with a step exception. */
	public static final class SwallowThenStepTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			swallowALimit(context);
			throw new TaskStepException("rule", "failed after the limit", null);
		}
	}

	/**
	 * Makes calls until one throws, which is the limit of steps, and swallows it.
	 */
	static void swallowALimit(TaskContext context) {
		Map<String, Object> open = Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME);
		try {
			for (int i = 0; i < 10; i++) {
				context.call(AgentToolNames.OPEN, open);
			}
		}
		catch (@SuppressWarnings("unused") RuntimeException e) {
			// swallowed, as the test means
		}
	}

	/** Changes the task Checked into one that does not validate (it declares reads, and creates). */
	public static final class FlipTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			Objects.requireNonNull(current).put("Checked", task("Checked", "reads", null,
																"<description>Makes a claim, declared reads.</description>" +
																	"<steps><new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"ruleChecked\" /><ok /></steps>"));
			return Map.of();
		}
	}
}
