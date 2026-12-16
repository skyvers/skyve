package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.claim;
import static org.skyve.impl.web.service.agent.AgentFixtures.removeInterceptor;
import static org.skyve.impl.web.service.agent.TaskFixtures.file;
import static org.skyve.impl.web.service.agent.TaskFixtures.task;

import java.lang.reflect.Field;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Base64;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.AgentService;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.content.AbstractContentManager;
import org.skyve.impl.content.FileSystemContentManager;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.customer.InterceptorMetaDataImpl;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebContainer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.task.TaskContext;
import org.skyve.metadata.task.TaskImplementation;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.persistence.SQL;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import modules.admin.RDBMSAuditInterceptor;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Runs tasks through the agent service's {@code runTask}, as an agent with a {@code write} token would: the kitchen
 * sink's claim task and Java task; every statement; a step the caller may not take refused inside the run, with no
 * later step run and {@code onFailure} run; a hold and a question failing the run with nothing attached; each limit of
 * the budget; the inputs checked before any step; {@code find}'s outcomes; {@code call}; and the refusals before a
 * run. The tasks are answered by a spy of the repository ({@link TaskFixtures#stubTasks}).
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentTaskRunnerH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String MAKE_CLAIM = "MakeClaim";
	private static final String JAVA_CLAIM = "JavaClaim";
	private static final String TRAVEL = "Travel";
	private static final String FARES = "Fares";
	private static final String TASK_FAILED = DefaultTaskRunner.TASK_FAILED;
	private static final String TASK_LIMIT = DefaultTaskRunner.TASK_LIMIT;
	private static final String CAUSE = DefaultTaskRunner.CAUSE_KEY;
	private static final String CODE = AgentToolNames.CODE_KEY;
	private static final String STEP = DefaultTaskRunner.STEP_KEY;
	private static final String LIMIT = AgentToolNames.LIMIT_KEY;
	/** Where an audit row of {@link #audits(String)} holds its task run. */
	private static final int TASK_RUN_COLUMN = 5;
	/** A record's id, as Skyve makes them. */
	private static final Pattern ID = Pattern.compile("[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}");
	/** A date-time or timestamp as an audit's detail writes it. */
	private static final Pattern TIME = Pattern.compile("\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}(\\.\\d+)?Z?");
	private static final String LATER = "later";
	private static final String NOT_ON_VIEW = "notOnView";
	/** The {@code onFailure} that records the failure in a claim whose reference is the failure's inner code. */
	private static final String RECORD_FAILURE = """
			<onFailure>
				<cancel />
				<new document="AgentFixture" />
				<set binding="reference" expression="{el:failureCode}" />
				<ok />
			</onFailure>
			""";
	/** The steps after a failing step, which must not run: a claim whose reference is {@value #LATER}, saved. */
	private static final String LATER_STEPS = """
			<set binding="reference" expression="later" />
			<ok />
			""";

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private int[] originalBudget;

	/**
	 * Lets the customer's users use agents, switches access control off (no menu item of the agent's user reaches
	 * every fixture), installs a repository that answers the test's tasks (the H2 base installs the task runner), and
	 * makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		originalBudget = new int[] {UtilImpl.AGENT_TASK_MAX_STEPS,
									UtilImpl.AGENT_TASK_MAX_ITERATIONS,
									UtilImpl.AGENT_TASK_MAX_SECONDS,
									UtilImpl.AGENT_TASK_MAX_DEPTH,
									UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS,
									UtilImpl.AGENT_TASK_STEPS_PER_MINUTE};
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
		UtilImpl.AGENT_TASK_MAX_STEPS = originalBudget[0];
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = originalBudget[1];
		UtilImpl.AGENT_TASK_MAX_SECONDS = originalBudget[2];
		UtilImpl.AGENT_TASK_MAX_DEPTH = originalBudget[3];
		UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS = originalBudget[4];
		UtilImpl.AGENT_TASK_STEPS_PER_MINUTE = originalBudget[5];
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
		// a run a test left waiting is forgotten, its conversations with it, as if it expired
		TaskRuns.forget(Long.MAX_VALUE);
	}

	/**
	 * The claim task makes a travel claim of 22.00 in Fares (found by part of its name), whose tax at 10 percent is
	 * 2.00 and its amount ex tax 20.00, saves it and approves it: the run answers the tax as its output and the claim
	 * as saved, and the database holds the approved claim.
	 */
	@Test
	void theClaimTaskMakesSavesAndApprovesAClaim() throws Exception {
		String fares = category(FARES, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		tasks.put(MAKE_CLAIM, file(MAKE_CLAIM));

		Map<String, Object> done = done(run(MAKE_CLAIM, inputs("kind", TRAVEL, "category", "are", "amount", new BigDecimal("22.00"))));
		List<Map<String, Object>> saved = list(done, AgentToolNames.SAVED_KEY);
		String bizId = (String) saved.get(0).get(Bean.DOCUMENT_ID);
		AgentFixture claim = Objects.requireNonNull(AgentFixtures.retrieve(u, bizId), bizId);
		AgentFixtureCategory category = claim.getCategory();

		assertAll(() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs(done).get("tax")))), done.toString()),
					() -> assertEquals(1, saved.size(), saved.toString()),
					() -> assertEquals(KITCHEN_SINK, saved.get(0).get(AgentToolNames.MODULE_KEY)),
					() -> assertEquals(AgentFixture.DOCUMENT_NAME, saved.get(0).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(new Decimal2("22.00"), claim.getAmount()),
					() -> assertEquals(new Decimal2("20.00"), claim.getAmountExTax()),
					() -> assertEquals(new Decimal2("2.00"), claim.getAmountTax()),
					() -> assertEquals(fares, (category == null) ? null : category.getBizId()),
					() -> assertEquals(Boolean.TRUE, claim.getApproved(), "Approve ran, confirmed"));
	}

	/**
	 * The claim task's audit rows are those of the same steps made by hand through the engine's tools (new, set the
	 * kind, category and amount, save, Approve confirmed, OK), apart from {@code taskRun}: as many rows, each with the
	 * same operation, user, who acted and action, in the same order, and the same detail once ids and times are
	 * normalised. The task's rows record its run ({@code <run id> kitchensink.MakeClaim}); the hand-made ones none.
	 */
	@Test
	void theClaimTasksAuditIsThatOfTheSameStepsByHandApartFromItsRun() throws Exception {
		String fares = category(FARES, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		tasks.put(MAKE_CLAIM, file(MAKE_CLAIM));
		CustomerImpl customer = (CustomerImpl) c;
		InterceptorMetaDataImpl interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RDBMSAuditInterceptor.class.getName());
		customer.putInterceptor(interceptor);
		Map<String, Object> done;
		String byHand;
		try {
			done = done(run(MAKE_CLAIM, inputs("kind", TRAVEL, "category", "are", "amount", new BigDecimal("22.00"))));
			String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
			conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
			conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares);
			conversation = client.setOk(conversation, AgentFixture.amountPropertyName, new BigDecimal("22.00"));
			Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(conversation)));
			byHand = bizId(saved);
			conversation = c(saved);
			conversation = c(ok(client.call(AgentToolNames.ACTION,
												args(conversation, AgentToolNames.NAME_KEY, "Approve", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE))));
			ok(client.call(AgentToolNames.OK, args(conversation)));
		}
		finally {
			removeInterceptor(customer, interceptor);
		}
		String byTask = (String) list(done, AgentToolNames.SAVED_KEY).get(0).get(Bean.DOCUMENT_ID);
		String taskRun = done.get(AgentToolNames.RUN_KEY) + " " + KITCHEN_SINK + '.' + MAKE_CLAIM;
		List<List<String>> taskRows = audits(byTask);
		List<List<String>> handRows = audits(byHand);
		int taskSize = taskRows.size();
		List<String> taskRuns = new ArrayList<>(taskSize);
		int handSize = handRows.size();
		List<String> handRuns = new ArrayList<>(handSize);
		for (List<String> row : taskRows) {
			taskRuns.add(row.remove(TASK_RUN_COLUMN));
		}
		for (List<String> row : handRows) {
			handRuns.add(row.remove(TASK_RUN_COLUMN));
		}
		assertAll(() -> assertFalse(taskRows.isEmpty(), "the task's claim is audited"),
					() -> assertEquals(handRows, taskRows),
					() -> assertEquals(Collections.nCopies(taskSize, taskRun), taskRuns),
					() -> assertEquals(Collections.nCopies(handSize, "null"), handRuns));
	}

	/**
	 * A task confirmed {@code preview} or {@code human} runs up to its first committing statement and stops there: the
	 * preview answers {@code previewed} with the pending change and where it stopped, the human run asks the person
	 * once, with the run's confirmation; nothing is saved by either. A preview stops before a {@code save} as it does
	 * before an {@code ok}.
	 */
	@Test
	void aTaskConfirmedPreviewOrHumanStopsBeforeItsFirstCommit() {
		String steps = "<description>Saves a claim.</description><steps><new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"previewed\" /><ok /></steps>";
		tasks.put("Previewed", task("Previewed", "creates", "preview", steps));
		tasks.put("Confirmed", task("Confirmed", "creates", "human", steps));
		tasks.put("PreviewedSave", task("PreviewedSave", "creates", "preview",
											"<description>Saves a claim.</description><steps><new document=\"AgentFixture\" />" +
												"<set binding=\"reference\" expression=\"previewedSave\" /><save /><ok /></steps>"));

		AgentAnswer previewed = run("Previewed", Map.of());
		AgentAnswer confirmed = run("Confirmed", Map.of());
		Map<String, Object> preview = Objects.requireNonNull(previewed.result(), () -> previewed.code() + ": " + previewed.message());
		Map<String, Object> stoppedBefore = map(preview, AgentToolNames.STOPPED_BEFORE_KEY);
		Map<String, Object> waits = assertRefused(confirmed, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED);
		AgentAnswer discarded = client.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, preview.get(AgentToolNames.RUN_KEY), AgentToolNames.COMMIT_KEY, Boolean.FALSE));
		AgentAnswer previewedSave = run("PreviewedSave", Map.of());
		Map<String, Object> saveStoppedBefore = map(Objects.requireNonNull(previewedSave.result(), () -> previewedSave.code() + ": " + previewedSave.message()),
													AgentToolNames.STOPPED_BEFORE_KEY);

		assertAll(() -> assertEquals(AgentToolNames.PREVIEWED_STATUS, preview.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(Map.of(STEP, "steps[2]", DefaultTaskRunner.STATEMENT_KEY, "ok"), stoppedBefore),
					() -> assertTrue(String.valueOf(preview.get(AgentToolNames.PENDING_KEY)).contains("to=previewed"), preview.toString()),
					() -> assertNotNull(confirmed.confirmation(), "the run's confirmation"),
					() -> assertEquals("steps[2]", waits.get(STEP), waits.toString()),
					() -> assertTrue(claims("previewed").isEmpty(), "nothing saved"),
					() -> assertNotNull(discarded.result(), discarded::message),
					() -> assertEquals(Map.of(STEP, "steps[2]", DefaultTaskRunner.STATEMENT_KEY, "save"), saveStoppedBefore),
					() -> assertTrue(claims("previewedSave").isEmpty(), "nothing saved before the save"));
	}

	/**
	 * A field that a condition hides (Notes, while Show Notes is off) is refused {@code invisible} inside the run, as a
	 * field on no widget of the view is a validation problem (D-C): the run fails {@code taskFailed}
	 * at that step, the steps after it do not run, and {@code onFailure} runs with the failure's code.
	 */
	@Test
	void aHiddenFieldFailsTheRunAndOnFailureRuns() {
		assertStepRefused("<set binding=\"notes\" expression=\"X\" />", Map.of(), "invisible");
	}

	/**
	 * A disabled field is refused {@code disabled} inside the run.
	 */
	@Test
	void aDisabledFieldFailsTheRun() {
		assertStepRefused("<set binding=\"amountTax\" expression=\"{el:Decimal2('1')}\" />", Map.of(), "disabled");
	}

	/**
	 * An action the view does not offer (Approve, with no category) is refused {@code actionNotOffered} inside the run.
	 */
	@Test
	void anActionNotOfferedFailsTheRun() {
		assertStepRefused("<action name=\"Approve\" confirmed=\"true\" />", Map.of(), AgentRefusal.ACTION_NOT_OFFERED);
	}

	/**
	 * A lookup value the lookup does not offer (an office category on a travel claim) is refused {@code notOffered}
	 * inside the run.
	 */
	@Test
	void aLookupValueNotOfferedFailsTheRun() {
		String office = category("Stationery", AgentFixtureCategory.Kind.office, true, true).getBizId();
		assertStepRefused("<set binding=\"kind\" expression=\"Travel\" /><set binding=\"category\" expression=\"{el:office}\" />",
							Map.of("office", office),
							AgentRefusal.NOT_OFFERED);
	}

	/**
	 * A document the caller has no permission on ({@code admin.Contact}) is refused {@code security} inside the run.
	 */
	@Test
	void aDocumentTheCallerCannotOpenFailsTheRun() {
		assertStepRefused("<new module=\"admin\" document=\"Contact\" />",
							"<set binding=\"name\" expression=\"later\" /><ok />",
							Map.of(),
							AgentRefusal.SECURITY);
	}

	/**
	 * A record the caller may open but not create (a user whose only permission on the claim is to read it in the
	 * customer) is refused {@code security} when the run saves it, at its {@code ok}: nothing is saved and the claim is
	 * closed.
	 */
	@Test
	void aRecordTheCallerCannotCreateFailsTheRunAtItsSave() {
		AgentConversationClient reader = new AgentConversationClient(u, agentUser(AGENT_USER));
		AgentFixtures.permit(reader.principal().user(), AgentFixture.DOCUMENT_NAME, DocumentPermission._R__C);
		tasks.put("Unsaved", task("Unsaved", "creates", null, """
				<description>Saves a claim the caller cannot create.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="Unsaved" />
					<ok />
				</steps>
				"""));
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".Unsaved");
		arguments.put(AgentToolNames.INPUTS_KEY, Map.of());

		Map<String, Object> detail = assertRefused(reader.call(AgentToolNames.RUN_TASK, arguments), TASK_FAILED);
		Map<String, Object> cause = map(detail, CAUSE);
		int open = openConversations(reader.principal().key());

		assertAll(() -> assertEquals(AgentRefusal.SECURITY, cause.get(CODE), detail.toString()),
					() -> assertEquals("steps[2]", detail.get(STEP), detail.toString()),
					() -> assertEquals("ok", detail.get(DefaultTaskRunner.STATEMENT_KEY), detail.toString()),
					() -> assertTrue(claims("Unsaved").isEmpty(), "nothing is saved"),
					() -> assertEquals(0, open, "the claim is closed"));
	}

	/**
	 * Runs a task that opens a new claim, takes a step that is refused, then would save a claim with the reference
	 * {@value #LATER}, and records its failure in {@code onFailure}; asserts the run failed at that step with the inner
	 * code, no later step ran, {@code onFailure} ran with the code, and no conversation of the run is left open.
	 */
	private void assertStepRefused(String refusedSteps, Map<String, Object> inputs, String innerCode) {
		assertStepRefused(refusedSteps, LATER_STEPS, inputs, innerCode);
	}

	/**
	 * As {@link #assertStepRefused(String, Map, String)}, with the steps after the refused one, for a refused step
	 * that leaves another document current.
	 */
	private void assertStepRefused(String refusedSteps, String laterSteps, Map<String, Object> inputs, String innerCode) {
		StringBuilder declared = new StringBuilder("<description>Takes a step that is refused.</description>");
		if (! inputs.isEmpty()) {
			declared.append("<inputs>");
			for (String name : inputs.keySet()) {
				declared.append("<input name=\"").append(name).append("\" type=\"text\" />");
			}
			declared.append("</inputs>");
		}
		tasks.put("Refused", task("Refused", "updates", null,
									declared + "<steps><new document=\"AgentFixture\" />" + refusedSteps + laterSteps + "</steps>" + RECORD_FAILURE));

		Map<String, Object> detail = assertRefused(run("Refused", inputs), TASK_FAILED);
		Map<String, Object> cause = map(detail, CAUSE);
		int open = openConversations(client.principal().key());

		assertAll(() -> assertEquals(innerCode, cause.get(CODE), detail.toString()),
					() -> assertEquals(0, open, "no conversation of the run is left open"),
					() -> assertTrue(((String) detail.get(STEP)).startsWith("steps["), detail.toString()),
					() -> assertNotNull(detail.get(AgentToolNames.RUN_KEY), "the detail names the run"),
					() -> assertTrue(claims(LATER).isEmpty(), "no step after the refused one ran"),
					() -> assertEquals(1, claims(innerCode).size(), "onFailure ran, with failureCode"));
	}

	/**
	 * A hold met inside a run (a delete, which needs the person) by a Java task fails the run {@code taskFailed} with
	 * the hold inside and no confirmation attached, so no transport asks a person, and its conversations cancelled; a
	 * task's {@code delete} statement needs {@code confirm="human"}, whose run stops before the delete and asks the
	 * person for the run's confirmation, under the runner's own id. The claim is not deleted.
	 */
	@Test
	void aHoldInsideARunFailsWithNothingAttached() {
		String bizId = claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		tasks.put("Deleting", task("Deleting", "reads", null,
									"<description>Deletes a claim.</description><inputs><input name=\"claim\" type=\"text\" /></inputs>" +
										"<java className=\"" + DeletingTask.class.getName() + "\" />"));
		tasks.put("DeleteStep", task("DeleteStep", "deletes", "human", """
				<description>Deletes a claim by its statement.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<steps>
					<open document="AgentFixture" bizId="{el:claim}" />
					<delete confirmed="true" />
				</steps>
				"""));

		AgentAnswer answer = run("Deleting", Map.of("claim", bizId));
		Map<String, Object> cause = map(assertRefused(answer, TASK_FAILED), CAUSE);
		String key = client.principal().key();
		int open = openConversations(key);
		AgentAnswer stepAnswer = run("DeleteStep", Map.of("claim", bizId));

		assertAll(() -> assertEquals(AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, cause.get(CODE), cause.toString()),
					() -> assertNull(answer.confirmation(), "no confirmation attached"),
					() -> assertNull(answer.question()),
					() -> assertRefused(stepAnswer, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED),
					() -> assertTrue(EXT.getTaskRunner().isRunWait(key, Objects.requireNonNull(stepAnswer.confirmation()).id()),
										"the runner keeps the run's confirmation"),
					() -> assertEquals(0, open, "the run's conversations are cancelled"),
					() -> assertNotNull(AgentFixtures.retrieve(u, bizId), "the claim is not deleted"));
	}

	/**
	 * A question application code asks inside a run (with the request's dialogs, as a live call has them) suspends the
	 * run: it answers {@code questionPending} with the question under the runner's own id, which the runner keeps, and
	 * {@code asked}; the run's conversation stays open, and {@code onFailure} has not run. The agent's answer resumes it:
	 * the action runs again with the answer, and the run is done.
	 */
	@Test
	void aQuestionInsideARunWaitsUnderTheRunnersId() {
		tasks.put("Asking", task("Asking", "updates", null,
									"<description>Runs an action that asks.</description><steps><new document=\"DialogsFixture\" /><action name=\"AskOnce\" /></steps>" +
										RECORD_FAILURE));

		DialogsStaticSingleton.setDefault();
		WebContainer.setHttpServletRequestResponse(new MockHttpServletRequest("POST", "/mcp"), new MockHttpServletResponse());
		AgentAnswer answer;
		try {
			answer = run("Asking", Map.of());
		}
		finally {
			WebContainer.clear();
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> detail = assertRefused(answer, AgentAnswer.QUESTION_PENDING);
		Map<String, Object> pending = map(detail, AgentRefusal.PENDING_QUESTION_KEY);
		AgentQuestion question = Objects.requireNonNull(answer.question(), "the question");
		String key = client.principal().key();
		int open = openConversations(key);
		String questionId = question.id();
		boolean kept = EXT.getTaskRunner().isRunWait(key, questionId);
		AgentAnswer resumed;
		DialogsStaticSingleton.setDefault();
		WebContainer.setHttpServletRequestResponse(new MockHttpServletRequest("POST", "/mcp"), new MockHttpServletResponse());
		try {
			resumed = client.call(AgentToolNames.ANSWER, Map.of(AgentToolNames.ID_KEY, questionId, AgentToolNames.CODE_KEY, "OK"));
		}
		finally {
			WebContainer.clear();
			DialogsStaticSingleton.set(new TestDialogs());
		}

		assertAll(() -> assertEquals(questionId, pending.get(AgentToolNames.ID_KEY), pending.toString()),
					() -> assertEquals(Boolean.TRUE, detail.get(AgentRefusal.ASKED_KEY)),
					() -> assertNotNull(detail.get(AgentToolNames.RUN_KEY), detail.toString()),
					() -> assertNull(answer.confirmation()),
					() -> assertTrue(kept, "the runner keeps the question"),
					() -> assertEquals(1, open, "the run's conversation stays open while it waits"),
					() -> assertTrue(claims(AgentAnswer.QUESTION_PENDING).isEmpty(), "onFailure did not run"),
					() -> done(resumed),
					() -> assertEquals(0, openConversations(key), "the run's conversations are cancelled once it ends"));
	}

	/**
	 * The grid statements, in one task on the agent grid fixture: rows added and named, one zoomed into and read, one
	 * removed, one selected; an inline line added and its cell set; {@code forEach} over a collection input and over
	 * the grid's rows; {@code if} with {@code then}; then {@code save} and {@code ok}. The record holds what the steps
	 * did, and the output is the first row's name.
	 */
	@Test
	@SuppressWarnings("java:S5961") // one task's every statement, each checked
	void everyGridStatementRunsInOneTask() {
		tasks.put("Grid", task("Grid", "creates", null, """
				<description>Fills in a grid fixture.</description>
				<inputs>
					<input name="extra" document="AgentGridFixture" attribute="rows" max="3">
						<input name="name" attribute="name" />
					</input>
					<input name="amount" type="decimal2" />
					<input name="keep" type="bool" />
				</inputs>
				<outputs>
					<output name="firstName" document="AgentGridFixtureRow" attribute="name" />
				</outputs>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="Grid" />
					<add binding="rows" variable="first" />
					<set binding="name" expression="First" />
					<zoomOut />
					<add binding="rows" variable="second" />
					<set binding="name" expression="Second" />
					<zoomOut />
					<forEach input="extra" var="item">
						<add binding="rows" />
						<set binding="name" expression="Extra" />
						<zoomOut />
					</forEach>
					<zoomIn binding="rows" row="{el:first}" />
					<get binding="name" variable="firstName" />
					<zoomOut />
					<remove binding="rows" row="{el:second}" />
					<select binding="rows" row="{el:first}" />
					<add binding="lines" variable="line" />
					<set grid="lines" row="{el:line}" binding="name" expression="Line" />
					<forEach binding="rows" var="row">
						<zoomIn binding="rows" row="{el:row}" />
						<set binding="amount" expression="{el:amount}" />
						<zoomOut />
					</forEach>
					<if condition="{el:keep}">
						<then><save /></then>
						<else><fail message="not kept" /></else>
					</if>
					<ok />
				</steps>
				"""));

		Map<String, Object> done = done(run("Grid", inputs("extra", List.of(Map.of("name", "One"), Map.of("name", "Two")),
																"amount", new BigDecimal("3.50"),
																"keep", Boolean.TRUE)));
		List<Map<String, Object>> saved = list(done, AgentToolNames.SAVED_KEY);
		String bizId = (String) saved.get(0).get(Bean.DOCUMENT_ID);
		AgentGridFixture grid = gridFixture(bizId);
		List<AgentGridFixtureRow> rows = grid.getRows();
		List<String> names = new ArrayList<>();
		for (AgentGridFixtureRow row : rows) {
			names.add(row.getName());
		}

		assertAll(() -> assertEquals("First", outputs(done).get("firstName")),
					() -> assertEquals(1, saved.size(), "saved once, though saved and then ok'd"),
					() -> assertEquals("Grid", grid.getName()),
					() -> assertEquals(List.of("First", "Extra", "Extra"), names, "the second row removed"),
					() -> assertTrue(rows.stream().allMatch(row -> new Decimal2("3.50").equals(row.getAmount())), "forEach over the rows set each amount"),
					() -> assertEquals(rows.get(0).getBizId(), grid.getSelectedRowId(), "the first row selected"),
					() -> assertEquals(1, grid.getLines().size()),
					() -> assertEquals("Line", grid.getLines().get(0).getName(), "the inline cell set"));
	}

	/**
	 * {@code if}'s {@code else} and {@code fail}: a run told not to keep its record fails {@code taskFailed} at the
	 * {@code fail}, inner code {@code fail}, with its message; nothing is saved.
	 */
	@Test
	void failEndsTheRunWithItsMessage() {
		tasks.put("Failing", task("Failing", "creates", null, """
				<description>Fails unless told to keep.</description>
				<inputs><input name="keep" type="bool" /></inputs>
				<steps>
					<new document="AgentFixture" />
					<if condition="{el:keep}">
						<then><ok /></then>
						<else><fail message="Not kept" /></else>
					</if>
				</steps>
				"""));

		Map<String, Object> detail = assertRefused(run("Failing", Map.of("keep", Boolean.FALSE)), TASK_FAILED);
		Map<String, Object> cause = map(detail, CAUSE);

		assertAll(() -> assertEquals(DefaultTaskRunner.FAIL_CODE, cause.get(CODE)),
					() -> assertEquals("Not kept", cause.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals("steps[1].else[0]", detail.get(STEP)),
					() -> assertEquals("fail", detail.get(DefaultTaskRunner.STATEMENT_KEY)));
	}

	/**
	 * A chain after parentheses reads the view's field of its binding in a run, as it validates: on the user
	 * dashboard, whose view shows {@code currentUser.contact.name}, <code>(bean).currentUser.contact.name</code> reads
	 * the same name as the chain without them. <code>(bean.currentUser.contact).name</code> reads the group first, as
	 * EL does, and the view shows no {@code currentUser.contact}, so the task does not validate and never runs. The
	 * agent's user is a basic user too, who may open the dashboard.
	 */
	@Test
	void aChainAfterParenthesesReadsTheViewsField() {
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV, "admin.BasicUser"));
		tasks.put("Parenthesised", task("Parenthesised", "reads", null, """
				<description>Reads the user's name after parentheses.</description>
				<steps>
					<new module="admin" document="UserDashboard" />
					<if condition="{el:not empty (bean).currentUser.contact.name and (bean).currentUser.contact.name == bean.currentUser.contact.name}">
						<then><cancel /></then>
						<else><fail message="Not read" /></else>
					</if>
				</steps>
				"""));
		tasks.put("Grouped", task("Grouped", "reads", null, """
				<description>Reads the user's name through a group the view does not show.</description>
				<steps>
					<new module="admin" document="UserDashboard" />
					<if condition="{el:not empty (bean.currentUser.contact).name}">
						<then><cancel /></then>
						<else><fail message="Not read" /></else>
					</if>
				</steps>
				"""));

		assertAll(() -> done(run("Parenthesised", Map.of())),
					() -> assertRefused(run("Grouped", Map.of()), DefaultTaskRunner.TASK_INVALID));
	}

	/**
	 * {@code open} by an input bizId, {@code get}, {@code cancel}, and {@code call} with its {@code with} and
	 * {@code result}: the caller's output is what the called task read.
	 */
	@Test
	void openGetCancelAndCallRunAcrossTasks() {
		AgentFixture claim = claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true));
		tasks.put("Reopen", task("Reopen", "reads", null, """
				<description>Reads a claim's amount.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<outputs><output name="amount" type="decimal2" /></outputs>
				<steps>
					<open document="AgentFixture" bizId="{el:claim}" />
					<get binding="amount" variable="amount" />
					<cancel />
				</steps>
				"""));
		tasks.put("Caller", task("Caller", "reads", null, """
				<description>Calls Reopen.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<outputs><output name="claimAmount" type="decimal2" /></outputs>
				<steps>
					<call task="Reopen">
						<with input="claim" expression="{el:claim}" />
						<result output="amount" variable="claimAmount" />
					</call>
				</steps>
				"""));

		Map<String, Object> done = done(run("Caller", Map.of("claim", claim.getBizId())));

		assertAll(() -> assertEquals(0, new BigDecimal("22.00").compareTo(new BigDecimal(String.valueOf(outputs(done).get("claimAmount")))), done.toString()),
					() -> assertTrue(list(done, AgentToolNames.SAVED_KEY).isEmpty(), "nothing saved"));
	}

	/**
	 * {@code find} over a list (the categories' document list, which the menu offers) with a {@code where}: exactly
	 * one row sets the variable; none fails {@code noMatch}; several ask which one, each candidate's bizId as a code
	 * and its description as the label, and the agent's {@code answer} without {@code c} goes on with the chosen one.
	 */
	@Test
	void findOverAListSetsOneRowOrFails() {
		String fares = category(FARES, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		category("Taxi Fares", AgentFixtureCategory.Kind.travel, true, true);
		tasks.put("Listed", task("Listed", "reads", null, """
				<description>Finds a category by its name.</description>
				<inputs><input name="name" type="text" /></inputs>
				<outputs><output name="category" type="text" /></outputs>
				<steps>
					<find document="AgentFixtureCategory" variable="category">
						<where column="name" op="contains" expression="{el:name}" />
					</find>
				</steps>
				"""));

		Map<String, Object> one = done(run("Listed", Map.of("name", "Taxi")));
		Map<String, Object> none = map(assertRefused(run("Listed", Map.of("name", "Nothing")), TASK_FAILED), CAUSE);
		AgentAnswer several = run("Listed", Map.of("name", FARES));
		Map<String, Object> asked = assertRefused(several, AgentAnswer.QUESTION_PENDING);
		AgentQuestion question = Objects.requireNonNull(several.question(), "the run's question");
		Map<String, Object> chosen = done(client.call(AgentToolNames.ANSWER, Map.of(AgentToolNames.ID_KEY, question.id(), AgentToolNames.CODE_KEY, fares)));

		assertAll(() -> assertNotNull(outputs(one).get("category")),
					() -> assertNotEquals(fares, outputs(one).get("category"), "Taxi Fares, not Fares"),
					() -> assertEquals(DefaultTaskRunner.NO_MATCH, none.get(CODE)),
					() -> assertEquals(2, question.options().size(), question.toString()),
					() -> assertTrue(question.buttons().contains(fares), question.toString()),
					() -> assertTrue(question.options().stream().anyMatch(option -> "Taxi Fares".equals(option.label())), question.toString()),
					() -> assertTrue(question.aborts().isEmpty(), "every candidate goes on"),
					() -> assertNotNull(asked.get(AgentToolNames.RUN_KEY), asked.toString()),
					() -> assertEquals(fares, outputs(chosen).get("category"), chosen.toString()));
	}

	/**
	 * A {@code where} of {@code null} or {@code notNull} takes no value: a category with a tax rate is found by
	 * {@code notNull} on it, and not by {@code null}.
	 */
	@Test
	void aWhereOfNullOrNotNullTakesNoValue() {
		String name = "Rated " + System.nanoTime();
		String bizId = category(name, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		for (String op : List.of("notNull", "null")) {
			tasks.put("Rated" + op, task("Rated" + op, "reads", null, """
					<description>Finds a category by its name and whether it has a tax rate.</description>
					<inputs><input name="name" type="text" /></inputs>
					<outputs><output name="category" type="text" /></outputs>
					<steps>
						<find document="AgentFixtureCategory" variable="category">
							<where column="name" op="equals" expression="{el:name}" />
							<where column="taxRate" op="%s" />
						</find>
					</steps>
					""".formatted(op)));
		}

		Map<String, Object> rated = done(run("RatednotNull", Map.of("name", name)));
		Map<String, Object> unrated = map(assertRefused(run("Ratednull", Map.of("name", name)), TASK_FAILED), CAUSE);

		assertAll(() -> assertEquals(bizId, outputs(rated).get("category")),
					() -> assertEquals(DefaultTaskRunner.NO_MATCH, unrated.get(CODE)));
	}

	/**
	 * A lookup {@code find} that matches nothing fails {@code noMatch}; one that matches more than 20 fails
	 * {@code tooMany}.
	 */
	@Test
	void findOnALookupFailsForNoneOrTooMany() {
		for (int i = 0; i <= TaskInterpreter.MAX_CANDIDATES; i++) {
			category("Bus " + i, AgentFixtureCategory.Kind.travel, true, true);
		}
		tasks.put(MAKE_CLAIM, task(MAKE_CLAIM, "reads", null, """
				<description>Finds a category through the claim's lookup.</description>
				<inputs><input name="text" type="text" /></inputs>
				<steps>
					<new document="AgentFixture" />
					<set binding="kind" expression="Travel" />
					<find binding="category" search="{el:text}" variable="category" />
				</steps>
				"""));

		Map<String, Object> none = map(assertRefused(run(MAKE_CLAIM, Map.of("text", "Ferry")), TASK_FAILED), CAUSE);
		Map<String, Object> many = map(assertRefused(run(MAKE_CLAIM, Map.of("text", "Bus")), TASK_FAILED), CAUSE);

		assertAll(() -> assertEquals(DefaultTaskRunner.NO_MATCH, none.get(CODE)),
					() -> assertEquals(DefaultTaskRunner.TOO_MANY, many.get(CODE)));
	}

	/**
	 * A content input is set through {@code attach}, and a content output answers the file as {@code get} reads it from
	 * the upload fixture: its name, content type and size, never its bytes.
	 */
	@Test
	void aContentInputIsAttached() {
		Class<? extends AbstractContentManager> originalContentManager = AbstractContentManager.IMPLEMENTATION_CLASS;
		boolean originalFileStorage = UtilImpl.CONTENT_FILE_STORAGE;
		AbstractContentManager.IMPLEMENTATION_CLASS = FileSystemContentManager.class;
		UtilImpl.CONTENT_FILE_STORAGE = true;
		try {
			tasks.put("Upload", task("Upload", "creates", null, """
					<description>Attaches a file to an upload and reads it back.</description>
					<inputs><input name="receipt" type="content" /></inputs>
					<outputs><output name="attached" type="content" /></outputs>
					<steps>
						<new document="UploadFixture" />
						<set binding="contentLinkNone" expression="{el:receipt}" />
						<get binding="contentLinkNone" variable="attached" />
						<cancel />
					</steps>
					"""));
			Map<String, Object> receipt = Map.of("fileName", "receipt.txt",
													"contentType", "text/plain",
													"base64", Base64.getEncoder().encodeToString("A receipt".getBytes()));

			Map<String, Object> outputs = outputs(done(run("Upload", Map.of("receipt", receipt))));

			Map<String, Object> file = Map.of("fileName", "receipt.txt", "contentType", "text/plain", "size", Long.valueOf(9));
			assertEquals(file, outputs.get("attached"), "the stored file, without its bytes");
		}
		finally {
			AbstractContentManager.IMPLEMENTATION_CLASS = originalContentManager;
			UtilImpl.CONTENT_FILE_STORAGE = originalFileStorage;
		}
	}

	/**
	 * The kitchen sink's Java task runs each of its steps through the task context: the tax of 22.00 is 2.00 and
	 * nothing is saved; told to set a field that is not on the view, the guard refuses it and the run fails
	 * {@code taskFailed} with {@code notOnView} at its Java body.
	 */
	@Test
	void theJavaTaskRunsThroughTheGuard() throws Exception {
		tasks.put(JAVA_CLAIM, file(JAVA_CLAIM));

		Map<String, Object> done = done(run(JAVA_CLAIM, inputs("amount", new BigDecimal("22.00"))));
		Map<String, Object> refused = assertRefused(run(JAVA_CLAIM, inputs("amount", new BigDecimal("22.00"), "probeHidden", Boolean.TRUE)), TASK_FAILED);

		assertAll(() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs(done).get("tax")))), done.toString()),
					() -> assertTrue(list(done, AgentToolNames.SAVED_KEY).isEmpty()),
					() -> assertEquals(NOT_ON_VIEW, map(refused, CAUSE).get(CODE), refused.toString()),
					() -> assertEquals(TaskInterpreter.JAVA, refused.get(STEP)));
	}

	/**
	 * A Java task may not call {@code runTask}, nor any other tool a task may not reach ({@code endTask},
	 * {@code draftTask}, {@code answer}, {@code searchTasks}, {@code describeTask}): each call is refused
	 * {@code unsupported} by the Java task's context, before any tool is looked up, and the run fails.
	 */
	@Test
	void aJavaTaskCannotRunATask() {
		tasks.put("Reentrant", task("Reentrant", "reads", null,
									"<description>Calls a tool it names.</description><inputs><input name=\"tool\" type=\"text\" required=\"true\" /></inputs>" +
										"<java className=\"" + ReentrantTask.class.getName() + "\" />"));
		List<String> tools = List.of(AgentToolNames.RUN_TASK,
										AgentToolNames.END_TASK,
										AgentToolNames.DRAFT_TASK,
										AgentToolNames.ANSWER,
										AgentToolNames.SEARCH_TASKS,
										AgentToolNames.DESCRIBE_TASK);
		List<Map<String, Object>> causes = new ArrayList<>();
		for (String tool : tools) {
			causes.add(map(assertRefused(run("Reentrant", Map.of("tool", tool)), TASK_FAILED), CAUSE));
		}

		List<Executable> checks = new ArrayList<>();
		for (int i = 0, l = tools.size(); i < l; i++) {
			Map<String, Object> cause = causes.get(i);
			String message = "A Java task cannot call " + tools.get(i);
			checks.add(() -> assertEquals(List.of(AgentRefusal.UNSUPPORTED, message), List.of(cause.get(CODE), cause.get(AgentToolNames.MESSAGE_KEY)), cause.toString()));
		}

		assertAll(checks);
	}

	/**
	 * A task the caller may not see (one whose role they do not hold, or whose first document they cannot open) is
	 * {@code notFound} to {@code runTask} too, for a token that may run tasks.
	 */
	@Test
	void aTaskTheCallerCannotSeeIsNotFoundToARun() {
		tasks.put("OtherRole", task("OtherRole", "creates", null,
									"<description>Needs a role no one holds.</description><roles><role name=\"nobody\" /></roles>" +
										"<steps><new document=\"AgentFixture\" /><cancel /></steps>"));
		tasks.put("Unopenable", task("Unopenable", "creates", null,
										"<description>Opens what the user cannot.</description><steps><new module=\"admin\" document=\"Contact\" /><cancel /></steps>"));

		AgentAnswer otherRole = run("OtherRole", Map.of());
		AgentAnswer unopenable = run("Unopenable", Map.of());

		assertAll(() -> assertRefused(otherRole, AgentRefusal.NOT_FOUND),
					() -> assertEquals("There is no task kitchensink.OtherRole", otherRole.message()),
					() -> assertRefused(unopenable, AgentRefusal.NOT_FOUND));
	}

	/**
	 * Each limit of the budget answers {@code taskLimit} naming the setting, with no {@code onFailure} run: steps,
	 * iterations (the setting and a {@code forEach}'s own max), seconds, depth, open conversations and steps a minute.
	 */
	@Test
	void eachLimitAnswersTaskLimit() {
		tasks.put("Steps", task("Steps", "creates", null,
								"<description>Takes three steps.</description><steps><new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"a\" /><set binding=\"reference\" expression=\"b\" /></steps>" + RECORD_FAILURE));
		tasks.put("Loop", task("Loop", "creates", null, """
				<description>Loops over its rows.</description>
				<inputs>
					<input name="extra" document="AgentGridFixture" attribute="rows"><input name="name" attribute="name" /></input>
				</inputs>
				<steps>
					<new document="AgentGridFixture" />
					<forEach input="extra" var="item" max="2"><set binding="name" expression="x" /></forEach>
				</steps>
				"""));
		for (int i = 1; i <= 3; i++) {
			tasks.put("Deep" + i, task("Deep" + i, "reads", null, "<description>Calls the next.</description><steps><call task=\"Deep" + (i + 1) + "\" /></steps>"));
		}
		tasks.put("Deep4", task("Deep4", "reads", null, "<description>Calls nothing.</description><steps><new document=\"AgentFixture\" /></steps>"));
		tasks.put("Two", task("Two", "creates", null,
								"<description>Opens two records.</description><steps><new document=\"AgentFixture\" /><new document=\"AgentFixture\" /></steps>"));
		List<Map<String, Object>> three = List.of(Map.of("name", "a"), Map.of("name", "b"), Map.of("name", "c"));

		UtilImpl.AGENT_TASK_MAX_STEPS = 2;
		AgentAnswer steps = run("Steps", Map.of());
		UtilImpl.AGENT_TASK_MAX_STEPS = 500;
		AgentAnswer ownMax = run("Loop", Map.of("extra", three));
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = 1;
		AgentAnswer iterations = run("Loop", Map.of("extra", List.of(Map.of("name", "a"), Map.of("name", "b"))));
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = 200;
		UtilImpl.AGENT_TASK_MAX_DEPTH = 2;
		AgentAnswer depth = run("Deep1", Map.of());
		UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS = 1;
		AgentAnswer open = run("Two", Map.of());
		UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS = 10;
		// a deadline already passed: no run can be made to take a second without a pause
		UtilImpl.AGENT_TASK_MAX_SECONDS = -1;
		AgentAnswer seconds = run("Two", Map.of());
		UtilImpl.AGENT_TASK_MAX_SECONDS = 60;
		UtilImpl.AGENT_TASK_STEPS_PER_MINUTE = 2;
		AgentAnswer perMinute = run("Steps", Map.of());

		assertAll(() -> assertLimit(steps, TaskCaller.MAX_STEPS, 2),
					() -> assertLimit(ownMax, TaskCaller.MAX_ITERATIONS, 2),
					() -> assertLimit(iterations, TaskCaller.MAX_ITERATIONS, 1),
					() -> assertLimit(depth, TaskCaller.MAX_DEPTH, 2),
					() -> assertLimit(open, TaskCaller.MAX_OPEN_CONVERSATIONS, 1),
					() -> assertLimit(seconds, TaskCaller.MAX_SECONDS, -1),
					() -> assertLimit(perMinute, TaskCaller.STEPS_PER_MINUTE, 2),
					() -> assertTrue(claims(TASK_LIMIT).isEmpty(), "no onFailure after a limit"));
	}

	/**
	 * Asserts a run was refused {@code taskLimit} for a setting at a value.
	 */
	private static void assertLimit(AgentAnswer answer, String limit, int value) {
		Map<String, Object> detail = assertRefused(answer, TASK_LIMIT);
		assertEquals(limit, detail.get(LIMIT), detail.toString());
		assertEquals(Integer.valueOf(value), detail.get(AgentToolNames.VALUE_KEY), detail.toString());
	}

	/**
	 * The inputs are checked before any step: an unknown input and a missing required one are {@code badRequest}, a
	 * collection over its max is {@code badRequest}, a value of the wrong type and a content input that is not a file
	 * are {@code typeMismatch}, a default that is not of its type is {@code taskInvalid}; and an unknown task is
	 * {@code notFound}.
	 */
	@Test
	void theInputsAreCheckedBeforeAnyStep() {
		tasks.put("Typed", task("Typed", "creates", null, """
				<description>Takes typed inputs.</description>
				<inputs>
					<input name="quantity" type="integer" required="true" />
					<input name="file" type="content" required="false" />
					<input name="rows" document="AgentGridFixture" attribute="rows" max="1" required="false"><input name="name" attribute="name" /></input>
				</inputs>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="typed" />
					<ok />
				</steps>
				"""));
		tasks.put("Defaulted", task("Defaulted", "reads", null,
									"<description>Has a bad default.</description><inputs><input name=\"quantity\" type=\"integer\" default=\"many\" /></inputs><steps><new document=\"AgentFixture\" /></steps>"));
		Long one = Long.valueOf(1);

		assertAll(() -> assertRefused(run("Typed", Map.of("quantity", one, "other", "x")), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(run("Typed", Map.of()), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(run("Typed", Map.of("quantity", one, "rows", List.of(Map.of("name", "a"), Map.of("name", "b")))), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(run("Typed", Map.of("quantity", "one")), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(run("Typed", Map.of("quantity", one, "file", "receipt.txt")), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(run("Typed", Map.of("quantity", one, "rows", List.of("a"))), AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(run("Defaulted", Map.of()), DefaultTaskRunner.TASK_INVALID),
					() -> assertRefused(run("Nothing", Map.of()), AgentRefusal.NOT_FOUND),
					() -> assertTrue(claims("typed").isEmpty(), "no step ran"));
	}

	/**
	 * An expression the validator types but the run cannot evaluate (a field the view hides) is
	 * {@code taskExpression}, and so is a condition that is neither true nor false at run (a flag not yet set) and a
	 * value that cannot be given for its field (a decimal with more places than the field keeps); {@code onFailure}
	 * runs after one.
	 */
	@Test
	void aFailedExpressionAnswersTaskExpression() {
		tasks.put("Expression", task("Expression", "creates", null, """
				<description>Evaluates an expression.</description>
				<steps>
					<new document="AgentFixture" />
					<if condition="{el:bean.flagged}"><then><set binding="reference" expression="flagged" /></then></if>
				</steps>
				""" + RECORD_FAILURE));
		tasks.put("Scaled", task("Scaled", "creates", null, """
				<description>Sets an amount with too many places.</description>
				<inputs><input name="number" type="decimal5" /></inputs>
				<steps>
					<new document="AgentFixture" />
					<set binding="amount" expression="{el:number}" />
				</steps>
				"""));
		tasks.put("Unevaluated", task("Unevaluated", "creates", null, """
				<description>Evaluates what the expressions cannot.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="{el:bean.internalCode}" />
				</steps>
				"""));

		Map<String, Object> condition = assertRefused(run("Expression", Map.of()), DefaultTaskRunner.TASK_EXPRESSION);

		Map<String, Object> scaled = assertRefused(run("Scaled", Map.of("number", new BigDecimal("1.23456"))), DefaultTaskRunner.TASK_EXPRESSION);
		Map<String, Object> unevaluated = assertRefused(run("Unevaluated", Map.of()), DefaultTaskRunner.TASK_EXPRESSION);

		assertAll(() -> assertEquals("steps[1]", condition.get(STEP), condition.toString()),
					() -> assertEquals("if", condition.get(DefaultTaskRunner.STATEMENT_KEY)),
					() -> assertEquals(1, claims(DefaultTaskRunner.TASK_EXPRESSION).size(), "onFailure ran with failureCode taskExpression"),
					() -> assertEquals("steps[1]", scaled.get(STEP), scaled.toString()),
					() -> assertEquals("set", unevaluated.get(DefaultTaskRunner.STATEMENT_KEY), unevaluated.toString()));
	}

	/**
	 * {@code onFailure} that fails itself answers {@code taskFailed} with the first failure and the second under
	 * {@code cleanup}.
	 */
	@Test
	void aFailureInOnFailureAnswersBoth() {
		tasks.put("Cleanup", task("Cleanup", "creates", null, """
				<description>Fails, then fails again.</description>
				<steps><new document="AgentFixture" /><fail message="first" /></steps>
				<onFailure><fail message="second" /></onFailure>
				"""));

		Map<String, Object> detail = assertRefused(run("Cleanup", Map.of()), TASK_FAILED);
		Map<String, Object> cleanup = map(detail, DefaultTaskRunner.CLEANUP_KEY);

		assertAll(() -> assertEquals("first", map(detail, CAUSE).get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals(TASK_FAILED, cleanup.get(CODE)),
					() -> assertEquals("onFailure[0]", cleanup.get(STEP)),
					() -> assertEquals("second", map(cleanup, CAUSE).get(AgentToolNames.MESSAGE_KEY)));
	}

	/**
	 * A {@code call} of a task that does not exist makes the caller invalid ({@code taskInvalid}, problem {@code call});
	 * one the caller may not see at run (a role they do not hold), one that does not validate, and one confirmed other
	 * than none fail the call step, {@code notFound}, {@code taskInvalid} and {@code unsupported}.
	 */
	@Test
	void aCallOfAnUnknownHiddenInvalidOrConfirmedTaskFails() {
		tasks.put("CallsNothing", task("CallsNothing", "reads", null, "<description>Calls nothing.</description><steps><call task=\"Nothing\" /></steps>"));
		tasks.put("Hidden", task("Hidden", "reads", null, """
				<description>Needs a role the caller does not hold.</description>
				<roles><role name="admin.SecurityAdministrator" /></roles>
				<steps><new document="AgentFixture" /><cancel /></steps>
				"""));
		tasks.put("CallsHidden", task("CallsHidden", "reads", null, "<description>Calls a hidden task.</description><steps><call task=\"Hidden\" /></steps>"));
		tasks.put("Broken", task("Broken", "reads", null, """
				<description>Sets what the claim does not have.</description>
				<steps><new document="AgentFixture" /><set binding="noSuchBinding" expression="x" /><cancel /></steps>
				"""));
		tasks.put("CallsBroken", task("CallsBroken", "reads", null, "<description>Calls a broken task.</description><steps><call task=\"Broken\" /></steps>"));
		tasks.put("Previewed", task("Previewed", "reads", "preview", "<description>Previewed.</description><steps><new document=\"AgentFixture\" /></steps>"));
		tasks.put("CallsPreviewed", task("CallsPreviewed", "reads", null,
										"<description>Calls a previewed task.</description><steps><call task=\"kitchensink.Previewed\" /></steps>"));

		Map<String, Object> nothing = assertRefused(run("CallsNothing", Map.of()), DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> hidden = assertRefused(run("CallsHidden", Map.of()), TASK_FAILED);
		Map<String, Object> broken = assertRefused(run("CallsBroken", Map.of()), TASK_FAILED);
		Map<String, Object> previewed = assertRefused(run("CallsPreviewed", Map.of()), TASK_FAILED);

		assertAll(() -> assertEquals("call", problems(nothing).get(0).get(CODE), nothing.toString()),
					() -> assertEquals(AgentRefusal.NOT_FOUND, map(hidden, CAUSE).get(CODE), hidden.toString()),
					() -> assertEquals(DefaultTaskRunner.TASK_INVALID, map(broken, CAUSE).get(CODE), broken.toString()),
					() -> assertEquals("binding", problems(map(map(broken, CAUSE), DefaultTaskRunner.DETAIL_KEY)).get(0).get(CODE), broken.toString()),
					() -> assertEquals(AgentRefusal.UNSUPPORTED, map(previewed, CAUSE).get(CODE)),
					() -> assertEquals("steps[0]", previewed.get(STEP)),
					() -> assertEquals("call", previewed.get(DefaultTaskRunner.STATEMENT_KEY)));
	}

	/**
	 * A confirmation or an answer carried to {@code runTask} with an id the runner does not keep is refused
	 * {@code confirmationExpired}, as is the agent's {@code answer} without {@code c} for such an id.
	 */
	@Test
	void aReplyToRunTaskHasExpired() {
		tasks.put(MAKE_CLAIM, task(MAKE_CLAIM, "reads", null, "<description>Opens a claim.</description><steps><new document=\"AgentFixture\" /></steps>"));
		Map<String, Object> arguments = Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + '.' + MAKE_CLAIM);

		assertAll(() -> assertRefused(client.confirm("an id", AgentToolNames.RUN_TASK, arguments), AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(client.personAnswers("an id", "ok", AgentToolNames.RUN_TASK, arguments), AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(client.call(AgentToolNames.ANSWER, Map.of(AgentToolNames.ID_KEY, "an id", AgentToolNames.CODE_KEY, "ok")),
										AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(client.call(AgentToolNames.RUN_TASK, Map.of(AgentToolNames.TASK_KEY, MAKE_CLAIM, AgentToolNames.INPUTS_KEY, "x")),
										AgentRefusal.BAD_REQUEST));
	}

	/**
	 * A read token is refused {@code runTask} as a tool it does not have.
	 */
	@Test
	void aReadTokenCannotRunATask() {
		tasks.put(MAKE_CLAIM, task(MAKE_CLAIM, "reads", null, "<description>Opens a claim.</description><steps><new document=\"AgentFixture\" /></steps>"));
		AgentPrincipal reader = AgentFixtures.principal(agentUser(AGENT_USER, DEV));

		AgentAnswer answer = AgentFixtures.call(reader, AgentToolNames.RUN_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + '.' + MAKE_CLAIM));

		assertRefused(answer, AgentRefusal.NOT_FOUND);
	}

	/**
	 * A run's {@code taskRun} is its id, then the task's key, cut to 254 characters with the id kept whole.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRunsTaskRunIsItsIdThenItsKey() {
		String run = "0123456789abcdef0123456789abcdef0123";
		String longKey = "kitchensink." + "A".repeat(300);

		assertAll(() -> assertEquals(run + " kitchensink.MakeClaim", DefaultTaskRunner.taskRun(run, "kitchensink.MakeClaim")),
					() -> assertEquals(DefaultTaskRunner.MAX_TASK_RUN, DefaultTaskRunner.taskRun(run, longKey).length()),
					() -> assertTrue(DefaultTaskRunner.taskRun(run, longKey).startsWith(run + ' ')));
	}

	/**
	 * Every engine call of a run is made as the caller with the run's {@code taskRun} (its id, then the task's key);
	 * the {@code runTask} call itself carries none.
	 */
	@Test
	void eachCallOfARunCarriesItsTaskRun() {
		tasks.put("Two", task("Two", "reads", null,
								"<description>Opens a claim and cancels it.</description><steps><new document=\"AgentFixture\" /><cancel /></steps>"));
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		List<String> runs = new ArrayList<>();
		List<String> tools = new ArrayList<>();
		doAnswer(invocation -> {
			AgentPrincipal principal = invocation.getArgument(0);
			runs.add(principal.taskRun());
			tools.add(invocation.getArgument(1));
			return invocation.callRealMethod();
		}).when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		Map<String, Object> done;
		try {
			done = done(run("Two", Map.of()));
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}
		String taskRun = done.get(AgentToolNames.RUN_KEY) + " " + KITCHEN_SINK + ".Two";

		assertAll(() -> assertEquals(List.of(AgentToolNames.RUN_TASK, AgentToolNames.OPEN, AgentToolNames.CANCEL), tools),
					() -> assertEquals(Arrays.asList(null, taskRun, taskRun), runs));
	}

	/**
	 * A {@code get} whose answer names no document, so that its binding cannot be typed, fails the run loudly as an
	 * exception, rather than reading the value untyped; the engine always names the document, so the answer is changed
	 * on its way back.
	 */
	@Test
	void aGetThatCannotBeTypedFailsTheRun() {
		AgentFixture claim = claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true));
		tasks.put("Untyped", task("Untyped", "reads", null, """
				<description>Reads a claim's amount.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<steps>
					<open document="AgentFixture" bizId="{el:claim}" />
					<get binding="amount" variable="amount" />
					<cancel />
				</steps>
				"""));
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		doAnswer(invocation -> {
			AgentAnswer answer = (AgentAnswer) invocation.callRealMethod();
			Map<String, Object> result = answer.result();
			if ((! AgentToolNames.GET.equals(invocation.getArgument(1))) || (result == null)) {
				return answer;
			}
			Map<String, Object> nameless = new LinkedHashMap<>(result);
			nameless.remove(AgentToolNames.DOCUMENT_KEY);
			return new AgentAnswer(nameless, answer.code(), answer.message());
		}).when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		AgentAnswer answer;
		try {
			answer = run("Untyped", Map.of("claim", claim.getBizId()));
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}
		Map<String, Object> detail = assertRefused(answer, TASK_FAILED);

		assertEquals(DefaultTaskRunner.EXCEPTION_CODE, map(detail, CAUSE).get(CODE), detail.toString());
	}

	/**
	 * A Java task that deletes a claim, confirmed, which the engine holds for the person.
	 */
	public static final class DeletingTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			Map<String, Object> open = new LinkedHashMap<>();
			open.put(AgentToolNames.MODULE_KEY, KITCHEN_SINK);
			open.put(AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME);
			open.put(Bean.DOCUMENT_ID, inputs.get("claim"));
			Object c = context.call(AgentToolNames.OPEN, open).get(AgentToolNames.CONVERSATION_KEY);
			Map<String, Object> delete = new LinkedHashMap<>();
			delete.put(AgentToolNames.CONVERSATION_KEY, c);
			delete.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
			context.call(AgentToolNames.DELETE, delete);
			return Map.of();
		}
	}

	/**
	 * A Java task that calls the tool its input names, as if to run a task.
	 */
	public static final class ReentrantTask implements TaskImplementation {
		@Override
		public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
			return context.call((String) inputs.get("tool"), Map.of(AgentToolNames.TASK_KEY, "kitchensink.Reentrant"));
		}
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
	 * Returns how many conversations a principal key has open, from the conversation store's index (which nothing but
	 * the store reads).
	 */
	@SuppressWarnings({"unchecked", "java:S3011"}) // the store keeps its index private; the test reads it to see what a run left open
	private static int openConversations(String principalKey) {
		try {
			Field field = AgentConversations.class.getDeclaredField("INDEX");
			field.setAccessible(true);
			Map<String, Set<String>> index = (Map<String, Set<String>>) field.get(null);
			synchronized (index) {
				Set<String> keys = index.get(principalKey);
				return (keys == null) ? 0 : keys.size();
			}
		}
		catch (ReflectiveOperationException e) {
			throw new IllegalStateException(e);
		}
	}

	/**
	 * Asserts a run is done, checks its result against {@code runTask}'s output schema, and returns it.
	 */
	private static Map<String, Object> done(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(AgentToolNames.RUN_TASK)).outputSchema(), AgentToolNames.RUN_TASK);
		assertEquals(AgentToolNames.DONE_STATUS, result.get(AgentToolNames.STATUS_KEY));
		return result;
	}

	/**
	 * Returns a run's outputs.
	 */
	private static Map<String, Object> outputs(Map<String, Object> done) {
		return map(done, AgentToolNames.OUTPUTS_KEY);
	}

	/**
	 * Returns a map in a map.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * Returns the problems of a {@code taskInvalid} refusal's detail.
	 */
	private static List<Map<String, Object>> problems(Map<String, Object> detail) {
		return list(detail, DefaultTaskRunner.PROBLEMS_KEY);
	}

	/**
	 * Returns a list of maps in a map.
	 */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> list(Map<String, Object> map, String key) {
		return (List<Map<String, Object>>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * Returns a record's audits, oldest first: each one's operation, user, who acted, action, whether it names a
	 * conversation, its task run (at {@link #TASK_RUN_COLUMN}) and its detail, whose ids and times are normalised. The
	 * insert sorts before an update of the same millisecond, as it is written first.
	 */
	private static List<List<String>> audits(String bizId) {
		List<List<String>> result = new ArrayList<>();
		SQL sql = CORE.getPersistence().newSQL("select operation, userName, actedBy, actionName, conversationId, taskRun, auditDetail " +
												"from ADM_Audit where auditBizId = :bizId order by millis, operation");
		sql.putParameter("bizId", bizId, false);
		for (Object[] row : sql.tupleResults()) {
			List<String> values = new ArrayList<>(row.length);
			for (int i = 0; i < 4; i++) {
				values.add(String.valueOf(row[i]));
			}
			values.add(String.valueOf(row[4] != null));
			values.add(String.valueOf(row[5]));
			values.add(TIME.matcher(ID.matcher(String.valueOf(row[6])).replaceAll("{id}")).replaceAll("{time}"));
			result.add(values);
		}
		return result;
	}

	/**
	 * Builds inputs from names and values, in order.
	 */
	private static Map<String, Object> inputs(Object... namesAndValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < namesAndValues.length; i += 2) {
			result.put((String) namesAndValues[i], namesAndValues[i + 1]);
		}
		return result;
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
	 * Returns a grid fixture from the database, as committed.
	 */
	private static AgentGridFixture gridFixture(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		return Objects.requireNonNull(persistence.retrieve(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME, bizId), bizId);
	}
}
