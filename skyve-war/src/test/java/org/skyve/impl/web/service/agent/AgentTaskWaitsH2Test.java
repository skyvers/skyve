package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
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
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.AgentService;
import org.skyve.domain.Bean;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebContainer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * A task run that waits, through the agent service: the run store's caps, expiry, busy runs and runs whose
 * conversations ended; the binding of a wait to the call it was issued for; holds and questions inside a run passed on
 * under the runner's own ids and resumed by the person; the run's confirmation bound to its conversations; a hold
 * met before a run's first commit; and waits inside an {@code onFailure}, which fail it.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentTaskWaitsH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String FARES = "Fares";
	private static final String CHOICE = "choice";
	private static final String HUMAN_ACTION = "kitchensink.AgentGridFixture.HumanAction";
	private static final String META_HUMAN = "kitchensink.AgentGridFixture.MetaHuman";
	/** A task that opens a claim and asks which of two options, its choice the output. */
	private static final String ASKS = "Asks";
	/** The steps of {@link #ASKS} after its {@code new}. */
	private static final String ASK = """
			<ask variable="choice" message="Which one?">
				<option code="a" label="The first" />
				<option code="b" label="The second" />
			</ask>
			""";
	/** A task, confirmed by its argument, that makes a claim whose reference is {@code reference} and saves it. */
	private static final String SAVES = """
			<description>Saves a claim.</description>
			<steps>
				<new document="AgentFixture" />
				<set binding="reference" expression="%s" />
				<ok />
			</steps>
			""";

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;

	/**
	 * Lets the customer's users use agents, switches access control off, installs a repository that answers the
	 * test's tasks, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		repository = TaskFixtures.stubTasks(tasks);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		tasks.put(ASKS, task(ASKS, "reads", null, "<description>Asks.</description><outputs><output name=\"choice\" type=\"text\" /></outputs>" +
														"<steps><new document=\"AgentFixture\" />" + ASK + "</steps>"));
	}

	/**
	 * Forgets every run a test left waiting, then restores the repository, access control, the customer's agent roles
	 * and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		TaskRuns.forget(Long.MAX_VALUE);
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A key has at most two runs: a third is refused {@code taskLimit} ({@code maxRuns}) before any step, and once one
	 * of the two ends, another starts.
	 */
	@Test
	void aThirdRunOfAKeyIsRefused() {
		AgentQuestion first = question(run(ASKS));
		question(run(ASKS));
		int open = AgentConversations.count(key());

		Map<String, Object> third = assertRefused(run(ASKS), DefaultTaskRunner.TASK_LIMIT);
		int stillOpen = AgentConversations.count(key());
		done(answer(first.id(), "a"));
		AgentAnswer fourth = run(ASKS);

		assertAll(() -> assertEquals(TaskRuns.RUNS_LIMIT, third.get(AgentToolNames.LIMIT_KEY), third.toString()),
					() -> assertEquals(String.valueOf(TaskRuns.MAX_RUNS), String.valueOf(third.get("value"))),
					() -> assertEquals(open, stillOpen, "the third run opened nothing"),
					() -> assertNotNull(fourth.question(), "a run starts once one ends"));
	}

	/**
	 * A run is refused {@code taskLimit} ({@code maxConversationsAtStart}) before any step when its key keeps 15
	 * conversations: nothing is saved.
	 */
	@Test
	void aRunIsRefusedBeforeItStartsWhenItsKeyKeepsFifteenConversations() {
		tasks.put("Saves", task("Saves", "creates", null, SAVES.formatted("started")));
		List<String> mine = open(TaskRuns.MAX_CONVERSATIONS_AT_START);
		Map<String, Object> refused;
		try {
			refused = assertRefused(run("Saves"), DefaultTaskRunner.TASK_LIMIT);
		}
		finally {
			cancel(mine);
		}

		assertAll(() -> assertEquals(TaskRuns.CONVERSATIONS_AT_START, refused.get(AgentToolNames.LIMIT_KEY), refused.toString()),
					() -> assertEquals(String.valueOf(TaskRuns.MAX_CONVERSATIONS_AT_START), String.valueOf(refused.get("value"))),
					() -> assertTrue(claims("started").isEmpty(), "no step ran"));
	}

	/**
	 * A key's runs keep at most ten conversations between them: a run that waits holding six leaves a second run four,
	 * whose fifth {@code new} is refused {@code taskLimit} ({@code maxRunConversations}); the second run's
	 * conversations are cancelled and the first still waits.
	 */
	@Test
	void anEleventhRunConversationIsRefused() {
		StringBuilder six = new StringBuilder();
		for (int i = 0; i < 6; i++) {
			six.append("<new document=\"AgentFixture\" />");
		}
		tasks.put("Six", task("Six", "reads", null, "<description>Opens six claims and asks.</description><steps>" + six + ASK + "</steps>"));
		tasks.put("SixMore", task("SixMore", "reads", null, "<description>Opens six claims.</description><steps>" + six + "</steps>"));

		AgentQuestion waiting = question(run("Six"));
		int held = AgentConversations.count(key());
		Map<String, Object> refused = assertRefused(run("SixMore"), DefaultTaskRunner.TASK_LIMIT);
		int after = AgentConversations.count(key());
		boolean stillWaits = EXT.getTaskRunner().isRunWait(key(), waiting.id());

		assertAll(() -> assertEquals(6, held),
					() -> assertEquals(TaskRuns.RUN_CONVERSATIONS, refused.get(AgentToolNames.LIMIT_KEY), refused.toString()),
					() -> assertEquals(String.valueOf(TaskRuns.MAX_RUN_CONVERSATIONS), String.valueOf(refused.get("value"))),
					() -> assertEquals(6, after, "the second run's conversations are cancelled"),
					() -> assertTrue(stillWaits, "the first run still waits"));
	}

	/**
	 * A wait for an answer is kept five minutes and a preview thirty, measured by the time passed to the store: just
	 * before five minutes both are kept; at five minutes the question has expired (its answer is
	 * {@code confirmationExpired}) and its conversation is gone, while the preview is kept; at thirty minutes the preview
	 * has expired too ({@code endTask} answers {@code taskEnded}) and nothing is left open.
	 */
	@Test
	void aWaitExpiresAfterFiveMinutesAndAPreviewAfterThirty() {
		tasks.put("Previews", task("Previews", "creates", "preview", SAVES.formatted("previewed")));
		long before = System.currentTimeMillis();
		AgentQuestion question = question(run(ASKS));
		Object previewRun = previewed(run("Previews")).get(AgentToolNames.RUN_KEY);
		long after = System.currentTimeMillis();

		TaskRuns.forget(before + TaskRuns.WAIT_MILLIS - 1);
		String questionId = question.id();
		boolean keptBefore = EXT.getTaskRunner().isRunWait(key(), questionId);
		TaskRuns.forget(after + TaskRuns.WAIT_MILLIS);
		int openAtFive = AgentConversations.count(key());
		AgentAnswer expired = answer(questionId, "a");
		TaskRuns.forget(after + TaskRuns.PREVIEW_MILLIS);
		int openAtThirty = AgentConversations.count(key());
		AgentAnswer ended = endTask(previewRun, true);

		assertAll(() -> assertTrue(keptBefore, "kept until five minutes"),
					() -> assertEquals(1, openAtFive, "the preview's conversation only"),
					() -> assertRefused(expired, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertEquals(0, openAtThirty),
					() -> assertRefused(ended, DefaultTaskRunner.TASK_ENDED),
					() -> assertTrue(claims("previewed").isEmpty(), "nothing saved"));
	}

	/**
	 * A run another request is working on is refused {@code busy}, and is still there once that request lets it go.
	 */
	@Test
	void aBusyRunIsRefusedBusy() {
		tasks.put("Previews", task("Previews", "creates", "preview", SAVES.formatted("busy")));
		String run = (String) previewed(run("Previews")).get(AgentToolNames.RUN_KEY);

		TaskRun taken = Objects.requireNonNull(TaskRuns.takeRun(key(), run, System.currentTimeMillis()));
		AgentAnswer busy;
		try {
			busy = endTask(run, true);
		}
		finally {
			TaskRuns.release(taken);
		}
		AgentAnswer committed = endTask(run, true);

		assertAll(() -> assertRefused(busy, AgentRefusal.BUSY),
					() -> done(committed),
					() -> assertEquals(1, claims("busy").size()));
	}

	/**
	 * A previewed run one of whose conversations has ended (the agent cancelled it) answers {@code taskEnded} to
	 * {@code endTask}, is ended, and saves nothing.
	 */
	@Test
	void aRunWhoseConversationEndedIsEnded() {
		tasks.put("Previews", task("Previews", "creates", "preview", SAVES.formatted("cancelled")));
		Map<String, Object> preview = previewed(run("Previews"));
		Object run = preview.get(AgentToolNames.RUN_KEY);

		ok(client.call(AgentToolNames.CANCEL, args((String) preview.get(AgentToolNames.CONVERSATION_KEY))));
		AgentAnswer ended = endTask(run, true);
		AgentAnswer again = endTask(run, false);

		assertAll(() -> assertRefused(ended, DefaultTaskRunner.TASK_ENDED),
					() -> assertRefused(again, DefaultTaskRunner.TASK_ENDED),
					() -> assertTrue(claims("cancelled").isEmpty()));
	}

	/**
	 * The run's confirmation is bound to its conversations: an edit to the conversation the run stopped on (its
	 * {@code c} in the detail) while the person is asked expires the confirmation, which ends the run, and nothing is
	 * saved; the same run unedited is confirmed and saved.
	 */
	@Test
	void anEditWhileThePersonIsAskedExpiresTheRunsConfirmation() {
		tasks.put("Confirmed", task("Confirmed", "creates", "human", SAVES.formatted("human")));
		Map<String, Object> arguments = arguments("Confirmed");

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		Map<String, Object> detail = assertRefused(asked, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED);
		AgentConfirmation confirmation = Objects.requireNonNull(asked.confirmation());
		ok(client.set((String) detail.get(AgentToolNames.CONVERSATION_KEY), AgentFixture.referencePropertyName, "edited"));
		String confirmationId = confirmation.id();
		AgentAnswer expired = client.confirm(confirmationId, AgentToolNames.RUN_TASK, arguments);
		AgentAnswer again = client.confirm(confirmationId, AgentToolNames.RUN_TASK, arguments);
		AgentAnswer unedited = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentAnswer confirmed = client.confirm(Objects.requireNonNull(unedited.confirmation()).id(), AgentToolNames.RUN_TASK, arguments);

		String message = confirmation.message();
		assertAll(() -> assertTrue(message.contains("reference null -> human"), message),
					() -> assertRefused(expired, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertEquals(detail.get(AgentToolNames.RUN_KEY), Objects.requireNonNull(expired.detail()).get(AgentToolNames.RUN_KEY)),
					() -> assertRefused(again, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertTrue(claims("edited").isEmpty(), "the edited run saved nothing"),
					() -> done(confirmed),
					() -> assertEquals(1, claims("human").size(), "the unedited run is saved"));
	}

	/**
	 * A person's reply is for the call whose answer issued the wait: a confirmation or an answer carried to another
	 * call is refused {@code confirmationExpired}, and the run still waits for the right one, which resumes it. The
	 * agent's {@code answer} needs only the id.
	 */
	@Test
	void aReplyToAnotherCallIsExpiredAndTheRunStillWaits() {
		tasks.put("Confirmed", task("Confirmed", "creates", "human", SAVES.formatted("bound")));
		Map<String, Object> arguments = arguments("Confirmed");
		Map<String, Object> other = new LinkedHashMap<>(arguments);
		other.put(AgentToolNames.INPUTS_KEY, Map.of("other", "x"));

		String confirmation = Objects.requireNonNull(client.call(AgentToolNames.RUN_TASK, arguments).confirmation()).id();
		AgentAnswer otherArguments = client.confirm(confirmation, AgentToolNames.RUN_TASK, other);
		AgentAnswer otherTool = client.confirm(confirmation, AgentToolNames.END_TASK, arguments);
		AgentAnswer asAnswer = client.personAnswers(confirmation, "yes", AgentToolNames.RUN_TASK, arguments);
		boolean stillWaits = EXT.getTaskRunner().isRunWait(key(), confirmation);
		AgentAnswer confirmed = client.confirm(confirmation, AgentToolNames.RUN_TASK, arguments);
		Map<String, Object> asks = arguments(ASKS);
		String question = question(client.call(AgentToolNames.RUN_TASK, asks)).id();
		AgentAnswer personOtherTool = client.personAnswers(question, "a", AgentToolNames.OPEN, asks);
		AgentAnswer confirmedQuestion = client.confirm(question, AgentToolNames.RUN_TASK, asks);
		AgentAnswer agent = answer(question, "b");

		assertAll(() -> assertRefused(otherArguments, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(otherTool, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(asAnswer, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertTrue(stillWaits, "the run still waits"),
					() -> done(confirmed),
					() -> assertEquals(1, claims("bound").size()),
					() -> assertRefused(personOtherTool, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(confirmedQuestion, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertEquals(Map.of(CHOICE, "b"), outputs(done(agent))));
	}

	/**
	 * An answer whose code is not one of the question's options is refused {@code badRequest} and the question still
	 * waits; the right code resumes the run with it; the same id again is {@code confirmationExpired}. A person's
	 * answer through the transport resumes it the same way.
	 */
	@Test
	void anAnswerOutsideTheOptionsIsABadRequestAndTheQuestionStillWaits() {
		Map<String, Object> arguments = arguments(ASKS);
		AgentQuestion question = question(client.call(AgentToolNames.RUN_TASK, arguments));

		String questionId = question.id();
		AgentAnswer outside = answer(questionId, "z");
		AgentAnswer chosen = answer(questionId, "a");
		AgentAnswer twice = answer(questionId, "a");
		AgentQuestion second = question(client.call(AgentToolNames.RUN_TASK, arguments));
		AgentAnswer person = client.personAnswers(second.id(), "b", AgentToolNames.RUN_TASK, arguments);

		assertAll(() -> assertRefused(outside, AgentRefusal.BAD_REQUEST),
					() -> assertEquals(Map.of(CHOICE, "a"), outputs(done(chosen))),
					() -> assertRefused(twice, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertEquals(List.of(new AgentQuestion.Option("a", "The first"), new AgentQuestion.Option("b", "The second")), question.options()),
					() -> assertEquals(Map.of(CHOICE, "b"), outputs(done(person))));
	}

	/**
	 * A hold inside a run (a delete, which the person confirms as it is met, even in a run they confirmed) suspends the
	 * run and is passed on under a new runner id, with the step it waits at: the person's confirmation, carried to
	 * {@code runTask}, confirms the inner call in-process, and the run goes on: the claim is deleted.
	 */
	@Test
	void aHoldInsideARunIsPassedOnUnderTheRunnersId() {
		String bizId = AgentFixtures.claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		tasks.put("Deletes", task("Deletes", "deletes", "human", """
				<description>Deletes a claim.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<steps>
					<open document="AgentFixture" bizId="{el:claim}" />
					<delete confirmed="true" />
				</steps>
				"""));
		Map<String, Object> arguments = new LinkedHashMap<>(arguments("Deletes"));
		arguments.put(AgentToolNames.INPUTS_KEY, Map.of("claim", bizId));

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		Map<String, Object> askedDetail = asked.detail();
		AgentConfirmation run = Objects.requireNonNull(asked.confirmation(), () -> asked.code() + ": " + asked.message() + ' ' + askedDetail);
		AgentAnswer held = client.confirm(run.id(), AgentToolNames.RUN_TASK, arguments);
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), () -> held.code() + ": " + held.message() + ' ' + held.detail());
		Map<String, Object> detail = assertRefused(held, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED);
		String confirmationId = confirmation.id();
		boolean kept = EXT.getTaskRunner().isRunWait(key(), confirmationId);
		AgentAnswer done = client.confirm(confirmationId, AgentToolNames.RUN_TASK, arguments);
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();

		assertAll(() -> assertEquals("steps[1]", detail.get(DefaultTaskRunner.STEP_KEY), detail.toString()),
					() -> assertEquals("delete", detail.get(DefaultTaskRunner.STATEMENT_KEY)),
					() -> assertEquals(detail.get(AgentToolNames.RUN_KEY), Objects.requireNonNull(askedDetail).get(AgentToolNames.RUN_KEY), "the same run"),
					() -> assertTrue(kept, "the runner keeps the hold under its own id"),
					() -> done(done),
					() -> assertNull(persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId), "deleted"));
	}

	/**
	 * A question application code asks inside a run is passed on under the runner's id, and the person's answer
	 * through the transport (a retry of {@code runTask}) answers the inner call in-process: the action runs again with
	 * the answer, and the run is done. A person who declines the question fails the run {@code declined} at the step.
	 */
	@Test
	void aQuestionInsideARunIsAnsweredByThePerson() {
		tasks.put("Asking", task("Asking", "updates", null,
									"<description>Runs an action that asks.</description><steps><new document=\"DialogsFixture\" /><action name=\"AskOnce\" /></steps>"));
		Map<String, Object> arguments = arguments("Asking");

		DialogsStaticSingleton.setDefault();
		WebContainer.setHttpServletRequestResponse(new MockHttpServletRequest("POST", "/mcp"), new MockHttpServletResponse());
		AgentAnswer asked;
		AgentAnswer answered;
		AgentAnswer declined;
		try {
			asked = client.call(AgentToolNames.RUN_TASK, arguments);
			answered = client.personAnswers(question(asked).id(), "OK", AgentToolNames.RUN_TASK, arguments);
			declined = client.personAnswers(question(client.call(AgentToolNames.RUN_TASK, arguments)).id(), null, AgentToolNames.RUN_TASK, arguments);
		}
		finally {
			WebContainer.clear();
			DialogsStaticSingleton.set(new TestDialogs());
		}
		AgentQuestion question = question(asked);

		assertAll(() -> assertTrue(question.goingOn().contains("OK"), question.toString()),
					() -> assertFalse(EXT.getTaskRunner().isRunWait(key(), question.id()), "used up"),
					() -> done(answered),
					() -> assertEquals(TaskCaller.DECLINED, map(assertRefused(declined, DefaultTaskRunner.TASK_FAILED), DefaultTaskRunner.CAUSE_KEY).get(AgentToolNames.CODE_KEY)));
	}

	/**
	 * A hold met before a run's first committing statement (Run Human's change handler runs Human Action, tagged
	 * {@code human}) becomes the boundary of a run confirmed {@code human}: the run asks the person there, before the
	 * {@code set}, showing Human Action; once confirmed, the {@code set} runs and its hold is confirmed in-process, as
	 * it is within what the person was shown, and the fixture is saved with Human Action run once.
	 */
	@Test
	void aHoldBeforeTheFirstCommitBecomesTheRunsBoundary() {
		tasks.put("HoldsFirst", task("HoldsFirst", "external", "human", """
				<description>Runs a handler a person confirms, then saves.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="Boundary" />
					<set binding="runHuman" expression="{el:true}" />
					<ok />
				</steps>
				"""));
		Map<String, Object> arguments = arguments("HoldsFirst");

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		Map<String, Object> detail = assertRefused(asked, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED);
		AgentConfirmation confirmation = Objects.requireNonNull(asked.confirmation());
		Map<String, Object> done = done(client.confirm(confirmation.id(), AgentToolNames.RUN_TASK, arguments));
		String bizId = (String) list(done, AgentToolNames.SAVED_KEY).get(0).get(Bean.DOCUMENT_ID);

		String message = confirmation.message();
		assertAll(() -> assertEquals("steps[2]", detail.get(DefaultTaskRunner.STEP_KEY), detail.toString()),
					() -> assertEquals("set", detail.get(DefaultTaskRunner.STATEMENT_KEY)),
					() -> assertTrue(message.contains(HUMAN_ACTION), message),
					() -> assertEquals(Integer.valueOf(1), gridFixture(bizId).getHumanCount()));
	}

	/**
	 * The run's confirmation counts an action in both branches of an {@code if} (the most the statements can run:
	 * Meta Human 2 times), and gives an action inside a {@code forEach} over a grid, whose rows the inputs do not fix,
	 * no count; only the fixed count is among the confirmation's operations.
	 */
	@Test
	void theRunsConfirmationCountsActionsWhereTheInputsFixThem() {
		tasks.put("Branches", task("Branches", "external", "human", """
				<description>Runs Meta Human in one branch or the other.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="Branches" />
					<if condition="{el:true}">
						<then><action name="MetaHuman" /></then>
						<else><action name="MetaHuman" /></else>
					</if>
					<ok />
				</steps>
				"""));
		tasks.put("OverRows", task("OverRows", "external", "human", """
				<description>Runs Meta Human for each row.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="Rows" />
					<forEach binding="rows" var="row">
						<action name="MetaHuman" />
					</forEach>
					<ok />
				</steps>
				"""));

		AgentConfirmation branches = Objects.requireNonNull(run("Branches").confirmation());
		AgentConfirmation overRows = Objects.requireNonNull(run("OverRows").confirmation());

		String branchesMessage = branches.message();
		String overRowsMessage = overRows.message();
		assertAll(() -> assertTrue(branchesMessage.contains("kitchensink.AgentGridFixture.MetaHuman: 2 times"), branchesMessage),
					() -> assertEquals(Map.of(META_HUMAN, Integer.valueOf(2)), branches.operations()),
					() -> assertTrue(overRowsMessage.contains("kitchensink.AgentGridFixture.MetaHuman: as many times as the run reaches it"), overRowsMessage),
					() -> assertEquals(Map.of(), overRows.operations()));
	}

	/**
	 * Nothing waits inside an {@code onFailure}: an {@code ask} there is refused before the run starts
	 * ({@code taskInvalid}, problem {@code ask}), and a {@code find} there that finds two candidates fails it
	 * {@code ambiguous} with them, reported as the cleanup's failure.
	 */
	@Test
	void aWaitInsideOnFailureFailsIt() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		category("Taxi Fares", AgentFixtureCategory.Kind.travel, true, true);
		tasks.put("AsksInCleanup", task("AsksInCleanup", "reads", null,
										"<description>Fails, then asks.</description><steps><fail message=\"x\" /></steps><onFailure>" + ASK + "</onFailure>"));
		tasks.put("FindsInCleanup", task("FindsInCleanup", "reads", null, """
				<description>Fails, then finds.</description>
				<steps><fail message="x" /></steps>
				<onFailure>
					<find document="AgentFixtureCategory" variable="category">
						<where column="name" op="contains" expression="Fares" />
					</find>
				</onFailure>
				"""));

		Map<String, Object> asks = assertRefused(run("AsksInCleanup"), DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> finds = assertRefused(run("FindsInCleanup"), DefaultTaskRunner.TASK_FAILED);
		Map<String, Object> findCleanup = map(finds, DefaultTaskRunner.CLEANUP_KEY);

		assertAll(() -> assertTrue(String.valueOf(asks.get(DefaultTaskRunner.PROBLEMS_KEY)).contains("An onFailure cannot ask"), asks.toString()),
					() -> assertEquals(DefaultTaskRunner.AMBIGUOUS, map(findCleanup, DefaultTaskRunner.CAUSE_KEY).get(AgentToolNames.CODE_KEY), finds.toString()),
					() -> assertEquals(0, AgentConversations.count(key())));
	}

	/**
	 * An {@code onFailure} of a run confirmed {@code preview} that fails before its first committing statement cannot
	 * commit, as the preview was never shown: its {@code ok} fails the cleanup {@code unsupported}, and nothing is saved.
	 */
	@Test
	void anOnFailureCannotCommitBeforeTheRunIsConfirmed() {
		tasks.put("CommitsInCleanup", task("CommitsInCleanup", "creates", "preview", """
				<description>Fails, then saves in its cleanup.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="reference" expression="savedByTheCleanup" />
					<fail message="x" />
				</steps>
				<onFailure><ok /></onFailure>
				"""));

		Map<String, Object> failed = assertRefused(run("CommitsInCleanup"), DefaultTaskRunner.TASK_FAILED);
		Map<String, Object> cleanup = map(failed, DefaultTaskRunner.CLEANUP_KEY);

		assertAll(() -> assertEquals(AgentRefusal.UNSUPPORTED, map(cleanup, DefaultTaskRunner.CAUSE_KEY).get(AgentToolNames.CODE_KEY), failed.toString()),
					() -> assertTrue(String.valueOf(cleanup).contains("An onFailure cannot commit before the run is confirmed"), cleanup.toString()),
					() -> assertTrue(claims("savedByTheCleanup").isEmpty()),
					() -> assertEquals(0, AgentConversations.count(key())));
	}

	/**
	 * The agent's {@code answer} without {@code c} for an id the runner does not keep, and {@code endTask} for an
	 * unknown run, are refused as expired and ended; {@code endTask} without {@code commit} is a bad request. The
	 * runner itself, asked to confirm or answer an id it does not keep (as a wait that expired between the service's
	 * routing and the runner's taking it would be), answers it expired.
	 */
	@Test
	void anUnknownRunOrWaitIsEndedOrExpired() {
		AgentPrincipal principal = client.principal();

		assertAll(() -> assertRefused(answer("unknown", "a"), AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(endTask("unknown", true), DefaultTaskRunner.TASK_ENDED),
					() -> assertRefused(client.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, "unknown")), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(EXT.getTaskRunner().confirm(principal, "unknown", AgentToolNames.RUN_TASK, Map.of()), AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(EXT.getTaskRunner().answer(principal, "unknown", "a", AgentToolNames.ANSWER, Map.of()), AgentRefusal.CONFIRMATION_EXPIRED));
	}

	/**
	 * A run's seconds count its working time, not its waits: a run of 60 seconds that started ten minutes ago, worked
	 * one second and then waited, still has time once resumed; one that worked 61 seconds before its wait has not; and
	 * one that never stopped to wait has not either.
	 */
	@Test
	void aWaitIsNotCountedInTheRunsSeconds() {
		long now = System.currentTimeMillis();
		long started = now - 600_000L;
		TaskCaller.Budget budget = new TaskCaller.Budget(10, 10, 60, 2, 2, 10, 100);
		AgentPrincipal principal = client.principal();
		TaskCaller worked = new TaskCaller(principal, budget, started);
		worked.pause(started + 1_000L);
		worked.resume(principal, now);
		TaskCaller overran = new TaskCaller(principal, budget, started);
		overran.pause(started + 61_000L);
		overran.resume(principal, now);
		TaskCaller unpaused = new TaskCaller(principal, budget, started);

		assertAll(worked::checkTime,
					() -> assertThrows(TaskFailures.LimitReachedException.class, overran::checkTime),
					() -> assertThrows(TaskFailures.LimitReachedException.class, unpaused::checkTime));
	}

	/**
	 * A wait inside a {@code forEach} resumes inside it: each item's row is added once, its two questions asked once
	 * each (the second a wait again inside the same iteration), and the run goes on at the next item, then after the
	 * loop, so the saved grid has one row an item and the last answers are the outputs.
	 */
	@Test
	void aWaitInsideALoopResumesAtItsNextStatement() {
		tasks.put("LoopAsks", task("LoopAsks", "creates", null, """
				<description>Adds a row for each item and asks about it.</description>
				<inputs>
					<input name="extra" document="AgentGridFixture" attribute="rows" max="3"><input name="name" attribute="name" /></input>
				</inputs>
				<outputs><output name="choice" type="text" /><output name="again" type="text" /></outputs>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="Looped" />
					<forEach input="extra" var="item">
						<add binding="rows" />
						<set binding="name" expression="Row" />
						<zoomOut />
				""" + ASK + """
						<ask variable="again" message="Again?"><option code="c" label="C" /><option code="d" label="D" /></ask>
					</forEach>
					<ok />
				</steps>
				"""));

		AgentQuestion first = question(client.call(AgentToolNames.RUN_TASK, arguments("LoopAsks", Map.of("extra", List.of(Map.of("name", "A"), Map.of("name", "B"))))));
		AgentQuestion firstAgain = question(answer(first.id(), "a"));
		AgentQuestion second = question(answer(firstAgain.id(), "c"));
		AgentQuestion secondAgain = question(answer(second.id(), "b"));
		Map<String, Object> done = done(answer(secondAgain.id(), "d"));
		List<AgentGridFixture> grids = grids("Looped");
		int rows = grids.isEmpty() ? -1 : grids.get(0).getRows().size();

		assertAll(() -> assertEquals(List.of("Which one?", "Again?", "Which one?", "Again?"),
										List.of(first.message(), firstAgain.message(), second.message(), secondAgain.message())),
					() -> assertEquals(Map.of(CHOICE, "b", "again", "d"), outputs(done)),
					() -> assertEquals(1, grids.size(), "saved once"),
					() -> assertEquals(2, rows, "one row an item, none added again"));
	}

	/**
	 * A wait inside a called task resumes inside it, and a second wait there is passed on too: the callee's two answers
	 * come back through the call's results.
	 */
	@Test
	void aWaitInsideACallResumesInsideIt() {
		tasks.put("AsksTwice", task("AsksTwice", "reads", null, """
				<description>Asks twice.</description>
				<outputs><output name="first" type="text" /><output name="second" type="text" /></outputs>
				<steps>
					<new document="AgentFixture" />
					<ask variable="first" message="Which first?"><option code="a" label="A" /><option code="b" label="B" /></ask>
					<ask variable="second" message="Which second?"><option code="c" label="C" /><option code="d" label="D" /></ask>
				</steps>
				"""));
		tasks.put("CallsTwice", task("CallsTwice", "reads", null, """
				<description>Calls Asks Twice.</description>
				<outputs><output name="one" type="text" /><output name="two" type="text" /></outputs>
				<steps>
					<call task="AsksTwice">
						<result output="first" variable="one" />
						<result output="second" variable="two" />
					</call>
				</steps>
				"""));

		AgentQuestion first = question(run("CallsTwice"));
		AgentQuestion second = question(answer(first.id(), "b"));
		Map<String, Object> done = done(answer(second.id(), "c"));

		assertAll(() -> assertEquals("Which second?", second.message()),
					() -> assertEquals(Map.of("one", "b", "two", "c"), outputs(done)),
					() -> assertEquals(0, AgentConversations.count(key()), "the callee's conversation is cancelled"));
	}

	/**
	 * A Java task confirmed {@code preview} stops before its class runs, with nothing pending; {@code endTask} runs it.
	 */
	@Test
	void aPreviewedJavaTaskStopsBeforeItsClassRuns() {
		tasks.put("JavaPreview", task("JavaPreview", "reads", "preview", """
				<description>Works out the tax, previewed first.</description>
				<inputs><input name="amount" document="AgentFixture" attribute="amount" required="true" /></inputs>
				<outputs><output name="tax" document="AgentFixture" attribute="amountTax" /></outputs>
				<java className="modules.kitchensink.JavaClaimTask" />
				"""));

		Map<String, Object> preview = previewed(client.call(AgentToolNames.RUN_TASK, arguments("JavaPreview", Map.of("amount", "22.00"))));
		Map<String, Object> done = done(endTask(preview.get(AgentToolNames.RUN_KEY), true));

		assertAll(() -> assertEquals(Map.of(DefaultTaskRunner.STEP_KEY, TaskInterpreter.JAVA, DefaultTaskRunner.STATEMENT_KEY, TaskInterpreter.JAVA),
										preview.get(AgentToolNames.STOPPED_BEFORE_KEY)),
					() -> assertFalse(preview.containsKey(AgentToolNames.CONVERSATION_KEY), "no conversation is open yet"),
					() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs(done).get("tax")))), done.toString()));
	}

	/**
	 * A run whose conversation the key's later conversations evicted (a key keeps 20) is ended when the agent answers
	 * its question or the person confirms it, answering {@code taskEnded}.
	 */
	@Test
	void aRunWhoseConversationWasEvictedEndsAtItsAnswerOrConfirmation() {
		tasks.put("Confirmed", task("Confirmed", "creates", "human", SAVES.formatted("evicted")));

		AgentQuestion asked = question(run(ASKS));
		List<String> evicting = open(DefaultTaskRunner.MOST_OPEN_CONVERSATIONS);
		AgentAnswer answered = answer(asked.id(), "a");
		cancel(evicting);
		AgentAnswer held = run("Confirmed");
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), () -> held.code() + ": " + held.message());
		cancel(open(DefaultTaskRunner.MOST_OPEN_CONVERSATIONS));
		AgentAnswer confirmed = client.confirm(confirmation.id(), AgentToolNames.RUN_TASK, arguments("Confirmed"));

		assertAll(() -> assertRefused(answered, DefaultTaskRunner.TASK_ENDED),
					() -> assertRefused(confirmed, DefaultTaskRunner.TASK_ENDED),
					() -> assertTrue(claims("evicted").isEmpty()),
					() -> assertEquals(0, TaskRuns.runConversations(key()), "both runs ended"));
	}

	/**
	 * The run's confirmation lists at most 20 pending changes and says how many more there are, lists each row
	 * gained, and counts the changes no view shows (Notes, hidden again by Show Notes) without listing them.
	 */
	@Test
	void theRunsConfirmationListsAtMostTwentyChangesAndCountsHiddenOnes() {
		tasks.put("ManyRows", task("ManyRows", "creates", "human", """
				<description>Adds ten rows.</description>
				<inputs>
					<input name="extra" document="AgentGridFixture" attribute="rows" max="10"><input name="name" attribute="name" /></input>
				</inputs>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="Many" />
					<forEach input="extra" var="item">
						<add binding="rows" />
						<set binding="name" expression="Row" />
						<zoomOut />
					</forEach>
					<ok />
				</steps>
				<onFailure><cancel /></onFailure>
				"""));
		tasks.put("HiddenNotes", task("HiddenNotes", "creates", "human", """
				<description>Writes notes, then hides them.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="showNotes" expression="{el:true}" />
					<set binding="notes" expression="Not for every eye" />
					<set binding="showNotes" expression="{el:false}" />
					<ok />
				</steps>
				"""));
		List<Map<String, Object>> ten = new ArrayList<>(10);
		for (int i = 0; i < 10; i++) {
			ten.add(Map.of("name", "R" + i));
		}

		AgentAnswer many = client.call(AgentToolNames.RUN_TASK, arguments("ManyRows", Map.of("extra", ten)));
		AgentAnswer hidden = run("HiddenNotes");
		String manyMessage = Objects.requireNonNull(many.confirmation(), () -> many.code() + ": " + many.message()).message();
		String hiddenMessage = Objects.requireNonNull(hidden.confirmation(), () -> hidden.code() + ": " + hidden.message()).message();

		assertAll(() -> assertTrue(manyMessage.contains("AgentGridFixture (new) gains a row in rows"), manyMessage),
					() -> assertTrue(manyMessage.matches("(?s).*\n- and \\d+ more.*"), manyMessage),
					() -> assertEquals(20 + 1, manyMessage.split("\n- ").length - 1 - (manyMessage.contains("changes that no view shows") ? 1 : 0), manyMessage),
					() -> assertTrue(hiddenMessage.contains("changes that no view shows"), hiddenMessage),
					() -> assertFalse(hiddenMessage.contains("Not for every eye"), hiddenMessage));
	}

	/**
	 * A view confirmation text the person was shown with the run (Approve's "Approve this claim?") is confirmed for them
	 * when the run meets it, so the claim is saved and approved without asking again.
	 */
	@Test
	void aConfirmationTextThePersonWasShownIsConfirmedForThem() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		tasks.put("ApprovesConfirmed", task("ApprovesConfirmed", "updates", "human", """
				<description>Saves and approves a claim.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="kind" expression="Travel" />
					<find binding="category" search="Fares" variable="categoryId" />
					<set binding="category" expression="{el:categoryId}" />
					<set binding="amount" expression="22.00" />
					<set binding="reference" expression="approvedForThePerson" />
					<save />
					<action name="Approve" />
					<ok />
				</steps>
				"""));
		Map<String, Object> arguments = arguments("ApprovesConfirmed");

		AgentAnswer held = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), () -> held.code() + ": " + held.message() + ' ' + held.detail());
		Map<String, Object> done = done(client.confirm(confirmation.id(), AgentToolNames.RUN_TASK, arguments));
		List<AgentFixture> approved = claims("approvedForThePerson");

		String message = confirmation.message();
		assertAll(() -> assertTrue(message.contains("Approve this claim?"), message),
					() -> assertEquals(1, approved.size(), done.toString()),
					() -> assertEquals(Boolean.TRUE, approved.isEmpty() ? null : approved.get(0).getApproved()));
	}

	/**
	 * A hold met inside an {@code onFailure}, where nothing waits, fails it with the hold's code: the delete there is
	 * never run, so the claim the run saved stays.
	 */
	@Test
	void aHoldInsideOnFailureFailsIt() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		tasks.put("DeletesInCleanup", task("DeletesInCleanup", "deletes", "human", """
				<description>Saves a claim, fails, then deletes it.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="kind" expression="Travel" />
					<find binding="category" search="Fares" variable="categoryId" />
					<set binding="category" expression="{el:categoryId}" />
					<set binding="amount" expression="22.00" />
					<set binding="reference" expression="keptByTheCleanup" />
					<save />
					<fail message="x" />
				</steps>
				<onFailure><delete confirmed="true" /></onFailure>
				"""));
		Map<String, Object> arguments = arguments("DeletesInCleanup");

		AgentAnswer held = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), () -> held.code() + ": " + held.message() + ' ' + held.detail());
		String confirmationId = confirmation.id();
		Map<String, Object> failed = assertRefused(client.confirm(confirmationId, AgentToolNames.RUN_TASK, arguments), DefaultTaskRunner.TASK_FAILED);
		Map<String, Object> cleanup = map(failed, DefaultTaskRunner.CLEANUP_KEY);

		assertAll(() -> assertEquals(AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, map(cleanup, DefaultTaskRunner.CAUSE_KEY).get(AgentToolNames.CODE_KEY), failed.toString()),
					() -> assertFalse(String.valueOf(cleanup).contains(confirmationId), "no id of the hold"),
					() -> assertEquals(1, claims("keptByTheCleanup").size(), "the delete never ran"));
	}

	/**
	 * {@code endTask} with {@code commit: false} ends any run of the key that waits, not only a preview: with two runs
	 * waiting (one for the person's confirmation, one for an answer, after a save) a third is refused
	 * {@code taskLimit}, whose message names endTask; {@code commit: true} on the run waiting for the person is a
	 * {@code badRequest} and it still waits; {@code commit: false} discards it, its wait withdrawn (the person's late
	 * confirmation is {@code confirmationExpired}), and the third run starts. The run that saved before it asked is
	 * discarded with its save listed, which stays.
	 */
	@Test
	void endTaskWithoutCommitEndsAWaitingRunAndFreesItsPlace() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		tasks.put("Confirmed", task("Confirmed", "creates", "human", SAVES.formatted("waitsForAPerson")));
		tasks.put("SavesThenAsks", task("SavesThenAsks", "creates", null, """
				<description>Saves a claim, then asks.</description>
				<steps>
					<new document="AgentFixture" />
					<set binding="kind" expression="Travel" />
					<find binding="category" search="Fares" variable="categoryId" />
					<set binding="category" expression="{el:categoryId}" />
					<set binding="amount" expression="22.00" />
					<set binding="reference" expression="savedThenDiscarded" />
					<save />
				""" + ASK + """
				</steps>
				"""));
		Map<String, Object> arguments = arguments("Confirmed");

		AgentAnswer human = client.call(AgentToolNames.RUN_TASK, arguments);
		Map<String, Object> humanDetail = human.detail();
		AgentConfirmation confirmation = Objects.requireNonNull(human.confirmation(), () -> human.code() + ": " + human.message() + ' ' + humanDetail);
		Object humanRun = Objects.requireNonNull(humanDetail).get(AgentToolNames.RUN_KEY);
		AgentAnswer asking = run("SavesThenAsks");
		AgentQuestion asked = question(asking);
		Object askingRun = Objects.requireNonNull(asking.detail()).get(AgentToolNames.RUN_KEY);
		AgentAnswer third = run(ASKS);
		AgentAnswer committed = endTask(humanRun, true);
		String confirmationId = confirmation.id();
		boolean stillWaits = EXT.getTaskRunner().isRunWait(key(), confirmationId);
		Map<String, Object> discarded = ended(endTask(humanRun, false));
		AgentAnswer late = client.confirm(confirmationId, AgentToolNames.RUN_TASK, arguments);
		AgentAnswer started = run(ASKS);
		Map<String, Object> askDiscarded = ended(endTask(askingRun, false));
		AgentAnswer lateAnswer = answer(asked.id(), "a");

		String thirdMessage = third.message();
		assertAll(() -> assertTrue(Objects.requireNonNull(thirdMessage).contains("endTask"), thirdMessage),
					() -> assertEquals(TaskRuns.RUNS_LIMIT, assertRefused(third, DefaultTaskRunner.TASK_LIMIT).get(AgentToolNames.LIMIT_KEY)),
					() -> assertRefused(committed, AgentRefusal.BAD_REQUEST),
					() -> assertTrue(stillWaits, "a commit of a run that is not at a preview leaves it waiting"),
					() -> assertEquals(List.of(), discarded.get(AgentToolNames.SAVED_KEY)),
					() -> assertRefused(late, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertNotNull(started.question(), () -> "the third run starts: " + started.code() + ' ' + started.message()),
					() -> assertEquals(1, list(askDiscarded, AgentToolNames.SAVED_KEY).size(), askDiscarded.toString()),
					() -> assertRefused(lateAnswer, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertTrue(claims("waitsForAPerson").isEmpty()),
					() -> assertEquals(1, claims("savedThenDiscarded").size(), "what it saved before it waited stays saved"));
	}

	/**
	 * A fault while the runner checks a reply (a person's confirmation or answer whose arguments cannot be digested,
	 * a NaN) is thrown, and the run is forgotten with its conversations rather than left busy: the right reply then
	 * answers {@code confirmationExpired}, not {@code busy}, and nothing is saved.
	 */
	@Test
	void aFaultWhileAReplyIsCheckedForgetsTheRunRatherThanLeavingItBusy() {
		tasks.put("Confirmed", task("Confirmed", "creates", "human", SAVES.formatted("faulted")));
		Map<String, Object> arguments = arguments("Confirmed");
		Map<String, Object> unreadable = new LinkedHashMap<>(arguments);
		unreadable.put("nan", Double.valueOf(Double.NaN));
		Map<String, Object> asks = arguments(ASKS);
		Map<String, Object> unreadableAsks = new LinkedHashMap<>(asks);
		unreadableAsks.put("nan", Double.valueOf(Double.NaN));

		String confirmation = Objects.requireNonNull(client.call(AgentToolNames.RUN_TASK, arguments).confirmation()).id();
		assertThrows(NumberFormatException.class, () -> client.confirm(confirmation, AgentToolNames.RUN_TASK, unreadable));
		AgentAnswer confirmed = client.confirm(confirmation, AgentToolNames.RUN_TASK, arguments);
		String question = question(client.call(AgentToolNames.RUN_TASK, asks)).id();
		assertThrows(NumberFormatException.class, () -> client.personAnswers(question, "a", AgentToolNames.RUN_TASK, unreadableAsks));
		AgentAnswer answered = client.personAnswers(question, "a", AgentToolNames.RUN_TASK, asks);

		assertAll(() -> assertRefused(confirmed, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(answered, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertEquals(0, TaskRuns.runConversations(key()), "both runs are forgotten"),
					() -> assertEquals(0, AgentConversations.count(key()), "with their conversations"),
					() -> assertTrue(claims("faulted").isEmpty()));
	}

	/**
	 * Reading the run's conversation while the person is asked (the agent observes it, with and without its changes,
	 * gets a value and finds a lookup's candidates, and describes its document) leaves the confirmation's digest as it
	 * was: the person's confirmation is taken and the claim saved.
	 */
	@Test
	void readingTheRunsConversationWhileThePersonIsAskedKeepsTheConfirmation() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		tasks.put("Confirmed", task("Confirmed", "creates", "human", SAVES.formatted("readWhileAsked")));
		Map<String, Object> arguments = arguments("Confirmed");

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		Map<String, Object> detail = assertRefused(asked, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED);
		String conversation = (String) detail.get(AgentToolNames.CONVERSATION_KEY);
		ok(client.observe(conversation));
		ok(client.call(AgentToolNames.OBSERVE, args(conversation, AgentToolNames.CHANGES_KEY, Boolean.TRUE)));
		ok(client.get(conversation, AgentFixture.referencePropertyName));
		ok(client.call(AgentToolNames.FIND, args(conversation, AgentToolNames.BINDING_KEY, AgentFixture.categoryPropertyName)));
		ok(client.call(AgentToolNames.DESCRIBE_DOCUMENT, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME)));
		AgentAnswer confirmed = client.confirm(Objects.requireNonNull(asked.confirmation()).id(), AgentToolNames.RUN_TASK, arguments);

		assertAll(() -> done(confirmed),
					() -> assertEquals(1, claims("readWhileAsked").size()));
	}

	/**
	 * A wait an {@code answer} issued (the run, confirmed {@code human}, goes on from the agent's answer to its first
	 * committing statement, a delete) is bound to that answer call: the person's confirmations retrying it, of the run
	 * and then of the delete, resume the run and the claim is deleted; once such a wait has expired, the person's
	 * reply is {@code confirmationExpired}, not a bad request, and the claim stays.
	 */
	@Test
	void aPersonsReplyToAWaitAnAnswerIssuedIsBoundAndExpiresLikeAnyOther() {
		String kept = AgentFixtures.claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		String deleted = AgentFixtures.claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		tasks.put("AsksThenDeletes", task("AsksThenDeletes", "deletes", "human", """
				<description>Asks, then deletes a claim.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<steps>
					<open document="AgentFixture" bizId="{el:claim}" />
				""" + ASK + """
					<delete confirmed="true" />
				</steps>
				"""));

		Map<String, Object> answering = answerArguments(question(client.call(AgentToolNames.RUN_TASK, arguments("AsksThenDeletes", Map.of("claim", deleted)))).id(), "a");
		AgentConfirmation run = heldConfirmation(client.call(AgentToolNames.ANSWER, answering));
		AgentConfirmation delete = heldConfirmation(client.confirm(run.id(), AgentToolNames.ANSWER, answering));
		AgentAnswer confirmed = client.confirm(delete.id(), AgentToolNames.ANSWER, answering);
		Map<String, Object> expiring = answerArguments(question(client.call(AgentToolNames.RUN_TASK, arguments("AsksThenDeletes", Map.of("claim", kept)))).id(), "a");
		AgentConfirmation expires = heldConfirmation(client.call(AgentToolNames.ANSWER, expiring));
		TaskRuns.forget(System.currentTimeMillis() + TaskRuns.WAIT_MILLIS);
		AgentAnswer late = client.confirm(expires.id(), AgentToolNames.ANSWER, expiring);
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();

		assertAll(() -> done(confirmed),
					() -> assertNull(persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, deleted), "deleted"),
					() -> assertRefused(late, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertNotNull(persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, kept), "kept"));
	}

	/**
	 * The agent's {@code answer} names its question by id; a person's answer that retries an {@code answer} call (to
	 * the second question, which the agent's answer to the first issued) is a person's: bound to that call, so a retry
	 * of another answer call is {@code confirmationExpired} and the question still waits, and the right retry is taken.
	 */
	@Test
	void aPersonsRetryOfAnAnswerCallIsBoundToThatCall() {
		tasks.put("AsksTwice", task("AsksTwice", "reads", null, """
				<description>Asks twice.</description>
				<outputs><output name="first" type="text" /><output name="second" type="text" /></outputs>
				<steps>
					<new document="AgentFixture" />
					<ask variable="first" message="Which first?"><option code="a" label="A" /><option code="b" label="B" /></ask>
					<ask variable="second" message="Which second?"><option code="c" label="C" /><option code="d" label="D" /></ask>
				</steps>
				"""));

		AgentQuestion first = question(run("AsksTwice"));
		String firstId = first.id();
		Map<String, Object> answered = answerArguments(firstId, "a");
		AgentQuestion second = question(client.call(AgentToolNames.ANSWER, answered));
		String secondId = second.id();
		AgentAnswer anotherCall = client.personAnswers(secondId, "c", AgentToolNames.ANSWER, answerArguments(firstId, "b"));
		boolean stillWaits = EXT.getTaskRunner().isRunWait(key(), secondId);
		AgentAnswer retried = client.personAnswers(secondId, "d", AgentToolNames.ANSWER, answered);

		assertAll(() -> assertRefused(anotherCall, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertTrue(stillWaits, "the question still waits"),
					() -> assertEquals(Map.of("first", "a", "second", "d"), outputs(done(retried))));
	}

	/**
	 * The places a run's calls hold among the key's run conversations count against another run of the key, so that
	 * two runs cannot pass the cap together: with a run waiting on six conversations and four places held for its
	 * calls, another run's {@code new} is refused {@code maxRunConversations}; once the places are given back, it runs.
	 */
	@Test
	void placesHeldForOneRunsCallsCountAgainstAnother() {
		StringBuilder six = new StringBuilder();
		for (int i = 0; i < 6; i++) {
			six.append("<new document=\"AgentFixture\" />");
		}
		tasks.put("Six", task("Six", "reads", null, "<description>Opens six claims and asks.</description><steps>" + six + ASK + "</steps>"));
		tasks.put("OpensOne", task("OpensOne", "reads", null, "<description>Opens a claim.</description><steps><new document=\"AgentFixture\" /></steps>"));

		AgentAnswer waiting = run("Six");
		question(waiting);
		String sixRun = (String) Objects.requireNonNull(waiting.detail()).get(AgentToolNames.RUN_KEY);
		TaskRun taken = Objects.requireNonNull(TaskRuns.takeRun(key(), sixRun, System.currentTimeMillis()));
		TaskRuns.release(taken);
		TaskCaller holder = taken.getCaller();
		int places = TaskRuns.MAX_RUN_CONVERSATIONS - 6;
		AgentAnswer refused;
		try {
			for (int i = 0; i < places; i++) {
				TaskRuns.reserve(key(), holder);
			}
			refused = run("OpensOne");
		}
		finally {
			for (int i = 0; i < places; i++) {
				holder.opened();
			}
		}
		AgentAnswer opened = run("OpensOne");

		assertAll(() -> assertEquals(TaskRuns.RUN_CONVERSATIONS, assertRefused(refused, DefaultTaskRunner.TASK_LIMIT).get(AgentToolNames.LIMIT_KEY)),
					() -> done(opened));
	}

	/**
	 * The run's confirmation counts a Java action (Human Action, run twice) and a metadata action (Meta Human, once)
	 * under the operation keys their holds carry, so both are confirmed in-process within their counts: the person is
	 * asked once and Human Count is 3.
	 */
	@Test
	void aJavaActionAndAMetadataActionAreBothCoveredByTheRunsConfirmation() {
		tasks.put("CountsBoth", task("CountsBoth", "external", "human", """
				<description>Runs Human Action twice and Meta Human once.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="CountsBoth" />
					<action name="HumanAction" />
					<action name="HumanAction" />
					<action name="MetaHuman" />
					<ok />
				</steps>
				"""));
		Map<String, Object> arguments = arguments("CountsBoth");

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentConfirmation confirmation = Objects.requireNonNull(asked.confirmation(), () -> asked.code() + ": " + asked.message() + ' ' + asked.detail());
		Map<String, Object> done = done(client.confirm(confirmation.id(), AgentToolNames.RUN_TASK, arguments));
		String bizId = (String) list(done, AgentToolNames.SAVED_KEY).get(0).get(Bean.DOCUMENT_ID);

		assertAll(() -> assertEquals(Map.of(HUMAN_ACTION, Integer.valueOf(2), META_HUMAN, Integer.valueOf(1)),
										confirmation.operations()),
					() -> assertEquals(Integer.valueOf(3), gridFixture(bizId).getHumanCount()));
	}

	/**
	 * After the person's yes to a run confirmed {@code human}, a hold past the count they were shown is asked again,
	 * under a new runner id, before it runs. Past Count's confirmation shows Human Action once (its one statement), and
	 * Run Human's change handler then runs it a second time; Calls Meta Human's shows Meta Human once (its one
	 * statement), and the task it calls then runs Meta Human a second time. Each run waits at the second run, showing
	 * that action once. Past Count, confirmed again, is saved with Human Action run twice; Calls Meta Human, ended
	 * without commit at that wait, saves nothing.
	 */
	@Test
	void aHoldPastTheCountThePersonWasShownIsAskedAgain() {
		tasks.put("PastCount", task("PastCount", "external", "human", """
				<description>Runs Human Action, then a handler that runs it again.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="PastCount" />
					<action name="HumanAction" />
					<set binding="runHuman" expression="{el:true}" />
					<ok />
				</steps>
				"""));
		tasks.put("MetaHumanCallee", task("MetaHumanCallee", "external", "human", """
				<description>Runs Meta Human.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="MetaHumanCallee" />
					<action name="MetaHuman" />
					<ok />
				</steps>
				"""));
		tasks.put("CallsMetaHuman", task("CallsMetaHuman", "external", "human", """
				<description>Runs Meta Human, then calls a task that runs it again.</description>
				<steps>
					<new document="AgentGridFixture" />
					<set binding="name" expression="CallsMetaHuman" />
					<action name="MetaHuman" />
					<call task="MetaHumanCallee" />
					<ok />
				</steps>
				"""));
		Map<String, Object> pastCount = arguments("PastCount");
		Map<String, Object> callsMetaHuman = arguments("CallsMetaHuman");

		AgentConfirmation pastCountRun = confirmation(client.call(AgentToolNames.RUN_TASK, pastCount));
		String pastCountRunId = pastCountRun.id();
		AgentAnswer pastCountHeld = client.confirm(pastCountRunId, AgentToolNames.RUN_TASK, pastCount);
		Map<String, Object> pastCountDetail = assertRefused(pastCountHeld, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED);
		AgentConfirmation pastCountAgain = confirmation(pastCountHeld);
		String pastCountAgainId = pastCountAgain.id();
		Map<String, Object> done = done(client.confirm(pastCountAgainId, AgentToolNames.RUN_TASK, pastCount));
		String bizId = (String) list(done, AgentToolNames.SAVED_KEY).get(0).get(Bean.DOCUMENT_ID);
		AgentConfirmation callsRun = confirmation(client.call(AgentToolNames.RUN_TASK, callsMetaHuman));
		AgentAnswer callsHeld = client.confirm(callsRun.id(), AgentToolNames.RUN_TASK, callsMetaHuman);
		Map<String, Object> callsDetail = assertRefused(callsHeld, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED);
		AgentConfirmation callsAgain = confirmation(callsHeld);
		Map<String, Object> discarded = ended(endTask(callsDetail.get(AgentToolNames.RUN_KEY), false));

		Map<String, Integer> humanOnce = Map.of(HUMAN_ACTION, Integer.valueOf(1));
		Map<String, Integer> metaHumanOnce = Map.of(META_HUMAN, Integer.valueOf(1));
		assertAll(() -> assertEquals(humanOnce, pastCountRun.operations(), "Past Count shows Human Action once"),
					() -> assertEquals(humanOnce, pastCountAgain.operations()),
					() -> assertNotEquals(pastCountRunId, pastCountAgainId),
					() -> assertEquals("steps[3]", pastCountDetail.get(DefaultTaskRunner.STEP_KEY), pastCountDetail.toString()),
					() -> assertEquals("set", pastCountDetail.get(DefaultTaskRunner.STATEMENT_KEY)),
					() -> assertEquals(Integer.valueOf(2), gridFixture(bizId).getHumanCount(), "Human Action by its statement and by the handler"),
					() -> assertEquals(metaHumanOnce, callsRun.operations(), "Calls Meta Human shows Meta Human once"),
					() -> assertEquals(metaHumanOnce, callsAgain.operations()),
					() -> assertEquals("action", callsDetail.get(DefaultTaskRunner.STATEMENT_KEY), callsDetail.toString()),
					() -> assertEquals(List.of(), discarded.get(AgentToolNames.SAVED_KEY)),
					() -> assertTrue(grids("CallsMetaHuman").isEmpty(), "nothing is saved before a second yes"),
					() -> assertTrue(grids("MetaHumanCallee").isEmpty(), "nothing is saved before a second yes"));
	}

	/**
	 * A previewed run whose conversation the key's later conversations evicted (a key keeps 20) answers
	 * {@code taskEnded} to {@code endTask}, with or without {@code commit}, and saves nothing.
	 */
	@Test
	void aPreviewedRunWhoseConversationWasEvictedIsEnded() {
		tasks.put("Previews", task("Previews", "creates", "preview", SAVES.formatted("evictedPreview")));
		Map<String, Object> preview = previewed(run("Previews"));
		Object run = preview.get(AgentToolNames.RUN_KEY);

		cancel(open(DefaultTaskRunner.MOST_OPEN_CONVERSATIONS));
		AgentAnswer evicted = client.observe((String) preview.get(AgentToolNames.CONVERSATION_KEY));
		AgentAnswer ended = endTask(run, true);
		AgentAnswer again = endTask(run, false);

		assertAll(() -> assertRefused(evicted, AgentRefusal.CONVERSATION_ENDED),
					() -> assertRefused(ended, DefaultTaskRunner.TASK_ENDED),
					() -> assertRefused(again, DefaultTaskRunner.TASK_ENDED),
					() -> assertTrue(claims("evictedPreview").isEmpty()),
					() -> assertEquals(0, TaskRuns.runConversations(key()), "the run ended"));
	}

	/**
	 * A fault while a run's wait is answered (here its pending changes cannot be read, so the preview cannot be shown)
	 * answers {@code taskFailed} with the cause {@code exception}, the run and what it saved, as any other fault of the
	 * runner; the run has ended, with nothing saved and nothing left open.
	 */
	@Test
	void aFaultWhileAWaitIsAnsweredFailsTheRunWithWhatItSaved() {
		tasks.put("Previews", task("Previews", "creates", "preview", SAVES.formatted("faulted")));
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		doAnswer(invocation -> (AgentToolNames.OBSERVE.equals(invocation.getArgument(1)) &&
									((Map<?, ?>) invocation.getArgument(2)).containsKey(AgentToolNames.CHANGES_KEY)) ?
										new AgentAnswer(null, AgentRefusal.BAD_REQUEST, "No changes") :
										invocation.callRealMethod())
			.when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		AgentAnswer answer;
		try {
			answer = run("Previews");
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}
		Map<String, Object> failed = assertRefused(answer, DefaultTaskRunner.TASK_FAILED);
		int open = AgentConversations.count(key());

		assertAll(() -> assertEquals(DefaultTaskRunner.EXCEPTION_CODE, map(failed, DefaultTaskRunner.CAUSE_KEY).get(AgentToolNames.CODE_KEY), failed.toString()),
					() -> assertEquals(List.of(), failed.get(AgentToolNames.SAVED_KEY), failed.toString()),
					() -> assertTrue(failed.get(AgentToolNames.RUN_KEY) instanceof String, failed.toString()),
					() -> assertEquals(0, open, "the run has ended"),
					() -> assertTrue(claims("faulted").isEmpty()));
	}

	/** Returns the client's principal key. */
	private String key() {
		return client.principal().key();
	}

	/** Runs a task of the kitchen sink with no inputs. */
	private AgentAnswer run(String name) {
		return client.call(AgentToolNames.RUN_TASK, arguments(name));
	}

	/** Builds the arguments of {@code runTask} for a task of the kitchen sink with no inputs. */
	private static Map<String, Object> arguments(String name) {
		return arguments(name, Map.of());
	}

	/** Builds the arguments of {@code runTask} for a task of the kitchen sink with its inputs. */
	private static Map<String, Object> arguments(String name, Map<String, Object> inputs) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.TASK_KEY, KITCHEN_SINK + '.' + name);
		result.put(AgentToolNames.INPUTS_KEY, inputs);
		return result;
	}

	/** Answers a run's question as the agent, through {@code answer} without {@code c}. */
	private AgentAnswer answer(String questionId, String code) {
		return client.call(AgentToolNames.ANSWER, answerArguments(questionId, code));
	}

	/** Ends a previewed run. */
	private AgentAnswer endTask(Object run, boolean commit) {
		return client.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, run, AgentToolNames.COMMIT_KEY, Boolean.valueOf(commit)));
	}

	/** Builds the arguments of the agent's {@code answer} to a run's question. */
	private static Map<String, Object> answerArguments(String questionId, String code) {
		return Map.of(AgentToolNames.ID_KEY, questionId, AgentToolNames.CODE_KEY, code);
	}

	/** Asserts a call is held for the person's confirmation, and returns the confirmation. */
	private static AgentConfirmation heldConfirmation(AgentAnswer answer) {
		String code = answer.code();
		assertEquals(AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.confirmation());
	}

	/** Asserts a run is discarded, checks it against {@code endTask}'s output schema, and returns it. */
	private static Map<String, Object> ended(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(AgentToolNames.END_TASK)).outputSchema(), AgentToolNames.END_TASK);
		assertEquals(AgentToolNames.DISCARDED_STATUS, result.get(AgentToolNames.STATUS_KEY));
		return result;
	}

	/** Opens new claims as the agent, returning their conversations. */
	private List<String> open(int count) {
		List<String> result = new ArrayList<>(count);
		for (int i = 0; i < count; i++) {
			result.add((String) ok(client.call(AgentToolNames.OPEN, AgentConversationClient.open(AgentFixture.DOCUMENT_NAME))).get(AgentToolNames.CONVERSATION_KEY));
		}
		return result;
	}

	/** Cancels the agent's conversations. */
	private void cancel(List<String> conversations) {
		for (String conversation : conversations) {
			client.call(AgentToolNames.CANCEL, args(conversation));
		}
	}

	/** Asserts an answer asks the person to confirm, and returns its confirmation. */
	private static AgentConfirmation confirmation(AgentAnswer answer) {
		return Objects.requireNonNull(answer.confirmation(), () -> answer.code() + ": " + answer.message() + ' ' + answer.detail());
	}

	/** Asserts a run asks a question, and returns it. */
	private static AgentQuestion question(AgentAnswer answer) {
		String code = answer.code();
		assertEquals(AgentAnswer.QUESTION_PENDING, code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.question());
	}

	/** Asserts a run previewed, checks the preview against {@code runTask}'s output schema, and returns it. */
	private static Map<String, Object> previewed(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(AgentToolNames.RUN_TASK)).outputSchema(), AgentToolNames.RUN_TASK);
		assertEquals(AgentToolNames.PREVIEWED_STATUS, result.get(AgentToolNames.STATUS_KEY));
		return result;
	}

	/** Asserts a run is done, checks it against {@code runTask}'s output schema, and returns it. */
	private static Map<String, Object> done(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(AgentToolNames.RUN_TASK)).outputSchema(), AgentToolNames.RUN_TASK);
		assertEquals(AgentToolNames.DONE_STATUS, result.get(AgentToolNames.STATUS_KEY));
		return result;
	}

	/** Asserts a call answered a result, and returns it. */
	private static Map<String, Object> ok(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Returns a run's outputs. */
	private static Map<String, Object> outputs(Map<String, Object> done) {
		return map(done, AgentToolNames.OUTPUTS_KEY);
	}

	/** Returns a map in a map. */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/** Returns a list of maps in a map. */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> list(Map<String, Object> map, String key) {
		return (List<Map<String, Object>>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/** Returns the claims in the database with a reference, as committed. */
	private static List<AgentFixture> claims(String reference) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentFixture.referencePropertyName, reference);
		return query.beanResults();
	}

	/** Returns the grid fixtures in the database with a name, as committed. */
	private static List<AgentGridFixture> grids(String name) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentGridFixture.namePropertyName, name);
		return query.beanResults();
	}

	/** Returns a grid fixture from the database, as committed. */
	private static AgentGridFixture gridFixture(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		return Objects.requireNonNull(persistence.retrieve(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME, bizId), bizId);
	}
}
