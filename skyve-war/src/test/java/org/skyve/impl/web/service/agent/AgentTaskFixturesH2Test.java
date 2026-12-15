package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.claim;

import java.math.BigDecimal;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.content.AbstractContentManager;
import org.skyve.impl.content.FileSystemContentManager;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * Runs every fixture task of the kitchen sink's {@code tasks} folder through {@code runTask}, as the repository reads
 * them (no stub): the grid rows, approval, upload, delete, new claim, frame rows and actions tasks, each to its
 * outcome. The 3b fixtures wait: the ask and find tasks for an answer, the preview task at its preview, and the human
 * and delete tasks for the person's confirmation of the run (and of each delete), each then resumed to its outcome.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentTaskFixturesH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String FARES = "Fares";

	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;

	/**
	 * Lets the customer's users use agents, switches access control off (no menu item of the agent's user reaches
	 * every fixture), and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
		// a run a test left waiting is forgotten, its conversations with it, as if it expired
		TaskRuns.forget(Long.MAX_VALUE);
	}

	/**
	 * The grid rows task makes a grid fixture with its rows and lines, renames every row after the fixture (the second
	 * row removed) and saves it.
	 */
	@Test
	void agentGridRowsSavesTheGridWithItsRowsRenamed() {
		Map<String, Object> inputs = new LinkedHashMap<>();
		inputs.put("gridName", "Grid");
		inputs.put("firstAmount", new BigDecimal("3.50"));
		inputs.put("lines", List.of(Map.of("name", "L1", "amount", new BigDecimal("1.00")), Map.of("name", "L2", "amount", new BigDecimal("2.00"))));

		AgentGridFixture grid = retrieve(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME, savedId(done(run("AgentGridRows", inputs))));

		assertAll(() -> assertEquals("Grid", grid.getName()),
					() -> assertEquals(1, grid.getRows().size(), "the second row removed"),
					() -> assertEquals("Grid", grid.getRows().get(0).getName(), "renamed after the fixture"),
					() -> assertEquals(2, grid.getLines().size()));
	}

	/**
	 * The approval task opens a claim, approves it and saves it.
	 */
	@Test
	void approveAgentFixtureApprovesTheClaim() {
		String bizId = claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true)).getBizId();

		done(run("ApproveAgentFixture", Map.of("claim", bizId)));

		AgentFixture approved = retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId);
		assertEquals(Boolean.TRUE, approved.getApproved());
	}

	/**
	 * The upload task attaches its file to a new upload fixture and cancels, as the upload fixture is not persistent:
	 * it is done, and nothing is saved.
	 */
	@Test
	void attachUploadContentAttachesAndCancels() {
		Class<? extends AbstractContentManager> originalContentManager = AbstractContentManager.IMPLEMENTATION_CLASS;
		boolean originalFileStorage = UtilImpl.CONTENT_FILE_STORAGE;
		AbstractContentManager.IMPLEMENTATION_CLASS = FileSystemContentManager.class;
		UtilImpl.CONTENT_FILE_STORAGE = true;
		try {
			Map<String, Object> file = Map.of("fileName", "receipt.txt",
												"contentType", "text/plain",
												"base64", Base64.getEncoder().encodeToString("A receipt".getBytes()));

			Map<String, Object> done = done(run("AttachUploadContent", Map.of("file", file)));

			assertEquals(List.of(), saved(done));
		}
		finally {
			AbstractContentManager.IMPLEMENTATION_CLASS = originalContentManager;
			UtilImpl.CONTENT_FILE_STORAGE = originalFileStorage;
		}
	}

	/**
	 * The delete task is confirmed {@code human}: the run stops before the delete and asks the person to confirm the
	 * run, showing the delete's confirm text and that each delete is asked as it is met; once confirmed, the delete is
	 * held for the person again, under a new runner id, titled with the record; once that is confirmed, the claim is
	 * deleted. Each confirmation is the transport's retry of {@code runTask} with the person's yes.
	 */
	@Test
	void deleteAgentFixtureIsConfirmedForTheRunThenForTheDelete() {
		String bizId = claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true)).getBizId();
		Map<String, Object> arguments = arguments("DeleteAgentFixture", Map.of("claim", bizId));

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentConfirmation run = Objects.requireNonNull(asked.confirmation(), () -> asked.code() + ": " + asked.message() + " " + asked.detail());
		String runId = run.id();
		AgentAnswer held = client.confirm(runId, AgentToolNames.RUN_TASK, arguments);
		AgentConfirmation delete = Objects.requireNonNull(held.confirmation(), () -> held.code() + ": " + held.message() + " " + held.detail());
		boolean staysWhileHeld = exists(bizId);
		String deleteId = delete.id();
		AgentAnswer deleted = client.confirm(deleteId, AgentToolNames.RUN_TASK, arguments);

		String runMessage = run.message();
		String deleteTitle = delete.title();
		assertAll(() -> assertRefused(asked, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED),
					() -> assertTrue(runMessage.contains("Each delete is asked of you as the run meets it."), runMessage),
					() -> assertTrue(runMessage.contains("Do you want to delete this Agent Fixture?"), runMessage),
					() -> assertRefused(held, AgentAnswer.HUMAN_CONFIRMATION_REQUIRED),
					() -> assertNotEquals(runId, deleteId),
					() -> assertTrue(deleteTitle.contains("Claim for 22.00"), "titled with the record: " + deleteTitle),
					() -> assertTrue(staysWhileHeld, "the claim stays while the delete is held"),
					() -> done(deleted),
					() -> assertFalse(exists(bizId), "the claim is deleted"));
	}

	/**
	 * The ask task saves a claim, then asks whether to approve it, each option with its label; the agent's answer
	 * (the {@code answer} tool without {@code c}) resumes the run after the ask: the claim is approved and closed, and
	 * nothing before the ask ran again (the flag's handler counted once). A person's decline instead fails
	 * the run at the ask, its {@code onFailure} runs, and the saved claim stays unapproved.
	 */
	@Test
	void askApprovalResumesAfterTheAskOrFailsOnADecline() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		Map<String, Object> inputs = Map.of("kind", "Travel", "category", FARES, "amount", new BigDecimal("22.00"));
		Map<String, Object> arguments = arguments("AskApproval", inputs);

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentQuestion question = Objects.requireNonNull(asked.question(), () -> asked.code() + ": " + asked.message() + " " + asked.detail());
		Map<String, Object> done = done(client.call(AgentToolNames.ANSWER, Map.of(AgentToolNames.ID_KEY, question.id(), AgentToolNames.CODE_KEY, "approve")));
		List<Map<String, Object>> saved = saved(done);
		AgentFixture approved = retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, (String) saved.get(0).get(Bean.DOCUMENT_ID));
		AgentAnswer again = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentQuestion second = Objects.requireNonNull(again.question(), () -> again.code() + ": " + again.message() + " " + again.detail());
		AgentAnswer declined = client.personAnswers(second.id(), null, AgentToolNames.RUN_TASK, arguments);
		Map<String, Object> failed = assertRefused(declined, DefaultTaskRunner.TASK_FAILED);
		AgentFixture left = retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, (String) saved(failed).get(0).get(Bean.DOCUMENT_ID));

		String declinedMessage = declined.message();
		assertAll(() -> assertEquals("Approval", question.title()),
					() -> assertEquals("Approve the claim?", question.message()),
					() -> assertEquals(List.of(new AgentQuestion.Option("approve", "Approve it"), new AgentQuestion.Option("leave", "Leave it unapproved")),
										question.options()),
					() -> assertEquals(Map.of("choice", "approve"), outputs(done)),
					() -> assertEquals(1, saved.size(), saved.toString()),
					() -> assertEquals(Integer.valueOf(1), approved.getReviewedCount(), "nothing before the ask ran again"),
					() -> assertEquals(Boolean.TRUE, approved.getApproved()),
					() -> assertEquals(TaskCaller.DECLINED, cause(failed).get(AgentToolNames.CODE_KEY), failed.toString()),
					() -> assertEquals("steps[7]", failed.get(DefaultTaskRunner.STEP_KEY), failed.toString()),
					() -> assertTrue(String.valueOf(declinedMessage).contains("onFailure"), declinedMessage),
					() -> assertNotEquals(Boolean.TRUE, left.getApproved(), "the saved claim stays unapproved"));
	}

	/**
	 * The find that asks: a search that finds two categories asks which one, each category's bizId as its code and its
	 * description as its label; the chosen one is set and the claim saved in it.
	 */
	@Test
	void askCategoryAsksWhichCategoryWhenTheSearchFindsSeveral() {
		String fares = category(FARES, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String taxi = category("Taxi Fares", AgentFixtureCategory.Kind.travel, true, true).getBizId();

		AgentAnswer asked = run("AskCategory", Map.of("kind", "Travel", "category", "Fares", "amount", new BigDecimal("22.00")));
		AgentQuestion question = Objects.requireNonNull(asked.question(), () -> asked.code() + ": " + asked.message() + " " + asked.detail());
		Map<String, Object> done = done(client.call(AgentToolNames.ANSWER, Map.of(AgentToolNames.ID_KEY, question.id(), AgentToolNames.CODE_KEY, taxi)));
		AgentFixture claim = retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, savedId(done));
		AgentFixtureCategory category = claim.getCategory();

		assertAll(() -> assertEquals(Set.of(fares, taxi), Set.copyOf(question.buttons())),
					() -> assertTrue(question.options().stream().anyMatch(option -> taxi.equals(option.code()) && "Taxi Fares".equals(option.label())), question.toString()),
					() -> assertEquals(taxi, outputs(done).get("categoryId")),
					() -> assertEquals(taxi, (category == null) ? null : category.getBizId()));
	}

	/**
	 * Candidates of the find that share a description are told apart by their place among those that share it, so the
	 * person is never shown two choices alike; a description no other candidate has is shown as it is.
	 */
	@Test
	void askCategoryTellsApartCategoriesThatShareADescription() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		category("Taxi Fares", AgentFixtureCategory.Kind.travel, true, true);

		AgentAnswer asked = run("AskCategory", Map.of("kind", "Travel", "category", "Fares", "amount", new BigDecimal("22.00")));
		AgentQuestion question = Objects.requireNonNull(asked.question(), () -> asked.code() + ": " + asked.message() + " " + asked.detail());
		List<String> labels = question.options().stream().map(AgentQuestion.Option::label).toList();

		assertAll(() -> assertEquals(Set.of(FARES + " (1)", FARES + " (2)", "Taxi Fares"), Set.copyOf(labels)),
					() -> assertEquals(3, labels.size(), labels::toString));
	}

	/**
	 * The preview task stops before its first commit and answers the pending changes of its two conversations: the
	 * claim with the server's tax split (22.00 gives 20.00 and 2.00) and the grid fixture with a row added; nothing is
	 * saved. {@code endTask} with {@code commit} runs the rest: both are saved and the tax is the output. A second
	 * preview discarded saves nothing, and its run is gone.
	 */
	@Test
	void previewClaimPreviewsThenCommitsOrDiscards() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		Map<String, Object> inputs = Map.of("kind", "Travel", "category", FARES, "amount", new BigDecimal("22.00"), "gridName", "Previewed grid");

		Map<String, Object> preview = done(run("PreviewClaim", inputs));
		String pending = String.valueOf(preview.get(AgentToolNames.PENDING_KEY));
		int gridsBefore = count(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME);
		Map<String, Object> committed = done(client.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, preview.get(AgentToolNames.RUN_KEY), AgentToolNames.COMMIT_KEY, Boolean.TRUE)));
		List<Map<String, Object>> saved = saved(committed);
		AgentFixture claim = retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, (String) saved.get(1).get(Bean.DOCUMENT_ID));
		AgentGridFixture grid = retrieve(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME, (String) saved.get(0).get(Bean.DOCUMENT_ID));
		List<String> rows = grid.getRows().stream().map(AgentGridFixtureRow::getName).toList();
		Map<String, Object> second = done(run("PreviewClaim", inputs));
		Object secondRun = second.get(AgentToolNames.RUN_KEY);
		Map<String, Object> discarded = done(client.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, secondRun, AgentToolNames.COMMIT_KEY, Boolean.FALSE)));
		AgentAnswer gone = client.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, secondRun, AgentToolNames.COMMIT_KEY, Boolean.TRUE));

		assertAll(() -> assertEquals(AgentToolNames.PREVIEWED_STATUS, preview.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(Map.of(DefaultTaskRunner.STEP_KEY, "steps[10]", DefaultTaskRunner.STATEMENT_KEY, "ok"), preview.get(AgentToolNames.STOPPED_BEFORE_KEY)),
					() -> assertTrue(pending.contains("binding=amountExTax, from=null, to=20.00"), pending),
					() -> assertTrue(pending.contains("binding=amountTax, from=null, to=2.00"), pending),
					() -> assertTrue(pending.contains("added=[{binding=rows, bizId="), pending),
					() -> assertEquals(0, gridsBefore, "nothing saved by the preview"),
					() -> assertEquals(AgentToolNames.DONE_STATUS, committed.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs(committed).get("tax")))), committed.toString()),
					() -> assertEquals(new Decimal2("20.00"), claim.getAmountExTax()),
					() -> assertEquals(List.of("Previewed"), rows, "the row added"),
					() -> assertEquals(Map.of(AgentToolNames.RUN_KEY, secondRun, AgentToolNames.STATUS_KEY, AgentToolNames.DISCARDED_STATUS, AgentToolNames.SAVED_KEY, List.of()),
										discarded, "a preview saved nothing before it stopped"),
					() -> assertEquals(1, count(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME), "the discarded run saved nothing"),
					() -> assertRefused(gone, DefaultTaskRunner.TASK_ENDED));
	}

	/**
	 * The human task stops before its save and asks the person once, showing Meta Human with the count its input fixes
	 * (two names: 2 times) and Human Action, reached only through Run Human's change handler, with no fixed count; the
	 * confirmation's operations hold only the fixed count. Once confirmed, both Meta Humans and Human Action run without
	 * asking again, each counting in Human Count, and the fixture is saved with Human Count 3.
	 */
	@Test
	void humanGridActionsAsksOnceForTheRunsHumanActions() {
		Map<String, Object> inputs = Map.of("gridName", "Human grid", "names", List.of(Map.of("name", "A"), Map.of("name", "B")));
		Map<String, Object> arguments = arguments("HumanGridActions", inputs);

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments);
		AgentConfirmation confirmation = Objects.requireNonNull(asked.confirmation(), () -> asked.code() + ": " + asked.message() + " " + asked.detail());
		Map<String, Object> done = done(client.confirm(confirmation.id(), AgentToolNames.RUN_TASK, arguments));
		AgentGridFixture grid = retrieve(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME, (String) saved(done).get(0).get(Bean.DOCUMENT_ID));

		String message = confirmation.message();
		assertAll(() -> assertTrue(message.contains("kitchensink.AgentGridFixture.MetaHuman: 2 times"), message),
					() -> assertTrue(message.contains("kitchensink.AgentGridFixture.HumanAction: as many times as the run reaches it"), message),
					() -> assertEquals(Map.of("kitchensink.AgentGridFixture.MetaHuman", Integer.valueOf(2)), confirmation.operations()),
					() -> assertEquals(Integer.valueOf(3), grid.getHumanCount(), "Meta Human twice and Human Action once"),
					() -> assertEquals(Boolean.TRUE, grid.getRunHuman()));
	}

	/**
	 * {@code describeTask} of the delete task gives its confirmation and its delete as a hold.
	 */
	@Test
	void deleteAgentFixtureHoldsForItsDelete() {
		AgentAnswer described = client.call(AgentToolNames.DESCRIBE_TASK, Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".DeleteAgentFixture"));
		Map<String, Object> result = done(described);

		assertAll(() -> assertEquals("human", result.get(AgentToolNames.CONFIRM_KEY)),
					() -> assertEquals(List.of(Map.of(AgentToolNames.KIND_KEY, "delete", AgentToolNames.NAME_KEY, "kitchensink.AgentFixture")),
										result.get(AgentToolNames.HOLDS_KEY)),
					() -> assertEquals(Boolean.TRUE, result.get(AgentToolNames.SCANNED_KEY)));
	}

	/**
	 * The new claim task saves a claim in the category found by name and answers its tax: 2.00 of 22.00 at 10 percent.
	 */
	@Test
	void newAgentFixtureAnswersTheTax() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		Map<String, Object> inputs = new LinkedHashMap<>();
		inputs.put("kind", "Travel");
		inputs.put("amount", new BigDecimal("22.00"));
		inputs.put("reference", "T-1");
		inputs.put("categoryName", FARES);

		Map<String, Object> done = done(run("NewAgentFixture", inputs));

		AgentFixture saved = retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, savedId(done));
		assertAll(() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs(done).get("tax")))), done.toString()),
					() -> assertEquals("T-1", saved.getReference()),
					() -> assertEquals(FARES, Objects.requireNonNull(saved.getCategory()).getName()));
	}

	/**
	 * The frame rows task finds the category, makes a grid fixture in it with two rows, renames each row after the
	 * fixture and saves it with OK.
	 */
	@Test
	void renameFrameRowsSavesTheRowsRenamed() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);

		AgentGridFixture grid = retrieve(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME,
											savedId(done(run("RenameFrameRows", Map.of("name", "Frame", "categoryName", FARES)))));

		assertAll(() -> assertEquals(FARES, Objects.requireNonNull(grid.getCategory()).getName()),
					() -> assertEquals(List.of("Frame", "Frame"), grid.getRows().stream().map(AgentGridFixtureRow::getName).toList()));
	}

	/**
	 * The actions task runs the toolbar action and reads its outcome, then calls the new claim task twice, without the
	 * callee's optional category, answering the tax of the first: two claims are saved.
	 */
	@Test
	void runActionsFixtureRunsItsActionAndCalls() {
		Map<String, Object> done = done(run("RunActionsFixture", Map.of("amount", new BigDecimal("22.00"))));

		Map<String, Object> outputs = outputs(done);
		assertAll(() -> assertEquals(2, saved(done).size(), done.toString()),
					() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs.get("tax")))), done.toString()),
					() -> assertTrue(outputs.containsKey("outcome"), done.toString()));
	}

	/**
	 * Runs a task of the kitchen sink through {@code runTask} as the client's agent.
	 */
	private AgentAnswer run(String name, Map<String, Object> inputs) {
		return client.call(AgentToolNames.RUN_TASK, arguments(name, inputs));
	}

	/**
	 * Builds the arguments of {@code runTask} for a task of the kitchen sink.
	 */
	private static Map<String, Object> arguments(String name, Map<String, Object> inputs) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.TASK_KEY, KITCHEN_SINK + '.' + name);
		result.put(AgentToolNames.INPUTS_KEY, inputs);
		return result;
	}

	/**
	 * Returns the inner cause of a {@code taskFailed} refusal's detail.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> cause(Map<String, Object> failed) {
		return (Map<String, Object>) Objects.requireNonNull(failed.get(DefaultTaskRunner.CAUSE_KEY), failed::toString);
	}

	/**
	 * Indicates whether a claim is in the database, as committed.
	 */
	private static boolean exists(String bizId) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		return persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId) != null;
	}

	/**
	 * Counts the committed records of a document.
	 */
	private static int count(String moduleName, String documentName) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		return persistence.newDocumentQuery(moduleName, documentName).beanResults().size();
	}

	/**
	 * Asserts a call answered a result, not a refusal, and returns it.
	 */
	private static Map<String, Object> done(AgentAnswer answer) {
		String code = answer.code();
		assertEquals(null, code, code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/**
	 * Returns a run's outputs.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> outputs(Map<String, Object> done) {
		return (Map<String, Object>) Objects.requireNonNull(done.get(AgentToolNames.OUTPUTS_KEY), done::toString);
	}

	/**
	 * Returns the records a run saved.
	 */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> saved(Map<String, Object> done) {
		return (List<Map<String, Object>>) Objects.requireNonNull(done.get(AgentToolNames.SAVED_KEY), done::toString);
	}

	/**
	 * Returns the bizId of the one record a run saved.
	 */
	private static String savedId(Map<String, Object> done) {
		List<Map<String, Object>> saved = saved(done);
		assertEquals(1, saved.size(), saved.toString());
		return (String) saved.get(0).get(Bean.DOCUMENT_ID);
	}

	/**
	 * Retrieves a committed record, failing if there is none.
	 */
	private static <T extends Bean> T retrieve(String moduleName, String documentName, String bizId) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		return Objects.requireNonNull(persistence.<T> retrieve(moduleName, documentName, bizId), bizId);
	}
}
