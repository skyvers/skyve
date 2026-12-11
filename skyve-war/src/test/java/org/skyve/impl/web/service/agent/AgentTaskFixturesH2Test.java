package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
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

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.domain.Bean;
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
 * outcome in 3a. Three of them validate but cannot finish as written, and the tests pin where they stop: the upload
 * saves a document that is not persistent, the frame rows' zoom out runs a handler only a person can confirm, and the
 * actions task calls the new claim task without its required category.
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
	 * The delete task is confirmed {@code human}, which only phase 3b runs, so it is {@code unsupported} and the claim
	 * stays.
	 */
	@Test
	void deleteAgentFixtureWaitsForPhase3b() {
		String bizId = claim(category(FARES, AgentFixtureCategory.Kind.travel, true, true)).getBizId();

		assertRefused(run("DeleteAgentFixture", Map.of("claim", bizId)), AgentRefusal.UNSUPPORTED);

		assertEquals(bizId, retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId).getBizId(), "the claim stays");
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
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.TASK_KEY, KITCHEN_SINK + '.' + name);
		arguments.put(AgentToolNames.INPUTS_KEY, inputs);
		return client.call(AgentToolNames.RUN_TASK, arguments);
	}

	/**
	 * Asserts a call answered a result, not a refusal, and returns it.
	 */
	private static Map<String, Object> done(AgentAnswer answer) {
		assertEquals(null, answer.code(), answer.code() + ": " + answer.message() + ' ' + answer.detail());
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
