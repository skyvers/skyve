package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;

import modules.admin.User.UserExtension;
import modules.admin.domain.Task;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;

/**
 * Runs saved tasks ({@code admin.Task} rows saved through the persistence, so that the Task Bizlet validates them)
 * through the agent service, with each of the run's waits: a saved task that deletes, confirmed {@code human}, has the
 * person confirm the run and then the delete, which names its record, and deletes nothing before that yes nor when the
 * agent ends the run instead (checklist item 7); a saved task confirmed {@code preview} previews, and
 * {@code endTask} with {@code commit} saves; and a saved task's question is answered through {@code answer}.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class StoredTaskRunsH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String DELETE_MESSAGE = "Do you want to delete this Agent Fixture?";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private UserExtension owner;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off, and makes a client for an agent of a user
	 * with the kitchen sink's role, who owns the saved tasks.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		owner = agentUser(AGENT_USER, DEV);
		client = new AgentConversationClient(u, owner);
	}

	/**
	 * Forgets every run a test left waiting, then restores access control, the customer's agent roles and the test
	 * user on the persistence.
	 */
	@AfterEach
	void restore() {
		TaskRuns.forget(Long.MAX_VALUE);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A saved task that deletes, confirmed {@code human} (checklist item 7): the person confirms the run, which shows
	 * the delete's confirmation text; the delete is then held for the person again, titled with the record it deletes;
	 * once that is confirmed the claim is deleted, and not before. A run the person does not confirm, which the agent
	 * then ends with {@code commit} false, deletes nothing.
	 */
	@Test
	void aSavedTaskThatDeletesIsConfirmedByThePersonNamingTheRecord() {
		AgentFixtureCategory fares = AgentFixtures.category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		AgentFixture deleted = AgentFixtures.claim(fares);
		AgentFixture kept = AgentFixtures.claim(fares);
		String key = saved("DeleteClaim", "deletes", "human", "Deletes a claim.",
							"<inputs><input name=\"claim\" type=\"text\" required=\"true\" /></inputs>" +
							"<steps><open document=\"AgentFixture\" bizId=\"{el:claim}\" /><delete /></steps>");
		String deletedId = deleted.getBizId();
		Map<String, Object> arguments = arguments(key, Map.of("claim", deletedId));

		AgentConfirmation run = held(client.call(AgentToolNames.RUN_TASK, arguments));
		boolean keptWhileTheRunIsAsked = exists(deletedId);
		String runId = run.id();
		AgentConfirmation delete = held(client.confirm(runId, AgentToolNames.RUN_TASK, arguments));
		boolean keptWhileTheDeleteIsAsked = exists(deletedId);
		String deleteId = delete.id();
		AgentAnswer done = client.confirm(deleteId, AgentToolNames.RUN_TASK, arguments);
		boolean gone = ! exists(deletedId);

		String keptId = kept.getBizId();
		Map<String, Object> declining = arguments(key, Map.of("claim", keptId));
		AgentConfirmation declinedRun = held(client.call(AgentToolNames.RUN_TASK, declining));
		AgentAnswer declinedDelete = client.confirm(declinedRun.id(), AgentToolNames.RUN_TASK, declining);
		held(declinedDelete);
		Object declinedRunId = Objects.requireNonNull(declinedDelete.detail()).get(AgentToolNames.RUN_KEY);
		AgentAnswer ended = endTask(declinedRunId, false);

		String runMessage = run.message();
		assertAll(() -> assertTrue(runMessage.contains(DELETE_MESSAGE), runMessage),
					() -> assertTrue(runMessage.contains("Each delete is asked of you as the run meets it."), runMessage),
					() -> assertTrue(keptWhileTheRunIsAsked, "nothing is deleted before the person confirms the run"),
					() -> assertNotEquals(runId, deleteId),
					() -> assertEquals(DELETE_MESSAGE, delete.message()),
					() -> assertEquals("Agent Fixture: " + deleted.getBizKey(), delete.title(), "the delete names its record"),
					() -> assertTrue(keptWhileTheDeleteIsAsked, "nothing is deleted before the person confirms the delete"),
					() -> assertEquals(AgentToolNames.DONE_STATUS, ok(done).get(AgentToolNames.STATUS_KEY)),
					() -> assertTrue(gone, "deleted once the person confirmed"),
					() -> assertTrue(declinedRunId instanceof String, declinedDelete::toString),
					() -> assertEquals(AgentToolNames.DISCARDED_STATUS, ok(ended).get(AgentToolNames.STATUS_KEY)),
					() -> assertTrue(exists(keptId), "a delete the person did not confirm deletes nothing"));
	}

	/**
	 * A saved task confirmed {@code preview} stops before its first commit with the pending changes, nothing saved;
	 * {@code endTask} with {@code commit} runs the rest, and the claim is saved.
	 */
	@Test
	void aSavedPreviewIsCommittedByEndTask() {
		String key = saved("PreviewedClaim", "creates", "preview", "Previews a claim.",
							"<steps><new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"PreviewedClaim\" /><ok /></steps>");

		Map<String, Object> preview = ok(client.call(AgentToolNames.RUN_TASK, arguments(key, Map.of())));
		List<AgentFixture> whilePreviewed = claims("PreviewedClaim");
		Map<String, Object> committed = ok(endTask(preview.get(AgentToolNames.RUN_KEY), true));

		assertAll(() -> assertEquals(AgentToolNames.PREVIEWED_STATUS, preview.get(AgentToolNames.STATUS_KEY), preview::toString),
					() -> assertEquals(List.of(), whilePreviewed, "nothing is saved by a preview"),
					() -> assertEquals(AgentToolNames.DONE_STATUS, committed.get(AgentToolNames.STATUS_KEY), committed::toString),
					() -> assertEquals(1, claims("PreviewedClaim").size(), "saved by the commit"));
	}

	/**
	 * A saved task's question is asked of the agent, and the agent's {@code answer} resumes the run with the chosen
	 * option, which is its output, and the claim is saved.
	 */
	@Test
	void aSavedTasksQuestionIsAnsweredThroughAnswer() {
		String key = saved("AskedClaim", "creates", null, "Asks, then saves a claim.",
							"<outputs><output name=\"choice\" type=\"text\" /></outputs>" +
							"<steps><new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"AskedClaim\" />" +
								"<ask variable=\"choice\" message=\"Which one?\"><option code=\"a\" label=\"The first\" /><option code=\"b\" label=\"The second\" /></ask>" +
								"<ok /></steps>");

		AgentAnswer asked = client.call(AgentToolNames.RUN_TASK, arguments(key, Map.of()));
		String askedCode = asked.code();
		AgentQuestion question = Objects.requireNonNull(asked.question(), () -> askedCode + ": " + asked.message() + ' ' + asked.detail());
		List<AgentFixture> whileAsked = claims("AskedClaim");
		Map<String, Object> done = ok(client.call(AgentToolNames.ANSWER, Map.of(AgentToolNames.ID_KEY, question.id(), AgentToolNames.CODE_KEY, "b")));

		assertAll(() -> assertEquals(AgentAnswer.QUESTION_PENDING, askedCode),
					() -> assertEquals("Which one?", question.message()),
					() -> assertEquals(List.of(), whileAsked),
					() -> assertEquals(AgentToolNames.DONE_STATUS, done.get(AgentToolNames.STATUS_KEY), done::toString),
					() -> assertEquals(Map.of("choice", "b"), done.get(AgentToolNames.OUTPUTS_KEY)),
					() -> assertEquals(1, claims("AskedClaim").size()));
	}

	/**
	 * Saves and commits a saved task of the kitchen sink, owned by the test's agent user, through the persistence as
	 * the owner's own save would (the Task Bizlet validates it), and returns its key.
	 */
	private String saved(String name, String effect, String confirm, String description, String body) {
		Persistence persistence = CORE.getPersistence();
		User user = ProvidedRepositoryFactory.getNullSafe().retrieveUser(AgentFixtures.CUSTOMER + '/' + owner.getUserName());
		assertNotNull(user);
		AbstractPersistence.get().setUser(user);
		try {
			Task task = Task.newInstance();
			task.setModule(KITCHEN_SINK);
			task.setName(name);
			task.setXml("<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + name + "\" effect=\"" + effect + '"' +
							((confirm == null) ? "" : " confirm=\"" + confirm + '"') + "><description>" + description + "</description>" + body + "</task>");
			Task result;
			try {
				result = persistence.save(task);
			}
			catch (ValidationException e) {
				throw new AssertionError(name + " does not save: " + e.getMessages(), e);
			}
			persistence.commit(false);
			persistence.begin();
			return StoredTaskCatalogue.SAVED_PREFIX + KITCHEN_SINK + '.' + name + '@' + result.getBizUserId();
		}
		finally {
			AbstractPersistence.get().setUser(u);
		}
	}

	/** Builds the arguments of {@code runTask}. */
	private static Map<String, Object> arguments(String key, Map<String, Object> inputs) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.TASK_KEY, key);
		result.put(AgentToolNames.INPUTS_KEY, inputs);
		return result;
	}

	/** Ends a run as the agent. */
	private AgentAnswer endTask(Object run, boolean commit) {
		return client.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, run, AgentToolNames.COMMIT_KEY, Boolean.valueOf(commit)));
	}

	/** Asserts a call is held for the person's confirmation, and returns the confirmation. */
	private static AgentConfirmation held(AgentAnswer answer) {
		assertEquals(AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, answer.code(), () -> answer.code() + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.confirmation());
	}

	/** Asserts a call answered a result, and returns it. */
	private static Map<String, Object> ok(AgentAnswer answer) {
		assertNull(answer.code(), () -> answer.code() + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Indicates whether a claim is in the database, as another request would read it. */
	private boolean exists(String bizId) {
		return AgentFixtures.retrieve(u, bizId) != null;
	}

	/** Returns the committed claims with a reference. */
	private static List<AgentFixture> claims(String reference) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentFixture.referencePropertyName, reference);
		return query.beanResults();
	}
}
