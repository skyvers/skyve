package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;
import org.skyve.metadata.user.User;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;

/**
 * The preview replay check of {@code draftTask} ({@link AgentDrafts#replay}) and the refusal of a session the builder
 * cannot draft, each outcome on its own: a draft with a file input, one the validator refuses, values that do not fit
 * its inputs, a replay that asks, one that fails, and one that changed nothing the session showed, are each said so;
 * a session with no module to draft in is refused {@code invalid}.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDraftReplayH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = AgentConversationClient.KITCHEN_SINK;
	private static final String CLAIM = "c-claim";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentPrincipal principal;

	/**
	 * Lets the customer's users use agents, switches access control off and makes an agent that may write.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		principal = new AgentConversationClient(u, agentUser(AGENT_USER, DEV)).principal();
	}

	/**
	 * Forgets every log and run a test left, then restores access control, the customer's agent roles and the test
	 * user on the persistence.
	 */
	@AfterEach
	void restore() {
		AgentSessionLog.forget(Long.MAX_VALUE);
		TaskRuns.forget(Long.MAX_VALUE);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/** A draft with a file input is not replayed: the session log keeps a file's hash, not its bytes. */
	@Test
	void aDraftWithAFileIsNotReplayed() {
		String message = replay(claim(call(AgentToolNames.ATTACH, map(AgentToolNames.BINDING_KEY, "receipt", AgentContent.FILE_NAME_KEY, "r.pdf"))));

		assertTrue(message.endsWith("a file is among its inputs, and the session log keeps a file's hash, not its bytes"), message);
	}

	/** A draft the validator refuses as a saved task is not replayed. */
	@Test
	void aDraftThatWouldNotSaveIsNotReplayed() {
		String message = replay(claim(set("internalCode", "IC-1")));

		assertTrue(message.endsWith("it would not save as it is (see its problem decisions)"), message);
	}

	/** Session values that do not fit the draft's inputs are said so. */
	@Test
	void valuesThatDoNotFitTheInputsAreSaidSo() {
		String message = replay(claim(set("amount", "not a number")));

		assertTrue(message.startsWith("The draft was not replayed: the session's values do not fit its inputs ("), message);
	}

	/** A replay that asks a question before its first commit (a find several records match) is said so. */
	@Test
	void aReplayThatAsksIsSaidSo() {
		AgentFixtures.category("Twin", AgentFixtureCategory.Kind.travel, true, true);
		AgentFixtures.category("Twin", AgentFixtureCategory.Kind.travel, true, true);

		String message = replay(claim(call(AgentToolNames.FIND, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.TEXT_KEY, "Twin")),
										set("category", DraftCall.answerOf(3))));

		assertTrue(message.startsWith("The replay waited (ASK) before its first commit"), message);
	}

	/** A replay whose step fails before its first commit (a find no record matches) is said so. */
	@Test
	void aReplayThatFailsIsSaidSo() {
		String message = replay(claim(call(AgentToolNames.FIND, map(AgentToolNames.BINDING_KEY, "category", AgentToolNames.TEXT_KEY, "Nothing Like It")),
										set("category", DraftCall.answerOf(3))));

		assertTrue(message.startsWith("The replay with the session's values failed before its first commit (Nothing matched)"), message);
	}

	/** A replay of steps the session never saw answered has nothing to compare, and says so. */
	@Test
	void aReplayOfUnansweredStepsHasNothingToCompare() {
		String message = replay(claim(set("reference", "R-1")));

		assertTrue(message.startsWith("The replay with the session's values stopped before its first commit, but changed no value"), message);
	}

	/** A session with no step that names a module cannot be drafted: it is refused {@code invalid}, saying why. */
	@Test
	void aSessionWithNoModuleIsRefusedInvalid() {
		AgentConversationClient client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		client.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of());

		AgentAnswer answer = DraftSessions.draftAnswer(client, null);

		assertAll(() -> assertEquals(AgentRefusal.INVALID, answer.code(), answer::toString),
					() -> assertEquals("The session cannot be drafted: No step names a module to draft a task in", answer.message()));
	}

	// helpers

	/**
	 * Replays the draft of steps as the principal, its user on the persistence as the gate puts it, and returns the
	 * replay decision's message.
	 */
	private String replay(List<DraftStep> steps) {
		User agent = principal.user();
		TaskDraftBuilder.Built built = TaskDraftBuilder.draft(c, agent, null, steps);
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(agent);
		DraftDecision decision;
		try {
			decision = AgentDrafts.replay(principal, built, steps, System.currentTimeMillis());
		}
		finally {
			persistence.setUser(u);
			persistence.begin();
		}
		assertEquals(AgentDrafts.REPLAY_DECISION, decision.code());
		return decision.message();
	}

	/** Makes an unanswered claim: opened new, of a kind, then the steps given, then saved. */
	private static List<DraftStep> claim(DraftCall... middle) {
		List<DraftStep> result = new ArrayList<>();
		result.add(new DraftCall(1, false, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, AgentToolNames.OPEN,
									map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME), null, null, false, null,
									Map.of(), Map.of(), List.of()));
		result.add(renumber(set("kind", DraftSessions.TRAVEL), 2));
		int sequence = 3;
		for (DraftCall call : middle) {
			result.add(renumber(call, sequence++));
		}
		result.add(renumber(call(AgentToolNames.SAVE, map()), sequence));
		return result;
	}

	/** Makes an unanswered {@code set} of a claim's field, numbered when the claim is made. */
	private static DraftCall set(String binding, Object value) {
		return call(AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value));
	}

	/** Makes an unanswered call of the claim's conversation, numbered when the claim is made. */
	private static DraftCall call(String tool, Map<String, Object> arguments) {
		Map<String, Object> withC = new LinkedHashMap<>(arguments);
		withC.put(AgentToolNames.CONVERSATION_KEY, CLAIM);
		return new DraftCall(0, false, CLAIM, null, KITCHEN_SINK, AgentFixture.DOCUMENT_NAME, tool, withC, null, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Returns a call with a sequence. */
	private static DraftCall renumber(DraftCall call, int sequence) {
		return new DraftCall(sequence, call.answered(), call.conversation(), call.openedFrom(), call.module(), call.document(), call.tool(), call.arguments(),
								call.refusal(), call.taskRun(), call.personConfirmed(), call.answerCode(), call.changes(), call.shown(), call.rows());
	}

	/** Makes a map of names and values, in order. */
	private static Map<String, Object> map(Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}
}
