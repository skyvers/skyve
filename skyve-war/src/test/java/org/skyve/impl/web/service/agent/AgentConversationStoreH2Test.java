package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.key;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;

import org.ehcache.Cache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentTool;
import org.skyve.dialog.Question;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingConfirmation;
import org.skyve.persistence.DocumentQuery;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.BackgroundTask;

import modules.admin.User.UserExtension;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.DialogsFixture;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.LookupDescription;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Tests where an agent's conversations are kept and who may resume them, through the agent service: in the agent
 * conversation cache, not the browser's; only by the agent (principal key) that opened them; ended by a cancel, by
 * leaving the cache, or by an unknown key; the audit context application code sees during each call; a set of
 * several values kept whole or not at all; the scopes the conversation tools need; background tasks refused; a
 * conversation application code keeps, committed; and the web context's messages and pending confirmation.
 */
class AgentConversationStoreH2Test extends AbstractSkyveTest {
	private static final String DIALOGS_FIXTURE = DialogsFixture.DOCUMENT_NAME;
	private static final String TYPED = "typed";
	/** An agent task run: the run's id, then its outermost task's key. */
	private static final String TASK_RUN = "0193a3c5-0000-7000-8000-000000000002 kitchensink.FileClaim";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private UserExtension agentUser;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu items that
	 * reach the fixtures' views, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		agentUser = agentUser(AGENT_USER, DEV);
		client = new AgentConversationClient(u, agentUser);
	}

	/**
	 * Restores access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		DialogsStaticSingleton.set(new TestDialogs());
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * An agent's conversation is kept in the agent conversation cache under its key, and not in the browser's
	 * conversation cache.
	 */
	@Test
	void aConversationIsKeptInTheAgentsCacheNotTheBrowsers() {
		String key = key(client.conversation(DIALOGS_FIXTURE));
		assertAll(() -> assertNotNull(agentCache().get(key), "in the agents' cache"),
					() -> assertNull(cache(UtilImpl.CONVERSATION_CACHE.getName()).get(key), "not in the browsers' cache"));
	}

	/**
	 * Another agent's conversation answers as one that has ended, with the same message as an unknown one, whether the
	 * other agent is another user's or another token of the same user; the agent that opened it carries on.
	 */
	@Test
	void anotherAgentsConversationHasEnded() {
		AgentConversationClient otherUser = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		AgentConversationClient sameUser = new AgentConversationClient(u, agentUser);
		String conversation = client.conversation(DIALOGS_FIXTURE);
		AgentAnswer other = otherUser.observe(conversation);
		AgentAnswer same = sameUser.set(conversation, DialogsFixture.textPropertyName, TYPED);
		AgentAnswer unknown = client.observe(UUID.randomUUID().toString() + conversation.substring(AgentConversations.KEY_LENGTH));
		Map<String, Object> own = ok(client.observe(conversation));
		assertAll(() -> assertRefused(other, AgentRefusal.CONVERSATION_ENDED),
					() -> assertRefused(same, AgentRefusal.CONVERSATION_ENDED),
					() -> assertEquals(unknown.message(), other.message(), "the key is not confirmed"),
					() -> assertNull(value(own, DialogsFixture.textPropertyName), "the other agent's set did not happen"));
	}

	/**
	 * A conversation that has left the agent conversation cache, as when it was idle too long, has ended.
	 */
	@Test
	void aConversationThatLeftTheCacheHasEnded() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		agentCache().remove(key(conversation));
		assertRefused(client.observe(conversation), AgentRefusal.CONVERSATION_ENDED);
	}

	/**
	 * Cancel ends a conversation without saving what it changed.
	 */
	@Test
	void cancelEndsAConversationWithoutSaving() {
		String conversation = client.setOk(client.conversation(AgentFixture.DOCUMENT_NAME), AgentFixture.referencePropertyName, "R-1");
		Map<String, Object> cancelled = ok(client.call(AgentToolNames.CANCEL, args(conversation)));
		AgentAnswer ended = client.observe(conversation);
		assertAll(() -> assertEquals(Map.of(AgentToolNames.CANCELLED_KEY, Boolean.TRUE), cancelled),
					() -> assertRefused(ended, AgentRefusal.CONVERSATION_ENDED),
					() -> assertNull(agentCache().get(key(conversation)), "out of the cache"),
					() -> assertEquals(0, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME), "nothing saved"));
	}

	/**
	 * Application code sees the call's audit context on the persistence: the action's name (or Save or Delete), the
	 * conversation's key, or no action for a set, and the task run of the call's principal: a set, an action, and a
	 * delete held for the person and then confirmed, each made with a principal of a task run, see it; a save between
	 * them on the same conversation, made with a principal of none, sees none, as the run is taken from each call's own
	 * principal, never from an earlier call's. The test's own persistence is untouched.
	 */
	@Test
	void applicationCodeSeesTheAuditContext() {
		List<String> seen = new ArrayList<>();
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				AbstractPersistence persistence = AbstractPersistence.get();
				seen.add(question.getKey() + '=' + persistence.getAuditActionName() + '@' + persistence.getAuditConversationId() +
							'#' + persistence.getAuditTaskRun());
				return super.ask(question);
			}
		});
		AgentPrincipal plain = client.principal();
		AgentPrincipal running = plain.withTaskRun(TASK_RUN);
		String conversation = client.conversation(DIALOGS_FIXTURE);
		String key = key(conversation);
		client.actAs(running);
		conversation = client.setOk(conversation, DialogsFixture.textPropertyName, TYPED);
		conversation = c(ok(client.action(conversation, "AskOnce")));
		conversation = client.setOk(conversation, DialogsFixture.askOnSavePropertyName, Boolean.TRUE);
		conversation = client.setOk(conversation, DialogsFixture.askOnDeletePropertyName, Boolean.TRUE);
		client.actAs(plain);
		conversation = c(ok(client.call(AgentToolNames.SAVE, args(conversation))));
		client.actAs(running);
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.DELETE, arguments);
		Map<String, Object> deleted = ok(client.confirm(Objects.requireNonNull(held.confirmation()).id(), arguments));
		AbstractPersistence own = AbstractPersistence.get();
		assertAll(() -> assertEquals(List.of("DialogsFixture.preRerender=null@" + key + '#' + TASK_RUN,
												"DialogsFixture.AskOnce=AskOnce@" + key + '#' + TASK_RUN,
												"DialogsFixture.preSave=Save@" + key + "#null",
												"DialogsFixture.preDelete=Delete@" + key + '#' + TASK_RUN),
										seen),
					() -> assertEquals(Boolean.TRUE, deleted.get(AgentToolNames.DELETED_KEY)),
					() -> assertNull(own.getAuditActionName(), "the caller's persistence"),
					() -> assertNull(own.getAuditConversationId(), "the caller's persistence"),
					() -> assertNull(own.getAuditTaskRun(), "the caller's persistence"));
	}

	/**
	 * A set of several values is kept whole or not at all: when a later value is refused, an earlier one is not kept
	 * in the conversation, and what its handler wrote to the database is rolled back.
	 */
	@Test
	void aRefusedSetOfSeveralValuesKeepsNothing() {
		String written = UUID.randomUUID().toString();
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				LookupDescription description = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LOOKUP_DESCRIPTION);
				description.setDescription(written);
				CORE.getPersistence().save(description);
				return super.ask(question);
			}
		});
		String conversation = client.conversation(DIALOGS_FIXTURE);
		List<Map<String, Object>> values = List.of(Map.of(AgentToolNames.BINDING_KEY, DialogsFixture.textPropertyName, AgentToolNames.VALUE_KEY, TYPED),
													Map.of(AgentToolNames.BINDING_KEY, DialogsFixture.outcomePropertyName, AgentToolNames.VALUE_KEY, "set"));
		AgentAnswer refused = client.call(AgentToolNames.SET, args(conversation, AgentToolNames.VALUES_KEY, values));
		Map<String, Object> observed = ok(client.observe(conversation));
		assertAll(() -> assertRefused(refused, "disabled"),
					() -> assertNull(value(observed, DialogsFixture.textPropertyName), "the first value is not kept"),
					() -> assertNull(value(observed, DialogsFixture.outcomePropertyName), "its handler's change is not kept"),
					() -> assertEquals(0, count(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME), "its handler's write is rolled back"));
	}

	/**
	 * A set of several values runs each in order and answers one observation.
	 */
	@Test
	void aSetOfSeveralValuesSetsThemInOrder() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		List<Map<String, Object>> values = List.of(Map.of(AgentToolNames.BINDING_KEY, DialogsFixture.textPropertyName, AgentToolNames.VALUE_KEY, TYPED),
													Map.of(AgentToolNames.BINDING_KEY, DialogsFixture.actionTextPropertyName, AgentToolNames.VALUE_KEY, "action"));
		Map<String, Object> set = ok(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.VALUES_KEY, values)));
		List<Object> tooMany = new ArrayList<>(Arrays.asList(new Object[AgentToolNames.MAX_SET_VALUES + 1]));
		tooMany.replaceAll(o -> Map.of(AgentToolNames.BINDING_KEY, DialogsFixture.actionTextPropertyName, AgentToolNames.VALUE_KEY, "a"));
		assertAll(() -> assertEquals(TYPED, value(set, DialogsFixture.textPropertyName)),
					() -> assertEquals("action", value(set, DialogsFixture.actionTextPropertyName)),
					() -> assertEquals("Ask once answered OK", value(set, DialogsFixture.outcomePropertyName), "the second value's handler ran last"),
					() -> assertRefused(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.VALUES_KEY, List.of())), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.VALUES_KEY, tooMany)), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.VALUES_KEY, List.of("text"))), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.VALUES_KEY, values, AgentToolNames.BINDING_KEY, "text")), AgentRefusal.BAD_REQUEST));
	}

	/**
	 * An agent with a {@code read} token is offered no conversation tool and cannot call one: they are not found.
	 */
	@Test
	void aReadTokenCannotConverse() {
		AgentPrincipal reader = AgentConversationClient.authenticate(u, AgentFixtures.issue(agentUser, AgentTokens.READ_SCOPE));
		client.actAs(reader);
		List<String> offered = new ArrayList<>();
		for (AgentTool tool : EXT.getAgentService().tools(reader)) {
			offered.add(tool.name());
		}
		assertAll(() -> assertFalse(offered.contains(AgentToolNames.OPEN), offered.toString()),
					() -> assertTrue(offered.contains(AgentToolNames.QUERY), offered.toString()),
					() -> assertRefused(client.call(AgentToolNames.OPEN, open(DIALOGS_FIXTURE)), AgentRefusal.NOT_FOUND),
					() -> assertRefused(client.confirm(UUID.randomUUID().toString(), args(UUID.randomUUID().toString())), AgentRefusal.NOT_FOUND));
	}

	/**
	 * A background task reads its conversation from the browser's cache, which an agent's conversation is not in, so
	 * an agent's web context refuses to start one, naming it and saying that it did not run.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void backgroundTasksAreRefused() {
		AgentWebContext context = new AgentWebContext(UUID.randomUUID().toString(), "token:x");
		AgentRefusal background = assertThrows(AgentRefusal.class, () -> context.background(NeverRuns.class));
		AgentRefusal uncached = assertThrows(AgentRefusal.class, () -> context.backgroundWithoutCachingConversation(NeverRuns.class));
		String message = "NeverRuns is a background task, which agents cannot run yet: it did not run, and nothing of the call was kept";
		assertAll(() -> assertEquals(AgentRefusal.UNSUPPORTED, background.getCode()),
					() -> assertEquals(message, background.getMessage()),
					() -> assertEquals(AgentRefusal.UNSUPPORTED, uncached.getCode()),
					() -> assertEquals(message, uncached.getMessage()));
	}

	/** A background task that fails the test if it runs. */
	private static final class NeverRuns implements BackgroundTask<Bean> {
		@Override
		public Bean getBean() {
			throw new IllegalStateException("a refused task read its bean");
		}

		@Override
		public void cacheConversationAndCycleTransaction() {
			throw new IllegalStateException("a refused task cached its conversation");
		}

		@Override
		public void execute(Bean bean) {
			throw new IllegalStateException("a refused task ran");
		}
	}

	/**
	 * Application code that asks for its work so far to be committed and its conversation kept, as a long action does,
	 * has both: the write is committed, as another request sees straight away, and a new transaction begun, which a
	 * later rollback undoes; and the conversation is in the agents' cache, not the browsers', with no HTTP session.
	 */
	@Test
	void aConversationKeptByApplicationCodeIsCommittedAndCached() {
		AbstractPersistence persistence = AbstractPersistence.get();
		String key = UUID.randomUUID().toString();
		String principalKey = "token:" + key;
		AgentWebContext context = new AgentWebContext(key, principalKey);
		context.setConversation(persistence);
		DataBuilder builder = new DataBuilder().fixture(FixtureType.crud);
		LookupDescription first = builder.build(KitchensinkDocument.LOOKUP_DESCRIPTION);
		persistence.save(first);
		try {
			context.cacheConversationAndCycleTransaction();
			long committed = count(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME);
			LookupDescription second = builder.build(KitchensinkDocument.LOOKUP_DESCRIPTION);
			persistence.save(second);
			persistence.rollback();
			assertAll(() -> assertEquals(1, committed, "committed by the call"),
						() -> assertEquals(1, count(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME),
											"a write after the call is in a new transaction, rolled back"),
						() -> assertNotNull(agentCache().get(key), "in the agents' cache"),
						() -> assertNull(cache(UtilImpl.CONVERSATION_CACHE.getName()).get(key), "not in the browsers' cache"),
						() -> assertNull(context.getSessionId(), "no HTTP session"));
		}
		finally {
			AgentConversations.remove(principalKey, key);
		}
	}

	/**
	 * An agent's web context keeps its growls and messages as sanitised markup, each with its severity, and its
	 * pending confirmation never prints its id.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void anAgentsWebContextKeepsMessagesAndHidesTheConfirmationsId() {
		AgentWebContext context = new AgentWebContext(UUID.randomUUID().toString(), "token:x");
		context.message(MessageSeverity.warn, "Check the <b>amount</b>");
		context.message(MessageSeverity.info, "Saved");
		context.growl(MessageSeverity.info, "Done");
		List<Map<String, String>> messages = Objects.requireNonNull(context.getMessages());
		Map<String, String> first = messages.get(0);
		String confirmationId = UUID.randomUUID().toString();
		String pending = new PendingConfirmation(confirmationId, AgentToolNames.DELETE, "digest", Map.of(ConversationEngine.DELETE_ACTION, Integer.valueOf(1)), "bizId", null, 1L, "Delete it?", "Claim: 22.00", null).toString();
		assertAll(() -> assertEquals(2, messages.size()),
					() -> assertEquals("warn", first.get("severity")),
					() -> assertTrue(first.get("summary").contains("amount"), first.toString()),
					() -> assertEquals(1, Objects.requireNonNull(context.getGrowls()).size()),
					() -> assertFalse(pending.contains(confirmationId), pending),
					() -> assertTrue(pending.contains("Claim: 22.00"), pending));
	}

	// harness

	/** Returns the agents' conversation cache. */
	private static Cache<String, byte[]> agentCache() {
		return cache(Objects.requireNonNull(UtilImpl.AGENT_CONVERSATION_CACHE, "the agents' cache configuration").getName());
	}

	/** Returns a conversation cache by name. */
	private static Cache<String, byte[]> cache(String name) {
		return EXT.getCaching().getEHCache(name, String.class, byte[].class);
	}

	/**
	 * Counts a document's committed records, as another request would: in a persistence of its own, leaving the
	 * thread's persistence and its transaction as they were.
	 */
	private long count(String moduleName, String documentName) {
		AbstractPersistence persistence = AbstractPersistence.get();
		AbstractPersistence other = AbstractPersistence.newInstance();
		other.setForThread();
		try {
			other.setUser(u);
			other.begin();
			DocumentQuery query = other.newDocumentQuery(moduleName, documentName);
			return query.beanResults().size();
		}
		finally {
			try {
				other.commit(true);
			}
			finally {
				persistence.setForThread();
			}
		}
	}
}
