package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentTool;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;

/**
 * Tests the gate of {@link DefaultAgentService}: the persistence user must be the principal's, a tool must exist and
 * the principal must have its scope (the conversation tools {@code write}), a confirmation is only of a delete, the
 * rate limit's window and its reset (counted per request at authenticate, not per call), Skyve's messages answered as
 * {@value AgentRefusal#INVALID}, what is logged of a conversation, and that what is not a refusal reaches the caller.
 * No database: the tools are called with arguments they refuse before they read anything.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentGateTest {
	/** Arguments that {@value AgentTools#DESCRIBE_SYSTEM} refuses before reading anything. */
	private static final Map<String, Object> BAD_ARGUMENTS = Map.of("unknown", Boolean.TRUE);

	private User user;
	private DefaultAgentService service;

	@BeforeEach
	void bindTheUsersPersistence() {
		user = mock(User.class);
		when(user.getName()).thenReturn("agentUser");
		AbstractPersistence persistence = mock(AbstractPersistence.class, CALLS_REAL_METHODS);
		when(persistence.getUser()).thenReturn(user);
		persistence.setForThread();
		service = new DefaultAgentService();
	}

	@AfterEach
	@SuppressWarnings("unchecked")
	void unbindThePersistence() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		((ThreadLocal<AbstractPersistence>) field.get(null)).remove();
	}

	@Test
	void aPrincipalWithTheReadScopeHasTheFourToolsInOrder() {
		List<String> names = new ArrayList<>();
		for (AgentTool tool : service.tools(principal("a", AgentScope.read))) {
			names.add(tool.name());
		}
		assertEquals(List.of("describeSystem", "describeDocument", "searchMetadata", "query"), names);
	}

	/**
	 * A principal with the write scope, as a write token's holds read too, has the read tools then the nine
	 * conversation tools.
	 */
	@Test
	void aPrincipalWithTheWriteScopeHasTheThirteenToolsInOrder() {
		List<String> names = new ArrayList<>();
		for (AgentTool tool : service.tools(principal("a", AgentScope.read, AgentScope.write))) {
			names.add(tool.name());
		}
		assertEquals(List.of("describeSystem", "describeDocument", "searchMetadata", "query",
								"open", "observe", "set", "get", "action", "find", "save", "cancel", "delete"),
						names);
	}

	/**
	 * A principal with only the read scope cannot call a conversation tool, or confirm one: they are not found.
	 */
	@Test
	void aPrincipalWithoutTheWriteScopeCannotConverse() {
		AgentPrincipal reader = principal("a", AgentScope.read);
		Map<String, Object> arguments = Map.of(AgentTools.CONVERSATION_KEY, "c");
		assertAll(() -> assertRefused(AgentRefusal.NOT_FOUND, service.call(reader, AgentTools.OPEN, Map.of())),
					() -> assertRefused(AgentRefusal.NOT_FOUND, service.call(reader, AgentTools.SET, arguments)),
					() -> assertRefused(AgentRefusal.NOT_FOUND, service.confirm(reader, "id", AgentTools.DELETE, arguments)));
	}

	/**
	 * A confirmation is only of a delete: confirming any other tool answers that the confirmation has expired, before
	 * any conversation is read.
	 */
	@Test
	void aConfirmationOfAnotherToolHasExpired() {
		AgentPrincipal writer = principal("a", AgentScope.read, AgentScope.write);
		Map<String, Object> arguments = Map.of(AgentTools.CONVERSATION_KEY, "c");
		assertAll(() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.confirm(writer, "id", AgentTools.SAVE, arguments)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.confirm(writer, "id", AgentTools.ACTION, arguments)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.confirm(writer, "id", AgentTools.DESCRIBE_SYSTEM, Map.of())));
	}

	/**
	 * Skyve's messages are answered as {@value AgentRefusal#INVALID}: each as plain text under
	 * {@value AgentRefusal#MESSAGES_KEY}, the first as the message.
	 */
	@Test
	void skyvesMessagesAreAnsweredAsInvalidPlainText() {
		ValidationException exception = new ValidationException(List.of(new Message("Tom &amp; Jerry<br/>said"), new Message("a &lt; b")));

		AgentAnswer answer = DefaultAgentService.invalid(exception);

		assertAll(() -> assertRefused(AgentRefusal.INVALID, answer),
					() -> assertEquals("Tom & Jerry\nsaid", answer.message()),
					() -> assertEquals(Map.of(AgentRefusal.MESSAGES_KEY, List.of("Tom & Jerry\nsaid", "a < b")), answer.detail()));
	}

	/**
	 * A tool's exceptions are answered as refusals: a refusal as it is, except that a conversation that has ended
	 * during a confirmation answers that the confirmation has expired; Skyve's security exception as
	 * {@value AgentRefusal#SECURITY}; an ended browser conversation as every ended conversation answers (during a
	 * confirmation, that it has expired); and any other exception is thrown on.
	 */
	@Test
	void aToolsExceptionsAreAnsweredAsRefusals() {
		AgentRefusal ended = new AgentRefusal(AgentRefusal.CONVERSATION_ENDED, "ended");
		// a mock, as constructing a security exception logs it through a persistence this test does not have
		SecurityException denied = mock(SecurityException.class);
		when(denied.getMessage()).thenReturn("You do not have access");
		AgentAnswer security = DefaultAgentService.refusal(denied, null);
		ConversationEndedException browserEnded = new ConversationEndedException(Locale.ENGLISH);
		AgentAnswer conversationEnded = DefaultAgentService.refusal(browserEnded, null);
		IllegalStateException other = new IllegalStateException("bug");
		assertAll(() -> assertRefused(AgentRefusal.CONVERSATION_ENDED, DefaultAgentService.refusal(ended, null)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, DefaultAgentService.refusal(ended, "id")),
					() -> assertRefused(AgentRefusal.SECURITY, security),
					() -> assertEquals("You do not have access", security.message()),
					() -> assertRefused(AgentRefusal.CONVERSATION_ENDED, conversationEnded),
					() -> assertEquals(AgentConversations.ended().getMessage(), conversationEnded.message()),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, DefaultAgentService.refusal(browserEnded, "id")),
					() -> assertSame(other, assertThrows(IllegalStateException.class, () -> DefaultAgentService.refusal(other, null))));
	}

	/**
	 * A boolean argument such as {@value AgentTools#CONFIRMED_KEY} is false when absent and refused
	 * {@value AgentRefusal#BAD_REQUEST} when it is not a boolean.
	 */
	@Test
	void aBooleanArgumentMustBeABoolean() {
		Map<String, Object> yes = Map.of(AgentTools.CONFIRMED_KEY, "yes");
		AgentRefusal text = assertThrows(AgentRefusal.class, () -> AgentTools.optionalBoolean(yes, AgentTools.CONFIRMED_KEY));
		assertAll(() -> assertFalse(AgentTools.optionalBoolean(Map.of(), AgentTools.CONFIRMED_KEY)),
					() -> assertTrue(AgentTools.optionalBoolean(Map.of(AgentTools.CONFIRMED_KEY, Boolean.TRUE), AgentTools.CONFIRMED_KEY)),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, text.getCode()));
	}

	/**
	 * A conversation is logged by its key alone, never the bizId after it, whether the call named it or the answer
	 * opened it.
	 */
	@Test
	void aConversationIsLoggedByItsKeyAlone() {
		String key = "0123456789abcdef0123456789abcdef0123";
		String webId = key + "bizId-of-the-record";
		assertAll(() -> assertEquals(key, DefaultAgentService.conversationKey(Map.of(AgentTools.CONVERSATION_KEY, webId), null)),
					() -> assertEquals(key, DefaultAgentService.conversationKey(Map.of(), Map.of(AgentTools.CONVERSATION_KEY, webId))),
					() -> assertEquals("short", DefaultAgentService.conversationKey(Map.of(AgentTools.CONVERSATION_KEY, "short"), null)),
					() -> assertEquals("-", DefaultAgentService.conversationKey(Map.of(), null)));
	}

	/**
	 * A principal without the read scope has no tools, and a call of one is refused as a tool that does not exist.
	 */
	@Test
	void aPrincipalWithoutTheReadScopeIsRefused() {
		AgentPrincipal principal = principal("a");

		AgentAnswer answer = service.call(principal, AgentTools.DESCRIBE_SYSTEM, Map.of());

		assertAll(() -> assertTrue(service.tools(principal).isEmpty()),
					() -> assertRefused(AgentRefusal.NOT_FOUND, answer));
	}

	@Test
	void anUnknownToolIsNotFound() {
		assertRefused(AgentRefusal.NOT_FOUND, service.call(principal("a", AgentScope.read), "deleteEverything", Map.of()));
	}

	/**
	 * The gate fails loudly when the thread's persistence user is not the principal's: a tool must never run as one
	 * user for another's agent.
	 */
	@Test
	void aPrincipalWhoseUserIsNotThePersistenceUserFailsLoudly() {
		User other = mock(User.class);
		AgentPrincipal principal = new AgentPrincipal(other, "other", "agent test", Set.of(AgentScope.read));

		IllegalStateException e = assertThrows(IllegalStateException.class,
												() -> service.call(principal, AgentTools.DESCRIBE_SYSTEM, Map.of()));
		assertEquals("The thread's persistence user is not the agent's user", e.getMessage());
	}

	/**
	 * The 121st request in a minute on one principal's key is refused with the seconds to wait; another principal's
	 * key is not affected.
	 */
	@Test
	void theRequestAfterTheLimitIsRefusedForThatKeyOnly() {
		String busy = principal("busy", AgentScope.read).key();
		long now = System.currentTimeMillis();
		for (int i = 0; i < DefaultAgentService.REQUESTS_PER_MINUTE; i++) {
			assertEquals(0, service.refuseOverLimit(busy, now));
		}

		int limited = service.refuseOverLimit(busy, now);
		int other = service.refuseOverLimit(principal("quiet", AgentScope.read).key(), now);

		assertAll(() -> assertTrue((limited >= 1) && (limited <= 60), "retry after " + limited),
					() -> assertEquals(0, other));
	}

	/**
	 * A call does not count against the rate limit: its request did, once, when it was authenticated. More calls than
	 * the limit all answer, and leave the principal's window unused.
	 */
	@Test
	void aCallIsNotCountedAgainstTheRateLimit() {
		AgentPrincipal busy = principal("busy", AgentScope.read);
		for (int i = 0; i <= DefaultAgentService.REQUESTS_PER_MINUTE; i++) {
			assertRefused(AgentRefusal.BAD_REQUEST, service.call(busy, AgentTools.DESCRIBE_SYSTEM, BAD_ARGUMENTS));
		}

		assertFalse(service.windows.containsKey(busy.key()), service.windows.keySet().toString());
	}

	/**
	 * A window lasts a minute from the key's first request: the 121st is refused until then, with the seconds left
	 * rounded up, and the next window starts afresh.
	 */
	@Test
	void theWindowResetsAMinuteAfterItsFirstRequest() {
		long start = 1_000_000L;
		for (int i = 0; i < DefaultAgentService.REQUESTS_PER_MINUTE; i++) {
			assertEquals(0, service.refuseOverLimit("k", start + i));
		}
		assertAll(() -> assertEquals(60, service.refuseOverLimit("k", start + 200)),
					() -> assertEquals(1, service.refuseOverLimit("k", start + 59_999)),
					() -> assertEquals(0, service.refuseOverLimit("k", start + 60_000), "a new window"),
					() -> assertEquals(0, service.refuseOverLimit("k", start + 60_001)));
	}

	/**
	 * Windows that started two minutes or more ago are forgotten as the map is used, so it holds only the keys used
	 * lately.
	 */
	@Test
	void oldWindowsAreForgotten() {
		long start = 1_000_000L;
		service.refuseOverLimit("old", start);
		service.refuseOverLimit("recent", start + 70_000);
		assertEquals(Set.of("old", "recent"), service.windows.keySet());

		service.refuseOverLimit("new", start + 130_000);

		assertEquals(Set.of("recent", "new"), service.windows.keySet());
	}

	/**
	 * What a tool throws that is not a refusal reaches the caller, for the transport to answer as an error.
	 */
	@Test
	void anExceptionThatIsNotARefusalPropagates() {
		// the mock user has no customer, so describing the system fails
		AgentPrincipal principal = principal("a", AgentScope.read);
		assertThrows(NullPointerException.class, () -> service.call(principal, AgentTools.DESCRIBE_SYSTEM, Map.of()));
	}

	/**
	 * A name an agent sends is logged at most {@value DefaultAgentService#MAX_LOGGED_NAME} characters long, with no
	 * control character, so that a call cannot flood or forge the log.
	 */
	@Test
	void aLoggedNameIsBoundedAndSanitised() {
		String longName = "m".repeat(DefaultAgentService.MAX_LOGGED_NAME + 50);

		String bounded = DefaultAgentService.name(Map.of("module", longName), "module");
		String exact = DefaultAgentService.name(Map.of("module", "m".repeat(DefaultAgentService.MAX_LOGGED_NAME)), "module");
		String forged = DefaultAgentService.name(Map.of("module", "admin\nINFO forged"), "module");
		String missing = DefaultAgentService.name(Map.of("module", Long.valueOf(1)), "module");

		assertAll(() -> assertEquals("m".repeat(DefaultAgentService.MAX_LOGGED_NAME) + "...", bounded),
					() -> assertEquals("m".repeat(DefaultAgentService.MAX_LOGGED_NAME), exact),
					() -> assertFalse(forged.contains("\n"), forged),
					() -> assertEquals("-", missing));
	}

	private AgentPrincipal principal(String key, AgentScope... scopes) {
		return new AgentPrincipal(user, key, "agent test", Set.of(scopes));
	}

	private static void assertRefused(String code, AgentAnswer answer) {
		assertAll(() -> assertEquals(code, answer.code(), answer.message()),
					() -> assertNotNull(answer.message()),
					() -> assertNull(answer.result()));
	}
}
