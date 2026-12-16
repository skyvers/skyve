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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentTool;
import org.skyve.agent.AgentToolAnnotations;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.TaskRunnerStaticSingleton;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;

/**
 * Tests the gate of {@link DefaultAgentService}: the persistence user must be the principal's, a tool must exist and
 * the principal must have its scope (the conversation tools {@code write}), a confirmation is only of a delete,
 * Skyve's messages answered as {@value AgentRefusal#INVALID}, what is logged of a conversation, and that what is not
 * a refusal reaches the caller; and each fixed tool's annotations, and that a surfaced task's name is no fixed tool's.
 * No database: the tools are called with arguments they refuse before they read anything, and a write principal's
 * listing reads a mock customer with no modules.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentGateTest {
	/** The annotations of a fixed tool that changes nothing. */
	private static final AgentToolAnnotations READ_ONLY = new AgentToolAnnotations(Boolean.TRUE, null, null, Boolean.FALSE);
	/** The annotations of a fixed tool that only adds or moves. */
	private static final AgentToolAnnotations ADDITIVE = new AgentToolAnnotations(Boolean.FALSE, Boolean.FALSE, Boolean.FALSE, Boolean.FALSE);
	/** The annotations of a fixed tool that may overwrite or remove, in this application only. */
	private static final AgentToolAnnotations DESTRUCTIVE = new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE);
	/** The annotations of a fixed tool whose effect is what it runs. */
	private static final AgentToolAnnotations OPEN_WORLD = new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.TRUE);

	private User user;
	private DefaultAgentService service;
	private ProvidedRepository originalRepository;

	@BeforeEach
	void bindTheUsersPersistence() {
		user = mock(User.class);
		when(user.getName()).thenReturn("agentUser");
		AbstractPersistence persistence = mock(AbstractPersistence.class, CALLS_REAL_METHODS);
		when(persistence.getUser()).thenReturn(user);
		persistence.setForThread();
		// the gate asks the runner whether a reply's id is a task run's wait
		TaskRunnerStaticSingleton.set(new DefaultTaskRunner());
		service = new DefaultAgentService();
		originalRepository = ProvidedRepositoryFactory.get();
	}

	@AfterEach
	@SuppressWarnings("unchecked")
	void unbindThePersistence() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		((ThreadLocal<AbstractPersistence>) field.get(null)).remove();
		ProvidedRepositoryFactory.set(originalRepository);
	}

	/**
	 * A principal with the read scope has the six read tools: the four of discovery and query, then
	 * {@value AgentToolNames#SEARCH_TASKS} and {@value AgentToolNames#DESCRIBE_TASK}.
	 */
	@Test
	void aPrincipalWithTheReadScopeHasTheSixToolsInOrder() {
		List<String> names = new ArrayList<>();
		for (AgentTool tool : service.tools(principal("a", AgentScope.read))) {
			names.add(tool.name());
		}
		assertEquals(List.of("describeSystem", "describeDocument", "searchMetadata", "query", "searchTasks", "describeTask"), names);
	}

	/**
	 * A principal with the write scope, as a write token's holds read too, has the read tools then the nineteen
	 * conversation tools, {@value AgentToolNames#ATTACH} and {@value AgentToolNames#DOWNLOAD} after
	 * {@value AgentToolNames#ANSWER}, then {@value AgentToolNames#RUN_TASK}, {@value AgentToolNames#END_TASK} and
	 * {@value AgentToolNames#DRAFT_TASK} last: twenty-eight.
	 */
	@Test
	void aPrincipalWithTheWriteScopeHasTheTwentyEightToolsInOrder() {
		noTasks();
		List<String> names = new ArrayList<>();
		for (AgentTool tool : service.tools(principal("a", AgentScope.read, AgentScope.write))) {
			names.add(tool.name());
		}
		assertEquals(List.of("describeSystem", "describeDocument", "searchMetadata", "query", "searchTasks", "describeTask",
								"open", "observe", "set", "get", "action", "find", "save", "cancel", "delete",
								"zoomIn", "zoomOut", "add", "remove", "select", "rows", "ok", "answer", "attach", "download",
								"runTask", "endTask", "draftTask"),
						names);
	}

	/**
	 * A principal with only the read scope cannot call a conversation tool, or confirm one: they are not found.
	 */
	@Test
	void aPrincipalWithoutTheWriteScopeCannotConverse() {
		AgentPrincipal reader = principal("a", AgentScope.read);
		Map<String, Object> arguments = Map.of(AgentToolNames.CONVERSATION_KEY, "c");
		assertAll(() -> assertRefused(AgentRefusal.NOT_FOUND, service.call(reader, AgentToolNames.OPEN, Map.of())),
					() -> assertRefused(AgentRefusal.NOT_FOUND, service.call(reader, AgentToolNames.SET, arguments)),
					() -> assertRefused(AgentRefusal.NOT_FOUND, service.confirm(reader, "id", AgentToolNames.DELETE, arguments)));
	}

	/**
	 * A confirmation is only of a delete: confirming any other tool answers that the confirmation has expired, before
	 * any conversation is read.
	 */
	@Test
	void aConfirmationOfAnotherToolHasExpired() {
		AgentPrincipal writer = principal("a", AgentScope.read, AgentScope.write);
		Map<String, Object> arguments = Map.of(AgentToolNames.CONVERSATION_KEY, "c");
		assertAll(() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.confirm(writer, "id", AgentToolNames.SAVE, arguments)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.confirm(writer, "id", AgentToolNames.ACTION, arguments)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.confirm(writer, "id", AgentToolNames.DESCRIBE_SYSTEM, Map.of())));
	}

	/**
	 * {@value AgentToolNames#DRAFT_TASK} is a write tool that never waits: a read principal does not find it, and a
	 * person's confirmation or answer sent with it has expired, before the tool runs.
	 */
	@Test
	void draftTaskIsAWriteToolThatNeverWaits() {
		AgentPrincipal reader = principal("a", AgentScope.read);
		AgentPrincipal writer = principal("a", AgentScope.read, AgentScope.write);
		Map<String, Object> arguments = Map.of();
		assertAll(() -> assertRefused(AgentRefusal.NOT_FOUND, service.call(reader, AgentToolNames.DRAFT_TASK, arguments)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.confirm(writer, "id", AgentToolNames.DRAFT_TASK, arguments)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, service.answer(writer, "id", "yes", AgentToolNames.DRAFT_TASK, arguments)));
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
		AgentAnswer security = DefaultAgentService.refusal(denied, DefaultAgentService.Replying.NOTHING);
		ConversationEndedException browserEnded = new ConversationEndedException(Locale.ENGLISH);
		AgentAnswer conversationEnded = DefaultAgentService.refusal(browserEnded, DefaultAgentService.Replying.NOTHING);
		IllegalStateException other = new IllegalStateException("bug");
		DefaultAgentService.Replying confirmation = DefaultAgentService.Replying.CONFIRMATION;
		AgentAnswer expiredAnswer = DefaultAgentService.refusal(ended, DefaultAgentService.Replying.QUESTION);
		String expiredMessage = expiredAnswer.message();
		assertAll(() -> assertRefused(AgentRefusal.CONVERSATION_ENDED, DefaultAgentService.refusal(ended, DefaultAgentService.Replying.NOTHING)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, DefaultAgentService.refusal(ended, confirmation)),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, expiredAnswer),
					() -> assertTrue(expiredMessage.contains("question"), expiredMessage),
					() -> assertRefused(AgentRefusal.SECURITY, security),
					() -> assertEquals("You do not have access", security.message()),
					() -> assertRefused(AgentRefusal.CONVERSATION_ENDED, conversationEnded),
					() -> assertEquals(AgentConversations.ended().getMessage(), conversationEnded.message()),
					() -> assertRefused(AgentRefusal.CONFIRMATION_EXPIRED, DefaultAgentService.refusal(browserEnded, confirmation)),
					() -> assertSame(other, assertThrows(IllegalStateException.class, () -> DefaultAgentService.refusal(other, DefaultAgentService.Replying.NOTHING))));
	}

	/**
	 * A boolean argument such as {@value AgentToolNames#CONFIRMED_KEY} is false when absent and refused
	 * {@value AgentRefusal#BAD_REQUEST} when it is not a boolean.
	 */
	@Test
	void aBooleanArgumentMustBeABoolean() {
		Map<String, Object> yes = Map.of(AgentToolNames.CONFIRMED_KEY, "yes");
		AgentRefusal text = assertThrows(AgentRefusal.class, () -> AgentTools.optionalBoolean(yes, AgentToolNames.CONFIRMED_KEY));
		assertAll(() -> assertFalse(AgentTools.optionalBoolean(Map.of(), AgentToolNames.CONFIRMED_KEY)),
					() -> assertTrue(AgentTools.optionalBoolean(Map.of(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE), AgentToolNames.CONFIRMED_KEY)),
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
		assertAll(() -> assertEquals(key, DefaultAgentService.conversationKey(Map.of(AgentToolNames.CONVERSATION_KEY, webId), null)),
					() -> assertEquals(key, DefaultAgentService.conversationKey(Map.of(), Map.of(AgentToolNames.CONVERSATION_KEY, webId))),
					() -> assertEquals("short", DefaultAgentService.conversationKey(Map.of(AgentToolNames.CONVERSATION_KEY, "short"), null)),
					() -> assertEquals("-", DefaultAgentService.conversationKey(Map.of(), null)));
	}

	/**
	 * A principal without the read scope has no tools, and a call of one is refused as a tool that does not exist.
	 */
	@Test
	void aPrincipalWithoutTheReadScopeIsRefused() {
		AgentPrincipal principal = principal("a");

		AgentAnswer answer = service.call(principal, AgentToolNames.DESCRIBE_SYSTEM, Map.of());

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
												() -> service.call(principal, AgentToolNames.DESCRIBE_SYSTEM, Map.of()));
		assertEquals("The thread's persistence user is not the agent's user", e.getMessage());
	}

	/**
	 * What a tool throws that is not a refusal reaches the caller, for the transport to answer as an error.
	 */
	@Test
	void anExceptionThatIsNotARefusalPropagates() {
		// the mock user has no customer, so describing the system fails
		AgentPrincipal principal = principal("a", AgentScope.read);
		assertThrows(NullPointerException.class, () -> service.call(principal, AgentToolNames.DESCRIBE_SYSTEM, Map.of()));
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

	/**
	 * Every fixed tool states its annotations, as decided one by one: what changes nothing is read-only and closed;
	 * what only opens, zooms in or adds is additive; what may overwrite or remove in this application is destructive,
	 * including selecting a row and zooming out, which run the view's handlers as setting does; an action, an answer
	 * (which runs the call it answers) and a task run are open world; and {@value AgentToolNames#DRAFT_TASK}, which
	 * saves nothing, states all four hints false.
	 */
	@Test
	void everyFixedToolHasItsAnnotations() {
		noTasks();
		Map<String, AgentToolAnnotations> expected = new LinkedHashMap<>();
		for (String name : List.of("describeSystem", "describeDocument", "searchMetadata", "query", "searchTasks", "describeTask",
									"observe", "get", "find", "rows", "download")) {
			expected.put(name, READ_ONLY);
		}
		for (String name : List.of("open", "zoomIn", "add")) {
			expected.put(name, ADDITIVE);
		}
		for (String name : List.of("set", "select", "zoomOut", "save", "cancel", "delete", "remove", "ok", "attach")) {
			expected.put(name, DESTRUCTIVE);
		}
		for (String name : List.of("action", "answer", "runTask", "endTask")) {
			expected.put(name, OPEN_WORLD);
		}
		expected.put("draftTask", ADDITIVE);
		Map<String, AgentToolAnnotations> actual = new LinkedHashMap<>();
		for (AgentTool tool : service.tools(principal("a", AgentScope.read, AgentScope.write))) {
			actual.put(tool.name(), tool.annotations());
		}
		assertEquals(expected, actual);
	}

	/**
	 * A read-only tool states only {@code readOnlyHint} and {@code openWorldHint}: the destructive and idempotent hints
	 * mean something only for a tool that is not read-only, so they are left out.
	 */
	@Test
	void aReadOnlyToolStatesOnlyReadOnlyAndOpenWorld() {
		noTasks();
		List<Executable> checks = new ArrayList<>();
		for (AgentTool tool : service.tools(principal("a", AgentScope.read, AgentScope.write))) {
			AgentToolAnnotations annotations = tool.annotations();
			if (Boolean.TRUE.equals(annotations.readOnlyHint())) {
				String name = tool.name();
				checks.add(() -> assertNull(annotations.destructiveHint(), name));
				checks.add(() -> assertNull(annotations.idempotentHint(), name));
				checks.add(() -> assertNotNull(annotations.openWorldHint(), name));
			}
		}
		assertAll(checks);
	}

	/**
	 * No fixed tool's name has {@value AgentToolNames#SURFACED_SEPARATOR}, so no surfaced task's name can equal one,
	 * and a fixed name is never taken for a surfaced task's.
	 */
	@Test
	void noFixedToolsNameIsASurfacedTasks() {
		noTasks();
		List<Executable> checks = new ArrayList<>();
		for (AgentTool tool : service.tools(principal("a", AgentScope.read, AgentScope.write))) {
			String name = tool.name();
			checks.add(() -> assertFalse(name.contains(AgentToolNames.SURFACED_SEPARATOR), name));
			checks.add(() -> assertFalse(SurfacedTasks.isSurfaced(tool), name));
		}
		checks.add(() -> assertTrue(SurfacedTasks.isSurfaced("kitchensink_SurfacedClaim")));
		assertAll(checks);
	}

	/**
	 * A surfaced task's name is not found by a principal with only the read scope, before any task is read, nor by a
	 * write principal to whom no task makes it.
	 */
	@Test
	void aSurfacedNameIsNotFoundWithoutTheWriteScopeOrATask() {
		noTasks();
		AgentPrincipal reader = principal("a", AgentScope.read);
		AgentPrincipal writer = principal("a", AgentScope.read, AgentScope.write);
		Map<String, Object> arguments = Map.of();
		AgentAnswer read = service.call(reader, "kitchensink_SurfacedClaim", arguments);
		AgentAnswer written = service.call(writer, "kitchensink_SurfacedClaim", arguments);
		AgentAnswer unknown = service.call(writer, "deleteEverything", arguments);
		String writtenMessage = written.message();
		assertAll(() -> assertRefused(AgentRefusal.NOT_FOUND, read),
					() -> assertRefused(AgentRefusal.NOT_FOUND, written),
					() -> assertEquals(unknown.message().replace("deleteEverything", "kitchensink_SurfacedClaim"), writtenMessage),
					() -> assertEquals(writtenMessage, read.message()));
	}

	/**
	 * Gives the mock user a customer with no modules, in a repository with no tasks, so that a write principal's
	 * listing finds no surfaced task.
	 */
	private void noTasks() {
		Customer customer = mock(Customer.class);
		when(user.getCustomer()).thenReturn(customer);
		ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
	}

	private AgentPrincipal principal(String key, AgentScope... scopes) {
		return new AgentPrincipal(user, key, "agent test", Set.of(scopes));
	}

	private static void assertRefused(String code, AgentAnswer answer) {
		String message = answer.message();
		assertAll(() -> assertEquals(code, answer.code(), message),
					() -> assertNotNull(message),
					() -> assertNull(answer.result()));
	}
}
