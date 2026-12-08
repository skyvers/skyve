package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentTool;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;

/**
 * Tests the gate of {@link DefaultAgentService}: the persistence user must be the principal's, a tool must exist and
 * the principal must have its scope, the rate limit's window and its reset, and that what is not a refusal reaches the
 * caller. No database: the tools are called with arguments they refuse before they read anything.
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
	 * The 121st call in a minute on one key is refused with the seconds to wait; another key is not affected.
	 */
	@Test
	void theCallAfterTheLimitIsRateLimitedForThatKeyOnly() {
		AgentPrincipal busy = principal("busy", AgentScope.read);
		for (int i = 0; i < DefaultAgentService.CALLS_PER_MINUTE; i++) {
			assertRefused(AgentRefusal.BAD_REQUEST, service.call(busy, AgentTools.DESCRIBE_SYSTEM, BAD_ARGUMENTS));
		}

		AgentAnswer limited = service.call(busy, AgentTools.DESCRIBE_SYSTEM, BAD_ARGUMENTS);
		AgentAnswer other = service.call(principal("quiet", AgentScope.read), AgentTools.DESCRIBE_SYSTEM, BAD_ARGUMENTS);

		assertAll(() -> assertRefused(AgentRefusal.RATE_LIMITED, limited),
					() -> assertTrue((limited.retryAfterSeconds() >= 1) && (limited.retryAfterSeconds() <= 60),
										"retry after " + limited.retryAfterSeconds()),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, other));
	}

	/**
	 * A window lasts a minute from the key's first call: the 121st call is refused until then, with the seconds left
	 * rounded up, and the next window starts afresh.
	 */
	@Test
	void theWindowResetsAMinuteAfterItsFirstCall() throws Exception {
		long start = 1_000_000L;
		for (int i = 0; i < DefaultAgentService.CALLS_PER_MINUTE; i++) {
			assertEquals(0, refuseOverLimit("k", start + i));
		}
		assertAll(() -> assertEquals(60, refuseOverLimit("k", start + 200)),
					() -> assertEquals(1, refuseOverLimit("k", start + 59_999)),
					() -> assertEquals(0, refuseOverLimit("k", start + 60_000), "a new window"),
					() -> assertEquals(0, refuseOverLimit("k", start + 60_001)));
	}

	/**
	 * Windows that started two minutes or more ago are forgotten as the map is used, so it holds only the keys used
	 * lately.
	 */
	@Test
	void oldWindowsAreForgotten() throws Exception {
		long start = 1_000_000L;
		refuseOverLimit("old", start);
		refuseOverLimit("recent", start + 70_000);
		assertEquals(Set.of("old", "recent"), windows().keySet());

		refuseOverLimit("new", start + 130_000);

		assertEquals(Set.of("recent", "new"), windows().keySet());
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
	void aLoggedNameIsBoundedAndSanitised() throws Exception {
		Method method = DefaultAgentService.class.getDeclaredMethod("name", Map.class, String.class);
		method.setAccessible(true);
		String longName = "m".repeat(DefaultAgentService.MAX_LOGGED_NAME + 50);

		Object bounded = method.invoke(null, Map.of("module", longName), "module");
		Object exact = method.invoke(null, Map.of("module", "m".repeat(DefaultAgentService.MAX_LOGGED_NAME)), "module");
		Object forged = method.invoke(null, Map.of("module", "admin\nINFO forged"), "module");
		Object missing = method.invoke(null, Map.of("module", Long.valueOf(1)), "module");

		assertAll(() -> assertEquals("m".repeat(DefaultAgentService.MAX_LOGGED_NAME) + "...", bounded),
					() -> assertEquals("m".repeat(DefaultAgentService.MAX_LOGGED_NAME), exact),
					() -> assertFalse(String.valueOf(forged).contains("\n"), String.valueOf(forged)),
					() -> assertEquals("-", missing));
	}

	private AgentPrincipal principal(String key, AgentScope... scopes) {
		return new AgentPrincipal(user, key, "agent test", Set.of(scopes));
	}

	private int refuseOverLimit(String key, long now) throws Exception {
		Method method = DefaultAgentService.class.getDeclaredMethod("refuseOverLimit", String.class, long.class);
		method.setAccessible(true);
		return ((Integer) method.invoke(service, key, Long.valueOf(now))).intValue();
	}

	@SuppressWarnings("unchecked")
	private Map<String, ?> windows() throws Exception {
		Field field = DefaultAgentService.class.getDeclaredField("windows");
		field.setAccessible(true);
		return (Map<String, ?>) field.get(service);
	}

	private static void assertRefused(String code, AgentAnswer answer) {
		assertAll(() -> assertEquals(code, answer.code(), answer.message()),
					() -> assertNotNull(answer.message()),
					() -> assertNull(answer.result()));
	}
}
