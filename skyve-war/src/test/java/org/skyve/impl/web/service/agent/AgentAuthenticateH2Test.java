package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentFixtures.BASIC_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.commit;
import static org.skyve.impl.web.service.agent.AgentFixtures.result;
import static org.skyve.impl.web.service.agent.AgentFixtures.user;

import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentRateLimitException;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentService;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import util.AbstractH2TestTruncate;

/**
 * Tests {@link AgentService#authenticate(String)} against tokens issued by {@link AgentTokens} to security users
 * committed to H2, in a customer that lists {@code admin.AgentUser} in its agent roles: a good token answers its user's
 * principal, records who acted and when the token was used, and is not refused when that record fails; a malformed,
 * unknown, revoked or expired token, one still carrying its scheme, one with a scope this node does not know, or one
 * whose user is inactive, answers {@code null}; a request over the rate limit is refused with the seconds to wait;
 * the public user, a user
 * without an agent role, a user who must change their password, and a customer with agents switched off are refused
 * with a {@link SecurityException}.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentAuthenticateH2Test extends AbstractH2TestTruncate {
	private static final String AGENT_USER = "admin.AgentUser";
	private static final String TOKEN_NAME = "Claude Desktop";
	/** The rate limit's default, {@code agent.requestsPerMinute} when {@code skyve.json} does not set it. */
	private static final int REQUESTS_PER_MINUTE = 120;

	private User superUser;
	private Set<String> agentRoles;
	private boolean addedAgentRole;

	@BeforeEach
	void switchAgentsOn() {
		superUser = CORE.getPersistence().getUser();
		agentRoles = ((CustomerImpl) superUser.getCustomer()).getAgentRoles();
		addedAgentRole = agentRoles.add(AGENT_USER);
	}

	@AfterEach
	void switchAgentsOff() {
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			agentRoles.remove(AGENT_USER);
		}
		// a test may have made a public user, which the truncate removes
		ProvidedRepositoryFactory.getNullSafe().resetPublicUserName(CUSTOMER);
	}

	@Test
	void aGoodTokenAnswersItsUsersPrincipal() {
		UserExtension alice = commit(user("aliceAgent", AGENT_USER, BASIC_USER));
		String token = issue(alice);
		String bizId = tokenBizId();

		AgentPrincipal principal = authenticate(token);

		assertNotNull(principal);
		User user = principal.user();
		String actedBy = "agent token " + TOKEN_NAME + " (" + bizId.substring(0, 8) + ')';
		assertAll(() -> assertEquals("aliceAgent", user.getName()),
					() -> assertEquals(alice.getBizId(), user.getId()),
					() -> assertEquals("token:" + bizId, principal.key()),
					() -> assertEquals(actedBy, principal.actedBy()),
					() -> assertEquals(actedBy, user.getActedBy(), "the audit records the agent"),
					() -> assertEquals(Set.of(AgentScope.read), principal.scopes()),
					() -> assertSame(user, AbstractPersistence.get().getUser(), "the thread's persistence user"),
					() -> assertNotNull(lastUsed(), "the token's last use is recorded"),
					() -> assertEquals("aliceAgent", ((Map<?, ?>) result(principal, AgentToolNames.DESCRIBE_SYSTEM, Map.of()).get("user")).get("name")));
	}

	/**
	 * A token issued for {@code write} holds {@code read} too, so that its agent can find what to change.
	 */
	@Test
	void aWriteTokenHoldsReadAndWrite() {
		UserExtension alice = commit(user("aliceAgent", AGENT_USER, BASIC_USER));
		String token = AgentFixtures.issue(alice, AgentTokens.WRITE_SCOPE);

		AgentPrincipal principal = authenticate(token);

		assertNotNull(principal);
		assertAll(() -> assertEquals(Set.of(AgentScope.read, AgentScope.write), principal.scopes()),
					() -> assertEquals("aliceAgent", ((Map<?, ?>) result(principal, AgentToolNames.DESCRIBE_SYSTEM, Map.of()).get("user")).get("name")));
	}

	/**
	 * Authenticate ends the request's transaction once it has read the token, so that recording the token's use, on a
	 * connection of its own, never waits on it: what the transaction held is committed.
	 */
	@Test
	void authenticateEndsTheRequestsTransaction() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		AgentFixtures.dataGroup("pending");

		AgentPrincipal principal = authenticate(token);
		AbstractPersistence p = AbstractPersistence.get();
		p.setUser(superUser);
		p.rollback();
		p.begin();

		Number groups = CORE.getPersistence().newSQL("select count(*) from ADM_DataGroup").scalarResult(Number.class);
		assertAll(() -> assertNotNull(principal),
					() -> assertEquals(1, (groups == null) ? 0 : groups.intValue(), "committed before the rollback"));
	}

	/**
	 * The token is bare: the transport strips its scheme, so a token that still has one is not a Skyve token.
	 */
	@Test
	void aTokenWithItsSchemeIsRefused() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));

		assertAll(() -> assertNull(authenticate("Bearer " + token)),
					() -> assertNull(authenticate(token + ' '), "the transport strips whitespace too"),
					() -> assertNotNull(authenticate(token)));
	}

	@Test
	void aTokenThatCannotBeASkyveTokenIsRefused() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));

		assertAll(() -> assertNull(authenticate("")),
					() -> assertNull(authenticate(token.substring(0, token.length() - 1)), "too short"),
					() -> assertNull(authenticate(token + 'x'), "too long"),
					() -> assertNull(authenticate("other_" + token.substring(AgentTokens.TOKEN_PREFIX.length())), "not skyve_"),
					() -> assertNull(authenticate("Basic " + token), "a scheme"));
	}

	/**
	 * A token that cannot be a Skyve token is refused before the database is read: the request's transaction is left
	 * as it was, not ended as it is once a token is looked up.
	 */
	@Test
	void aMalformedTokenIsRefusedBeforeTheDatabaseIsRead() {
		AgentFixtures.dataGroup("pending");

		AgentPrincipal principal = authenticate("skyve_short");
		AbstractPersistence p = AbstractPersistence.get();
		p.rollback();
		p.begin();

		Number groups = CORE.getPersistence().newSQL("select count(*) from ADM_DataGroup").scalarResult(Number.class);
		assertAll(() -> assertNull(principal),
					() -> assertEquals(0, (groups == null) ? -1 : groups.intValue(), "not committed"));
	}

	@Test
	void anUnknownOrRevokedTokenIsRefused() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		String unknown = AgentTokens.TOKEN_PREFIX + "x".repeat(AgentTokens.TOKEN_LENGTH - AgentTokens.TOKEN_PREFIX.length());

		AgentPrincipal before = authenticate(unknown);
		CORE.getPersistence().newSQL("delete from ADM_AgentToken").execute();
		AgentFixtures.commit();

		assertAll(() -> assertNull(before, "unknown"),
					() -> assertNull(authenticate(token), "revoked"));
	}

	/**
	 * A token whose scope this node does not know, such as a later version's read during a rolling upgrade, is refused
	 * as an invalid token, not failed with an exception. (The column holds 4 characters, so the code here is
	 * {@code edit}.)
	 */
	@Test
	void aTokenWithAScopeThisNodeDoesNotKnowIsRefused() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		CORE.getPersistence().newSQL("update ADM_AgentToken set scope = 'edit'").execute();
		AgentFixtures.commit();

		assertNull(authenticate(token));
	}

	/**
	 * Every authenticated request counts once against its user's rate limit, whichever of the user's tokens it
	 * carries, and a tool call does not count again: with one request left in the window, a request and its call
	 * answer, and the next request, with the user's other token, is refused with the seconds to wait; another user's
	 * token is not affected.
	 */
	@Test
	void theRequestOverTheRateLimitIsRefused() {
		UserExtension alice = commit(user("aliceAgent", AGENT_USER, BASIC_USER));
		UserExtension bob = commit(user("bobAgent", AGENT_USER, BASIC_USER));
		String token = issue(alice);
		String otherToken = issue(alice);
		String bobsToken = issue(bob);
		for (int i = 1; i < REQUESTS_PER_MINUTE; i++) {
			assertNotNull(authenticate((i % 2 == 0) ? token : otherToken));
		}

		AgentPrincipal last = authenticate(token);
		assertNotNull(last);
		Map<String, Object> called = result(last, AgentToolNames.DESCRIBE_SYSTEM, Map.of());
		AgentRateLimitException e = assertThrows(AgentRateLimitException.class, () -> authenticate(otherToken));
		AgentPrincipal bobs = authenticate(bobsToken);

		int retryAfterSeconds = e.getRetryAfterSeconds();
		assertAll(() -> assertNotNull(called.get("user"), "the call answered"),
					() -> assertTrue((retryAfterSeconds >= 1) && (retryAfterSeconds <= 60), "retry after " + retryAfterSeconds),
					() -> assertEquals("More than " + REQUESTS_PER_MINUTE + " requests a minute; try again in " +
										retryAfterSeconds + " seconds", e.getMessage()),
					() -> assertNotNull(bobs, "another user's token"));
	}

	@Test
	void anExpiredTokenIsRefused() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		CORE.getPersistence().newSQL("update ADM_AgentToken set expires = :past")
								.putParameter("past", new Timestamp(System.currentTimeMillis() - 1000L))
								.execute();
		AgentFixtures.commit();

		assertNull(authenticate(token));
	}

	@Test
	void aTokenOfAnInactiveUserIsRefused() {
		UserExtension alice = commit(user("aliceAgent", AGENT_USER, BASIC_USER));
		String token = issue(alice);
		CORE.getPersistence().newSQL("update ADM_SecurityUser set inactive = true").execute();
		AgentFixtures.commit();

		assertNull(authenticate(token));
	}

	@Test
	void aUserWithoutAnAgentRoleIsRefused() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		CORE.getPersistence().newSQL("delete from ADM_SecurityUserRole where roleName = :role")
								.putParameter("role", AGENT_USER, false)
								.execute();
		AgentFixtures.commit();

		SecurityException e = assertThrows(SecurityException.class, () -> authenticate(token));
		assertEquals("aliceAgent does not have access to agents", e.getMessage());
	}

	@Test
	void aUserWhoMustChangeTheirPasswordIsRefused() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		CORE.getPersistence().newSQL("update ADM_SecurityUser set passwordExpired = true").execute();
		AgentFixtures.commit();

		SecurityException e = assertThrows(SecurityException.class, () -> authenticate(token));
		assertEquals("aliceAgent does not have access to agents: change your password in Skyve first", e.getMessage());
	}

	/**
	 * Recording when the token was used is not part of deciding who the caller is: a failure to record it, here an
	 * update of the token that the database refuses, is logged and the request goes on.
	 */
	@Test
	void aFailureToRecordTheTokensUseDoesNotRefuseIt() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		CORE.getPersistence().newSQL("create trigger agent_test_touch_fails before update on ADM_AgentToken for each row call \"" +
										TouchFails.class.getName() + "\"").execute();
		AgentFixtures.commit();
		AgentPrincipal principal = null;
		try {
			principal = authenticate(token);
		}
		finally {
			CORE.getPersistence().newSQL("drop trigger agent_test_touch_fails").execute();
			AgentFixtures.commit();
		}

		AgentPrincipal authenticated = principal;
		assertAll(() -> assertNotNull(authenticated),
					() -> assertNull(lastUsed(), "the use was not recorded"));
	}

	@Test
	void aCustomerWithAgentsSwitchedOffRefusesTheUser() {
		String token = issue(commit(user("aliceAgent", AGENT_USER, BASIC_USER)));
		agentRoles.remove(AGENT_USER);

		assertThrows(SecurityException.class, () -> authenticate(token));
	}

	@Test
	void thePublicUserIsRefused() {
		UserExtension alice = commit(user("aliceAgent", AGENT_USER, BASIC_USER));
		String token = issue(alice);
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		commit(configuration);
		// the user holds a token already, issued before they became the public user
		CORE.getPersistence().newSQL("update ADM_Configuration set publicUser_id = :id")
								.putParameter("id", alice.getBizId(), false)
								.execute();
		AgentFixtures.commit();
		// the repository keeps the public user's name for a while
		ProvidedRepositoryFactory.getNullSafe().resetPublicUserName(CUSTOMER);

		assertThrows(SecurityException.class, () -> authenticate(token));
	}

	/**
	 * An H2 trigger that refuses every update of the table it is on, as a lock timeout would.
	 */
	public static final class TouchFails implements org.h2.api.Trigger {
		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			throw new java.sql.SQLException("test: the update fails");
		}
	}

	/**
	 * Issues a token to a committed user, as the user would, and commits it.
	 */
	private static String issue(UserExtension user) {
		User resolved = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + user.getUserName());
		assertNotNull(resolved);
		String result = AgentTokens.issue(resolved, TOKEN_NAME, 30, AgentTokens.READ_SCOPE).token();
		AgentFixtures.commit();
		return result;
	}

	/**
	 * Authenticates a token, then begins a transaction again, as a transport does before it calls a tool:
	 * {@link AgentService#authenticate(String)} ends the thread's transaction.
	 */
	private static AgentPrincipal authenticate(String token) {
		try {
			return EXT.getAgentService().authenticate(token);
		}
		finally {
			AbstractPersistence.get().begin();
		}
	}

	/**
	 * The bizId of the one token.
	 */
	private static String tokenBizId() {
		List<String> ids = CORE.getPersistence().newSQL("select bizId from ADM_AgentToken").scalarResults(String.class);
		assertEquals(1, ids.size(), ids.toString());
		return ids.get(0);
	}

	/**
	 * When the one token was last used, as committed.
	 */
	private static Object lastUsed() {
		return CORE.getPersistence().newSQL("select lastUsed from ADM_AgentToken").scalarResult(Object.class);
	}
}
