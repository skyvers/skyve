package modules.admin.AgentToken;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.RDBMSAuditInterceptor;
import modules.admin.AgentToken.actions.Issue;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AgentToken;
import modules.admin.domain.Audit.Operation;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Tests agent tokens ({@link AgentTokens}, the {@link Issue} action and {@link AgentTokenBizlet}) against security
 * users committed to H2 and resolved by the real repository, in a customer that lists {@code admin.AgentUser} in its
 * agent roles: the token is shown once and only its hash is stored (in the database and in the cached conversation);
 * a user without an agent role, and the public user, are refused; at most 10 live tokens; the lifetime and expiry; a
 * user sees and revokes only their own tokens, a security administrator any; finding and touching a token; and the
 * bizlet's rules.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentTokenH2Test extends AbstractH2TestTruncate {
	private static final String AGENT_ROLE = "admin.AgentUser";
	private static final String BASIC_ROLE = "admin.BasicUser";
	private static final String SECURITY_ROLE = "admin.SecurityAdministrator";
	private static final long DAY_MILLIS = 24L * 60L * 60L * 1000L;

	private Set<String> agentRoles;
	private boolean addedAgentRole;
	private User superUser;

	@BeforeEach
	void switchAgentsOn() {
		superUser = CORE.getPersistence().getUser();
		agentRoles = ((CustomerImpl) superUser.getCustomer()).getAgentRoles();
		addedAgentRole = agentRoles.add(AGENT_ROLE);
	}

	@AfterEach
	void switchAgentsOff() {
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			agentRoles.remove(AGENT_ROLE);
		}
	}

	@Test
	@SuppressWarnings("java:S5961") // one issue, checked in the message, the database, the cached conversation, the security log and the audit
	void issueShowsTheTokenOnceInAMessageAndStoresOnlyItsHash() throws Exception {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		AgentToken bean = AgentToken.newInstance();
		bean.setName("Claude <Desktop>");
		bean.setDays(Integer.valueOf(7));
		AbstractWebContext webContext = mockWebContext();
		AbstractPersistence p = AbstractPersistence.get();
		webContext.setConversation(p);

		ServerSideActionResult<AgentToken> result = new Issue().execute(bean, webContext);

		AgentToken issued = result.getBean();
		List<Map<String, String>> messages = webContext.getMessages();
		assertNotNull(messages);
		assertEquals(1, messages.size());
		String summary = messages.get(0).get("summary");
		String token = tokenIn(summary);
		Timestamp issuedAt = issued.getIssued();
		Timestamp expires = issued.getExpires();
		assertAll(() -> assertTrue(summary.contains("Claude &lt;Desktop&gt;"), summary),
					() -> assertTrue(token.matches("skyve_[A-Za-z0-9_-]{43}"), token),
					() -> assertTrue(issued.isPersisted()),
					() -> assertEquals(alice.getId(), issued.getUser().getBizId()),
					() -> assertEquals(alice.getId(), issued.getBizUserId()),
					() -> assertEquals(AgentTokens.hash(token), issued.getTokenHash()),
					() -> assertEquals(AgentToken.Scope.read, issued.getScope()),
					() -> assertEquals(7 * DAY_MILLIS, expires.getTime() - issuedAt.getTime()),
					() -> assertNull(issued.getLastUsed()));

		// the audit of the issue holds neither the token nor its hash (the hash is not audited)
		RDBMSAuditInterceptor.audit(issued, Operation.insert);
		// the conversation as cached (serialised: what a disk tier writes) holds the hash, but not the token
		webContext.setCurrentBean(issued);
		StateUtil.commitAndCacheConversation(webContext);
		byte[] cached = EXT.getCaching().getEHCache(UtilImpl.CONVERSATION_CACHE.getName(), String.class, byte[].class)
											.get(webContext.getKey());
		assertNotNull(cached);
		String cachedText = new String(cached, StandardCharsets.ISO_8859_1);
		assertTrue(cachedText.contains(AgentTokens.hash(token)), "the cached conversation holds the issued token");
		assertFalse(cachedText.contains(token), "the cached conversation holds the token");

		// the database holds the hash but never the token: the token row, the security log and the audit
		p.setUser(superUser);
		List<String> tokenRow = values("select * from ADM_AgentToken");
		List<String> securityLog = values("select * from ADM_SecurityLog");
		List<String> audit = values("select * from ADM_Audit");
		assertAll(() -> assertTrue(tokenRow.contains(AgentTokens.hash(token)), tokenRow::toString),
					() -> assertFalse(contains(tokenRow, token), tokenRow::toString),
					() -> assertTrue(contains(securityLog, "Agent Token Issued"), securityLog::toString),
					() -> assertTrue(contains(securityLog, issued.getBizId()), securityLog::toString),
					() -> assertFalse(contains(securityLog, token), securityLog::toString),
					() -> assertTrue(contains(audit, issued.getBizId()), audit::toString),
					() -> assertFalse(contains(audit, token), audit::toString),
					() -> assertFalse(contains(audit, AgentTokens.hash(token)), audit::toString));
	}

	@Test
	void aUserWithoutAnAgentRoleIsRefusedIssue() {
		signIn(commit(user("dave", BASIC_ROLE)));
		AgentToken bean = AgentToken.newInstance();
		bean.setName("Claude");
		bean.setDays(Integer.valueOf(30));
		AbstractWebContext webContext = mockWebContext();

		Issue issue = new Issue();
		ValidationException e = assertThrows(ValidationException.class, () -> issue.execute(bean, webContext));

		assertEquals("You cannot issue agent tokens, as none of your roles allows agents.", e.getMessages().get(0).getText());
		assertEquals(0, count("select count(*) from ADM_AgentToken"));
	}

	@Test
	void noUserCanIssueATokenWhenTheCustomerListsNoAgentRoles() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		agentRoles.remove(AGENT_ROLE);

		assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Claude", 30));
		assertEquals(0, count("select count(*) from ADM_AgentToken"));
	}

	@Test
	void thePublicUserIsRefusedIssueThoughTheyHaveTheAgentRole() {
		UserExtension publicUser = makePublicUser(user("public" + System.nanoTime(), AGENT_ROLE, BASIC_ROLE));
		User user = signIn(publicUser);
		assertTrue(user.canUseAgents());
		AgentToken bean = AgentToken.newInstance();
		bean.setName("Claude");
		bean.setDays(Integer.valueOf(30));
		AbstractWebContext webContext = mockWebContext();

		Issue issue = new Issue();
		ValidationException e = assertThrows(ValidationException.class, () -> issue.execute(bean, webContext));

		assertEquals("The public user cannot issue agent tokens.", e.getMessages().get(0).getText());
		assertEquals(0, count("select count(*) from ADM_AgentToken"));
	}

	@Test
	void aUserMayHoldTenLiveTokensAndExpiredTokensDoNotCount() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		for (int i = 0; i < AgentTokens.MAX_LIVE_TOKENS; i++) {
			AgentTokens.issue(alice, "Agent " + i, 30);
		}

		ValidationException e = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Agent 11", 30));
		assertEquals("You already hold 10 agent tokens that have not expired: delete one before issuing another.",
						e.getMessages().get(0).getText());
		assertEquals(10, count("select count(*) from ADM_AgentToken"));

		// once one has expired, another can be issued
		CORE.getPersistence().newSQL("update ADM_AgentToken set expires = :past where name = 'Agent 0'")
								.putParameter("past", new Timestamp(System.currentTimeMillis() - 1000L))
								.execute();
		AgentTokens.issue(alice, "Agent 11", 30);
		assertEquals(11, count("select count(*) from ADM_AgentToken"));
	}

	@Test
	void aTokenLastsTheDaysChosenFromOneToNinety() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));

		ValidationException none = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "None", 0));
		ValidationException tooLong = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Long", 91));
		String oneDay = AgentTokens.issue(alice, "One", 1);
		String ninetyDays = AgentTokens.issue(alice, "Ninety", 90);

		TokenRow one = AgentTokens.find(oneDay);
		TokenRow ninety = AgentTokens.find(ninetyDays);
		assertNotNull(one);
		assertNotNull(ninety);
		long now = System.currentTimeMillis();
		assertAll(() -> assertEquals("Choose a lifetime from 1 to 90 days.", none.getMessages().get(0).getText()),
					() -> assertEquals(List.of(AgentToken.daysPropertyName), tooLong.getMessages().get(0).getBindings()),
					() -> assertTrue(Math.abs(one.expires().getTime() - now - DAY_MILLIS) < 60_000L),
					() -> assertTrue(Math.abs(ninety.expires().getTime() - now - (90 * DAY_MILLIS)) < 60_000L),
					() -> assertEquals(2, count("select count(*) from ADM_AgentToken")));
	}

	@Test
	void aUserSeesAndRevokesOnlyTheirOwnTokensAndASecurityAdministratorAny() throws Exception {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String aliceToken = AgentTokens.issue(alice, "Alice's agent", 30);
		User bob = signIn(commit(user("bobby", AGENT_ROLE, BASIC_ROLE)));
		String bobToken = AgentTokens.issue(bob, "Bob's agent", 30);
		CORE.getPersistence().commit(false);
		CORE.getPersistence().begin();
		TokenRow aliceRow = AgentTokens.find(aliceToken);
		TokenRow bobRow = AgentTokens.find(bobToken);
		assertNotNull(aliceRow);
		assertNotNull(bobRow);

		// bob sees only his own, cannot read alice's, and cannot revoke it by its id
		actAs(bob);
		List<String> bobSees = tokenNames();
		Persistence persistence = CORE.getPersistence();
		AgentToken alices = persistence.retrieve(AdminDocument.AGENT_TOKEN, aliceRow.bizId());
		assertNotNull(alices);
		boolean bobCanRead = bob.canReadBean(alices.getBizId(), alices.getBizModule(), alices.getBizDocument(),
												alices.getBizCustomer(), alices.getBizDataGroupId(), alices.getBizUserId());
		assertThrows(SecurityException.class, () -> persistence.delete(alices));
		assertAll(() -> assertEquals(List.of("Bob's agent"), bobSees),
					() -> assertFalse(bobCanRead),
					() -> assertNotNull(AgentTokens.find(aliceToken)));

		// a security administrator sees both, and revokes alice's
		User carol = signIn(commit(user("carol", SECURITY_ROLE, BASIC_ROLE)));
		List<String> carolSees = tokenNames();
		AgentToken alicesForCarol = persistence.retrieve(AdminDocument.AGENT_TOKEN, aliceRow.bizId());
		assertNotNull(alicesForCarol);
		boolean carolCanRead = carol.canReadBean(alicesForCarol.getBizId(), alicesForCarol.getBizModule(),
													alicesForCarol.getBizDocument(), alicesForCarol.getBizCustomer(),
													alicesForCarol.getBizDataGroupId(), alicesForCarol.getBizUserId());
		persistence.delete(alicesForCarol);
		assertAll(() -> assertEquals(List.of("Alice's agent", "Bob's agent"), carolSees),
					() -> assertTrue(carolCanRead),
					() -> assertNull(AgentTokens.find(aliceToken)));

		// bob revokes his own
		actAs(bob);
		AgentToken bobs = persistence.retrieve(AdminDocument.AGENT_TOKEN, bobRow.bizId());
		assertNotNull(bobs);
		persistence.delete(bobs);
		assertNull(AgentTokens.find(bobToken));

		List<String> securityLog = values("select eventType, eventMessage from ADM_SecurityLog where eventType = 'Agent Token Revoked'");
		assertAll(() -> assertTrue(contains(securityLog, aliceRow.bizId()), securityLog::toString),
					() -> assertTrue(contains(securityLog, bobRow.bizId()), securityLog::toString),
					() -> assertFalse(contains(securityLog, aliceToken), securityLog::toString),
					() -> assertFalse(contains(securityLog, bobToken), securityLog::toString));
	}

	@Test
	void theTokenListShowsTheUserNameToAUserWithOnlyTheAgentRole() {
		User erin = signIn(commit(user("erin", AGENT_ROLE)));
		AgentTokens.issue(erin, "Erin's agent", 30);

		List<Bean> rows = CORE.getPersistence().newNamedDocumentQuery(AgentToken.MODULE_NAME, "qAgentTokens").projectedResults();

		assertEquals(1, rows.size());
		Bean row = rows.get(0);
		assertEquals("erin", Binder.get(row, "user.userName"));
		assertEquals("Erin's agent", Binder.get(row, AgentToken.namePropertyName));
	}

	@Test
	void findGivesTheStoredTokenAndTouchRecordsItsUseAtMostEveryFiveMinutes() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30);
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();

		TokenRow row = AgentTokens.find(token);
		assertNotNull(row);
		assertAll(() -> assertEquals(CUSTOMER, row.customerName()),
					() -> assertEquals("alice", row.userName()),
					() -> assertEquals("Claude", row.name()),
					() -> assertEquals("read", row.scope()),
					() -> assertNull(row.lastUsed()),
					() -> assertNull(AgentTokens.find(AgentTokens.TOKEN_PREFIX + "x".repeat(43))));

		AgentTokens.touch(row);
		TokenRow touched = AgentTokens.find(token);
		assertNotNull(touched);
		Timestamp firstUse = touched.lastUsed();
		assertNotNull(firstUse);

		// used again at once: not written
		AgentTokens.touch(touched);
		TokenRow again = AgentTokens.find(token);
		assertNotNull(again);
		assertEquals(firstUse, again.lastUsed());

		// last used 6 minutes ago: written
		Timestamp sixMinutesAgo = new Timestamp(System.currentTimeMillis() - (6L * 60L * 1000L));
		p.newSQL("update ADM_AgentToken set lastUsed = :lastUsed").putParameter("lastUsed", sixMinutesAgo).execute();
		p.commit(false);
		p.begin();
		TokenRow stale = AgentTokens.find(token);
		assertNotNull(stale);
		AgentTokens.touch(stale);
		TokenRow fresh = AgentTokens.find(token);
		assertNotNull(fresh);
		Timestamp lastUsed = fresh.lastUsed();
		assertNotNull(lastUsed);
		assertTrue(lastUsed.getTime() > sixMinutesAgo.getTime() + 60_000L, lastUsed::toString);
	}

	@Test
	void aTouchThatFailsIsRethrownAndRecordsNothing() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30);
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		TokenRow row = AgentTokens.find(token);
		assertNotNull(row);
		TokenRow ofNoCustomer = new TokenRow(row.bizId(), "nosuchcustomer", row.userName(), row.name(), row.scope(),
												row.expires(), row.lastUsed());

		assertThrows(RuntimeException.class, () -> AgentTokens.touch(ofNoCustomer));

		TokenRow after = AgentTokens.find(token);
		assertNotNull(after);
		assertNull(after.lastUsed());
	}

	@Test
	void aStoredTokenWithNoExpiryFailsLoudly() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30);
		CORE.getPersistence().newSQL("update ADM_AgentToken set expires = null").execute();

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> AgentTokens.find(token));
		assertTrue(e.getMessage().endsWith(" has no expiry"), e::getMessage);
	}

	@Test
	void aNewTokenWithNoUserIsRefused() {
		signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		AgentToken noUser = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.AGENT_TOKEN);
		noUser.setUser(null);
		Persistence persistence = CORE.getPersistence();

		ValidationException e = assertThrows(ValidationException.class, () -> persistence.save(noUser));
		assertEquals(List.of(AgentToken.userPropertyName), e.getMessages().get(0).getBindings());
	}

	@Test
	void aNewTokenTakesItsUsersAndOnlyThatUserCanBeSavedOnIt() {
		UserExtension alice = commit(user("alice", AGENT_ROLE, BASIC_ROLE));
		UserExtension bob = commit(user("bobby", AGENT_ROLE, BASIC_ROLE));
		signIn(alice);
		Persistence persistence = CORE.getPersistence();
		AgentToken made = AgentToken.newInstance();
		assertEquals(alice.getBizId(), made.getUser().getBizId());

		// a new token for someone else is refused
		AgentToken forBob = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.AGENT_TOKEN);
		forBob.setUser(bob);
		ValidationException notOwner = assertThrows(ValidationException.class, () -> persistence.save(forBob));
		assertEquals("An agent token can only be saved for the user who holds it.", notOwner.getMessages().get(0).getText());

		// a saved token's user cannot be changed
		AgentToken unsaved = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.AGENT_TOKEN);
		AgentToken saved = persistence.save(unsaved);
		saved.setUser(bob);
		ValidationException unchangeable = assertThrows(ValidationException.class, () -> persistence.save(saved));
		assertEquals("The user of an agent token cannot be changed.", unchangeable.getMessages().get(0).getText());
	}

	@Test
	void issueRefusesANewTokenWithoutANameOrDaysAndAnIssuedOne() throws Exception {
		signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		AbstractWebContext webContext = mockWebContext();
		AgentToken noName = AgentToken.newInstance();
		AgentToken noDays = AgentToken.newInstance();
		noDays.setName("Claude");
		noDays.setDays(null);

		Issue issue = new Issue();
		ValidationException nameMissing = assertThrows(ValidationException.class, () -> issue.execute(noName, webContext));
		ValidationException daysMissing = assertThrows(ValidationException.class, () -> issue.execute(noDays, webContext));
		noDays.setDays(Integer.valueOf(30));
		AgentToken issued = issue.execute(noDays, webContext).getBean();

		assertAll(() -> assertEquals(List.of(AgentToken.namePropertyName), nameMissing.getMessages().get(0).getBindings()),
					() -> assertEquals(List.of(AgentToken.daysPropertyName), daysMissing.getMessages().get(0).getBindings()),
					() -> assertThrows(IllegalStateException.class, () -> issue.execute(issued, webContext)),
					() -> assertEquals(1, count("select count(*) from ADM_AgentToken")));
	}

	/**
	 * Returns the token shown in the Issue action's message.
	 */
	private static String tokenIn(String summary) {
		int at = summary.indexOf(AgentTokens.TOKEN_PREFIX);
		assertTrue(at >= 0, summary);
		return summary.substring(at, at + AgentTokens.TOKEN_LENGTH);
	}

	/**
	 * Returns the names of the agent tokens the thread's persistence user can see, in name order.
	 */
	private static List<String> tokenNames() {
		List<AgentToken> tokens = CORE.getPersistence().newDocumentQuery(AdminDocument.AGENT_TOKEN).beanResults();
		return tokens.stream().map(AgentToken::getName).sorted().toList();
	}

	/**
	 * Makes a committed security user the thread's persistence user, as the repository resolves them.
	 */
	private static User signIn(UserExtension user) {
		User result = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + user.getUserName());
		assertNotNull(result);
		actAs(result);
		return result;
	}

	/**
	 * Makes a user the thread's persistence user again.
	 */
	private static void actAs(User user) {
		AbstractPersistence.get().setUser(user);
	}

	/**
	 * A security user, not yet saved, with no groups or data group, and the roles given.
	 */
	private static UserExtension user(String userName, String... roleNames) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		for (String roleName : roleNames) {
			UserRole role = UserRole.newInstance();
			role.setRoleName(roleName);
			result.addRolesElement(role);
		}
		return result;
	}

	/**
	 * Saves a user and makes them the customer's public user, committed so that the repository's own connection sees
	 * it.
	 */
	private static UserExtension makePublicUser(UserExtension user) {
		UserExtension publicUser = CORE.getPersistence().save(user);
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		commit(configuration);
		return publicUser;
	}

	/**
	 * Saves and commits a bean, so that the repository's own connection sees it.
	 */
	private static <T extends PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	/**
	 * Returns a count query's answer.
	 */
	private static int count(String sql) {
		Number result = CORE.getPersistence().newSQL(sql).scalarResult(Number.class);
		assertNotNull(result);
		return result.intValue();
	}

	/**
	 * Returns every value of every row of a query, as text.
	 */
	private static List<String> values(String sql) {
		List<String> result = new ArrayList<>();
		for (Object[] row : CORE.getPersistence().newSQL(sql).tupleResults()) {
			for (Object value : row) {
				result.add(String.valueOf(value));
			}
		}
		return result;
	}

	/**
	 * Returns whether any of the values contains the text.
	 */
	private static boolean contains(List<String> values, String text) {
		return values.stream().anyMatch(value -> value.contains(text));
	}
}
