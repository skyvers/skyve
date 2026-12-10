package modules.admin.AgentToken;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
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
import org.skyve.agent.AgentPrincipal;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.ActionAvailability;
import org.skyve.impl.metadata.view.ActionAvailability.Offer;
import org.skyve.impl.metadata.view.ViewGuard;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.WebUtil;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.RDBMSAuditInterceptor;
import modules.admin.AgentToken.actions.Issue;
import modules.admin.ChangePassword.actions.MakePasswordChange;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AgentToken;
import modules.admin.domain.ChangePassword;
import modules.admin.domain.Audit.Operation;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Tests agent tokens ({@link AgentTokens}, the {@link Issue} action and {@link AgentTokenBizlet}) against security
 * users committed to H2 and resolved by the real repository, in a customer that lists {@code admin.AgentUser} in its
 * agent roles: the token is shown once and only its hash is stored (in the database and in the cached conversation);
 * a user without an agent role, and the public user, are refused; at most 10 live tokens; the lifetime and expiry; a
 * user sees and revokes only their own tokens, a security administrator any; finding and touching a token; a token
 * refused once its user's name names another user; revocation when the user is deleted or their password is changed
 * (by an administrator, by the user, or by a reset); and the bizlet's rules.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentTokenH2Test extends AbstractH2TestTruncate {
	private static final String AGENT_ROLE = "admin.AgentUser";
	private static final String BASIC_ROLE = "admin.BasicUser";
	private static final String SECURITY_ROLE = "admin.SecurityAdministrator";
	private static final long DAY_MILLIS = 24L * 60L * 60L * 1000L;
	private static final String UXUI = "desktop";
	private static final String ISSUE = "Issue";
	private static final String OLD_PASSWORD = "Alice0Old0Password!";
	private static final String NEW_PASSWORD = "Alice0New0Password!";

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

		assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE));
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
			AgentTokens.issue(alice, "Agent " + i, 30, AgentTokens.READ_SCOPE);
		}

		ValidationException e = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Agent 11", 30, AgentTokens.READ_SCOPE));
		assertEquals("You already hold 10 agent tokens that have not expired: delete one before issuing another.",
						e.getMessages().get(0).getText());
		assertEquals(10, count("select count(*) from ADM_AgentToken"));

		// once one has expired, another can be issued
		CORE.getPersistence().newSQL("update ADM_AgentToken set expires = :past where name = 'Agent 0'")
								.putParameter("past", new Timestamp(System.currentTimeMillis() - 1000L))
								.execute();
		AgentTokens.issue(alice, "Agent 11", 30, AgentTokens.READ_SCOPE);
		assertEquals(11, count("select count(*) from ADM_AgentToken"));
	}

	@Test
	void aTokenLastsTheDaysChosenFromOneToNinety() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));

		ValidationException none = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "None", 0, AgentTokens.READ_SCOPE));
		ValidationException tooLong = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Long", 91, AgentTokens.READ_SCOPE));
		String oneDay = AgentTokens.issue(alice, "One", 1, AgentTokens.READ_SCOPE).token();
		String ninetyDays = AgentTokens.issue(alice, "Ninety", 90, AgentTokens.READ_SCOPE).token();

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
	void aTokenIsIssuedReadOrWriteAndAnyOtherScopeIsRefused() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));

		String read = AgentTokens.issue(alice, "Reader", 30, AgentTokens.READ_SCOPE).token();
		String write = AgentTokens.issue(alice, "Writer", 30, AgentTokens.WRITE_SCOPE).token();
		ValidationException admin = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Admin", 30, "admin"));
		ValidationException upper = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Upper", 30, "WRITE"));
		ValidationException empty = assertThrows(ValidationException.class, () -> AgentTokens.issue(alice, "Empty", 30, ""));

		TokenRow reader = AgentTokens.find(read);
		TokenRow writer = AgentTokens.find(write);
		assertNotNull(reader);
		assertNotNull(writer);
		List<String> issuedLog = CORE.getPersistence()
										.newSQL("select eventMessage from ADM_SecurityLog where eventType = 'Agent Token Issued'")
										.scalarResults(String.class);
		String refused = "Choose the scope Read, or Read and write.";
		Message adminMessage = admin.getMessages().get(0);
		assertAll(() -> assertEquals(AgentTokens.READ_SCOPE, reader.scope()),
					() -> assertEquals(AgentTokens.WRITE_SCOPE, writer.scope()),
					() -> assertEquals(refused, adminMessage.getText()),
					() -> assertEquals(List.of(AgentToken.scopePropertyName), adminMessage.getBindings()),
					() -> assertEquals(refused, upper.getMessages().get(0).getText()),
					() -> assertEquals(refused, empty.getMessages().get(0).getText()),
					() -> assertEquals(2, count("select count(*) from ADM_AgentToken")),
					() -> assertTrue(contains(issuedLog, reader.bizId() + ") issued for 30 days with scope read"), issuedLog::toString),
					() -> assertTrue(contains(issuedLog, writer.bizId() + ") issued for 30 days with scope write"), issuedLog::toString),
					() -> assertEquals(2, issuedLog.size(), issuedLog::toString));
	}

	@Test
	void issueIssuesTheScopeChosenOnTheView() throws Exception {
		signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		AgentToken writer = AgentToken.newInstance();
		writer.setName("Writer");
		AgentToken reader = AgentToken.newInstance();
		reader.setName("Reader");
		AgentToken none = AgentToken.newInstance();
		none.setName("None");
		none.setScope(null);
		AbstractWebContext webContext = mockWebContext();
		AgentToken.Scope defaultScope = reader.getScope();
		writer.setScope(AgentToken.Scope.write);

		Issue issue = new Issue();
		AgentToken issuedWriter = issue.execute(writer, webContext).getBean();
		AgentToken issuedReader = issue.execute(reader, webContext).getBean();
		ValidationException scopeMissing = assertThrows(ValidationException.class, () -> issue.execute(none, webContext));

		List<String> scopes = CORE.getPersistence().newSQL("select scope from ADM_AgentToken order by name").scalarResults(String.class);
		assertAll(() -> assertEquals(AgentToken.Scope.read, defaultScope, "a new token defaults to read"),
					() -> assertEquals(AgentToken.Scope.write, issuedWriter.getScope()),
					() -> assertEquals(AgentToken.Scope.read, issuedReader.getScope()),
					() -> assertEquals(List.of(AgentToken.scopePropertyName), scopeMissing.getMessages().get(0).getBindings()),
					() -> assertEquals(List.of(AgentTokens.READ_SCOPE, AgentTokens.WRITE_SCOPE), scopes));
	}

	@Test
	void aUserSeesAndRevokesOnlyTheirOwnTokensAndASecurityAdministratorAny() throws Exception {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String aliceToken = AgentTokens.issue(alice, "Alice's agent", 30, AgentTokens.READ_SCOPE).token();
		User bob = signIn(commit(user("bobby", AGENT_ROLE, BASIC_ROLE)));
		String bobToken = AgentTokens.issue(bob, "Bob's agent", 30, AgentTokens.READ_SCOPE).token();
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
		AgentTokens.issue(erin, "Erin's agent", 30, AgentTokens.READ_SCOPE);

		List<Bean> rows = CORE.getPersistence().newNamedDocumentQuery(AgentToken.MODULE_NAME, "qAgentTokens").projectedResults();

		assertEquals(1, rows.size());
		Bean row = rows.get(0);
		assertEquals("erin", Binder.get(row, "user.userName"));
		assertEquals("Erin's agent", Binder.get(row, AgentToken.namePropertyName));
	}

	@Test
	void findGivesTheStoredTokenAndTouchRecordsItsUseAtMostEveryFiveMinutes() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		String recent = AgentTokens.issue(alice, "Recent", 30, AgentTokens.READ_SCOPE).token();
		String stale = AgentTokens.issue(alice, "Stale", 30, AgentTokens.READ_SCOPE).token();
		Persistence p = CORE.getPersistence();
		long now = System.currentTimeMillis();
		setLastUsed(p, "Recent", new Timestamp(now - (60L * 1000L)));
		Timestamp sixMinutesAgo = new Timestamp(now - (6L * 60L * 1000L));
		setLastUsed(p, "Stale", sixMinutesAgo);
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
		Timestamp firstUse = lastUsed(token);
		assertNotNull(firstUse);

		// used again at once: not written
		TokenRow touched = AgentTokens.find(token);
		assertNotNull(touched);
		AgentTokens.touch(touched);
		assertEquals(firstUse, lastUsed(token));

		// last used a minute ago (as the row says): not written
		TokenRow recentRow = AgentTokens.find(recent);
		assertNotNull(recentRow);
		Timestamp recentUse = recentRow.lastUsed();
		AgentTokens.touch(recentRow);
		assertEquals(recentUse, lastUsed(recent));

		// last used 6 minutes ago: written
		TokenRow staleRow = AgentTokens.find(stale);
		assertNotNull(staleRow);
		AgentTokens.touch(staleRow);
		Timestamp written = lastUsed(stale);
		assertNotNull(written);
		assertTrue(written.getTime() > sixMinutesAgo.getTime() + 60_000L, written::toString);
	}

	@Test
	void touchWritesATokenOncePerIntervalInThisProcessWhateverTheRowSays() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		TokenRow row = AgentTokens.find(token);
		assertNotNull(row);
		AgentTokens.touch(row);
		Timestamp anHourAgo = new Timestamp(System.currentTimeMillis() - (60L * 60L * 1000L));
		setLastUsed(p, "Claude", anHourAgo);
		p.commit(false);
		p.begin();

		// the row this request found says never used, but this process wrote it a moment ago
		AgentTokens.touch(row);

		assertEquals(anHourAgo, lastUsed(token));
	}

	@Test
	void touchLeavesTheCallersPersistenceAndItsWorkAlone() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		TokenRow row = AgentTokens.find(token);
		assertNotNull(row);
		// uncommitted work of the caller, on another table (a row the update waits for would time out)
		p.newSQL("update ADM_SecurityUser set userName = 'uncommitted' where bizId = :bizId")
			.putParameter("bizId", alice.getId(), false)
			.execute();

		AgentTokens.touch(row);
		Persistence after = CORE.getPersistence();
		User userAfter = after.getUser();
		p.rollback();
		p.begin();

		assertAll(() -> assertSame(p, after),
					() -> assertSame(alice, userAfter),
					() -> assertEquals(1, count("select count(*) from ADM_SecurityUser where userName = 'alice'")),
					() -> assertNotNull(lastUsed(token)));
	}

	@Test
	void aTouchThatFailsIsRethrownAndRecordsNothing() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		TokenRow row = AgentTokens.find(token);
		assertNotNull(row);
		TokenRow ofNoCustomer = new TokenRow(row.bizId(), "nosuchcustomer", row.userId(), row.userName(), row.name(),
												row.scope(), row.expires(), row.lastUsed());

		assertThrows(RuntimeException.class, () -> AgentTokens.touch(ofNoCustomer));

		assertNull(lastUsed(token));
	}

	@Test
	void findGivesAnExpiredTokenForTheCallerToRefuse() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		Timestamp yesterday = new Timestamp(System.currentTimeMillis() - DAY_MILLIS);
		CORE.getPersistence().newSQL("update ADM_AgentToken set expires = :expires").putParameter("expires", yesterday).execute();

		TokenRow row = AgentTokens.find(token);

		assertNotNull(row);
		assertEquals(yesterday, row.expires());
	}

	@Test
	void aStoredTokenWithNoExpiryFailsLoudly() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		CORE.getPersistence().newSQL("update ADM_AgentToken set expires = null").execute();

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> AgentTokens.find(token));
		assertTrue(e.getMessage().endsWith(" has no expiry"), e::getMessage);
	}

	@Test
	void twoStoredTokensWithTheSameHashFailLoudly() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		CORE.getPersistence().newSQL("insert into ADM_AgentToken (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizUserId, user_id, " +
										"name, tokenHash, scope, issued, expires) " +
										"select 'duplicate', bizVersion, bizLock, bizKey, bizCustomer, bizUserId, user_id, " +
										"name, tokenHash, scope, issued, expires from ADM_AgentToken").execute();

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> AgentTokens.find(token));
		assertEquals("2 agent tokens have the same hash", e.getMessage());
	}

	@Test
	void aTokenIsMadeOnlyByIssuingItAndNeverChanges() {
		UserExtension alice = commit(user("alice", AGENT_ROLE, BASIC_ROLE));
		UserExtension bob = commit(user("bobby", AGENT_ROLE, BASIC_ROLE));
		User aliceUser = signIn(alice);
		Persistence persistence = CORE.getPersistence();
		AgentToken made = AgentToken.newInstance();
		assertEquals(alice.getBizId(), made.getUser().getBizId());

		// a new token saved but not issued is refused, the user's own included
		AgentToken direct = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.AGENT_TOKEN);
		ValidationException notIssued = assertThrows(ValidationException.class, () -> persistence.save(direct));

		// an issued token's hash, expiry and user cannot be changed
		AgentToken rehashed = issued(aliceUser, "Rehashed");
		rehashed.setTokenHash(AgentTokens.hash(AgentTokens.TOKEN_PREFIX + "a".repeat(43)));
		ValidationException hashChanged = assertThrows(ValidationException.class, () -> persistence.save(rehashed));
		AgentToken extended = issued(aliceUser, "Extended");
		extended.setExpires(new Timestamp(System.currentTimeMillis() + (365L * DAY_MILLIS)));
		ValidationException expiryChanged = assertThrows(ValidationException.class, () -> persistence.save(extended));
		AgentToken given = issued(aliceUser, "Given");
		given.setUser(bob);
		ValidationException userChanged = assertThrows(ValidationException.class, () -> persistence.save(given));
		AgentToken widened = issued(aliceUser, "Widened");
		widened.setScope(AgentToken.Scope.write);
		ValidationException scopeChanged = assertThrows(ValidationException.class, () -> persistence.save(widened));

		String unchangeable = "An agent token cannot be changed once it is issued.";
		assertAll(() -> assertEquals("An agent token can only be made by issuing it.", notIssued.getMessages().get(0).getText()),
					() -> assertEquals(unchangeable, hashChanged.getMessages().get(0).getText()),
					() -> assertEquals(unchangeable, expiryChanged.getMessages().get(0).getText()),
					() -> assertEquals(unchangeable, userChanged.getMessages().get(0).getText()),
					() -> assertEquals(unchangeable, scopeChanged.getMessages().get(0).getText()));
	}

	@Test
	void deletingAUserRevokesTheirTokens() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String aliceToken = AgentTokens.issue(alice, "Alice's first", 30, AgentTokens.READ_SCOPE).token();
		AgentTokens.issue(alice, "Alice's second", 30, AgentTokens.READ_SCOPE);
		User bob = signIn(commit(user("bobby", AGENT_ROLE, BASIC_ROLE)));
		String bobToken = AgentTokens.issue(bob, "Bob's agent", 30, AgentTokens.READ_SCOPE).token();
		TokenRow aliceRow = AgentTokens.find(aliceToken);
		assertNotNull(aliceRow);
		actAs(superUser);
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();

		UserExtension aliceUser = p.retrieve(AdminDocument.USER, alice.getId());
		assertNotNull(aliceUser);
		p.delete(aliceUser);
		p.commit(false);
		p.begin();

		List<String> securityLog = values("select eventType, eventMessage from ADM_SecurityLog where eventType = 'Agent Token Revoked'");
		assertAll(() -> assertNull(AgentTokens.find(aliceToken)),
					() -> assertEquals(0, count("select count(*) from ADM_SecurityUser where bizId = '" + alice.getId() + "'")),
					() -> assertNotNull(AgentTokens.find(bobToken)),
					() -> assertEquals(4, securityLog.size(), securityLog::toString),
					() -> assertTrue(contains(securityLog, aliceRow.bizId()), securityLog::toString));
	}

	@Test
	void theViewOfANewTokenOffersIssueTheNameAndTheDaysAndHidesTheRest() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		AgentToken bean = AgentToken.newInstance();

		ViewGuard guard = guard(alice, bean);

		assertAll(() -> assertTrue(offered(alice, bean, ISSUE), "Issue"),
					() -> assertTrue(enabled(guard, AgentToken.namePropertyName), "name enabled"),
					() -> assertTrue(visible(guard, AgentToken.daysPropertyName), "days visible"),
					() -> assertTrue(enabled(guard, AgentToken.scopePropertyName), "scope enabled"),
					() -> assertFalse(visible(guard, AgentToken.issuedPropertyName), "issued visible"),
					() -> assertFalse(visible(guard, AgentToken.expiresPropertyName), "expires visible"),
					() -> assertFalse(visible(guard, AgentToken.lastUsedPropertyName), "last used visible"),
					() -> assertFalse(offered(alice, bean, ImplicitActionName.Delete), "Delete"));
	}

	@Test
	void theViewOfASavedTokenOffersDeleteAndShowsItsTimesAndNothingToChange() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		AgentToken bean = issued(alice, "Claude");

		ViewGuard guard = guard(alice, bean);

		assertAll(() -> assertFalse(offered(alice, bean, ISSUE), "Issue"),
					() -> assertFalse(enabled(guard, AgentToken.namePropertyName), "name enabled"),
					() -> assertFalse(visible(guard, AgentToken.daysPropertyName), "days visible"),
					() -> assertTrue(visible(guard, AgentToken.scopePropertyName), "scope visible"),
					() -> assertFalse(enabled(guard, AgentToken.scopePropertyName), "scope enabled"),
					() -> assertTrue(visible(guard, AgentToken.issuedPropertyName), "issued visible"),
					() -> assertTrue(visible(guard, AgentToken.expiresPropertyName), "expires visible"),
					() -> assertTrue(visible(guard, AgentToken.lastUsedPropertyName), "last used visible"),
					() -> assertTrue(offered(alice, bean, ImplicitActionName.Delete), "Delete"));
	}

	/**
	 * The guard of the token's view as it is shown for a bean (the edit view, as a bean is always created).
	 */
	private static ViewGuard guard(User user, AgentToken bean) {
		Document document = bean.getDocumentMetaData();
		return ViewGuard.guard(user, document, editView(user, document), UXUI, bean);
	}

	/**
	 * Whether the token's view offers the user a class action on the bean.
	 */
	private static boolean offered(User user, AgentToken bean, String actionName) {
		Document document = bean.getDocumentMetaData();
		return ActionAvailability.directOffer(user, document, editView(user, document), UXUI, bean, actionName) == Offer.ENABLED;
	}

	/**
	 * Whether the token's view offers the user an implicit action on the bean.
	 */
	private static boolean offered(User user, AgentToken bean, ImplicitActionName action) {
		Document document = bean.getDocumentMetaData();
		return ActionAvailability.directOffer(user, document, editView(user, document), UXUI, bean, action) == Offer.ENABLED;
	}

	/**
	 * The token's edit view.
	 */
	private static View editView(User user, Document document) {
		return document.getView(UXUI, user.getCustomer(), ViewType.edit.toString());
	}

	/**
	 * Whether the view shows a binding's widget.
	 */
	private static boolean visible(ViewGuard guard, String binding) {
		Field field = guard.getField(binding);
		assertNotNull(field, binding);
		return field.isVisible();
	}

	/**
	 * Whether the view shows a binding's widget and lets the user type into it.
	 */
	private static boolean enabled(ViewGuard guard, String binding) {
		Field field = guard.getField(binding);
		assertNotNull(field, binding);
		return field.isVisible() && field.isEnabled();
	}

	/**
	 * Issues a token for a user and returns its saved bean.
	 */
	@Test
	void anAdministratorChangingAUsersPasswordRevokesTheirTokens() {
		Tokens tokens = aliceAndBobWithTokens();
		Persistence p = CORE.getPersistence();
		UserExtension alice = p.retrieve(AdminDocument.USER, tokens.alice().userId());
		assertNotNull(alice);
		alice.setNewPassword(NEW_PASSWORD);
		alice.setConfirmPassword(NEW_PASSWORD);

		p.save(alice);
		p.commit(false);
		p.begin();

		assertOnlyAlicesTokensRevoked(tokens);
	}

	@Test
	void aUserChangingTheirOwnPasswordRevokesTheirTokens() throws Exception {
		Tokens tokens = aliceAndBobWithTokens();
		signIn(tokens.aliceUser());
		ChangePassword change = ChangePassword.newInstance();
		change.setOldPassword(OLD_PASSWORD);
		change.setNewPassword(NEW_PASSWORD);
		change.setConfirmPassword(NEW_PASSWORD);

		new MakePasswordChange().execute(change, null);
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		actAs(superUser);

		assertOnlyAlicesTokensRevoked(tokens);
	}

	@Test
	void aPasswordResetByTokenRevokesTheUsersTokens() throws Exception {
		Tokens tokens = aliceAndBobWithTokens();
		Persistence p = CORE.getPersistence();
		p.newSQL("update ADM_SecurityUser set passwordResetToken = 'reset-alice', passwordResetTokenCreationTimestamp = :now " +
					"where bizId = :bizId")
			.putParameter("now", new Timestamp())
			.putParameter("bizId", tokens.alice().userId(), false)
			.execute();
		p.commit(false);

		assertNull(WebUtil.resetPassword("reset-alice", NEW_PASSWORD, NEW_PASSWORD));
		// the reset commits and closes the thread's persistence
		actAs(superUser);
		AbstractPersistence.get().begin();

		assertOnlyAlicesTokensRevoked(tokens);
	}

	/**
	 * A token's user is looked up by name after the token is found, so a user renamed in between, whose name another
	 * user then takes, must not hand the token to that other user.
	 */
	@Test
	void aTokenIsRefusedWhenItsUsersNameNowNamesAnotherUser() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		commit(user("bobby", AGENT_ROLE, BASIC_ROLE));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		// authenticate commits once it has found the token, and before it looks up the user
		p.addAfterCommit(() -> {
			Persistence renamer = CORE.getPersistence();
			renamer.newSQL("update ADM_SecurityUser set userName = 'carol' where userName = 'alice'").execute();
			renamer.newSQL("update ADM_SecurityUser set userName = 'alice' where userName = 'bobby'").execute();
		});

		AgentPrincipal principal;
		try {
			principal = EXT.getAgentService().authenticate(token);
		}
		finally {
			AbstractPersistence.get().begin();
		}

		AgentPrincipal refused = principal;
		assertAll(() -> assertNull(refused, () -> String.valueOf(refused)),
					() -> assertEquals(1, count("select count(*) from ADM_SecurityUser where userName = 'carol'")));
	}

	/**
	 * A last use that the database refuses to write (here a trigger refuses the update, as a lock timeout would) is
	 * rethrown, and the write's own transaction ends without touching the caller's.
	 */
	@Test
	void aWriteTheDatabaseRefusesIsRethrownAndLeavesTheCallersTransactionAlone() {
		User alice = signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		String token = AgentTokens.issue(alice, "Claude", 30, AgentTokens.READ_SCOPE).token();
		Persistence p = CORE.getPersistence();
		p.newSQL("create trigger agent_tokens_test_write_fails before update on ADM_AgentToken for each row call \"" +
					WriteFails.class.getName() + "\"").execute();
		p.commit(false);
		p.begin();
		TokenRow row = AgentTokens.find(token);
		assertNotNull(row);
		// uncommitted work of the caller, on another table
		p.newSQL("update ADM_SecurityUser set userName = 'uncommitted' where bizId = :bizId")
			.putParameter("bizId", alice.getId(), false)
			.execute();

		RuntimeException e;
		try {
			e = assertThrows(RuntimeException.class, () -> AgentTokens.touch(row));
		}
		finally {
			p.rollback();
			p.begin();
			p.newSQL("drop trigger agent_tokens_test_write_fails").execute();
			p.commit(false);
			p.begin();
		}
		// the token's row is not held by the failed write: the caller can write it
		setLastUsed(p, "Claude", new Timestamp(System.currentTimeMillis() - DAY_MILLIS));
		p.commit(false);
		p.begin();

		Throwable thrown = e;
		assertAll(() -> assertSame(p, CORE.getPersistence()),
					() -> assertTrue(String.valueOf(rootCause(thrown).getMessage()).contains("test: the write fails"), thrown::toString),
					() -> assertEquals(1, count("select count(*) from ADM_SecurityUser where userName = 'alice'")),
					() -> assertNotNull(lastUsed(token)));
	}

	/**
	 * An H2 trigger that refuses every update of the table it is on, as a lock timeout would.
	 */
	public static final class WriteFails implements org.h2.api.Trigger {
		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			throw new java.sql.SQLException("test: the write fails");
		}
	}

	/**
	 * Alice and Bob, committed with the agent role, each holding a committed token; Alice's password is
	 * {@link #OLD_PASSWORD}. The thread's persistence user is the super user again.
	 */
	private Tokens aliceAndBobWithTokens() {
		UserExtension aliceUser = user("alice", AGENT_ROLE, BASIC_ROLE);
		aliceUser.setPassword(EXT.hashPassword(OLD_PASSWORD));
		aliceUser.setPasswordHistory(null);
		aliceUser = commit(aliceUser);
		String aliceToken = AgentTokens.issue(signIn(aliceUser), "Alice's agent", 30, AgentTokens.READ_SCOPE).token();
		String bobToken = AgentTokens.issue(signIn(commit(user("bobby", AGENT_ROLE, BASIC_ROLE))), "Bob's agent", 30, AgentTokens.READ_SCOPE).token();
		actAs(superUser);
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		TokenRow alice = AgentTokens.find(aliceToken);
		assertNotNull(alice);
		return new Tokens(aliceUser, aliceToken, alice, bobToken);
	}

	/**
	 * Alice's committed user, her token and its row, and Bob's token.
	 */
	private record Tokens(UserExtension aliceUser, String aliceToken, TokenRow alice, String bobToken) {
		// the fixture of the password tests
	}

	/**
	 * Asserts that Alice's token is gone, with an "Agent Token Revoked" security log entry that names it and the
	 * password change, and that Bob's token stays.
	 */
	private static void assertOnlyAlicesTokensRevoked(Tokens tokens) {
		List<String> revoked = CORE.getPersistence()
									.newSQL("select eventMessage from ADM_SecurityLog where eventType = 'Agent Token Revoked'")
									.scalarResults(String.class);
		String aliceBizId = tokens.alice().bizId();
		assertAll(() -> assertNull(AgentTokens.find(tokens.aliceToken())),
					() -> assertNotNull(AgentTokens.find(tokens.bobToken())),
					() -> assertEquals(List.of("Agent token Alice's agent (" + aliceBizId + ") revoked: its user's password was changed"),
										revoked));
	}

	/**
	 * The innermost cause of a throwable.
	 */
	private static Throwable rootCause(Throwable thrown) {
		Throwable result = thrown;
		Throwable cause = result.getCause();
		while (cause != null) {
			result = cause;
			cause = result.getCause();
		}
		return result;
	}

	private static AgentToken issued(User user, String name) {
		return (AgentToken) AgentTokens.issue(user, name, 30, AgentTokens.READ_SCOPE).bean();
	}

	/**
	 * Sets the last use of the token of a name, by SQL on the thread's persistence (not committed).
	 */
	private static void setLastUsed(Persistence p, String name, Timestamp lastUsed) {
		p.newSQL("update ADM_AgentToken set lastUsed = :lastUsed where name = :name")
			.putParameter("lastUsed", lastUsed)
			.putParameter("name", name, false)
			.execute();
	}

	/**
	 * The last use of a token, as {@link AgentTokens#find(String)} reads it.
	 */
	private static Timestamp lastUsed(String token) {
		TokenRow row = AgentTokens.find(token);
		assertNotNull(row);
		return row.lastUsed();
	}

	@Test
	void issueWithoutAWebContextIssuesNothing() {
		signIn(commit(user("alice", AGENT_ROLE, BASIC_ROLE)));
		AgentToken bean = AgentToken.newInstance();
		bean.setName("Claude");
		Issue issue = new Issue();

		assertThrows(NullPointerException.class, () -> issue.execute(bean, null));

		assertAll(() -> assertEquals(0, count("select count(*) from ADM_AgentToken")),
					() -> assertEquals(0, count("select count(*) from ADM_SecurityLog where eventType = 'Agent Token Issued'")));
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
