package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.quartz.JobDataMap;
import org.quartz.JobExecutionContext;
import org.quartz.JobExecutionException;
import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.StoredDefinitionCheckJob.Findings;
import org.skyve.impl.agent.StoredDefinitionCheckJob.Found;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.mail.CaptureMailService;
import org.skyve.impl.mail.MailServiceStaticSingleton;
import org.skyve.impl.mail.NoOpMailService;
import org.skyve.impl.mail.SMTPMailService;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.customer.CustomerModuleRoleMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerRoleMetaData;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.AsyncExecutor;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.CustomerRole;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.Mail;
import org.skyve.util.MailDispatchOutcome;
import org.skyve.util.MailService;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.slf4j.event.Level;

import jakarta.annotation.Nonnull;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Task;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;
import util.CapturingLoggerProvider;
import util.CapturingLoggerProvider.Logged;

/**
 * Tests the startup check of stored agent tasks ({@link StoredDefinitionCheckJob}, decision 12's third validation
 * point) against rows committed to H2: a row broken by a change of metadata is marked invalid with its problems and
 * its owner, the agent administrators and the security log are told once (checklist item 12), and a second check, as a
 * restart or a second node makes, tells no one again (fact 8); a row put right is marked valid again; an override
 * whose file task changed is marked stale once; a customer whose admin module does not list {@code admin.Task} is left
 * alone; and the job checks the customers with agent roles and fails naming a customer whose check failed.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class StoredDefinitionCheckJobH2Test extends AbstractH2TestTruncate {
	private static final String AGENT_USER = "admin.AgentUser";
	private static final String AGENT_ADMINISTRATOR = "admin.AgentAdministrator";
	private static final String DEV = "kitchensink.dev";
	/** A role that no other test lists as a cockpit role. */
	private static final String BASIC_USER = "admin.BasicUser";
	private static final String KITCHEN_SINK = "kitchensink";
	/** The longest wait on the async pool, a bound for a stuck pool. */
	private static final long WAIT_SECONDS = 30;
	private static final String NAME = "StoredClaim";
	/** Steps that make, name and save a claim. */
	private static final String STEPS = "<new document=\"AgentFixture\" /><set binding=\"reference\" expression=\"R-1\" /><save />";
	/** The steps after the field they set was removed from the document. */
	private static final String BROKEN_STEPS = STEPS.replace("\"reference\"", "\"removedField\"");

	private User superUser;
	private Set<String> cockpitRoles;
	private Set<String> agentRoles;
	private boolean addedCockpitRole;
	private boolean addedAgentRole;

	/**
	 * Remembers the harness's super user and lists {@code admin.AgentUser} as the customer's cockpit and agent role.
	 */
	@BeforeEach
	void listTheAgentUserRole() {
		superUser = CORE.getPersistence().getUser();
		CustomerImpl customer = (CustomerImpl) superUser.getCustomer();
		cockpitRoles = customer.getCockpitRoles();
		agentRoles = customer.getAgentRoles();
		addedCockpitRole = cockpitRoles.add(AGENT_USER);
		addedAgentRole = agentRoles.add(AGENT_USER);
	}

	/**
	 * Takes the roles away again and makes the super user the persistence user again.
	 */
	@AfterEach
	void unlistTheAgentUserRole() {
		if (addedCockpitRole) {
			cockpitRoles.remove(AGENT_USER);
		}
		if (addedAgentRole) {
			agentRoles.remove(AGENT_USER);
		}
		AbstractPersistence.get().setUser(superUser);
	}

	/**
	 * A saved task whose step sets a field its document no longer has is marked invalid with the problem; its owner
	 * and the agent administrator each get one notification and the security log one entry; a second check finds
	 * nothing new and tells no one (fact 8).
	 */
	@Test
	void aRowBrokenByAMetadataChangeIsMarkedInvalidAndToldOnce() {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		UserExtension admin = commit(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV));
		signIn(alice);
		Task task = commit(task(STEPS));
		String bizId = task.getBizId();
		breakXml(bizId);

		Findings first = check();
		Task marked = reread(bizId);
		String errors = marked.getErrors();
		int firstLogs = securityLogs();
		int aliceFirst = notifications(alice);
		int adminFirst = notifications(admin);
		Findings second = check();

		assertNotNull(errors);
		List<Found> firstInvalid = first.newlyInvalid();
		Found found = firstInvalid.get(0);
		String line = found.line();

		assertAll(() -> assertArrayEquals(new int[] {1, 1, 1}, new int[] {first.rows(), first.invalid(), firstInvalid.size()}, "rows, invalid, newly invalid"),
					() -> assertEquals(alice.getBizId(), found.ownerId()),
					() -> assertTrue(line.startsWith("saved kitchensink.StoredClaim: steps[1].set@binding (binding): "), line),
					() -> assertEquals(List.of(), first.newlyStale()),
					() -> assertEquals(modules.admin.domain.StoredDefinition.State.invalid, marked.getState()),
					() -> assertTrue(errors.startsWith("steps[1].set@binding (binding): "), errors),
					() -> assertEquals(StoredTasks.digest(errors), marked.getErrorsDigest()),
					() -> assertNotNull(marked.getValidatedTime()),
					() -> assertArrayEquals(new int[] {1, 1, 1}, new int[] {firstLogs, aliceFirst, adminFirst}, "the security log, the owner and the administrator, once each"),
					() -> assertEquals(1, second.invalid(), "still invalid"),
					() -> assertEquals(List.of(), second.newlyInvalid(), "fact 8: found already"),
					() -> assertArrayEquals(new int[] {1, 1, 1}, new int[] {securityLogs(), notifications(alice), notifications(admin)}, "fact 8: logged and told once"));
	}

	/**
	 * A row the check cannot check is that row's problem and the check goes on to the others (N6): one a write past
	 * Skyve left without a module or sharing is marked invalid naming the columns, and one whose XML is longer than a
	 * stored task may have is marked invalid saying so (S3), beside a row broken by a metadata change.
	 */
	@Test
	void aRowTheCheckCannotCheckIsItsOwnProblem() {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		UserExtension bob = commit(user("bobby", AGENT_USER, DEV));
		UserExtension carol = commit(user("carol", AGENT_USER, DEV));
		signIn(alice);
		String noModule = commit(task(STEPS)).getBizId();
		signIn(bob);
		String tooLong = commit(task(STEPS)).getBizId();
		signIn(carol);
		String broken = commit(task(STEPS)).getBizId();
		AbstractPersistence.get().setUser(superUser);
		CORE.getPersistence().newSQL("update ADM_Task set module = null, sharing = null where bizId = :bizId").putParameter("bizId", noModule, false).execute();
		commitAndBegin();
		String longXml = task(STEPS + "<!--" + "x".repeat(StoredTasks.MAX_XML_LENGTH) + "-->").getXml();
		setXml(tooLong, longXml);
		breakXml(broken);

		Findings findings = check();
		List<Found> newlyInvalid = findings.newlyInvalid();
		Map<String, String> lines = new TreeMap<>();
		for (Found found : newlyInvalid) {
			lines.put(found.ownerId(), found.line());
		}

		assertAll(() -> assertArrayEquals(new int[] {3, 3, 3}, new int[] {findings.rows(), findings.invalid(), newlyInvalid.size()}, "rows, invalid, newly invalid"),
					() -> assertEquals("saved .StoredClaim: The row has no module, sharing, which only a write past Skyve can make", lines.get(alice.getBizId())),
					() -> assertEquals("saved kitchensink.StoredClaim: task (load): The XML is " + longXml.length() + " characters, more than the 65536 a stored task may have",
										lines.get(bob.getBizId())),
					() -> assertTrue(String.valueOf(lines.get(carol.getBizId())).startsWith("saved kitchensink.StoredClaim: steps[1].set@binding (binding): "), lines::toString),
					() -> assertEquals(modules.admin.domain.StoredDefinition.State.invalid, reread(noModule).getState()));
	}

	/**
	 * The check reads the policies of Java actions as a save and every run do (P10, correctness review 4): a row whose
	 * steps reach a human Java action without declaring it, through a handler or directly, is marked invalid with the
	 * effect and confirm problems.
	 */
	@Test
	void aRowThatReachesAHumanJavaActionIsMarkedInvalid() {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		UserExtension bob = commit(user("bobby", AGENT_USER, DEV));
		signIn(alice);
		String throughHandler = commit(task(STEPS)).getBizId();
		signIn(bob);
		String direct = commit(task(STEPS)).getBizId();
		AbstractPersistence.get().setUser(superUser);
		String grid = "<new document=\"AgentGridFixture\" /><set binding=\"name\" expression=\"Probe\" />";
		setXml(throughHandler, humanTask(grid + "<set binding=\"runHuman\" expression=\"{el:true}\" /><ok />"));
		setXml(direct, humanTask(grid + "<action name=\"HumanAction\" /><ok />"));

		Findings findings = check();
		String expected = "task@effect (effect): The steps can have the effect external through the policy of a Java action, more than the declared updates\n" +
							"task@confirm (confirm): A task whose effect is external through the policy of a Java action needs confirm=\"human\"";
		String handlerErrors = reread(throughHandler).getErrors();
		String directErrors = reread(direct).getErrors();

		assertAll(() -> assertEquals(2, findings.invalid()),
					() -> assertEquals(expected, handlerErrors),
					() -> assertEquals(expected, directErrors));
	}

	/**
	 * An owner who cannot use the cockpit gets no notification; the agent administrator still does.
	 */
	@Test
	void onlyThoseWhoCanUseTheCockpitAreNotified() {
		cockpitRoles.remove(AGENT_USER);
		boolean added = cockpitRoles.add(AGENT_ADMINISTRATOR);
		try {
			UserExtension alice = commit(user("alice", AGENT_USER, DEV));
			UserExtension admin = commit(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV));
			signIn(alice);
			String bizId = commit(task(STEPS)).getBizId();
			breakXml(bizId);

			Findings findings = check();

			assertAll(() -> assertEquals(1, findings.newlyInvalid().size()),
						() -> assertEquals(0, notifications(alice)),
						() -> assertEquals(1, notifications(admin)),
						() -> assertEquals(1, securityLogs()));
		}
		finally {
			if (added) {
				cockpitRoles.remove(AGENT_ADMINISTRATOR);
			}
		}
	}

	/**
	 * An owner who cannot use the cockpit is emailed at their contact's address, once: the email names the task's module
	 * and name and where to see its problems, never its XML or problems; a second check, with the same digest, mails no
	 * one (fact 8). The agent administrator, who can use the cockpit, gets their notification and no email.
	 */
	@Test
	void anOwnerOffTheCockpitIsMailedOnce() {
		cockpitRoles.remove(AGENT_USER);
		boolean added = cockpitRoles.add(AGENT_ADMINISTRATOR);
		CaptureMailService mail = new CaptureMailService();
		mail.install();
		try {
			UserExtension alice = commit(withEmail(user("alice", AGENT_USER, DEV), "alice@example.com"));
			UserExtension admin = commit(withEmail(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV), "admin@example.com"));
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());

			Findings first = check();
			List<Mail> firstSent = List.copyOf(mail.getSent());
			check();
			List<Mail> secondSent = List.copyOf(mail.getSent());

			assertEquals(1, firstSent.size(), firstSent::toString);
			Mail sent = firstSent.get(0);
			String body = String.valueOf(sent.getBody());
			assertAll(() -> assertEquals(1, first.newlyInvalid().size()),
						() -> assertEquals(Set.of("alice@example.com"), sent.getRecipientEmailAddresses()),
						() -> assertEquals(StoredDefinitionCheckJob.OWNER_TITLE, sent.getSubject()),
						() -> assertTrue(body.contains("Kitchen Sink." + NAME), body),
						() -> assertTrue(body.contains("Agent Tasks"), body),
						() -> assertFalse(body.contains("removedField"), "no problem text: " + body),
						() -> assertFalse(body.contains("steps"), "no problem path: " + body),
						() -> assertFalse(body.contains("&lt;task") || body.contains("<task"), "no XML: " + body),
						() -> assertEquals(0, notifications(alice), "not in the cockpit"),
						() -> assertEquals(1, notifications(admin), "the administrator in the cockpit"),
						() -> assertEquals(firstSent, secondSent, "fact 8: a second check mails no one"));
		}
		finally {
			mail.uninstall();
			if (added) {
				cockpitRoles.remove(AGENT_ADMINISTRATOR);
			}
		}
	}

	/**
	 * An owner who can use the cockpit is notified there and not emailed.
	 */
	@Test
	void anOwnerOnTheCockpitIsNotMailed() {
		CaptureMailService mail = new CaptureMailService();
		mail.install();
		try {
			UserExtension alice = commit(withEmail(user("alice", AGENT_USER, DEV), "alice@example.com"));
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());

			Findings findings = check();

			assertAll(() -> assertEquals(1, findings.newlyInvalid().size()),
						() -> assertEquals(1, notifications(alice)),
						() -> assertEquals(List.of(), mail.getSent(), "no email"));
		}
		finally {
			mail.uninstall();
		}
	}

	/**
	 * An owner who cannot use the cockpit and has no email address is not told, and the security log entry names them
	 * as not told; an owner of the cockpit is not named.
	 */
	@Test
	void anOwnerOffTheCockpitWithNoEmailIsNamedInTheSecurityLog() {
		cockpitRoles.remove(AGENT_USER);
		boolean added = cockpitRoles.add(BASIC_USER);
		CaptureMailService mail = new CaptureMailService();
		mail.install();
		try {
			UserExtension carol = commit(user("carol", AGENT_USER, DEV, BASIC_USER));
			UserExtension alice = commit(user("alice", AGENT_USER, DEV));
			// a user's save requires an email address, which a write past Skyve, or an older row, can leave out
			CORE.getPersistence().newSQL("update ADM_Contact set email1 = null where bizId = :bizId")
									.putParameter("bizId", Objects.requireNonNull(alice.getContact()).getBizId(), false)
									.execute();
			commitAndBegin();
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());
			signIn(carol);
			breakXml(commit(task(STEPS)).getBizId());

			check();
			String logged = securityLogMessage();

			assertAll(() -> assertEquals(List.of(), mail.getSent(), "no email"),
						() -> assertEquals(1, notifications(carol), "carol is told in the cockpit"),
						() -> assertTrue(logged.endsWith("\nNot told, as they cannot use the cockpit and could not be emailed: alice (no email address)"), logged));
		}
		finally {
			mail.uninstall();
			if (added) {
				cockpitRoles.remove(BASIC_USER);
			}
		}
	}

	/**
	 * An owner off the cockpit whose email was not sent, as the send is done and failed, or threw on the mail thread,
	 * counts as not told: the security log entry names them with the reason.
	 */
	@Test
	void anOwnerWhoseEmailWasNotSentIsNamedInTheSecurityLog() {
		cockpitRoles.remove(AGENT_USER);
		CaptureMailService mail = new CaptureMailService() {
			@Override
			public @Nonnull MailDispatchOutcome dispatchMail(@Nonnull Mail sent) {
				if (sent.getRecipientEmailAddresses().contains("carol@example.com")) {
					throw new IllegalStateException("The relay is down");
				}
				return MailDispatchOutcome.failed("test", "Refused by the relay");
			}
		};
		mail.install();
		try {
			UserExtension alice = commit(withEmail(user("alice", AGENT_USER, DEV), "alice@example.com"));
			UserExtension carol = commit(withEmail(user("carol", AGENT_USER, DEV), "carol@example.com"));
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());
			signIn(carol);
			breakXml(commit(task(STEPS)).getBizId());

			check();
			String logged = securityLogMessage();

			assertAll(() -> assertTrue(logged.contains("\nNot told, as they cannot use the cockpit and could not be emailed: "), logged),
						() -> assertTrue(logged.contains("alice (the email was not sent)"), "a send that failed: " + logged),
						() -> assertTrue(logged.contains("carol (the email was not sent)"), "a send that threw: " + logged));
		}
		finally {
			mail.uninstall();
		}
	}

	/**
	 * An owner off the cockpit of a server with no mail service ({@link NoOpMailService}) is not emailed and counts as
	 * not told: the security log entry names them with the reason.
	 */
	@Test
	void anOwnerOfAServerWithNoMailServiceIsNamedInTheSecurityLog() {
		cockpitRoles.remove(AGENT_USER);
		MailService configured = MailServiceStaticSingleton.get();
		MailServiceStaticSingleton.set(new NoOpMailService());
		try {
			UserExtension alice = commit(withEmail(user("alice", AGENT_USER, DEV), "alice@example.com"));
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());

			check();
			String logged = securityLogMessage();

			assertTrue(logged.endsWith("\nNot told, as they cannot use the cockpit and could not be emailed: alice (no mail service is configured)"), logged);
		}
		finally {
			MailServiceStaticSingleton.set(configured);
		}
	}

	/**
	 * An owner off the cockpit whose email is still pending on the mail thread when the check moves on counts as told:
	 * the security log entry does not name them, and the email is sent once the mail thread is free.
	 */
	@Test
	void anOwnerWhoseEmailIsStillPendingCountsAsTold() throws InterruptedException {
		cockpitRoles.remove(AGENT_USER);
		CaptureMailService mail = new CaptureMailService();
		mail.install();
		CountDownLatch releasePool = new CountDownLatch(1);
		AsyncExecutor.start(1, 10);
		try {
			UserExtension alice = commit(withEmail(user("alice", AGENT_USER, DEV), "alice@example.com"));
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());
			holdThePool(releasePool);

			check();
			String logged = securityLogMessage();
			releasePool.countDown();
			AsyncExecutor.stop((int) WAIT_SECONDS);
			List<Mail> sent = mail.getSent();

			assertAll(() -> assertFalse(logged.contains("Not told"), logged),
						() -> assertEquals(1, sent.size(), sent::toString),
						() -> assertEquals(Set.of("alice@example.com"), sent.get(0).getRecipientEmailAddresses()));
		}
		finally {
			releasePool.countDown();
			AsyncExecutor.stop((int) WAIT_SECONDS);
			mail.uninstall();
		}
	}

	/**
	 * An owner off the cockpit of a server whose SMTP server is {@code localhost}, the shipped {@code skyve.json}'s
	 * marker of email not configured, is not emailed and counts as not told, as with no mail service.
	 */
	@Test
	void anOwnerOfAServerWhoseSmtpServerIsLocalhostIsNamedInTheSecurityLog() {
		cockpitRoles.remove(AGENT_USER);
		MailService configured = MailServiceStaticSingleton.get();
		String smtp = UtilImpl.SMTP;
		MailServiceStaticSingleton.set(new SMTPMailService());
		UtilImpl.SMTP = "localhost";
		try {
			UserExtension alice = commit(withEmail(user("alice", AGENT_USER, DEV), "alice@example.com"));
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());

			check();
			String logged = securityLogMessage();

			assertTrue(logged.endsWith("\nNot told, as they cannot use the cockpit and could not be emailed: alice (no mail service is configured)"), logged);
		}
		finally {
			UtilImpl.SMTP = smtp;
			MailServiceStaticSingleton.set(configured);
		}
	}

	/**
	 * A server sends no mail when its mail service is the no-op one, or SMTP with no server or {@code localhost}; SMTP
	 * with a server, or another service whatever the SMTP setting, sends mail.
	 */
	@Test
	void theMailIsUnconfiguredOnlyWithNoMailServiceOrNoSmtpServer() {
		MailService configured = MailServiceStaticSingleton.get();
		String smtp = UtilImpl.SMTP;
		try {
			MailServiceStaticSingleton.set(new SMTPMailService());
			UtilImpl.SMTP = null;
			boolean smtpNoServer = MailServiceStaticSingleton.isMailUnconfigured();
			UtilImpl.SMTP = "localhost";
			boolean smtpLocalhost = MailServiceStaticSingleton.isMailUnconfigured();
			UtilImpl.SMTP = "smtp.example.com";
			boolean smtpServer = MailServiceStaticSingleton.isMailUnconfigured();
			MailServiceStaticSingleton.set(new NoOpMailService());
			boolean noOp = MailServiceStaticSingleton.isMailUnconfigured();
			MailServiceStaticSingleton.set(new CaptureMailService());
			UtilImpl.SMTP = "localhost";
			boolean otherService = MailServiceStaticSingleton.isMailUnconfigured();

			assertAll(() -> assertTrue(smtpNoServer, "SMTP with no server"),
						() -> assertTrue(smtpLocalhost, "SMTP to localhost"),
						() -> assertFalse(smtpServer, "SMTP to a server"),
						() -> assertTrue(noOp, "the no-op service"),
						() -> assertFalse(otherService, "another service, whatever the SMTP setting"));
		}
		finally {
			UtilImpl.SMTP = smtp;
			MailServiceStaticSingleton.set(configured);
		}
	}

	/**
	 * An agent administrator who cannot use the cockpit is emailed their own rows newly invalid, as any owner is, and
	 * not the rows of others, which their notification of every row would have named.
	 */
	@Test
	void anAgentAdministratorOffTheCockpitIsMailedTheirOwnRows() {
		cockpitRoles.remove(AGENT_USER);
		CaptureMailService mail = new CaptureMailService();
		mail.install();
		try {
			UserExtension alice = commit(withEmail(user("alice", AGENT_USER, DEV), "alice@example.com"));
			UserExtension admin = commit(withEmail(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV), "admin@example.com"));
			signIn(alice);
			breakXml(commit(task(STEPS)).getBizId());
			signIn(admin);
			breakXml(commit(task(STEPS)).getBizId());

			Findings findings = check();
			Map<String, String> bodies = new TreeMap<>();
			for (Mail sent : mail.getSent()) {
				String body = String.valueOf(sent.getBody());
				for (String recipient : sent.getRecipientEmailAddresses()) {
					bodies.put(recipient, body);
				}
			}

			String adminBody = String.valueOf(bodies.get("admin@example.com"));
			String task = "Kitchen Sink." + NAME;
			assertAll(() -> assertEquals(2, findings.newlyInvalid().size()),
						() -> assertEquals(Set.of("admin@example.com", "alice@example.com"), bodies.keySet(), bodies::toString),
						() -> assertEquals(1, adminBody.split(task, -1).length - 1, "only the administrator's own row: " + adminBody),
						() -> assertEquals(0, notifications(admin), "not in the cockpit"));
		}
		finally {
			mail.uninstall();
		}
	}

	/**
	 * A failure while telling one owner is logged at ERROR naming the owner, and the other owners and the security log
	 * are still told.
	 */
	@Test
	void aFailureTellingOneOwnerIsLoggedAndTheOthersAreStillTold() throws Throwable {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		UserExtension bob = commit(user("bobby", AGENT_USER, DEV));
		signIn(alice);
		breakXml(commit(task(STEPS)).getBizId());
		signIn(bob);
		breakXml(commit(task(STEPS)).getBizId());
		InternalCockpit cockpit = CockpitStaticSingleton.get();
		InternalCockpit failing = spy(cockpit);
		IllegalStateException failure = new IllegalStateException("The cockpit is down");
		doThrow(failure).when(failing).notify(argThat(user -> "alice".equals(user.getName())));
		CockpitStaticSingleton.set(failing);
		List<Logged> logged;
		try {
			logged = CapturingLoggerProvider.capture(StoredDefinitionCheckJob.class.getName(), this::check);
		}
		finally {
			CockpitStaticSingleton.set(cockpit);
		}

		List<Logged> errors = new ArrayList<>();
		for (Logged call : logged) {
			if (Level.ERROR.equals(call.level())) {
				errors.add(call);
			}
		}
		assertEquals(1, errors.size(), logged::toString);
		Logged error = errors.get(0);
		assertAll(() -> assertEquals("Owner " + alice.getBizId() + " of customer " + CUSTOMER + " could not be told of their stored agent tasks newly invalid",
										error.message()),
					() -> assertSame(failure, error.throwable()),
					() -> assertEquals(0, notifications(alice)),
					() -> assertEquals(1, notifications(bob), "bob is still told"),
					() -> assertEquals(1, securityLogs(), "the security log is still told"));
	}

	/**
	 * The email to an owner escapes the tasks it names, whose module and name a write past Skyve can fill with markup,
	 * one a line.
	 */
	@Test
	void theOwnersMailEscapesTheTasksItNames() {
		String body = StoredDefinitionCheckJob.ownerMail(List.of("<b>Module</b>.A&B", "Kitchen Sink.Other"));

		assertAll(() -> assertTrue(body.contains("&lt;b&gt;Module&lt;/b&gt;.A&amp;B<br/>Kitchen Sink.Other"), body),
					() -> assertFalse(body.contains("<b>"), body));
	}

	/**
	 * The security log's line of the owners not told escapes their user names, and names at most
	 * {@value StoredDefinitionCheckJob#MAX_LINES} of them and a count of the rest; it is empty when every owner was told.
	 */
	@Test
	void theOwnersNotToldAreEscapedAndCapped() {
		List<String> names = new ArrayList<>();
		names.add("al&ice (no email address)");
		for (int i = 1; i < StoredDefinitionCheckJob.MAX_LINES + 5; i++) {
			names.add("user" + i);
		}

		String line = StoredDefinitionCheckJob.notTold(names);

		assertAll(() -> assertTrue(line.startsWith("\nNot told, as they cannot use the cockpit and could not be emailed: al&amp;ice (no email address), user1, "), line),
					() -> assertTrue(line.endsWith(", user19, ... and 5 more"), line),
					() -> assertEquals("", StoredDefinitionCheckJob.notTold(List.of())));
	}

	/**
	 * A row put right is marked valid again, without telling anyone; broken again in another way, it is found and told
	 * again.
	 */
	@Test
	void aRowPutRightIsMarkedValidAgain() {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		signIn(alice);
		String bizId = commit(task(STEPS)).getBizId();
		breakXml(bizId);
		check();
		setXml(bizId, task(STEPS).getXml());

		Findings fixed = check();
		Task valid = reread(bizId);
		int logsWhenFixed = securityLogs();
		setXml(bizId, task(STEPS.replace("AgentFixture", "NoSuchDocument")).getXml());
		Findings brokenAgain = check();

		assertAll(() -> assertEquals(0, fixed.invalid()),
					() -> assertEquals(List.of(), fixed.newlyInvalid()),
					() -> assertEquals(modules.admin.domain.StoredDefinition.State.valid, valid.getState()),
					() -> assertNull(valid.getErrors()),
					() -> assertEquals(StoredTasks.digest(""), valid.getErrorsDigest()),
					() -> assertEquals(1, logsWhenFixed, "nothing told of a row put right"),
					() -> assertEquals(1, brokenAgain.newlyInvalid().size()),
					() -> assertEquals(2, securityLogs()),
					() -> assertEquals(2, notifications(alice)));
	}

	/**
	 * An override whose file task changed since it was made is marked stale once, and the administrator told once; its
	 * owner, being the administrator, is not told twice.
	 */
	@Test
	void anOverrideWhoseFileChangedIsMarkedStaleOnce() throws Exception {
		UserExtension admin = commit(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV));
		signIn(admin);
		Task overridden = new modules.admin.Task.actions.Override().execute(fileOverride(), null).getBean();
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		String bizId = overridden.getBizId();

		Findings unchanged = check();
		// the check closed the thread's persistence, so this is a new one
		CORE.getPersistence().newSQL("update ADM_Task set overridesDigest = 'an earlier file' where bizId = :bizId")
								.putParameter("bizId", bizId, false)
								.execute();
		commitAndBegin();
		Findings changed = check();
		Task stale = reread(bizId);
		Findings again = check();
		List<Found> changedStale = changed.newlyStale();

		assertAll(() -> assertEquals(1, unchanged.rows()),
					() -> assertEquals(List.of(), unchanged.newlyStale()),
					() -> assertEquals(List.of(), unchanged.newlyInvalid()),
					() -> assertEquals(1, changedStale.size()),
					() -> assertEquals("system kitchensink.NewAgentFixture: the task file changed since the override was made from it",
										changedStale.get(0).line()),
					() -> assertNotNull(stale.getFileChangedTime()),
					() -> assertEquals(List.of(), again.newlyStale()),
					() -> assertEquals(1, securityLogs()),
					() -> assertEquals(1, notifications(admin)));
	}

	/**
	 * A customer whose admin module does not list {@code admin.Task} has no stored tasks to check, and its rows are
	 * left as they are.
	 */
	@Test
	void aCustomerWithoutTheTaskDocumentIsLeftAlone() {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		signIn(alice);
		String bizId = commit(task(STEPS)).getBizId();
		breakXml(bizId);
		Map<String, DocumentRef> refs = superUser.getCustomer().getModule("admin").getDocumentRefs();
		DocumentRef ref = refs.remove(StoredTasks.TASK_DOCUMENT_NAME);
		Findings findings;
		try {
			findings = check();
		}
		finally {
			refs.put(StoredTasks.TASK_DOCUMENT_NAME, ref);
		}
		Task row = reread(bizId);

		assertAll(() -> assertNotNull(ref),
					() -> assertEquals(new Findings(0, 0, List.of(), List.of()), findings),
					() -> assertEquals(modules.admin.domain.StoredDefinition.State.valid, row.getState()),
					() -> assertEquals(0, securityLogs()));
	}

	/**
	 * With no customers in its data, the job checks each customer with agent roles; a customer whose check fails is
	 * named in the job's failure, after the others are checked.
	 */
	@Test
	void theJobChecksEachAgentCustomerAndNamesAFailure() throws JobExecutionException {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		signIn(alice);
		String bizId = commit(task(STEPS)).getBizId();
		breakXml(bizId);
		List<String> agentCustomers = StoredDefinitionCheckJob.getAgentCustomerNames();

		StoredDefinitionCheckJob job = new StoredDefinitionCheckJob();
		assertAll(() -> assertTrue(agentCustomers.contains(CUSTOMER), agentCustomers.toString()));
		runAs(() -> job.execute(null));
		Task marked = reread(bizId);
		JobDataMap data = new JobDataMap();
		data.put(StoredDefinitionCheckJob.CUSTOMER_NAMES, List.of("nowhere", CUSTOMER));
		JobExecutionContext context = mock(JobExecutionContext.class);
		when(context.getMergedJobDataMap()).thenReturn(data);
		JobExecutionException failure = assertThrows(JobExecutionException.class, () -> runAs(() -> job.execute(context)));
		String message = failure.getMessage();

		assertAll(() -> assertEquals(modules.admin.domain.StoredDefinition.State.invalid, marked.getState()),
					() -> assertTrue(message.startsWith("The stored agent task check failed for 1 customer(s):\nnowhere: "), message),
					() -> assertNotNull(failure.getCause()),
					() -> assertEquals(1, securityLogs(), "bizhub checked after nowhere, and found nothing new"));
	}

	/**
	 * An owner who is gone, or inactive, is not told; the agent administrator still is.
	 */
	@Test
	void anOwnerWhoIsGoneOrInactiveIsNotTold() {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		UserExtension carol = commit(user("carol", AGENT_USER, DEV));
		UserExtension admin = commit(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV));
		signIn(alice);
		String gone = commit(task(STEPS)).getBizId();
		signIn(carol);
		String inactive = commit(task(STEPS)).getBizId();
		breakXml(gone);
		breakXml(inactive);
		Persistence p = CORE.getPersistence();
		p.newSQL("update ADM_Task set bizUserId = 'nobody' where bizId = :bizId").putParameter("bizId", gone, false).execute();
		p.newSQL("update ADM_SecurityUser set inactive = true where bizId = :bizId").putParameter("bizId", carol.getBizId(), false).execute();
		commitAndBegin();

		Findings findings = check();

		assertAll(() -> assertEquals(2, findings.newlyInvalid().size()),
					() -> assertEquals(0, notifications(carol), "inactive"),
					() -> assertEquals(1, notifications(admin)),
					() -> assertEquals(1, securityLogs()));
	}

	/**
	 * An owner whose roles cannot be read is not told, and the others still are.
	 */
	@Test
	void anOwnerWhoseRolesCannotBeReadIsNotTold() {
		UserExtension alice = commit(user("alice", AGENT_USER, DEV));
		UserExtension admin = commit(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV));
		signIn(alice);
		breakXml(commit(task(STEPS)).getBizId());
		commitAndBegin();
		org.skyve.metadata.repository.ProvidedRepository repository = ProvidedRepositoryFactory.get();
		org.skyve.metadata.repository.ProvidedRepository failing = spy(repository);
		doThrow(new org.skyve.metadata.MetaDataException("cannot read"))
				.when(failing).populatePermissions(org.mockito.ArgumentMatchers.argThat(u -> (u != null) && "alice".equals(u.getName())));
		Findings findings;
		ProvidedRepositoryFactory.set(failing);
		try {
			findings = check();
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}

		assertAll(() -> assertEquals(1, findings.newlyInvalid().size()),
					() -> assertEquals(0, notifications(alice)),
					() -> assertEquals(1, notifications(admin)),
					() -> assertEquals(1, securityLogs()));
	}

	/**
	 * An override of a module the customer no longer has, or whose task file cannot be read, is marked stale (and the
	 * first invalid), as its file is not the one it was made from.
	 */
	@Test
	void anOverrideWhoseModuleIsGoneOrWhoseFileCannotBeReadIsStale() throws Exception {
		UserExtension admin = commit(user("admin", AGENT_USER, AGENT_ADMINISTRATOR, DEV));
		signIn(admin);
		modules.admin.Task.actions.Override override = new modules.admin.Task.actions.Override();
		String gone = override.execute(fileOverride(), null).getBean().getBizId();
		commitAndBegin();
		Persistence p = CORE.getPersistence();
		p.newSQL("update ADM_Task set module = 'nowhere' where bizId = :bizId").putParameter("bizId", gone, false).execute();
		commitAndBegin();
		Findings moduleGone = check();

		// the check closed the thread's persistence, so this is a new one
		CORE.getPersistence().newSQL("delete from ADM_Task").execute();
		commitAndBegin();
		signIn(admin);
		String unreadable = override.execute(fileOverride(), null).getBean().getBizId();
		commitAndBegin();
		org.skyve.metadata.repository.ProvidedRepository repository = ProvidedRepositoryFactory.get();
		org.skyve.metadata.repository.ProvidedRepository failing = spy(repository);
		doThrow(new org.skyve.metadata.MetaDataException("cannot read"))
				.when(failing).getTask(org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.eq("NewAgentFixture"));
		Findings fileUnreadable;
		ProvidedRepositoryFactory.set(failing);
		try {
			fileUnreadable = check();
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
		Task stale = reread(unreadable);

		List<Found> goneInvalid = moduleGone.newlyInvalid();
		assertAll(() -> assertEquals(1, goneInvalid.size()),
					() -> assertTrue(goneInvalid.get(0).line().startsWith("system nowhere.NewAgentFixture: task (module): "), moduleGone.toString()),
					() -> assertEquals(1, moduleGone.newlyStale().size()),
					() -> assertEquals(1, fileUnreadable.newlyStale().size(), fileUnreadable.toString()),
					() -> assertNotNull(stale.getFileChangedTime()));
	}

	/**
	 * Every customer whose check fails is named; the first failure is the cause, the others suppressed by it.
	 */
	@Test
	void theJobNamesEveryCustomerThatFailed() {
		JobDataMap data = new JobDataMap();
		data.put(StoredDefinitionCheckJob.CUSTOMER_NAMES, List.of("nowhere", "nowhere2"));
		JobExecutionContext context = mock(JobExecutionContext.class);
		when(context.getMergedJobDataMap()).thenReturn(data);
		StoredDefinitionCheckJob job = new StoredDefinitionCheckJob();

		JobExecutionException failure = assertThrows(JobExecutionException.class, () -> runAs(() -> job.execute(context)));
		String message = failure.getMessage();

		assertAll(() -> assertTrue(message.startsWith("The stored agent task check failed for 2 customer(s):\nnowhere: "), message),
					() -> assertTrue(message.contains("\nnowhere2: "), message),
					() -> assertEquals(1, failure.getCause().getSuppressed().length));
	}

	/** A notice lists at most twenty lines, and counts the rest. */
	@Test
	void aNoticeListsAtMostTwentyLines() {
		List<String> lines = new ArrayList<>();
		for (int i = 1; i <= 22; i++) {
			lines.add("line " + i);
		}

		String text = StoredDefinitionCheckJob.text(lines);

		assertAll(() -> assertEquals(String.join("\n", lines.subList(0, 20)) + "\n... and 2 more", text),
					() -> assertEquals("line 1\nline 2", StoredDefinitionCheckJob.text(List.of("line 1", "line 2"))));
	}

	/**
	 * An agent administrator is a user with {@code admin.AgentAdministrator}, or with a customer role that includes it,
	 * which {@code admin.UserRole} stores by its name alone.
	 */
	@Test
	void aCustomerRoleThatIncludesAgentAdministratorMakesAnAdministrator() {
		CustomerImpl customer = mock(CustomerImpl.class);
		CustomerRoleMetaData overseer = customerRole("Overseer", "admin", "AgentAdministrator");
		CustomerRoleMetaData clerk = customerRole("Clerk", "admin", "AgentUser");
		CustomerRoleMetaData other = customerRole("Other", "kitchensink", "AgentAdministrator");
		when(customer.getRoles()).thenReturn(List.<CustomerRole>of(overseer, clerk, other));

		assertEquals(Set.of("admin.AgentAdministrator", "Overseer"), StoredDefinitionCheckJob.administratorRoleNames(customer));
	}

	/** A customer role of one module role. */
	private static CustomerRoleMetaData customerRole(String name, String moduleName, String roleName) {
		CustomerRoleMetaData result = new CustomerRoleMetaData();
		result.setName(name);
		CustomerModuleRoleMetaData role = new CustomerModuleRoleMetaData();
		role.setModuleName(moduleName);
		role.setName(roleName);
		result.getRoles().add(role);
		return result;
	}

	// the check

	/** Something the job does that may fail. */
	private interface JobRun {
		void run() throws JobExecutionException;
	}

	/**
	 * Queues a call that holds the async pool's only thread until the latch is counted down, so that an email handed
	 * to the pool meanwhile is still pending; waits (at most {@value #WAIT_SECONDS} seconds, a bound for a stuck pool,
	 * not a pause) until the pool's thread is held.
	 */
	private static void holdThePool(CountDownLatch release) throws InterruptedException {
		CountDownLatch held = new CountDownLatch(1);
		AsyncExecutor.callWithoutTransaction(null, () -> {
			held.countDown();
			return Boolean.valueOf(release.await(WAIT_SECONDS, TimeUnit.SECONDS));
		});
		assertTrue(held.await(WAIT_SECONDS, TimeUnit.SECONDS), "the pool's thread is held");
	}

	/** Runs the job as its scheduler does, then makes the super user the persistence user again and begins. */
	private void runAs(JobRun run) throws JobExecutionException {
		try {
			run.run();
		}
		finally {
			again();
		}
	}

	/** Checks the harness customer now, then makes the super user the persistence user again and begins. */
	private Findings check() {
		try {
			return StoredDefinitionCheckJob.check(CUSTOMER, new Timestamp());
		}
		finally {
			again();
		}
	}

	/** Makes the super user the thread's persistence user and begins, after a check closed the persistence. */
	private void again() {
		AbstractPersistence p = AbstractPersistence.get();
		p.setUser(superUser);
		p.begin();
	}

	// rows

	/** A new task of the kitchen sink, unsaved, as the signed-in user's. */
	private static Task task(String steps) {
		Task result = Task.newInstance();
		result.setModule(KITCHEN_SINK);
		result.setName(NAME);
		result.setXml("<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + NAME + "\" effect=\"creates\">" +
						"<description>Makes a claim.</description><roles><role name=\"dev\" /></roles><steps>" + steps + "</steps></task>");
		return result;
	}

	/** The XML of a task of the row's name that declares only updates, of steps. */
	private static String humanTask(String steps) {
		return "<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + NAME + "\" effect=\"updates\">" +
				"<description>Runs a human Java action.</description><steps>" + steps + "</steps></task>";
	}

	/** A new task row naming the kitchen sink's NewAgentFixture file task, with no definition. */
	private static Task fileOverride() {
		Task result = Task.newInstance();
		result.setModule(KITCHEN_SINK);
		result.setName("NewAgentFixture");
		return result;
	}

	/** Changes a row's XML as a change of metadata would find it: its step sets a field that is gone. */
	private static void breakXml(String bizId) {
		setXml(bizId, task(BROKEN_STEPS).getXml());
	}

	/** Changes a row's XML by SQL, so that no save validates it, and commits. */
	private static void setXml(String bizId, String xml) {
		CORE.getPersistence().newSQL("update ADM_Task set xml = :xml where bizId = :bizId")
								.putParameter("xml", xml, true)
								.putParameter("bizId", bizId, false)
								.execute();
		commitAndBegin();
	}

	/** Reads a row as stored. */
	private static Task reread(String bizId) {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		Task result = p.retrieve(Task.MODULE_NAME, Task.DOCUMENT_NAME, bizId);
		assertNotNull(result);
		return result;
	}

	/** Returns the number of security log entries of the check. */
	private static int securityLogs() {
		Number result = CORE.getPersistence().newSQL("select count(*) from ADM_SecurityLog where eventType = :eventType")
												.putParameter("eventType", StoredDefinitionCheckJob.SECURITY_EVENT, false)
												.scalarResult(Number.class);
		assertNotNull(result);
		return result.intValue();
	}

	/** Returns the message of the check's one security log entry. */
	private static String securityLogMessage() {
		String result = CORE.getPersistence().newSQL("select eventMessage from ADM_SecurityLog where eventType = :eventType")
												.putParameter("eventType", StoredDefinitionCheckJob.SECURITY_EVENT, false)
												.scalarResult(String.class);
		assertNotNull(result);
		return result;
	}

	/** Returns the number of cockpit notifications a user has. */
	private static int notifications(UserExtension user) {
		Number result = CORE.getPersistence().newSQL("select count(*) from ADM_Notification where bizUserId = :userId")
												.putParameter("userId", user.getBizId(), false)
												.scalarResult(Number.class);
		assertNotNull(result);
		return result.intValue();
	}

	// users

	/** Builds a security user with roles, unsaved. */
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

	/** Sets the email address of an unsaved user's contact. */
	private static UserExtension withEmail(UserExtension user, String email) {
		Objects.requireNonNull(user.getContact()).setEmail1(email);
		return user;
	}

	/** Makes a committed user the thread's persistence user, resolved as a sign in does. */
	private static User signIn(UserExtension user) {
		User result = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + user.getUserName());
		assertNotNull(result);
		AbstractPersistence.get().setUser(result);
		return result;
	}

	/** Saves and commits a bean, and begins again. */
	private static <T extends PersistentBean> T commit(T bean) {
		T result = CORE.getPersistence().save(bean);
		commitAndBegin();
		return result;
	}

	/** Commits and begins again. */
	private static void commitAndBegin() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}
}
