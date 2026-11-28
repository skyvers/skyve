package org.skyve.impl.mail;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.hibernate.engine.spi.SessionImplementor;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.content.MimeType;
import org.skyve.impl.cdi.MailServiceInjectable;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.AsyncExecutor;
import org.skyve.impl.util.UtilImpl;
import org.skyve.persistence.DocumentQuery;
import org.skyve.util.Mail;
import org.skyve.util.MailAttachment;
import org.skyve.util.MailDispatchOutcome;
import org.skyve.util.MailDispatchOutcome.DispatchStatus;
import org.skyve.util.MailService;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.MailLog;
import modules.test.AbstractSkyveTest;

/**
 * The asynchronous and after-commit mail methods, through {@link MailServiceInjectable} and so the effective
 * (pre-processing and logging) mail service, with a {@link CaptureMailService} configured.
 */
class MailAsyncH2Test extends AbstractSkyveTest {
	private static final long WAIT_SECONDS = 30;

	private final CaptureMailService capture = new CaptureMailService();
	private final MailService mailService = new MailServiceInjectable();
	private final CountDownLatch releasePool = new CountDownLatch(1);

	@BeforeEach
	void installCapture() {
		capture.install();
	}

	@AfterEach
	void uninstallCapture() {
		releasePool.countDown();
		AsyncExecutor.stop((int) WAIT_SECONDS);
		capture.uninstall();
	}

	@Test
	void testAfterCommitMailIsSentOnlyOnceTheTransactionCommits() {
		mailService.sendMailAfterCommit(mail("after commit"));
		mailService.sendBulkMailAfterCommit(List.of(mail("bulk after commit 1"), mail("bulk after commit 2")));
		assertEquals(List.of(), capture.getSent(), "not before the commit");
		assertEquals(List.of(), capture.getBulkSent(), "not before the commit");

		p.commit(false);
		p.begin();

		assertEquals("after commit", capture.getLastSent().getSubject());
		assertEquals(List.of("bulk after commit 1", "bulk after commit 2"), subjects(capture.getLastBulkSent()));
	}

	@Test
	void testAfterCommitMailIsNotSentWhenTheTransactionRollsBack() {
		mailService.sendMailAfterCommit(mail("rolled back"));
		mailService.sendBulkMailAfterCommit(List.of(mail("bulk rolled back")));

		p.rollback();
		p.begin();
		p.commit(false);
		p.begin();

		assertEquals(List.of(), capture.getSent());
		assertEquals(List.of(), capture.getBulkSent());
	}

	@Test
	void testAsyncMailNotStartedIsSentBeforeTheCallReturnsWithTheOutcome() {
		CompletableFuture<MailDispatchOutcome> one = mailService.sendMailAsync(mail("async"));
		CompletableFuture<MailDispatchOutcome> bulk = mailService.sendBulkMailAsync(List.of(mail("bulk async")));

		assertTrue(one.isDone());
		assertEquals(DispatchStatus.SENT, one.join().getStatus());
		assertEquals("CaptureMailService", one.join().getProvider());
		assertEquals(DispatchStatus.SENT, bulk.join().getStatus());
		assertEquals("async", capture.getLastSent().getSubject());
		assertEquals(List.of("bulk async"), subjects(capture.getLastBulkSent()));
	}

	/** The pool is held busy, so the mail is still queued when the caller changes it. */
	@Test
	void testChangingTheMailAfterSendMailAsyncDoesNotChangeWhatIsSent() throws Exception {
		AsyncExecutor.start(1, 10);
		holdThePool();
		Mail mail = mail("original subject").addCC("cc@skyve.org").addBCC("bcc@skyve.org").header("X-Test", "original");
		mail.attach("original.txt", new byte[] {1, 2, 3}, MimeType.plain);
		Mail bulkMail = mail("bulk original subject");
		List<Mail> bulk = new ArrayList<>(List.of(bulkMail));

		CompletableFuture<MailDispatchOutcome> one = mailService.sendMailAsync(mail);
		CompletableFuture<MailDispatchOutcome> many = mailService.sendBulkMailAsync(bulk);
		mail.subject("changed subject").body("changed body").from("changed@skyve.org").addTo("added@skyve.org").addCC("added-cc@skyve.org")
				.addBCC("added-bcc@skyve.org").header("X-Test", "changed").textPlain();
		mail.getAttachments().get(0).setAttachmentFileName("changed.txt");
		mail.attach("added.txt", new byte[] {4}, MimeType.plain);
		bulkMail.subject("bulk changed subject");
		bulk.add(mail("added to the bulk list"));
		releasePool.countDown();

		assertEquals(DispatchStatus.SENT, one.get(WAIT_SECONDS, TimeUnit.SECONDS).getStatus());
		assertEquals(DispatchStatus.SENT, many.get(WAIT_SECONDS, TimeUnit.SECONDS).getStatus());
		Mail sent = capture.getLastSent();
		assertNotSame(mail, sent);
		assertEquals("original subject", sent.getSubject());
		assertEquals("body of original subject", sent.getBody());
		assertEquals("from@skyve.org", sent.getSenderEmailAddress());
		assertEquals(Set.of("to@skyve.org"), sent.getRecipientEmailAddresses());
		assertEquals(Set.of("cc@skyve.org"), sent.getCcEmailAddresses());
		assertEquals(Set.of("bcc@skyve.org"), sent.getBccEmailAddresses());
		assertEquals("original", sent.getHeaders().get("X-Test"));
		assertEquals(MimeType.html, sent.getContentType());
		assertEquals(1, sent.getAttachments().size());
		MailAttachment attachment = sent.getAttachments().get(0);
		assertEquals("original.txt", attachment.getAttachmentFileName());
		assertEquals(MimeType.plain.toString(), attachment.getAttachmentContentType());
		// the bytes are shared, as documented
		assertSame(mail.getAttachments().get(0).getAttachment(), attachment.getAttachment());
		assertEquals(List.of("bulk original subject"), subjects(capture.getLastBulkSent()));
	}

	@Test
	void testAFailedAsyncMailCompletesTheFutureExceptionally() {
		IllegalStateException failure = new IllegalStateException("the mail server is down");
		MailServiceStaticSingleton.set(new CaptureMailService() {
			@Override
			public void sendMail(Mail mail) {
				throw failure;
			}

			@Override
			public void sendBulkMail(List<Mail> mails) {
				throw failure;
			}
		});

		CompletableFuture<MailDispatchOutcome> one = mailService.sendMailAsync(mail("fails"));
		CompletableFuture<MailDispatchOutcome> bulk = mailService.sendBulkMailAsync(List.of(mail("bulk fails")));

		assertSame(failure, assertThrows(ExecutionException.class, one::get).getCause());
		assertSame(failure, assertThrows(ExecutionException.class, bulk::get).getCause());
	}

	@Test
	void testNoOpMailServiceCompletesAsyncMailWithASkippedOutcome() {
		MailServiceStaticSingleton.set(new NoOpMailService());

		assertEquals(DispatchStatus.SKIPPED, mailService.sendMailAsync(mail("no-op")).join().getStatus());
		assertEquals(DispatchStatus.SKIPPED, mailService.sendBulkMailAsync(List.of(mail("bulk no-op"))).join().getStatus());
	}

	/** The mail log is written on the pool thread as the user who sent the mail, and nothing is left bound there. */
	@Test
	void testAsyncMailIsLoggedAsTheSenderOnThePoolAndLeavesNoPersistenceBound() throws Exception {
		AsyncExecutor.start(1, 10);
		String subject = "logged as the sender " + System.nanoTime();

		mailService.sendMailAsync(mail(subject)).get(WAIT_SECONDS, TimeUnit.SECONDS);

		assertEquals(u.getId(), mailLog(subject).getBizUserId());
		assertEquals(Boolean.FALSE, AsyncExecutor.callWithoutTransaction(null, AbstractPersistence::isPresent).get(WAIT_SECONDS, TimeUnit.SECONDS));
	}

	/**
	 * A mail sent from a thread with no persistence, as the two-factor code is before sign-in, is logged as the
	 * anonymous mail log user of the default customer, as a synchronous send logged it, and no persistence is made
	 * on the sending thread or left on the pool thread.
	 */
	@Test
	void testAsyncMailFromAThreadWithNoPersistenceIsLoggedAnonymouslyAndMakesNoPersistence() throws Exception {
		String originalCustomer = UtilImpl.CUSTOMER;
		UtilImpl.CUSTOMER = u.getCustomerName();
		try {
			AsyncExecutor.start(1, 10);
			String subject = "logged anonymously " + System.nanoTime();
			AtomicReference<CompletableFuture<MailDispatchOutcome>> future = new AtomicReference<>();
			AtomicReference<Boolean> senderBound = new AtomicReference<>();
			Thread sender = new Thread(() -> {
				future.set(mailService.sendMailAsync(mail(subject)));
				senderBound.set(Boolean.valueOf(AbstractPersistence.isPresent()));
			});
			sender.start();
			sender.join(TimeUnit.SECONDS.toMillis(WAIT_SECONDS));

			assertEquals(DispatchStatus.SENT, future.get().get(WAIT_SECONDS, TimeUnit.SECONDS).getStatus());
			assertEquals(Boolean.FALSE, senderBound.get());
			assertEquals("mailLogUser", mailLog(subject).getBizUserId());
			assertEquals(Boolean.FALSE, AsyncExecutor.callWithoutTransaction(null, AbstractPersistence::isPresent).get(WAIT_SECONDS, TimeUnit.SECONDS));
		}
		finally {
			UtilImpl.CUSTOMER = originalCustomer;
		}
	}

	/** After-commit mail on a thread with no persistence is refused, and no persistence is made and left bound. */
	@Test
	void testAfterCommitMailOnAThreadWithNoPersistenceIsRefusedAndMakesNoPersistence() throws InterruptedException {
		List<String> messages = new java.util.concurrent.CopyOnWriteArrayList<>();
		AtomicReference<Boolean> bound = new AtomicReference<>();
		Mail refused = mail("refused");
		List<Mail> refusedBulk = List.of(mail("refused"));
		Thread sender = new Thread(() -> {
			messages.add(assertThrows(IllegalStateException.class, () -> mailService.sendMailAfterCommit(refused)).getMessage());
			messages.add(assertThrows(IllegalStateException.class, () -> mailService.sendBulkMailAfterCommit(refusedBulk)).getMessage());
			bound.set(Boolean.valueOf(AbstractPersistence.isPresent()));
		});
		sender.start();
		sender.join(TimeUnit.SECONDS.toMillis(WAIT_SECONDS));

		assertEquals(List.of("sendMailAfterCommit needs the calling thread's persistence to have a user, as it has in a Skyve request, job or background task",
								"sendBulkMailAfterCommit needs the calling thread's persistence to have a user, as it has in a Skyve request, job or background task"),
						messages);
		assertEquals(Boolean.FALSE, bound.get());
	}

	/**
	 * An async or after-commit mail sent with a user runs with that user's persistence bound but no transaction
	 * begun, so the send holds no database connection (the mail log saves on a connection of its own, after the send).
	 */
	@Test
	@SuppressWarnings("resource") // the bound persistence owns its session; this only asks it about its connection
	void testAsyncMailHoldsNoConnectionDuringTheSend() throws Exception {
		AsyncExecutor.start(1, 10);
		List<String> seen = new java.util.concurrent.CopyOnWriteArrayList<>();
		MailServiceStaticSingleton.set(new CaptureMailService() {
			@Override
			public void sendMail(Mail mail) {
				seeTheConnection();
				super.sendMail(mail);
			}

			@Override
			public void sendBulkMail(List<Mail> mails) {
				seeTheConnection();
				super.sendBulkMail(mails);
			}

			private void seeTheConnection() {
				AbstractHibernatePersistence bound = (AbstractHibernatePersistence) AbstractPersistence.get();
				boolean connected = bound.getSession()
											.unwrap(SessionImplementor.class)
											.getJdbcCoordinator()
											.getLogicalConnection()
											.isPhysicallyConnected();
				seen.add(bound.getUser().getName() + " connected " + connected);
			}
		});

		mailService.sendMailAsync(mail("no connection")).get(WAIT_SECONDS, TimeUnit.SECONDS);
		mailService.sendBulkMailAsync(List.of(mail("bulk no connection"))).get(WAIT_SECONDS, TimeUnit.SECONDS);
		mailService.sendMailAfterCommit(mail("after commit no connection"));
		mailService.sendBulkMailAfterCommit(List.of(mail("bulk after commit no connection")));
		p.commit(false);
		p.begin();
		// the pool's only thread runs this after the after-commit batch
		AsyncExecutor.callWithoutTransaction(null, () -> null).get(WAIT_SECONDS, TimeUnit.SECONDS);

		String notConnected = u.getName() + " connected false";
		assertEquals(List.of(notConnected, notConnected, notConnected, notConnected), seen);
	}

	/** Queues a call that holds the pool's only thread until {@link #releasePool} is counted down. */
	private void holdThePool() throws InterruptedException {
		CountDownLatch held = new CountDownLatch(1);
		AsyncExecutor.callWithoutTransaction(null, () -> {
			held.countDown();
			return Boolean.valueOf(releasePool.await(WAIT_SECONDS, TimeUnit.SECONDS));
		});
		assertTrue(held.await(WAIT_SECONDS, TimeUnit.SECONDS));
	}

	private static Mail mail(String subject) {
		return new Mail().addTo("to@skyve.org").from("from@skyve.org").subject(subject).body("body of " + subject);
	}

	private static List<String> subjects(List<Mail> mails) {
		return mails.stream().map(Mail::getSubject).toList();
	}

	private static MailLog mailLog(String subject) {
		CORE.getPersistence().evictAllCached();
		DocumentQuery q = CORE.getPersistence().newDocumentQuery(AdminDocument.MAIL_LOG);
		q.getFilter().addEquals(MailLog.subjectPropertyName, subject);
		List<MailLog> logs = q.beanResults();
		assertEquals(1, logs.size());
		MailLog result = logs.get(0);
		assertNotNull(result);
		return result;
	}
}
