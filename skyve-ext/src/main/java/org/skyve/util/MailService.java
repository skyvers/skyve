package org.skyve.util;

import java.io.OutputStream;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;

import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.AsyncExecutor;

import jakarta.annotation.Nonnull;

/**
 * A mail service interface for Skyve.
 */
public interface MailService {

	/**
	 * Write an email to the output stream in MIME RFC 822 format.
	 * 
	 * Outlook <em>may</em> be able to load this format. Note - "on behalf of"... If the sender
	 * email address differs from the Skyve configured email credentials then,
	 * depending on the email client receiving the email at the destination, the
	 * email sending address may display with an indication that it wasn't
	 * actually sent from the email account the email says it was. For example,
	 * outlook displays a from addresses something like
	 * "mailer@skyve.com (on behalf of sender@foo.com)".
	 * 
	 * @param mail The email to write.
	 * @param out The stream to write to.
	 */
	void writeMail(@Nonnull Mail mail, @Nonnull OutputStream out);

	/**
	 * Send an email.
	 * 
	 * @param mail	The email to send.
	 */
	void sendMail(@Nonnull Mail mail);

	/**
	 * Dispatch an email and return dispatch metadata.
	 * <p>
	 * Implementations can override to provide provider-specific IDs and relay status.
	 * </p>
	 * 
	 * @param mail	The email to send.
	 * @return	The dispatch outcome metadata.
	 */
	default @Nonnull MailDispatchOutcome dispatchMail(@Nonnull Mail mail) {
		sendMail(mail);
		return MailDispatchOutcome.sent(null);
	}

	/**
	 * Send bulk/broadcast email messages.
	 * 
	 * @param mails	The emails to send.
	 */
	void sendBulkMail(@Nonnull List<Mail> mails);

	/**
	 * Dispatch bulk/broadcast email messages and return dispatch metadata.
	 * <p>
	 * Implementations can override to provide provider-specific IDs and relay status.
	 * </p>
	 * 
	 * @param mails	The emails to send.
	 * @return	The dispatch outcome metadata.
	 */
	default @Nonnull MailDispatchOutcome dispatchBulkMail(@Nonnull List<Mail> mails) {
		sendBulkMail(mails);
		return MailDispatchOutcome.sent(null);
	}

	/**
	 * Sends an email now, off this thread, so a slow mail server does not hold up the caller, with
	 * {@link #dispatchMail(Mail)}, on the pool that {@code EXT.runAsync} uses and by its rules (see there; in short:
	 * do not wait on the future from inside async or after-commit work, call {@link #sendMail(Mail)} there). It runs
	 * as this thread's user when it has one, with that user's persistence bound but no transaction begun, so no
	 * database connection is held during the send; with no user (before sign-in) no persistence is bound. It does not
	 * wait for this thread's transaction: to send only once that commits, use {@link #sendMailAfterCommit(Mail)}.
	 *
	 * <p>The mail is copied on this thread, so changing it after this call does not change what is sent. The copy has
	 * its own recipient sets, headers and attachments, but shares the attachments' bytes: do not change those.
	 *
	 * <p>The future completes with the outcome, or exceptionally with the failure, which is also logged at ERROR and,
	 * through the effective mail service, in the mail log. {@link #sendMail(Mail)} stays synchronous, for callers that
	 * handle its failure. Through {@code EXT.getMailService()} this default method is the one that runs, whatever a
	 * configured service overrides: the configured service is called for {@code dispatchMail} on the pool thread.
	 *
	 * @param mail	The email to send.
	 * @return	The future of the dispatch outcome.
	 */
	default @Nonnull CompletableFuture<MailDispatchOutcome> sendMailAsync(@Nonnull Mail mail) {
		Mail copy = copy(mail);
		return AsyncExecutor.callWithoutTransaction(AbstractPersistence.threadUser(), () -> dispatchMail(copy));
	}

	/**
	 * Sends bulk/broadcast email messages now, off this thread, with {@link #dispatchBulkMail(List)}, as
	 * {@link #sendMailAsync(Mail)} sends one. The list and each mail are copied on this thread.
	 *
	 * @param mails	The emails to send.
	 * @return	The future of the dispatch outcome.
	 */
	default @Nonnull CompletableFuture<MailDispatchOutcome> sendBulkMailAsync(@Nonnull List<Mail> mails) {
		List<Mail> copies = copy(mails);
		return AsyncExecutor.callWithoutTransaction(AbstractPersistence.threadUser(), () -> dispatchBulkMail(copies));
	}

	/**
	 * Sends an email once this thread's transaction has committed, off this thread, with {@link #dispatchMail(Mail)},
	 * as an action added with {@link org.skyve.persistence.Persistence#addAfterCommit(ThrowingRunnable)} (see there
	 * for the rules): a rollback drops it, so no mail goes out for work that was not saved. The mail is copied on this
	 * thread, as {@link #sendMailAsync(Mail)} copies it. Like that one, it runs with the user's persistence bound but
	 * no transaction begun, so no database connection is held during the send.
	 *
	 * <p>Nothing is returned, as the mail may never be sent. A failure is logged and, through the effective mail
	 * service, recorded in the mail log; it does not reach the caller, whose data is already committed.
	 *
	 * @param mail	The email to send.
	 * @throws IllegalStateException	when no persistence is bound to this thread (none is made), or it has no user.
	 */
	default void sendMailAfterCommit(@Nonnull Mail mail) {
		Mail copy = copy(mail);
		AbstractPersistence.requireThreadUser("sendMailAfterCommit");
		((AbstractHibernatePersistence) AbstractPersistence.get()).addAfterCommitWithoutTransaction(() -> dispatchMail(copy));
	}

	/**
	 * Sends bulk/broadcast email messages once this thread's transaction has committed, with
	 * {@link #dispatchBulkMail(List)}, as {@link #sendMailAfterCommit(Mail)} sends one. The list and each mail are
	 * copied on this thread.
	 *
	 * @param mails	The emails to send.
	 * @throws IllegalStateException	when no persistence is bound to this thread (none is made), or it has no user.
	 */
	default void sendBulkMailAfterCommit(@Nonnull List<Mail> mails) {
		List<Mail> copies = copy(mails);
		AbstractPersistence.requireThreadUser("sendBulkMailAfterCommit");
		((AbstractHibernatePersistence) AbstractPersistence.get()).addAfterCommitWithoutTransaction(() -> dispatchBulkMail(copies));
	}

	/**
	 * Copies a mail for sending on another thread: new recipient sets, header map and attachment list, and new
	 * attachments that share the original's bytes. O(r + h + a) for r recipients, h headers and a attachments.
	 * Every field of {@link Mail} must be carried here (MailServiceTest checks it by reflection).
	 */
	private static @Nonnull Mail copy(@Nonnull Mail mail) {
		Mail result = new Mail().addTo(mail.getRecipientEmailAddresses())
									.addCC(mail.getCcEmailAddresses())
									.addBCC(mail.getBccEmailAddresses())
									.from(mail.getSenderEmailAddress())
									.subject(mail.getSubject())
									.body(mail.getBody())
									.contentType(mail.getContentType())
									.header(mail.getHeaders());
		for (MailAttachment attachment : mail.getAttachments()) {
			result.attach(new MailAttachment(attachment.getAttachmentFileName(),
												attachment.getAttachment(),
												attachment.getAttachmentContentType()));
		}
		return result;
	}

	/** Copies each mail of a list, as {@link #copy(Mail)} does, into a new list in the same order. */
	private static @Nonnull List<Mail> copy(@Nonnull List<Mail> mails) {
		List<Mail> result = new ArrayList<>(mails.size());
		for (Mail mail : mails) {
			result.add(copy(mail));
		}
		return result;
	}
}
