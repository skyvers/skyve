package org.skyve.util;

import java.io.OutputStream;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;

import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.AsyncExecutor;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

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
	 * {@link #dispatchMail(Mail)}. It runs on the small pool that after-commit actions and {@code EXT.runAsync} use,
	 * as this thread's user when it has one (and with no persistence when it has not, as before sign-in). It does not
	 * wait for this thread's transaction: to send only once that commits, use {@link #sendMailAfterCommit(Mail)}.
	 *
	 * <p>The mail is copied on this thread, so changing it after this call does not change what is sent. The copy has
	 * its own recipient sets, headers and attachments, but shares the attachments' bytes: do not change those.
	 *
	 * <p>The future completes with the outcome, or exceptionally with the failure, which is also logged at ERROR and,
	 * through the effective mail service, in the mail log. Use it to wait for or check the outcome only: a stage chained
	 * on it may run on a pool thread with no persistence. When the pool is not running (unit tests and tools) or its
	 * queue is full, the mail is sent on this thread before this returns. Not durable: a mail still waiting is lost if
	 * the server stops. {@link #sendMail(Mail)} stays synchronous, for callers that handle its failure.
	 *
	 * <p>Do not wait on the future ({@code get}, {@code join}) from inside async or after-commit work, where the send
	 * would need a thread of the same small pool, so the pool can end up waiting on itself: call
	 * {@link #sendMail(Mail)} there instead.
	 *
	 * @param mail	The email to send.
	 * @return	The future of the dispatch outcome.
	 */
	default @Nonnull CompletableFuture<MailDispatchOutcome> sendMailAsync(@Nonnull Mail mail) {
		Mail copy = copy(mail);
		return AsyncExecutor.call(threadUser(), () -> dispatchMail(copy));
	}

	/**
	 * Sends bulk/broadcast email messages now, off this thread, with {@link #dispatchBulkMail(List)}, as
	 * {@link #sendMailAsync(Mail)} sends one. The list and each mail are copied on this thread. As there, do not wait
	 * on the future from inside async or after-commit work: call {@link #sendBulkMail(List)} there instead.
	 *
	 * @param mails	The emails to send.
	 * @return	The future of the dispatch outcome.
	 */
	default @Nonnull CompletableFuture<MailDispatchOutcome> sendBulkMailAsync(@Nonnull List<Mail> mails) {
		List<Mail> copies = copy(mails);
		return AsyncExecutor.call(threadUser(), () -> dispatchBulkMail(copies));
	}

	/**
	 * Sends an email once this thread's transaction has committed, off this thread, with {@link #dispatchMail(Mail)},
	 * as an action added with {@link org.skyve.persistence.Persistence#addAfterCommit(ThrowingRunnable)}: a rollback
	 * drops it, so no mail goes out for work that was not saved. The mail is copied on this thread, as
	 * {@link #sendMailAsync(Mail)} copies it.
	 *
	 * <p>Nothing is returned, as the mail may never be sent. A failure is logged and, through the effective mail
	 * service, recorded in the mail log; it does not reach the caller, whose data is already committed.
	 *
	 * @param mail	The email to send.
	 * @throws IllegalStateException	when no persistence is bound to this thread (none is made), or it has no user.
	 */
	default void sendMailAfterCommit(@Nonnull Mail mail) {
		Mail copy = copy(mail);
		threadPersistence("sendMailAfterCommit").addAfterCommit(() -> dispatchMail(copy));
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
		threadPersistence("sendBulkMailAfterCommit").addAfterCommit(() -> dispatchBulkMail(copies));
	}

	/**
	 * Returns the persistence bound to this thread, without making one when there is none: a persistence made here
	 * would have no user, so {@code addAfterCommit} would refuse it and it would be left bound and open.
	 *
	 * @param method	The method asking, for the message.
	 * @return	The thread's persistence.
	 * @throws IllegalStateException	when no persistence is bound to this thread.
	 */
	private static @Nonnull Persistence threadPersistence(@Nonnull String method) {
		if (! AbstractPersistence.isPresent()) {
			throw new IllegalStateException(method + " needs the calling thread's persistence to have a user, " +
												"as it has in a Skyve request, job or background task");
		}
		return AbstractPersistence.get();
	}

	/**
	 * Returns the user of this thread's persistence, or {@code null} when no persistence is bound or it has no user.
	 * Never makes a persistence.
	 *
	 * @return	The user, or {@code null}.
	 */
	private static @Nullable User threadUser() {
		return AbstractPersistence.isPresent() ? AbstractPersistence.get().getUser() : null;
	}

	/**
	 * Copies a mail for sending on another thread: new recipient sets, header map and attachment list, and new
	 * attachments that share the original's bytes. O(r + h + a) for r recipients, h headers and a attachments.
	 *
	 * @param mail	The mail.
	 * @return	The copy.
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

	/**
	 * Copies each mail of a list, as {@link #copy(Mail)} does, into a new list.
	 *
	 * @param mails	The mails.
	 * @return	The copies, in the same order.
	 */
	private static @Nonnull List<Mail> copy(@Nonnull List<Mail> mails) {
		List<Mail> result = new ArrayList<>(mails.size());
		for (Mail mail : mails) {
			result.add(copy(mail));
		}
		return result;
	}
}
