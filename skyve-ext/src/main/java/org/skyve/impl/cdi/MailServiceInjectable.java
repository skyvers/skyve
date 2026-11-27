package org.skyve.impl.cdi;

import java.io.OutputStream;
import java.io.Serializable;
import java.util.List;
import java.util.concurrent.CompletableFuture;

import org.skyve.EXT;
import org.skyve.util.Mail;
import org.skyve.util.MailDispatchOutcome;
import org.skyve.util.MailService;

import jakarta.annotation.Nonnull;
import jakarta.enterprise.inject.Alternative;

/**
 * Stateless CDI proxy for {@link MailService}.
 *
 * <p>Delegates all operations to {@link EXT#getMailService()} so a serialized
 * reference remains valid across session passivation/activation.
 */
@Alternative
public class MailServiceInjectable implements MailService, Serializable {
	private static final long serialVersionUID = 1022932117847703726L;

	/**
	 * Writes the MIME payload for the supplied mail object.
	 *
	 * @param mail the mail definition to render.
	 * @param out the output stream receiving the MIME payload.
	 */
	@Override
	public void writeMail(@Nonnull Mail mail, @Nonnull OutputStream out) {
		EXT.getMailService().writeMail(mail, out);
	}

	/**
	 * Sends a single mail message.
	 *
	 * <p>Side effects: performs outbound mail delivery through the configured mail service.
	 *
	 * @param mail the mail definition to send.
	 */
	@Override
	public void sendMail(@Nonnull Mail mail) {
		EXT.getMailService().sendMail(mail);
	}

	/**
	 * Sends multiple mail messages in a single dispatch operation.
	 *
	 * <p>Side effects: performs outbound mail delivery for each entry in {@code mails}.
	 *
	 * @param mails the mail definitions to send.
	 */
	@Override
	public void sendBulkMail(@Nonnull List<Mail> mails) {
		EXT.getMailService().sendBulkMail(mails);
	}

	/**
	 * Dispatches a single message and returns delivery telemetry.
	 *
	 * @param mail the mail definition to dispatch.
	 * @return the dispatch outcome for the submitted message.
	 */
	@Override
	public @Nonnull MailDispatchOutcome dispatchMail(@Nonnull Mail mail) {
		return EXT.getMailService().dispatchMail(mail);
	}

	/**
	 * Dispatches multiple messages and returns aggregate delivery telemetry.
	 *
	 * @param mails the mail definitions to dispatch.
	 * @return the aggregate dispatch outcome for all submitted messages.
	 */
	@Override
	public @Nonnull MailDispatchOutcome dispatchBulkMail(@Nonnull List<Mail> mails) {
		return EXT.getMailService().dispatchBulkMail(mails);
	}

	/**
	 * Sends a single message off the calling thread through the configured mail service.
	 * See {@link MailService#sendMailAsync(Mail)}.
	 *
	 * @param mail the mail definition to send; copied before this returns.
	 * @return the future of the dispatch outcome.
	 */
	@Override
	public @Nonnull CompletableFuture<MailDispatchOutcome> sendMailAsync(@Nonnull Mail mail) {
		return EXT.getMailService().sendMailAsync(mail);
	}

	/**
	 * Sends multiple messages off the calling thread through the configured mail service.
	 * See {@link MailService#sendBulkMailAsync(List)}.
	 *
	 * @param mails the mail definitions to send; copied before this returns.
	 * @return the future of the dispatch outcome.
	 */
	@Override
	public @Nonnull CompletableFuture<MailDispatchOutcome> sendBulkMailAsync(@Nonnull List<Mail> mails) {
		return EXT.getMailService().sendBulkMailAsync(mails);
	}

	/**
	 * Sends a single message through the configured mail service once the calling thread's transaction commits.
	 * See {@link MailService#sendMailAfterCommit(Mail)}.
	 *
	 * @param mail the mail definition to send; copied before this returns.
	 */
	@Override
	public void sendMailAfterCommit(@Nonnull Mail mail) {
		EXT.getMailService().sendMailAfterCommit(mail);
	}

	/**
	 * Sends multiple messages through the configured mail service once the calling thread's transaction commits.
	 * See {@link MailService#sendBulkMailAfterCommit(List)}.
	 *
	 * @param mails the mail definitions to send; copied before this returns.
	 */
	@Override
	public void sendBulkMailAfterCommit(@Nonnull List<Mail> mails) {
		EXT.getMailService().sendBulkMailAfterCommit(mails);
	}
}
