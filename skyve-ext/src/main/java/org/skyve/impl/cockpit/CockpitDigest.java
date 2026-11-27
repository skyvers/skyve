package org.skyve.impl.cockpit;

import java.time.Instant;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.function.Function;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.CockpitDigestMail.Conversation;
import org.skyve.impl.cockpit.CockpitDigestMail.Excerpt;
import org.skyve.impl.cockpit.CockpitMessages.RecordReference;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.Mail;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Sends a customer's email digest of unread messages, for {@link CockpitJob}, which
 * runs it as the customer's super user on the customer's digest cadence.
 *
 * <p><b>What it sends.</b> A digest covers a recipient's {@code message} and {@code mention} notifications that are
 * unread, have not been in a digest, and were created at least {@code cockpit.digestDelayMinutes} ago. These are the
 * messages that notify the recipient: a muted thread creates none, reading a thread marks its notifications read, an
 * edit replaces their excerpt and a delete removes them, so a digest never tells anyone about a message they have seen
 * or that is gone. Recipients are taken in the order of their oldest such notification. A run
 * tries to send at most {@link CockpitJob#MAX_DIGEST_RECIPIENTS_PER_RUN} emails, counting the sends that fail, and
 * stops after {@link CockpitJob#MAX_FAILURES_IN_A_ROW} failed sends in a row, as a mail server that is down would fail
 * them all; the rest wait for the next run.
 *
 * <p><b>Who is skipped.</b> A recipient is sent nothing, and their notifications are left for a later run, while they
 * have a push stream open on this node (a receiver in {@link PushMessage#RECEIVERS} that is not stale), when they are
 * not an eligible recipient ({@link CockpitEligibility}: inactive, without a cockpit role, or the customer's public
 * user, whose address is never mailed), when their contact has no email address, or when they have turned the digest
 * off. The query that finds the recipients already leaves out users who turned the digest off, have no email
 * address, are inactive or hold no cockpit role ({@link CockpitEligibility#holdsACockpitRole(String)}), so that they
 * cost nothing at each run; {@link CockpitEligibility} and {@link CockpitMessages#preferences} are still asked, as the
 * authorities. When the customer's public user cannot be found out, the whole run is skipped, with a warning, rather
 * than take the public user for an ordinary one.
 *
 * <p><b>As the recipient.</b> The digest reads each recipient's preference and threads through
 * {@link CockpitMessages#preferences}, {@link CockpitMessages#thread} and {@link CockpitMessages#messages}, as the
 * recipient that {@link CockpitEligibility} resolved, so it shows only what the recipient could read in the panel. A
 * thread the recipient can no longer reach (they left it, or can no longer read its record) or has muted is left out,
 * and its notifications, those from before a mute included, are marked with the digest time unmailed, so that they
 * stop coming back. A thread whose read fails is left out with a warning, and its notifications are left for the next
 * run. A thread's count is of the distinct messages its notifications are about. Each thread shows the newest three
 * of the messages it notified the recipient of, read as the panel reads them (current text, and never a deleted
 * message), from the page of {@link MessageLimits#MAX_PAGE_SIZE} messages that ends at the newest of them; with
 * {@code cockpit.digestIncludesText} false it shows no message at all. {@link CockpitDigestMail} writes the email, in
 * the recipient's language.
 *
 * <p><b>Transactions.</b> Each recipient's digest has a transaction of its own, committed or abandoned through
 * {@link CockpitJob#commit(AbstractPersistence)} and {@link CockpitJob#abandon(AbstractPersistence)}, so one
 * recipient's failure is logged and does not stop the others. What writing the digest changed (a record thread's
 * name, the notifications that are never mailed) is committed before the send, so that no row stays locked while the
 * mail server answers (the send runs in the new, empty transaction the commit begins, which holds a pooled connection
 * but no locks), and a transaction left rollback-only by then sends nothing. A thread whose failed read left the
 * transaction rollback-only is left out, the transaction abandoned and the digest written again without that
 * thread, so the recipient's other conversations still go. The email is sent through
 * {@link EXT#getMailService()}, which logs it in a transaction of its own, and only when the send returns are the
 * notifications it covered marked with their digest time, and committed. A send that throws leaves them for the next
 * run; only a failure between the send and the commit (marking or committing) can send them twice, and is logged as
 * such.
 *
 * <p>Thread-confined: it works on the calling thread's persistence.
 */
final class CockpitDigest {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(CockpitDigest.class);

	private static final String CUSTOMER = "customer";
	private static final String USER_ID = "userId";
	private static final String BIZ_ID = "bizId";
	private static final String MESSAGE = "message";
	private static final String MENTION = "mention";
	private static final String CUTOFF = "cutoff";
	private static final String NOW = "now";

	private static final String NOTIFICATIONS = "{" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.NOTIFICATION_DOCUMENT_NAME + "} as bean";
	// the notifications a digest is for: message and mention notifications, unread, in no digest yet, and old enough
	private static final String DUE = " where bean.bizCustomer = :" + CUSTOMER +
										" and (bean.kind = :" + MESSAGE + " or bean.kind = :" + MENTION + ")" +
										" and bean.readTime is null and bean.digestedTime is null and bean.createdTime <= :" + CUTOFF +
										" and bean.linkThreadId is not null";
	// leaves out, in the query, users who turned the digest off (admin.User's embedded cockpit preference), have no
	// email address, are inactive or hold no cockpit role, so that skipping them costs nothing
	private static final String SELECT_RECIPIENT_IDS = "select bean.recipientUserId from " + NOTIFICATIONS + DUE +
														" and exists (select recipient.bizId from {" + AppConstants.ADMIN_MODULE_NAME + '.' +
														AppConstants.USER_DOCUMENT_NAME + "} as recipient" +
														" where recipient.bizId = bean.recipientUserId and recipient.bizCustomer = :" + CUSTOMER +
														" and (recipient.cockpit.digest is null or recipient.cockpit.digest = true)" +
														" and recipient." + AppConstants.CONTACT_ATTRIBUTE_NAME + '.' +
														AppConstants.EMAIL1_ATTRIBUTE_NAME + " is not null" +
														" and (recipient.inactive is null or recipient.inactive = false)" +
														" and " + CockpitEligibility.holdsACockpitRole("recipient") + ')' +
														" group by bean.recipientUserId order by min(bean.createdTime), bean.recipientUserId";
	private static final String SELECT_DUE_NOTIFICATIONS = "select bean.bizId, bean.linkThreadId, bean.linkMessageId, bean.createdTime from " +
															NOTIFICATIONS + DUE + " and bean.recipientUserId = :" + USER_ID +
															" order by bean.createdTime desc, bean.bizId desc";
	private static final String SELECT_EMAIL = "select bean." + AppConstants.CONTACT_ATTRIBUTE_NAME + '.' + AppConstants.EMAIL1_ATTRIBUTE_NAME +
												" from {" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.USER_DOCUMENT_NAME + "} as bean" +
												" where bean.bizCustomer = :" + CUSTOMER + " and bean.bizId = :" + BIZ_ID;
	private static final String MARK_DIGESTED = "update " + NOTIFICATIONS + " set bean.digestedTime = :" + NOW +
												" where bean.bizCustomer = :" + CUSTOMER + " and bean.bizId = :" + BIZ_ID +
												" and bean.digestedTime is null";

	/** How many of a thread's messages a digest shows. */
	private static final int MESSAGES_PER_THREAD = 3;

	/**
	 * One due notification of a recipient.
	 *
	 * @param notificationId	The notification's bizId.
	 * @param messageId	The id of the message it is about, or {@code null}.
	 * @param created	When it was created, in milliseconds since the epoch.
	 */
	private record Due(@Nonnull String notificationId, @Nullable String messageId, long created) {
		// the values only
	}

	/**
	 * One recipient's digest, written and ready to send.
	 *
	 * @param mail	The email, or {@code null} when nothing the recipient can be mailed about is due.
	 * @param notificationIds	The notifications it covers, to mark once it is sent.
	 * @param neverMailedIds	The due notifications that no digest will mail, in threads the recipient can no longer
	 * 							reach or has muted, to mark before the send so that they stop coming back.
	 */
	private record Digest(@Nullable Mail mail, @Nonnull List<String> notificationIds, @Nonnull List<String> neverMailedIds) {
		// the values only
	}

	/** What became of one recipient's digest. */
	private enum Outcome {
		/** Nothing was sent: the recipient was skipped, or their digest could not be written. */
		SKIPPED,
		/** The email was sent (whether or not its notifications could then be marked). */
		SENT,
		/** The send failed. */
		FAILED
	}

	/**
	 * Thrown by {@link #prepare} when a thread's failed read left the recipient's transaction rollback-only, so that
	 * {@link #attempt} abandons it and writes the digest again without that thread.
	 */
	private static final class SpoiledByAThread extends RuntimeException {
		private static final long serialVersionUID = 1L;

		/**
		 * Creates it, with no message or stack trace: it is caught at once, and the read's failure is logged already.
		 */
		SpoiledByAThread() {
			super(null, null, false, false);
		}
	}

	private CockpitDigest() {
		// static methods only
	}

	/**
	 * Sends the digest emails of a customer, as the class describes.
	 *
	 * <p>Precondition: the calling thread's persistence has the customer's super user and a transaction begun; it has
	 * one begun on return too.
	 *
	 * <p>Side effects: sends up to {@link CockpitJob#MAX_DIGEST_RECIPIENTS_PER_RUN} emails and logs each through the
	 * mail service; sets {@code digestedTime} on the notifications each email covered; commits or abandons a
	 * transaction per recipient.
	 *
	 * <p>Cost: one query for the recipients and, when there are any, the public-user lookup and one pass over
	 * {@link PushMessage#RECEIVERS}; then, per recipient who is not online, an eligibility check (a query for the user
	 * name and one for the roles), one query for the email address,
	 * {@link CockpitMessages#preferences}, one query for the due notifications, and per thread
	 * {@link CockpitMessages#thread} and, with text, one {@link CockpitMessages#messages}; and one update per
	 * notification marked. A recipient who is skipped is looked at again at each run while their notifications stay due.
	 *
	 * @param customerName	The customer.
	 * @param now	The time of the run: notifications created up to {@code cockpit.digestDelayMinutes} before it are due,
	 * 				and it is the digest time marked on them.
	 */
	static void run(@Nonnull String customerName, @Nonnull Instant now) {
		Timestamp runTime = new Timestamp(now.toEpochMilli());
		Timestamp cutoff = new Timestamp(now.toEpochMilli() - TimeUnit.MINUTES.toMillis(UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES));
		Set<String> cockpitRoleNames = CockpitEligibility.cockpitRoleNames((CustomerImpl) CORE.getCustomer());
		if (cockpitRoleNames.isEmpty()) {
			// the customer lost its cockpit roles since start-up: nobody can be mailed
			return;
		}
		Function<Persistence, List<String>> selectRecipientIds = p -> p.newBizQL(SELECT_RECIPIENT_IDS)
																		.putParameter(CUSTOMER, customerName)
																		.putParameter(MESSAGE, Kind.message)
																		.putParameter(MENTION, Kind.mention)
																		.putParameter(CUTOFF, cutoff)
																		.putParameter(CockpitEligibility.COCKPIT_ROLE_NAMES, cockpitRoleNames)
																		.scalarResults(String.class);
		List<String> recipientIds = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, selectRecipientIds);
		if (recipientIds.isEmpty()) {
			return;
		}
		CockpitEligibility eligibility;
		try {
			eligibility = new CockpitEligibility(customerName);
		}
		catch (DomainException e) {
			LOGGER.warn("The cockpit job skips customer {}'s email digest, as it cannot find out the customer's public user; it is tried at the next digest run",
							customerName, e);
			return;
		}
		Set<String> online = onlineUserIds();
		CockpitMessages messages = CockpitStaticSingleton.get().messages();
		AbstractPersistence persistence = AbstractPersistence.get();
		int attempts = 0;
		int failuresInARow = 0;
		int size = recipientIds.size();
		for (int i = 0; i < size; i++) {
			String recipientId = recipientIds.get(i);
			Outcome outcome = online.contains(recipientId) ?
								Outcome.SKIPPED :
								attempt(persistence, messages, eligibility, customerName, recipientId, runTime, cutoff);
			if (outcome != Outcome.SKIPPED) {
				attempts++;
				failuresInARow = (outcome == Outcome.FAILED) ? (failuresInARow + 1) : 0;
				if (stops(customerName, attempts, failuresInARow, size - i - 1)) {
					return;
				}
			}
		}
	}

	/**
	 * Tells whether a customer's digest run stops after a send: after {@link CockpitJob#MAX_FAILURES_IN_A_ROW} failed
	 * sends in a row, or at {@link CockpitJob#MAX_DIGEST_RECIPIENTS_PER_RUN} sends tried when recipients are left, and
	 * logs why it stops.
	 *
	 * @param customerName	The customer, for the log.
	 * @param attempts	The sends tried so far, those that failed included.
	 * @param failuresInARow	The sends that failed in a row, up to the last.
	 * @param left	How many recipients are left to look at.
	 * @return	{@code true} when the run stops.
	 */
	private static boolean stops(@Nonnull String customerName, int attempts, int failuresInARow, int left) {
		if (failuresInARow >= CockpitJob.MAX_FAILURES_IN_A_ROW) {
			LOGGER.error("The cockpit job stops customer {}'s email digest after {} failed sends in a row; {} more recipients are looked at in the next digest run",
							customerName, Integer.valueOf(failuresInARow), Integer.valueOf(left));
			return true;
		}
		if ((attempts >= CockpitJob.MAX_DIGEST_RECIPIENTS_PER_RUN) && (left > 0)) {
			LOGGER.info("The cockpit job's email digest for customer {} tried its cap of {} emails; {} more recipients are looked at in the next digest run",
							customerName, Integer.valueOf(attempts), Integer.valueOf(left));
			return true;
		}
		return false;
	}

	/**
	 * Returns the ids of the users who have a push stream open on this node: a receiver that is not stale.
	 *
	 * <p>Cost: O(r) in the receivers.
	 *
	 * @return	A new set of user ids.
	 */
	private static @Nonnull Set<String> onlineUserIds() {
		Set<String> result = new HashSet<>();
		for (PushMessageReceiver receiver : PushMessage.RECEIVERS) {
			if (! receiver.isStale()) {
				result.add(receiver.forUserId());
			}
		}
		return result;
	}

	/**
	 * Writes one recipient's digest, unless they are skipped, commits what writing it changed, sends it, and then marks
	 * the notifications it covered and commits again. The send runs in the new, empty transaction the commit begins,
	 * which holds a pooled connection but no locks while the mail server answers, and the notifications are marked
	 * only once the send has returned. A thread whose read fails and leaves the transaction rollback-only is left out,
	 * and the digest is written again without it. Each failure is
	 * logged: writing it or committing before the send (nothing is sent, and it is tried at the next run), sending it
	 * (the same), or marking it after the send (the email went, and the next run may send it again).
	 *
	 * @param persistence	The thread's persistence, in a new transaction, and in a new one on return.
	 * @param messages	The cockpit's messages, read as the recipient.
	 * @param eligibility	The run's eligibility check.
	 * @param customerName	The customer.
	 * @param recipientId	The recipient's user id.
	 * @param now	The digest time to mark.
	 * @param cutoff	The newest creation time a due notification can have.
	 * @return	What became of it.
	 */
	private static @Nonnull Outcome attempt(@Nonnull AbstractPersistence persistence,
												@Nonnull CockpitMessages messages,
												@Nonnull CockpitEligibility eligibility,
												@Nonnull String customerName,
												@Nonnull String recipientId,
												@Nonnull Timestamp now,
												@Nonnull Timestamp cutoff) {
		Set<String> failedThreadIds = new HashSet<>();
		Digest digest = null;
		boolean written = false;
		while (! written) {
			try {
				digest = prepare(messages, eligibility, customerName, recipientId, cutoff, failedThreadIds);
				if (digest != null) {
					// what can never be mailed stops coming back, whether or not there is an email to send
					mark(customerName, digest.neverMailedIds(), now);
					CockpitJob.commit(persistence);
				}
				written = true;
			}
			catch (@SuppressWarnings("unused") SpoiledByAThread e) {
				// one thread's failed read left the transaction rollback-only: write the digest again without it, at
				// most once more for each thread
				CockpitJob.abandon(persistence);
			}
			catch (RuntimeException e) {
				LOGGER.error("The cockpit job could not write user {}'s email digest, which is tried again at the next digest run", recipientId, e);
				CockpitJob.abandon(persistence);
				return Outcome.SKIPPED;
			}
		}
		if (digest == null) {
			// nothing was written that is meant to be kept
			CockpitJob.abandon(persistence);
			return Outcome.SKIPPED;
		}
		Mail mail = digest.mail();
		if (mail == null) {
			return Outcome.SKIPPED;
		}
		try {
			EXT.getMailService().sendMail(mail);
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job could not send user {} their email digest, which is tried again at the next digest run", recipientId, e);
			CockpitJob.abandon(persistence);
			return Outcome.FAILED;
		}
		try {
			mark(customerName, digest.notificationIds(), now);
			CockpitJob.commit(persistence);
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job sent user {} their email digest but could not mark the notifications it covered, so the next digest run may send it again",
							recipientId, e);
			CockpitJob.abandon(persistence);
		}
		return Outcome.SENT;
	}

	/**
	 * Writes one recipient's digest, unless they are skipped.
	 *
	 * @param messages	The cockpit's messages, read as the recipient.
	 * @param eligibility	The run's eligibility check.
	 * @param customerName	The customer.
	 * @param recipientId	The recipient's user id.
	 * @param cutoff	The newest creation time a due notification can have.
	 * @param failedThreadIds	The threads whose read has failed in this run, which are left out, their notifications
	 * 							unmarked; a thread whose read fails now is added.
	 * @return	The digest, or {@code null} when the recipient is skipped; its mail is {@code null} when nothing they can be
	 * 			mailed about is due.
	 * @throws SpoiledByAThread	when a thread's failed read left the transaction rollback-only, so that nothing written
	 * 			so far can be committed.
	 */
	private static @Nullable Digest prepare(@Nonnull CockpitMessages messages,
												@Nonnull CockpitEligibility eligibility,
												@Nonnull String customerName,
												@Nonnull String recipientId,
												@Nonnull Timestamp cutoff,
												@Nonnull Set<String> failedThreadIds) {
		User recipient = eligibility.recipient(recipientId);
		if (recipient == null) {
			return null;
		}
		Function<Persistence, String> selectEmail = p -> p.newBizQL(SELECT_EMAIL)
															.putParameter(CUSTOMER, customerName)
															.putParameter(BIZ_ID, recipientId)
															.scalarResult(String.class);
		String email = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, selectEmail);
		if (email == null) {
			return null;
		}
		Map<String, Object> preferences = messages.preferences(recipient).answer();
		if ((preferences == null) || (! Boolean.TRUE.equals(preferences.get("digest")))) {
			return null;
		}

		List<Conversation> conversations = new ArrayList<>();
		List<String> included = new ArrayList<>();
		List<String> neverMailed = new ArrayList<>();
		for (Map.Entry<String, List<Due>> entry : dueByThread(customerName, recipientId, cutoff).entrySet()) {
			String threadId = entry.getKey();
			if (failedThreadIds.contains(threadId)) {
				continue;
			}
			List<Due> due = entry.getValue();
			try {
				Map<String, Object> thread = messages.thread(recipient, threadId).answer();
				// a thread the recipient can no longer reach, or has muted, is never mailed about: not even what it
				// notified them of before the mute
				List<String> marked = neverMailed;
				if ((thread != null) && (! Boolean.TRUE.equals(thread.get("muted")))) {
					conversations.add(conversation(messages, recipient, threadId, thread, due));
					marked = included;
				}
				for (Due notification : due) {
					marked.add(notification.notificationId());
				}
			}
			catch (RuntimeException e) {
				LOGGER.warn("The cockpit job leaves thread {} out of user {}'s email digest, as it could not be read; its notifications wait for the next digest run",
								threadId, recipientId, e);
				failedThreadIds.add(threadId);
				if (DefaultCockpit.isRollbackOnly(AbstractPersistence.get())) {
					throw new SpoiledByAThread();
				}
			}
		}
		if (conversations.isEmpty()) {
			return new Digest(null, included, neverMailed);
		}
		conversations.sort(Comparator.comparing(Conversation::last).reversed());
		return new Digest(CockpitDigestMail.build(email, recipient, conversations), included, neverMailed);
	}

	/**
	 * Marks notifications with their digest time, one update each, as a collection parameter is not bound reliably by
	 * a BizQL update.
	 *
	 * <p>Cost: one update per notification.
	 *
	 * @param customerName	The customer.
	 * @param notificationIds	The notifications.
	 * @param now	The digest time.
	 */
	private static void mark(@Nonnull String customerName, @Nonnull List<String> notificationIds, @Nonnull Timestamp now) {
		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			for (String notificationId : notificationIds) {
				p.newBizQL(MARK_DIGESTED)
					.putParameter(NOW, now)
					.putParameter(CUSTOMER, customerName)
					.putParameter(BIZ_ID, notificationId)
					.execute();
			}
		});
	}

	/**
	 * Returns a recipient's due notifications, by the thread they link to, each thread's newest first.
	 *
	 * @param customerName	The customer.
	 * @param recipientId	The recipient's user id.
	 * @param cutoff	The newest creation time a due notification can have.
	 * @return	A new map from thread id to its due notifications, in the order of each thread's newest.
	 */
	private static @Nonnull Map<String, List<Due>> dueByThread(@Nonnull String customerName,
																@Nonnull String recipientId,
																@Nonnull Timestamp cutoff) {
		Function<Persistence, List<Object[]>> selectDue = p -> p.newBizQL(SELECT_DUE_NOTIFICATIONS)
																	.putParameter(CUSTOMER, customerName)
																	.putParameter(MESSAGE, Kind.message)
																	.putParameter(MENTION, Kind.mention)
																	.putParameter(CUTOFF, cutoff)
																	.putParameter(USER_ID, recipientId)
																	.tupleResults();
		List<Object[]> rows = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, selectDue);
		Map<String, List<Due>> result = new LinkedHashMap<>();
		for (Object[] row : rows) {
			result.computeIfAbsent((String) row[1], k -> new ArrayList<>())
					.add(new Due((String) row[0], (String) row[2], ((Timestamp) row[3]).getTime()));
		}
		return result;
	}

	/**
	 * Reads one thread of a digest as the recipient. Its count is of the distinct messages its notifications are
	 * about (a notification about no message counts on its own), so that two notifications of one message, should
	 * there be any, count it once.
	 *
	 * @param messages	The cockpit's messages.
	 * @param recipient	The recipient.
	 * @param threadId	The thread's id.
	 * @param thread	The thread, in the {@code thread} shape of {@link CockpitMessages}, as the recipient reads it.
	 * @param due	The thread's due notifications, newest first; never empty.
	 * @return	The thread as the email shows it.
	 */
	private static @Nonnull Conversation conversation(@Nonnull CockpitMessages messages,
														@Nonnull User recipient,
														@Nonnull String threadId,
														@Nonnull Map<String, Object> thread,
														@Nonnull List<Due> due) {
		RecordReference about = null;
		boolean recordDeleted = false;
		if (thread.get("about") instanceof Map<?, ?> shape) {
			about = new RecordReference((String) shape.get("module"), (String) shape.get("document"), (String) shape.get(BIZ_ID));
			recordDeleted = Boolean.TRUE.equals(shape.get("deleted"));
		}
		Set<String> notified = new HashSet<>();
		int unread = 0;
		for (Due notification : due) {
			String messageId = notification.messageId();
			if ((messageId == null) || notified.add(messageId)) {
				unread++;
			}
		}
		Object last = thread.get("last");
		return new Conversation(threadId,
									(String) thread.get("kind"),
									(String) thread.get("name"),
									about,
									recordDeleted,
									(last instanceof String time) ? Instant.parse(time) : Instant.EPOCH,
									unread,
									UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT ? excerpts(messages, recipient, threadId, due, notified) : List.of());
	}

	/**
	 * Reads the newest {@value #MESSAGES_PER_THREAD} of the messages a thread notified the recipient of, as the
	 * recipient reads them, from the page of {@link MessageLimits#MAX_PAGE_SIZE} messages that ends at the newest of
	 * them. Deleted messages, and notified messages further back than that page, are not shown.
	 *
	 * @param messages	The cockpit's messages.
	 * @param recipient	The recipient.
	 * @param threadId	The thread's id.
	 * @param due	The thread's due notifications, newest first; never empty.
	 * @param notified	The ids of the messages they are about.
	 * @return	A new list of excerpts, newest first.
	 */
	private static @Nonnull List<Excerpt> excerpts(@Nonnull CockpitMessages messages,
													@Nonnull User recipient,
													@Nonnull String threadId,
													@Nonnull List<Due> due,
													@Nonnull Set<String> notified) {
		// The page starts after the newest notified message: a message is created before its notification, and times
		// are in whole seconds, so everything up to that notification's second is strictly before the next second
		Due newest = due.get(0);
		String newestMessageId = newest.messageId();
		Timestamp before = (newestMessageId == null) ? null : new Timestamp(newest.created() + TimeUnit.SECONDS.toMillis(1));
		Map<String, Object> page = messages.messages(recipient, threadId, before, newestMessageId, MessageLimits.MAX_PAGE_SIZE).answer();
		List<Excerpt> result = new ArrayList<>(MESSAGES_PER_THREAD);
		if ((page != null) && (page.get("items") instanceof List<?> items)) {
			for (Object item : items) {
				Excerpt excerpt = excerpt(item, notified);
				if (excerpt != null) {
					result.add(excerpt);
					if (result.size() == MESSAGES_PER_THREAD) {
						break;
					}
				}
			}
		}
		return result;
	}

	/**
	 * Returns the excerpt of one message of a page, when it is one the thread notified the recipient of and is not
	 * deleted.
	 *
	 * @param item	The message, in the {@code message} shape of {@link CockpitMessages}.
	 * @param notified	The ids of the messages the thread notified the recipient of.
	 * @return	Its excerpt, or {@code null} when it is not to be shown.
	 */
	private static @Nullable Excerpt excerpt(@Nullable Object item, @Nonnull Set<String> notified) {
		if ((item instanceof Map<?, ?> message) &&
				notified.contains(message.get("id")) &&
				(message.get("text") instanceof String text) &&
				(! Boolean.TRUE.equals(message.get("deleted")))) {
			String authorName = (message.get("author") instanceof Map<?, ?> author) ? (String) author.get("name") : null;
			return new Excerpt(authorName, Instant.parse((String) message.get("created")), text);
		}
		return null;
	}
}
