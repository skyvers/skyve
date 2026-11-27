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
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Sends a customer's email digest of unread messages (plan decisions 17, 30 and 49), for {@link CockpitJob}, which
 * runs it as the customer's super user on the customer's digest cadence.
 *
 * <p><b>What it sends.</b> A digest covers a recipient's {@code message} and {@code mention} notifications that are
 * unread, have not been in a digest, and were created at least {@code cockpit.digestDelayMinutes} ago. These are the
 * messages that notify the recipient (plan decision 30): a muted thread creates none, reading a thread marks its
 * notifications read, an edit replaces their excerpt and a delete removes them, so a digest never tells anyone about a
 * message they have seen or that is gone. Recipients are taken in the order of their oldest such notification, and at
 * most {@link CockpitJob#MAX_DIGEST_RECIPIENTS_PER_RUN} are sent an email in one run; the rest wait for the next run.
 *
 * <p><b>Who is skipped.</b> A recipient is sent nothing, and their notifications are left for a later run, while they
 * have a push stream open on this node (a receiver in {@link PushMessage#RECEIVERS} that is not stale), when they are
 * not an eligible recipient ({@link CockpitEligibility}: inactive, without a cockpit role, or the customer's public
 * user, whose address is never mailed), when their contact has no email address, or when they have turned the digest
 * off. When the customer's public user cannot be found out, the whole run is skipped, with a warning, rather than
 * take the public user for an ordinary one.
 *
 * <p><b>As the recipient.</b> The digest reads each recipient's preference and threads through
 * {@link CockpitMessages#preferences}, {@link CockpitMessages#thread} and {@link CockpitMessages#messages}, as the
 * recipient that {@link CockpitEligibility} resolved, so it shows only what the recipient could read in the panel. A
 * thread the recipient can no longer reach (they left it, or can no longer read its record) is left out, with its
 * notifications, which are neither mailed nor marked. Each thread shows the newest three of the messages it notified
 * the recipient of, read as the panel reads them (current text, and never a deleted message), from the page of
 * {@link MessageLimits#MAX_PAGE_SIZE} messages that ends at the newest of them; with
 * {@code cockpit.digestIncludesText} false it shows no message at all. {@link CockpitDigestMail} writes the email, in
 * the recipient's language.
 *
 * <p><b>Transactions.</b> Each recipient's digest has a transaction of its own, committed or abandoned through
 * {@link CockpitJob#commit(AbstractPersistence)} and {@link CockpitJob#abandon(AbstractPersistence)}, so one
 * recipient's failure is logged and does not stop the others. The email is sent through
 * {@link EXT#getMailService()}, which logs it in a transaction of its own, and only when the send returns are the
 * notifications it covered marked with their digest time, and committed. A send that throws leaves them for the next
 * run; only a failure between the send and the commit can send them twice.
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
										" and bean.readTime is null and bean.digestedTime is null and bean.createdTime <= :" + CUTOFF;
	private static final String SELECT_RECIPIENT_IDS = "select bean.recipientUserId from " + NOTIFICATIONS + DUE +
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
		Function<Persistence, List<String>> selectRecipientIds = p -> p.newBizQL(SELECT_RECIPIENT_IDS)
																		.putParameter(CUSTOMER, customerName)
																		.putParameter(MESSAGE, Kind.message)
																		.putParameter(MENTION, Kind.mention)
																		.putParameter(CUTOFF, cutoff)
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
		int sent = 0;
		for (String recipientId : recipientIds) {
			if (sent >= CockpitJob.MAX_DIGEST_RECIPIENTS_PER_RUN) {
				LOGGER.info("The cockpit job sent customer {}'s email digest to {} users; the others wait for the next digest run",
								customerName, Integer.valueOf(sent));
				return;
			}
			if (! online.contains(recipientId)) {
				try {
					if (send(messages, eligibility, customerName, recipientId, runTime, cutoff)) {
						sent++;
					}
					CockpitJob.commit(persistence);
				}
				catch (RuntimeException e) {
					LOGGER.error("The cockpit job could not send user {} their email digest, which is tried again at the next digest run",
									recipientId, e);
					CockpitJob.abandon(persistence);
				}
			}
		}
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
	 * Sends one recipient their digest, unless they are skipped, and marks the notifications it covered.
	 *
	 * @param messages	The cockpit's messages, read as the recipient.
	 * @param eligibility	The run's eligibility check.
	 * @param customerName	The customer.
	 * @param recipientId	The recipient's user id.
	 * @param now	The digest time to mark.
	 * @param cutoff	The newest creation time a due notification can have.
	 * @return	{@code true} when an email was sent.
	 */
	private static boolean send(@Nonnull CockpitMessages messages,
									@Nonnull CockpitEligibility eligibility,
									@Nonnull String customerName,
									@Nonnull String recipientId,
									@Nonnull Timestamp now,
									@Nonnull Timestamp cutoff) {
		User recipient = eligibility.recipient(recipientId);
		if (recipient == null) {
			return false;
		}
		Function<Persistence, String> selectEmail = p -> p.newBizQL(SELECT_EMAIL)
															.putParameter(CUSTOMER, customerName)
															.putParameter(BIZ_ID, recipientId)
															.scalarResult(String.class);
		String email = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, selectEmail);
		if (email == null) {
			return false;
		}
		Map<String, Object> preferences = messages.preferences(recipient).answer();
		if ((preferences == null) || (! Boolean.TRUE.equals(preferences.get("digest")))) {
			return false;
		}

		List<Conversation> conversations = new ArrayList<>();
		List<String> included = new ArrayList<>();
		for (Map.Entry<String, List<Due>> entry : dueByThread(customerName, recipientId, cutoff).entrySet()) {
			Conversation conversation = conversation(messages, recipient, entry.getKey(), entry.getValue());
			if (conversation != null) {
				conversations.add(conversation);
				for (Due due : entry.getValue()) {
					included.add(due.notificationId());
				}
			}
		}
		if (conversations.isEmpty()) {
			return false;
		}
		conversations.sort(Comparator.comparing(Conversation::last).reversed());

		EXT.getMailService().sendMail(CockpitDigestMail.build(email, recipient, conversations));

		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			for (String notificationId : included) {
				p.newBizQL(MARK_DIGESTED)
					.putParameter(NOW, now)
					.putParameter(CUSTOMER, customerName)
					.putParameter(BIZ_ID, notificationId)
					.execute();
			}
		});
		return true;
	}

	/**
	 * Returns a recipient's due notifications, by the thread they link to, each thread's newest first.
	 *
	 * @param customerName	The customer.
	 * @param recipientId	The recipient's user id.
	 * @param cutoff	The newest creation time a due notification can have.
	 * @return	A new map from thread id to its due notifications, in the order of each thread's newest; notifications
	 * 			that link to no thread are left out.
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
			if (row[1] instanceof String threadId) {
				result.computeIfAbsent(threadId, k -> new ArrayList<>())
						.add(new Due((String) row[0], (String) row[2], ((Timestamp) row[3]).getTime()));
			}
		}
		return result;
	}

	/**
	 * Reads one thread of a digest as the recipient.
	 *
	 * @param messages	The cockpit's messages.
	 * @param recipient	The recipient.
	 * @param threadId	The thread's id.
	 * @param due	The thread's due notifications, newest first; never empty.
	 * @return	The thread as the email shows it, or {@code null} when the recipient can no longer reach it.
	 */
	private static @Nullable Conversation conversation(@Nonnull CockpitMessages messages,
														@Nonnull User recipient,
														@Nonnull String threadId,
														@Nonnull List<Due> due) {
		Map<String, Object> thread = messages.thread(recipient, threadId).answer();
		if (thread == null) {
			return null;
		}
		RecordReference about = null;
		boolean recordDeleted = false;
		if (thread.get("about") instanceof Map<?, ?> shape) {
			about = new RecordReference((String) shape.get("module"), (String) shape.get("document"), (String) shape.get(BIZ_ID));
			recordDeleted = Boolean.TRUE.equals(shape.get("deleted"));
		}
		Object last = thread.get("last");
		return new Conversation(threadId,
									(String) thread.get("kind"),
									(String) thread.get("name"),
									about,
									recordDeleted,
									(last instanceof String time) ? Instant.parse(time) : Instant.EPOCH,
									due.size(),
									UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT ? excerpts(messages, recipient, threadId, due) : List.of());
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
	 * @return	A new list of excerpts, newest first.
	 */
	private static @Nonnull List<Excerpt> excerpts(@Nonnull CockpitMessages messages,
													@Nonnull User recipient,
													@Nonnull String threadId,
													@Nonnull List<Due> due) {
		Set<String> notified = new HashSet<>();
		for (Due notification : due) {
			notified.add(notification.messageId());
		}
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
