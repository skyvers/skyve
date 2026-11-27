package org.skyve.impl.cockpit;

import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

import org.skyve.CORE;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.MessageAuditLog;
import org.skyve.domain.app.admin.MessageAuditLog.Action;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.JSON;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's {@link MessageAuditService}, for one auditor, which {@link DefaultCockpitMessages#audit(User)} returns.
 *
 * <p>Each read first refuses an auditor without {@code admin.MessageAuditor} ({@link #AUDITOR_ROLE_NAME}), then
 * a bad page or search text, then writes its {@code admin.MessageAuditLog} row on a persistence of its own, reads
 * through the {@link MessageStore} on the calling thread's persistence, applies the auditor's deletion overlay, sets
 * the row's result count, commits, and only then returns the rows. Any failure on the way, an {@link Error} included,
 * rolls the log row back and is thrown, so no row is returned.
 *
 * <p><b>Document permission scopes.</b> The store elevates its own queries, and the overlay runs with customer-wide
 * scopes. When a read returns, the calling thread's persistence has the scopes of its user's own privileges, whatever
 * scopes the caller had set before (Skyve's {@code withDocumentPermissionScopes} resets to the user's, not to the
 * caller's), so a caller that elevated around a read must elevate again for what it does after.
 *
 * <p>Cost of a read: one insert and one update of the log row, the store's read, and one query over
 * {@code admin.MessageDeletion} for the ids read (none when nothing was read).
 *
 * <p>Not thread-safe: an instance is for one auditor's request.
 */
class MessageAuditServiceImpl implements MessageAuditService {
	/** The admin module's role whose holders may audit messages (plan decision 29). */
	static final String AUDITOR_ROLE_NAME = "MessageAuditor";

	/**
	 * The most characters of text a search may look for: the length of {@code admin.MessageAudit.containing}. A longer
	 * one is refused rather than cut, so that the log holds exactly what was searched for.
	 */
	static final int MAX_CONTAINING_LENGTH = 500;

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(MessageAuditServiceImpl.class);

	private static final String CUSTOMER = "customer";
	private static final String MESSAGE_IDS = "messageIds";
	/** The deletions of the messages read, earliest first, so that the first deletion of a message is the one shown. */
	private static final String SELECT_DELETIONS = "select bean.messageId as messageId, " +
														"bean.deletedByUserId as deletedByUserId, " +
														"bean.deletedByName as deletedByName, " +
														"bean.deletedTime as deletedTime " +
													"from {admin.MessageDeletion} as bean " +
													"where bean.bizCustomer = :" + CUSTOMER + " " +
														"and bean.messageId in (:" + MESSAGE_IDS + ") " +
													"order by bean.deletedTime, bean.bizId";

	/** The auditor whose reads this service makes and logs. */
	final User auditor;
	/** The merged read the service reads through. */
	final MessageStore store;

	/**
	 * Creates the service for an auditor, with a {@link DefaultMessageStore} to read through.
	 *
	 * @param auditor	The signed-in user who audits.
	 */
	MessageAuditServiceImpl(@Nonnull User auditor) {
		this(auditor, new DefaultMessageStore());
	}

	/**
	 * Creates the service for an auditor, reading through a given store.
	 *
	 * @param auditor	The signed-in user who audits.
	 * @param store	The merged read to read through.
	 */
	MessageAuditServiceImpl(@Nonnull User auditor, @Nonnull MessageStore store) {
		this.auditor = auditor;
		this.store = store;
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>The log row's criteria hold every criterion ({@code null} when not given) and the page asked for:
	 * {@code {"author", "member", "thread", "from", "to", "containing", "before", "beforeId", "limit"}}, with times as
	 * ISO 8601 strings in UTC and {@code limit} as reduced.
	 *
	 * @throws IllegalArgumentException	also when the text to look for has more than {@value #MAX_CONTAINING_LENGTH}
	 * 			characters; nothing is read or logged.
	 */
	@Override
	public @Nonnull List<MessageRow> search(@Nonnull Criteria criteria,
											@Nullable Timestamp before,
											@Nullable String beforeId,
											int limit) {
		int pageSize = checkRead(before, beforeId, limit);
		String containing = criteria.containing();
		if ((containing != null) && (containing.length() > MAX_CONTAINING_LENGTH)) {
			throw new IllegalArgumentException("containing has more than " + MAX_CONTAINING_LENGTH + " characters");
		}

		Map<String, Object> logged = new LinkedHashMap<>();
		logged.put("author", criteria.authorUserId());
		logged.put("member", criteria.memberUserId());
		logged.put("thread", criteria.threadId());
		logged.put("from", iso(criteria.from()));
		logged.put("to", iso(criteria.to()));
		logged.put("containing", containing);
		putPage(logged, before, beforeId, pageSize);

		return logged(Action.search,
						null,
						logged,
						customerName -> store.search(customerName, criteria, before, beforeId, pageSize));
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>The log row holds the thread's id, and its criteria hold the thread and the page asked for:
	 * {@code {"thread", "before", "beforeId", "limit"}}.
	 */
	@Override
	public @Nonnull List<MessageRow> openThread(@Nonnull String threadId,
												@Nullable Timestamp before,
												@Nullable String beforeId,
												int limit) {
		int pageSize = checkRead(before, beforeId, limit);

		Map<String, Object> logged = new LinkedHashMap<>();
		logged.put("thread", threadId);
		putPage(logged, before, beforeId, pageSize);

		return logged(Action.openThread,
						threadId,
						logged,
						customerName -> store.page(customerName, threadId, before, beforeId, pageSize));
	}

	/**
	 * Refuses a read by a user who is not a message auditor, and then a bad page.
	 *
	 * @param before	The created time of the last row shown, or {@code null}.
	 * @param beforeId	The bizId of the last row shown, or {@code null}.
	 * @param limit	The most rows asked for.
	 * @return	The most rows to read: {@code limit}, reduced to {@link MessageLimits#MAX_AUDIT_PAGE_SIZE}.
	 * @throws SecurityException	when the auditor does not hold {@code admin.MessageAuditor}.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given, or
	 * 			{@code limit} is less than 1.
	 */
	private int checkRead(@Nullable Timestamp before, @Nullable String beforeId, int limit) {
		if (! auditor.isInRole(AppConstants.ADMIN_MODULE_NAME, AUDITOR_ROLE_NAME)) {
			throw new SecurityException("read messages", auditor.getName());
		}
		if ((before == null) != (beforeId == null)) {
			throw new IllegalArgumentException("before and beforeId are given together or not at all");
		}
		if (limit < 1) {
			throw new IllegalArgumentException("limit " + limit + " is less than 1");
		}
		return Math.min(limit, MessageLimits.MAX_AUDIT_PAGE_SIZE);
	}

	/**
	 * Adds the page asked for to the criteria to log.
	 *
	 * @param logged	The criteria to log.
	 * @param before	The created time of the last row shown, or {@code null}.
	 * @param beforeId	The bizId of the last row shown, or {@code null}.
	 * @param pageSize	The most rows to read.
	 */
	private static void putPage(@Nonnull Map<String, Object> logged,
									@Nullable Timestamp before,
									@Nullable String beforeId,
									int pageSize) {
		logged.put("before", iso(before));
		logged.put("beforeId", beforeId);
		logged.put("limit", Integer.valueOf(pageSize));
	}

	/**
	 * Writes a log row, makes the read with the auditor's overlay, and commits the row with its result count, in a
	 * transaction of its own; then returns the rows.
	 *
	 * <p>The log's persistence is not bound to the thread, so the read and the overlay run on the calling thread's
	 * persistence, with customer-wide document permission scopes because no role has privileges on the message
	 * documents: the store elevates its own queries, and the overlay is elevated here, on its own, as scopes are reset to
	 * the user's own when an elevation ends. Saving the row flushes it, so a row that cannot be written fails before
	 * anything is read.
	 *
	 * @param action	What the auditor does.
	 * @param threadId	The thread opened, or {@code null} for a search.
	 * @param criteria	The criteria and page to log.
	 * @param read	Reads the rows of the customer whose name it is given.
	 * @return	The rows read, with the deletion overlay applied.
	 * @throws RuntimeException	whatever the insert, the read or the commit throws (as for an {@link Error}); the log row
	 * 			is rolled back and no row is returned.
	 */
	@SuppressWarnings("java:S1854") // the saved log is not read again, but save()'s result is always taken (learnings.md)
	private @Nonnull List<MessageRow> logged(@Nonnull Action action,
												@Nullable String threadId,
												@Nonnull Map<String, Object> criteria,
												@Nonnull Function<String, List<MessageRow>> read) {
		String customerName = auditor.getCustomer().getName();
		AbstractHibernatePersistence p = null;
		boolean committed = false;
		try {
			p = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
			SuperUser logUser = new SuperUser(auditor);
			p.setUser(logUser);
			p.begin();

			MessageAuditLog log = MessageAuditLog.newInstance(logUser);
			log.setAuditorUserId(auditor.getId());
			log.setAuditorName(auditor.getContactName());
			log.setTimestamp(new Timestamp());
			log.setAction(action);
			log.setCriteria(JSON.marshall(criteria));
			log.setThreadId(threadId);
			log = p.save(log);

			// the store elevates its own queries (MessageStore's contract); the overlay is elevated on its own
			List<MessageRow> rows = read.apply(customerName);
			List<MessageRow> result = elevated(q -> withDeletions(rows, customerName));

			log.setResultCount(Integer.valueOf(result.size()));
			log = p.save(log);
			p.commit(false);
			committed = true;
			return result;
		}
		finally {
			if (! committed) {
				rollbackQuietly(p);
			}
			closeQuietly(p);
		}
	}

	/**
	 * Applies a function to the calling thread's persistence with customer-wide document permission scopes, which are
	 * reset afterwards.
	 *
	 * @param work	The work, whose queries restrict themselves to the auditor's customer.
	 * @return	The function's result.
	 */
	private static @Nonnull List<MessageRow> elevated(@Nonnull Function<Persistence, List<MessageRow>> work) {
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, work);
	}

	/**
	 * Applies the auditor's deletion overlay: the row of each message deleted after its window gets who deleted it and
	 * when, and keeps its text.
	 *
	 * @param rows	The rows read, in order.
	 * @param customerName	The auditor's customer.
	 * @return	A new mutable list of the rows in the same order.
	 */
	private static @Nonnull List<MessageRow> withDeletions(@Nonnull List<MessageRow> rows, @Nonnull String customerName) {
		List<MessageRow> result = new ArrayList<>(rows.size());
		if (rows.isEmpty()) {
			return result;
		}

		List<String> messageIds = new ArrayList<>(rows.size());
		for (MessageRow row : rows) {
			messageIds.add(row.bizId());
		}
		Map<String, Object[]> deletions = new HashMap<>();
		for (Object[] deletion : CORE.getPersistence()
										.newBizQL(SELECT_DELETIONS)
										.putParameter(CUSTOMER, customerName)
										.putParameter(MESSAGE_IDS, messageIds)
										.tupleResults()) {
			deletions.putIfAbsent((String) deletion[0], deletion);
		}

		for (MessageRow row : rows) {
			Object[] deletion = deletions.get(row.bizId());
			result.add((deletion == null) ?
							row :
							new MessageRow(row.bizId(),
											row.threadId(),
											row.authorUserId(),
											row.authorName(),
											row.text(),
											row.mentionedUserIds(),
											row.aboutModuleName(),
											row.aboutDocumentName(),
											row.aboutBizId(),
											row.aboutBizKey(),
											row.createdTime(),
											row.editedTime(),
											row.archived(),
											(String) deletion[1],
											(String) deletion[2],
											(Timestamp) deletion[3]));
		}
		return result;
	}

	/**
	 * Formats a time for the log's criteria.
	 *
	 * @param time	The time, or {@code null}.
	 * @return	The time as an ISO 8601 string in UTC, or {@code null} for {@code null}.
	 */
	private static @Nullable String iso(@Nullable Timestamp time) {
		return (time == null) ? null : Instant.ofEpochMilli(time.getTime()).toString();
	}

	/**
	 * Ends the log's transaction with a rollback, whatever its state, logging rather than throwing a failure, so that
	 * it does not hide the failure that caused it.
	 *
	 * <p>Not {@code rollback()}: a failed flush leaves Hibernate's transaction rollback-only, which Skyve's
	 * {@code rollback()} leaves active, so closing would hand the connection back mid-transaction. Committing a
	 * rollback-only transaction rolls it back and ends it, and {@code commit(false)} leaves the calling thread's
	 * persistence alone.
	 *
	 * @param p	The persistence, or {@code null} when it was never made.
	 */
	private static void rollbackQuietly(@Nullable AbstractHibernatePersistence p) {
		if (p != null) {
			try {
				p.setRollbackOnly();
				p.commit(false);
			}
			catch (Exception e) {
				LOGGER.error("Failed to roll back the message audit log's transaction", e);
			}
		}
	}

	/**
	 * Closes the log's persistence, logging rather than throwing a failure.
	 *
	 * @param p	The persistence, or {@code null} when it was never made.
	 */
	private static void closeQuietly(@Nullable AbstractHibernatePersistence p) {
		if (p != null) {
			try {
				p.close();
			}
			catch (Exception e) {
				LOGGER.error("Failed to close the message audit log's persistence", e);
			}
		}
	}
}
