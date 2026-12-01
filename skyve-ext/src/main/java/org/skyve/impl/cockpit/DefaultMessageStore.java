package org.skyve.impl.cockpit;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.function.Function;

import org.apache.lucene.search.Sort;
import org.apache.lucene.search.SortField;
import org.skyve.CORE;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Message;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.list.LuceneFilter;
import org.skyve.impl.archive.support.ArchiveRetriever;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.persistence.BizQL;
import org.skyve.persistence.Persistence;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's {@link MessageStore}: the merged read across the {@code admin.Message} rows and the archive. The messaging
 * service and the message audit service each make one with {@link #DefaultMessageStore()}.
 *
 * <p>The database side is BizQL on the calling thread's persistence, with customer-wide document permission scopes,
 * whose {@code where} names the customer. The archive side is a Lucene search of the {@code admin.Message} archive,
 * when one is configured, whose filter always carries the customer's {@code bizCustomer} term, as the index is shared
 * by every customer. It searches the fields that skyve-war's message converter indexes: {@code bizId},
 * {@code bizCustomer}, {@code threadId}, {@code authorUserId}, {@code createdTime} and {@code text}, sorting by
 * {@code createdTime_sort} and {@code bizId_sort}. The archive is asked for the rows the database did not give, so a
 * row in both stores is taken from the database. A thread's page that the database fills with recent messages is not
 * looked for in the archive at all: see {@link #page(String, String, Timestamp, String, int)}.
 *
 * <p>Thread-safe: holds no state.
 */
class DefaultMessageStore implements MessageStore {
	private static final String THREAD_ID = "threadId";
	private static final String AUTHOR_USER_ID = "authorUserId";
	private static final String CREATED_TIME = "createdTime";
	private static final String TEXT = "text";
	private static final String CUSTOMER = "customer";
	private static final String BEFORE = "before";
	private static final String BEFORE_ID = "beforeId";
	private static final String BIZ_ID = "bizId";
	private static final String MEMBER = "member";
	private static final String FROM = "from";
	private static final String TO = "to";
	private static final String CONTAINING = "containing";

	/**
	 * Escapes {@code %}, {@code _} and itself in a {@code like} pattern: not a backslash, which some query languages
	 * and databases treat as special in a string.
	 */
	static final char LIKE_ESCAPE = '!';
	/** The {@code escape} clause of a {@code like} whose pattern {@link #likeContaining(String)} made. */
	static final String ESCAPE_CLAUSE = " escape '" + LIKE_ESCAPE + '\'';

	private static final String MESSAGES = "select bean from {" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.MESSAGE_DOCUMENT_NAME +
											"} as bean where bean.bizCustomer = :" + CUSTOMER;
	private static final String AND_THREAD = " and bean.threadId = :" + THREAD_ID;
	private static final String AND_AUTHOR = " and bean.authorUserId = :" + AUTHOR_USER_ID;
	private static final String AND_MEMBER = " and bean.threadId in (select m.threadId from {" + AppConstants.ADMIN_MODULE_NAME + '.' +
												AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME +
												"} as m where m.bizCustomer = :" + CUSTOMER + " and m.userId = :" + MEMBER + ')';
	private static final String AND_FROM = " and bean.createdTime >= :" + FROM;
	private static final String AND_TO = " and bean.createdTime <= :" + TO;
	private static final String AND_CONTAINING = " and lower(bean.text) like :" + CONTAINING + ESCAPE_CLAUSE;
	private static final String AND_ID = " and bean.bizId = :" + BIZ_ID;
	// after the last one shown in the order NEWEST_FIRST gives
	private static final String AND_AFTER_IN_NEWEST_FIRST = " and (bean.createdTime < :" + BEFORE +
																" or (bean.createdTime = :" + BEFORE + " and bean.bizId < :" + BEFORE_ID + "))";
	private static final String NEWEST_FIRST = " order by bean.createdTime desc, bean.bizId desc";
	private static final String MEMBER_THREAD_IDS = "select bean.threadId from {" + AppConstants.ADMIN_MODULE_NAME + '.' +
														AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME +
														"} as bean where bean.bizCustomer = :" + CUSTOMER + " and bean.userId = :" + MEMBER;

	/** The archive's order, newest first, by the converter's sort fields. */
	private static final Sort ARCHIVE_NEWEST_FIRST = new Sort(new SortField(DocumentConverter.toSortBinding(CREATED_TIME), SortField.Type.STRING, true),
																new SortField(DocumentConverter.toSortBinding(Bean.DOCUMENT_ID), SortField.Type.STRING, true));

	/**
	 * Newest first, as both stores order rows. Bean ids are lower-case UUIDs, so their natural order is the database's
	 * and Lucene's byte order.
	 */
	private static final Comparator<MessageRow> NEWEST_FIRST_ORDER = Comparator.comparing(MessageRow::createdTime)
																				.thenComparing(MessageRow::bizId)
																				.reversed();

	/**
	 * The margin, in days, taken off the archive's retention, as the servers that create, export, delete and read a
	 * message may not agree on the time.
	 */
	private static final int CLOCK_MARGIN_DAYS = 1;

	/**
	 * Creates the store, which holds no state, so making one costs nothing.
	 */
	DefaultMessageStore() {
		// no state
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>The archive is not searched when none is configured for {@code admin.Message}, nor when the database filled the
	 * page ({@code limit} rows) and the last of those rows was created less than {@code retainDeletedDocumentsDays - 1}
	 * days ago. The archive job deletes a row no sooner than
	 * {@code retainDeletedDocumentsDays} after it exported it, and exports it after it is created, so a row that is only
	 * in the archive is older than the retention, and so older than every row of the page, whatever order rows were
	 * exported and deleted in. The day less is a margin for servers whose clocks, time zones included, are less than a
	 * day apart. A retention of one day or less leaves nothing inside the margin, so the archive is then always searched.
	 *
	 * <p>Limits: a row inside the retention that the database lost in another way is not shown on a page that the
	 * database fills, until it is older than the retention less the margin. That is so when the database was restored
	 * from an older backup, when the retention was raised after rows had been deleted, and when rows are deleted sooner
	 * by a second {@code archive.documents} entry for {@code admin.Message}, or by another node, with a shorter retention.
	 *
	 * <p>Cost: one query of at most {@code limit} rows and, with an archive that may hold a row of the page, one Lucene
	 * search of at most {@code limit} hits, each read from its archive file (through the archive's cache).
	 */
	@Override
	public @Nonnull List<MessageRow> page(@Nonnull String customerName,
											@Nonnull String threadId,
											@Nullable Timestamp before,
											@Nullable String beforeId,
											int limit) {
		checkPage(before, beforeId, limit, Integer.MAX_VALUE);
		List<MessageRow> stored = elevated(p -> {
			BizQL query = p.newBizQL(MESSAGES + AND_THREAD + after(before) + NEWEST_FIRST)
							.putParameter(CUSTOMER, customerName)
							.putParameter(THREAD_ID, threadId);
			return rows(after(query, before, beforeId).setMaxResults(limit).beanResults());
		});
		ArchiveDocConfig docConfig = archive();
		if ((docConfig == null) ||
				((stored.size() == limit) && isTooRecentForArchiveAlone(docConfig, stored.get(limit - 1).createdTime()))) {
			return stored;
		}

		LuceneFilter filter = archiveFilter(customerName, before, beforeId, stored);
		filter.addEquals(THREAD_ID, threadId);
		return merge(stored, archived(docConfig, filter, limit), limit);
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Text is matched ignoring case, by the database's {@code lower} and the archive's lower-cased terms. A member
	 * criterion is resolved to the ids of the member's threads first; a member of no thread matches nothing.
	 *
	 * <p>Cost: one query of at most {@code limit} rows, one more for a member criterion and, with an archive, always one
	 * Lucene search of at most {@code limit} hits, each read as {@link #page}'s are. The database's "contains" is a
	 * {@code like} that no index serves, and the archive's a wildcard scan of whole-message terms.
	 */
	@Override
	public @Nonnull List<MessageRow> search(@Nonnull String customerName,
											@Nonnull MessageAuditService.Criteria criteria,
											@Nullable Timestamp before,
											@Nullable String beforeId,
											int limit) {
		checkPage(before, beforeId, limit, Integer.MAX_VALUE);
		String containing = criteria.containing();
		String memberUserId = criteria.memberUserId();
		List<String> memberThreadIds = null;
		if (memberUserId != null) {
			memberThreadIds = elevated(p -> p.newBizQL(MEMBER_THREAD_IDS)
												.putParameter(CUSTOMER, customerName)
												.putParameter(MEMBER, memberUserId)
												.scalarResults(String.class));
			if (memberThreadIds.isEmpty()) {
				return new ArrayList<>(0);
			}
		}

		StringBuilder bizQL = new StringBuilder(512).append(MESSAGES);
		Map<String, Object> parameters = new HashMap<>(16);
		parameters.put(CUSTOMER, customerName);
		criterion(bizQL, parameters, AND_AUTHOR, AUTHOR_USER_ID, criteria.authorUserId());
		criterion(bizQL, parameters, AND_MEMBER, MEMBER, memberUserId);
		criterion(bizQL, parameters, AND_THREAD, THREAD_ID, criteria.threadId());
		criterion(bizQL, parameters, AND_FROM, FROM, criteria.from());
		criterion(bizQL, parameters, AND_TO, TO, criteria.to());
		criterion(bizQL, parameters, AND_CONTAINING, CONTAINING, (containing == null) ? null : likeContaining(containing));
		bizQL.append(after(before)).append(NEWEST_FIRST);
		List<MessageRow> stored = elevated(p -> {
			BizQL query = p.newBizQL(bizQL.toString());
			for (Map.Entry<String, Object> parameter : parameters.entrySet()) {
				query.putParameter(parameter.getKey(), parameter.getValue());
			}
			return rows(after(query, before, beforeId).setMaxResults(limit).beanResults());
		});
		ArchiveDocConfig docConfig = archive();
		if (docConfig == null) {
			return stored;
		}

		LuceneFilter filter = archiveFilter(customerName, before, beforeId, stored);
		String authorUserId = criteria.authorUserId();
		if (authorUserId != null) {
			filter.addEquals(AUTHOR_USER_ID, authorUserId);
		}
		if (memberThreadIds != null) {
			filter.addIn(THREAD_ID, memberThreadIds.toArray());
		}
		String threadId = criteria.threadId();
		if (threadId != null) {
			filter.addEquals(THREAD_ID, threadId);
		}
		Timestamp from = criteria.from();
		if (from != null) {
			filter.addGreaterThanOrEqualTo(CREATED_TIME, from);
		}
		Timestamp to = criteria.to();
		if (to != null) {
			filter.addLessThanOrEqualTo(CREATED_TIME, to);
		}
		if (containing != null) {
			filter.addContains(TEXT, containing);
		}
		return merge(stored, archived(docConfig, filter, limit), limit);
	}

	/**
	 * Finds one of a customer's messages by its id, for an edit or a delete: in the database, or failing that in the
	 * archive, where only the author's own messages in threads they are a member of are looked for, as nobody else may
	 * change a message, so that the archive is never searched for a message the user could not act on. The caller then
	 * checks that the user may reach the message's thread and is its author.
	 *
	 * <p>Cost: one query and, when the row is not in the database and there is an archive, one query of the author's
	 * memberships and a Lucene search of one hit.
	 *
	 * @param customerName	The customer whose message to find.
	 * @param messageId	The message's bizId.
	 * @param authorUserId	The user who asks, whose own messages alone are looked for in the archive.
	 * @return	The message, with no deletion overlay, or {@code null} when there is no such message to act on.
	 */
	static @Nullable MessageRow find(@Nonnull String customerName, @Nonnull String messageId, @Nonnull String authorUserId) {
		Message stored = elevated(p -> p.newBizQL(MESSAGES + AND_ID)
											.putParameter(CUSTOMER, customerName)
											.putParameter(BIZ_ID, messageId)
											.beanResult());
		if (stored != null) {
			return row(stored, stored.getArchiveTimestamp() != null);
		}
		ArchiveDocConfig docConfig = archive();
		if (docConfig == null) {
			return null;
		}
		List<String> threadIds = elevated(p -> p.newBizQL(MEMBER_THREAD_IDS)
												.putParameter(CUSTOMER, customerName)
												.putParameter(MEMBER, authorUserId)
												.scalarResults(String.class));
		if (threadIds.isEmpty()) {
			return null;
		}
		LuceneFilter filter = new LuceneFilter();
		filter.addEquals(Bean.CUSTOMER_NAME, customerName);
		filter.addEquals(Bean.DOCUMENT_ID, messageId);
		filter.addEquals(AUTHOR_USER_ID, authorUserId);
		filter.addIn(THREAD_ID, threadIds.toArray());
		List<MessageRow> archived = archived(docConfig, filter, 1);
		return archived.isEmpty() ? null : archived.get(0);
	}

	/**
	 * Makes a {@code like} pattern that matches text containing a value, ignoring case, for a condition that ends with
	 * {@link #ESCAPE_CLAUSE}.
	 *
	 * @param value	The value.
	 * @return	The pattern: the value lower-cased, with {@code %}, {@code _} and {@link #LIKE_ESCAPE} escaped by
	 * 			{@link #LIKE_ESCAPE}, between {@code %}s.
	 */
	static @Nonnull String likeContaining(@Nonnull String value) {
		String lower = value.toLowerCase(Locale.ROOT);
		int length = lower.length();
		StringBuilder result = new StringBuilder(length + 8).append('%');
		for (int i = 0; i < length; i++) {
			char c = lower.charAt(i);
			if ((c == '%') || (c == '_') || (c == LIKE_ESCAPE)) {
				result.append(LIKE_ESCAPE);
			}
			result.append(c);
		}
		return result.append('%').toString();
	}

	/**
	 * Applies a function to the calling thread's persistence with customer-wide document permission scopes, which are
	 * reset afterwards.
	 *
	 * @param <R>	The function's result type.
	 * @param work	The work, whose queries restrict themselves to the customer.
	 * @return	The function's result.
	 */
	private static <R> R elevated(@Nonnull Function<Persistence, R> work) {
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, work);
	}

	/**
	 * Checks the arguments of a page, for the store's reads and the cockpit's calls. Package-private, for
	 * {@link DefaultCockpitMessages}.
	 *
	 * @param before	The time of the last item shown, or {@code null}.
	 * @param beforeId	The id of the last item shown, or {@code null}.
	 * @param limit	The most items to return.
	 * @param maxLimit	The most items a page may hold.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given, or {@code limit}
	 * 			is not 1 to {@code maxLimit}.
	 */
	static void checkPage(@Nullable Timestamp before, @Nullable String beforeId, int limit, int maxLimit) {
		if ((before == null) != (beforeId == null)) {
			throw new IllegalArgumentException("A page continues from both the time and the id of the last item shown");
		}
		if (limit < 1) {
			throw new IllegalArgumentException("A page holds at least one item, not " + limit);
		}
		if (limit > maxLimit) {
			throw new IllegalArgumentException("A page holds at most " + maxLimit + " items, not " + limit);
		}
	}

	/**
	 * Adds a criterion's condition and parameter when the criterion is given.
	 *
	 * @param bizQL	The query being built.
	 * @param parameters	The query's parameters.
	 * @param condition	The condition, which names the parameter.
	 * @param name	The parameter's name.
	 * @param value	The criterion, or {@code null} when it is not given.
	 */
	private static void criterion(@Nonnull StringBuilder bizQL,
									@Nonnull Map<String, Object> parameters,
									@Nonnull String condition,
									@Nonnull String name,
									@Nullable Object value) {
		if (value != null) {
			bizQL.append(condition);
			parameters.put(name, value);
		}
	}

	/**
	 * Returns the condition that a page continues after the last row shown.
	 *
	 * @param before	The created time of the last row shown, or {@code null} for the newest page.
	 * @return	The condition, or nothing for the newest page.
	 */
	private static @Nonnull String after(@Nullable Timestamp before) {
		return (before == null) ? "" : AND_AFTER_IN_NEWEST_FIRST;
	}

	/**
	 * Binds the parameters of {@link #after(Timestamp)}'s condition.
	 *
	 * @param query	The query.
	 * @param before	The created time of the last row shown, or {@code null}.
	 * @param beforeId	The bizId of the last row shown, or {@code null}.
	 * @return	The query.
	 */
	private static @Nonnull BizQL after(@Nonnull BizQL query, @Nullable Timestamp before, @Nullable String beforeId) {
		if ((before != null) && (beforeId != null)) {
			// lower case, as the archive's terms are, so both stores continue after the same row
			query.putParameter(BEFORE, before).putParameter(BEFORE_ID, beforeId.toLowerCase(Locale.ROOT));
		}
		return query;
	}

	/**
	 * Starts the archive's filter: the customer, after the last row shown, and none of the rows the database gave.
	 *
	 * @param customerName	The customer.
	 * @param before	The created time of the last row shown, or {@code null}.
	 * @param beforeId	The bizId of the last row shown, or {@code null}.
	 * @param stored	The rows the database gave, which the archive need not give again.
	 * @return	The filter, to add the read's own conditions to.
	 */
	private static @Nonnull LuceneFilter archiveFilter(@Nonnull String customerName,
														@Nullable Timestamp before,
														@Nullable String beforeId,
														@Nonnull List<MessageRow> stored) {
		LuceneFilter result = new LuceneFilter();
		result.addEquals(Bean.CUSTOMER_NAME, customerName);
		if ((before != null) && (beforeId != null)) {
			// addOr ORs with every clause already added, so the keyset condition is a filter of its own
			LuceneFilter older = new LuceneFilter();
			older.addLessThan(CREATED_TIME, before);
			LuceneFilter sameTime = new LuceneFilter();
			sameTime.addEquals(CREATED_TIME, before);
			sameTime.addLessThan(Bean.DOCUMENT_ID, beforeId);
			older.addOr(sameTime);
			result.addAnd(older);
		}
		int size = stored.size();
		if (size > 0) {
			Object[] ids = new Object[size];
			for (int i = 0; i < size; i++) {
				ids[i] = stored.get(i).bizId();
			}
			result.addNotIn(Bean.DOCUMENT_ID, ids);
		}
		return result;
	}

	/**
	 * Returns the archive of {@code admin.Message}.
	 *
	 * @return	Its configuration, or {@code null} when none is configured.
	 */
	private static @Nullable ArchiveDocConfig archive() {
		return Util.getArchiveConfig()
					.findArchiveDocConfig(AppConstants.ADMIN_MODULE_NAME, AppConstants.MESSAGE_DOCUMENT_NAME)
					.orElse(null);
	}

	/**
	 * Tells whether a message created at a time, or later, is too recent to be in the archive alone, for the reason that
	 * {@link #page(String, String, Timestamp, String, int)} gives.
	 *
	 * @param docConfig	The archive's configuration.
	 * @param createdTime	The time.
	 * @return	{@code true} when the retention is longer than {@link #CLOCK_MARGIN_DAYS} and the time is less than the
	 * 			retention less that margin ago.
	 */
	private static boolean isTooRecentForArchiveAlone(@Nonnull ArchiveDocConfig docConfig, @Nonnull Timestamp createdTime) {
		int retainedDays = docConfig.retainDeletedDocumentsDays();
		return (retainedDays > CLOCK_MARGIN_DAYS) &&
				(createdTime.getTime() > (System.currentTimeMillis() - TimeUnit.DAYS.toMillis((long) retainedDays - CLOCK_MARGIN_DAYS)));
	}

	/**
	 * Searches the archive of {@code admin.Message}, newest first.
	 *
	 * @param docConfig	The archive's configuration.
	 * @param filter	The filter, which names the customer.
	 * @param limit	The most rows to return.
	 * @return	A new mutable list of the rows, marked archived; empty when the archive has no index yet.
	 */
	private static @Nonnull List<MessageRow> archived(@Nonnull ArchiveDocConfig docConfig, @Nonnull LuceneFilter filter, int limit) {
		List<Message> messages = ArchiveRetriever.getInstance().retrieveAll(docConfig, filter, ARCHIVE_NEWEST_FIRST, limit);
		List<MessageRow> result = new ArrayList<>(messages.size());
		for (Message message : messages) {
			result.add(row(message, true));
		}
		return result;
	}

	/**
	 * Converts database rows.
	 *
	 * @param messages	The rows.
	 * @return	A new mutable list of them, in their order.
	 */
	private static @Nonnull List<MessageRow> rows(@Nonnull List<Message> messages) {
		List<MessageRow> result = new ArrayList<>(messages.size());
		for (Message message : messages) {
			result.add(row(message, message.getArchiveTimestamp() != null));
		}
		return result;
	}

	/**
	 * Converts a message, from either store.
	 *
	 * @param message	The message.
	 * @param archived	Whether it has been exported to the archive.
	 * @return	The row, with no deletion overlay.
	 */
	@SuppressWarnings("null") // the document makes the thread, the author, the text and the created time required
	private static @Nonnull MessageRow row(@Nonnull Message message, boolean archived) {
		return new MessageRow(message.getBizId(),
								message.getThreadId(),
								message.getAuthorUserId(),
								message.getAuthorName(),
								message.getText(),
								message.getMentionedUserIds(),
								message.getAboutModuleName(),
								message.getAboutDocumentName(),
								message.getAboutBizId(),
								message.getAboutBizKey(),
								message.getCreatedTime(),
								message.getEditedTime(),
								archived,
								null,
								null,
								null);
	}

	/**
	 * Takes the newest rows of the union of both stores' rows.
	 *
	 * @param stored	The database's rows, newest first.
	 * @param archived	The archive's rows, none of which the database gave (the archive's filter left them out).
	 * @param limit	The most rows to return.
	 * @return	A new mutable list of at most {@code limit} rows, newest first.
	 */
	private static @Nonnull List<MessageRow> merge(@Nonnull List<MessageRow> stored, @Nonnull List<MessageRow> archived, int limit) {
		if (archived.isEmpty()) {
			return stored;
		}
		List<MessageRow> result = new ArrayList<>(stored.size() + archived.size());
		result.addAll(stored);
		result.addAll(archived);
		result.sort(NEWEST_FIRST_ORDER);
		return (result.size() > limit) ? new ArrayList<>(result.subList(0, limit)) : result;
	}
}
