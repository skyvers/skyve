package org.skyve.impl.cockpit;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Consumer;
import java.util.function.Function;

import org.skyve.CORE;
import org.skyve.cockpit.Cockpit;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Message;
import org.skyve.domain.app.admin.MessageDeletion;
import org.skyve.domain.app.admin.MessageThread;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.domain.app.admin.MessageThreadMember;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.BizQL;
import org.skyve.persistence.Persistence;
import org.skyve.util.PushMessage;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's {@link CockpitMessages}, which {@link DefaultCockpit#messages()} returns: threads, members, messages and the
 * user directory, stored as {@code admin.MessageThread}, {@code admin.MessageThreadMember}, {@code admin.Message} and
 * {@code admin.MessageDeletion} rows, with each message's notifications as {@code admin.Notification} rows.
 *
 * <p>Every query is BizQL whose {@code where} names the user's customer, and the user's membership or the thread
 * wherever it reads by id, run with customer-wide document permission scopes as no role has privileges on the
 * documents. A record thread's record is the one exception: it is retrieved and the user is asked
 * {@link User#canReadBean}, as opening its edit view would.
 *
 * <p>A thread's row is changed only by single update statements (its last message time, its record's state, its
 * owner), never by saving the bean, so that two requests changing one thread at once neither lose a change nor fail
 * each other's version check; a membership's counter and settings likewise. The thread beans read are detached from
 * the session at once, so that the answer can show the values those statements wrote. Creating a direct thread, a
 * record thread or a membership is kept single by the documents' unique constraints, which make a concurrent second
 * insert wait for the first and then fail (see {@link CockpitMessages}).
 *
 * <p>The refusals' texts are {@code cockpit.server.*} i18n keys, in the language of the thread persistence's user.
 *
 * <p>Thread-safe: holds no mutable state.
 */
class DefaultCockpitMessages implements CockpitMessages {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultCockpitMessages.class);

	// The i18n keys of the refusals (plan_c2 "The /cockpit calls")
	private static final String NO_SUCH_THREAD = "cockpit.server.noSuchThread";
	private static final String NO_SUCH_MESSAGE = "cockpit.server.noSuchMessage";
	private static final String MESSAGE_BLANK = "cockpit.server.messageBlank";
	private static final String MESSAGE_TOO_LONG = "cockpit.server.messageTooLong";
	private static final String ONE_TARGET = "cockpit.server.oneTarget";
	private static final String CHANNEL_TITLE = "cockpit.server.channelTitle";
	private static final String CANNOT_ADD = "cockpit.server.cannotAdd";
	private static final String NOT_AUTHOR = "cockpit.server.notAuthor";
	private static final String NOT_OWNER = "cockpit.server.notOwner";
	private static final String WINDOW_CLOSED = "cockpit.server.windowClosed";
	private static final String CHANNEL_FULL = "cockpit.server.channelFull";
	private static final String OWNER_CANNOT_LEAVE = "cockpit.server.ownerCannotLeave";
	private static final String BAD_REQUEST = "cockpit.server.badRequest";

	// The reasons a mention is dropped, and a directory entry cannot be mentioned
	private static final String NOT_MEMBER = "not_member";
	private static final String CANNOT_READ = "cannot_read";
	private static final String DIRECT = "direct";
	private static final String LIMIT = "limit";
	private static final String INELIGIBLE = "ineligible";

	// The keys of the answers' shapes
	private static final String ID = "id";
	private static final String NAME = "name";
	private static final String ITEMS = "items";
	private static final String MORE = "more";
	private static final String OWNER = "owner";
	private static final String MODULE = "module";
	private static final String DOCUMENT = "document";
	private static final String BIZ_KEY = "bizKey";
	private static final String THREAD = "thread";
	private static final String ABOUT = "about";
	private static final String DELETED = "deleted";

	/** The length of {@code aboutBizKey} in {@code admin.MessageThread} and {@code admin.Message}. */
	private static final int ABOUT_BIZ_KEY_LENGTH = 1024;
	/** The length of {@code authorName} in {@code admin.Message} and {@code deletedByName} in {@code admin.MessageDeletion}. */
	private static final int NAME_LENGTH = 200;
	/** Joins the two user ids of a direct thread's key, and the ids of a message's mentions. */
	private static final char KEY_SEPARATOR = ':';
	private static final char ID_SEPARATOR = ',';
	/** The column of the user's embedded digest preference (the {@code cockpit} association, prefix {@code cockpit}). */
	private static final String DIGEST_COLUMN = "cockpit_digest";

	// Query parameters
	private static final String CUSTOMER = "customer";
	private static final String USER_ID = "userId";
	private static final String THREAD_ID = "threadId";
	private static final String BIZ_ID = "bizId";
	private static final String IDS = "ids";
	private static final String TIME = "time";
	private static final String VALUE = "value";
	private static final String BEFORE = "before";
	private static final String BEFORE_ID = "beforeId";
	private static final String Q = "q";
	private static final String CHANNEL = "channel";
	private static final String RECORD = "record";
	private static final String ROLES = "roles";
	private static final String PUBLIC_USER_NAME = "publicUserName";
	private static final String DATA_GROUP_ID = "dataGroupId";
	private static final String MODULE_NAME = "moduleName";
	private static final String DOCUMENT_NAME = "documentName";
	private static final String AUTHOR = "author";
	private static final String CREATED = "created";

	private static final String ADMIN = "{" + AppConstants.ADMIN_MODULE_NAME + '.';
	private static final String AS_BEAN = "} as bean";
	private static final String SELECT_BEAN = "select bean from ";
	private static final String FROM = " from ";
	private static final String UPDATE = "update ";
	private static final String DELETE = "delete from ";
	private static final String LIKE_Q = ") like :" + Q;
	private static final String AND_NOT_USER = " and bean.userId <> :";
	private static final String THREADS = ADMIN + AppConstants.MESSAGE_THREAD_DOCUMENT_NAME + AS_BEAN;
	private static final String MEMBERS = ADMIN + AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME + AS_BEAN;
	private static final String MESSAGES = ADMIN + AppConstants.MESSAGE_DOCUMENT_NAME + AS_BEAN;
	private static final String DELETIONS = ADMIN + AppConstants.MESSAGE_DELETION_DOCUMENT_NAME + AS_BEAN;
	private static final String NOTIFICATIONS = ADMIN + AppConstants.NOTIFICATION_DOCUMENT_NAME + AS_BEAN;
	private static final String USERS = ADMIN + AppConstants.USER_DOCUMENT_NAME + AS_BEAN + " inner join bean." +
											AppConstants.CONTACT_ATTRIBUTE_NAME + " as contact";
	private static final String WHERE_CUSTOMER = " where bean.bizCustomer = :" + CUSTOMER;
	private static final String AND_ID = " and bean.bizId = :" + BIZ_ID;
	private static final String AND_THREAD = " and bean.threadId = :" + THREAD_ID;
	private static final String AND_USER = " and bean.userId = :" + USER_ID;
	private static final String AND_THREADS = " and bean.threadId in (:" + IDS + ')';

	private static final String SELECT_THREAD = SELECT_BEAN + THREADS + WHERE_CUSTOMER + AND_ID;
	private static final String SELECT_DIRECT_THREAD = SELECT_BEAN + THREADS + WHERE_CUSTOMER + " and bean.directKey = :" + VALUE;
	private static final String SELECT_RECORD_THREAD = SELECT_BEAN + THREADS + WHERE_CUSTOMER + " and bean.kind = :" + RECORD +
														" and bean.aboutModuleName = :" + MODULE_NAME + " and bean.aboutDocumentName = :" +
														DOCUMENT_NAME + " and bean.aboutBizId = :" + BIZ_ID;
	// the user's threads, with a message, or a channel (plan "The /cockpit calls"): a record thread always, as only a
	// post makes one; a direct thread whose only messages were posted in the second it was made, and since exported and
	// deleted from the database, no longer shows
	private static final String SELECT_THREADS = SELECT_BEAN + THREADS + WHERE_CUSTOMER +
													" and exists (select m.bizId from " + ADMIN + AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME +
													"} as m where m.bizCustomer = :" + CUSTOMER + " and m.threadId = bean.bizId and m.userId = :" +
													USER_ID + ") and (bean.kind = :" + CHANNEL + " or bean.kind = :" + RECORD +
													" or bean.lastMessageTime > bean.createdTime" +
													" or exists (select x.bizId from " + ADMIN + AppConstants.MESSAGE_DOCUMENT_NAME +
													"} as x where x.bizCustomer = :" + CUSTOMER + " and x.threadId = bean.bizId))";
	private static final String AND_NAME_CONTAINS = " and (lower(bean.title" + LIKE_Q + DefaultMessageStore.ESCAPE_CLAUSE +
														" or lower(bean.aboutBizKey" + LIKE_Q + DefaultMessageStore.ESCAPE_CLAUSE +
														" or exists (select o.bizId from " + ADMIN + AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME +
														"} as o, " + ADMIN + AppConstants.USER_DOCUMENT_NAME + "} as u inner join u." +
														AppConstants.CONTACT_ATTRIBUTE_NAME + " as c where bean.directKey is not null" +
														" and o.bizCustomer = :" + CUSTOMER + " and o.threadId = bean.bizId and o.userId <> :" +
														USER_ID + " and u.bizCustomer = :" + CUSTOMER + " and u.bizId = o.userId and lower(c." +
														AppConstants.NAME_ATTRIBUTE_NAME + LIKE_Q + DefaultMessageStore.ESCAPE_CLAUSE + "))";
	private static final String AND_LAST_AFTER = " and (bean.lastMessageTime < :" + BEFORE + " or (bean.lastMessageTime = :" + BEFORE +
													" and bean.bizId < :" + BEFORE_ID + "))";
	private static final String LAST_FIRST = " order by bean.lastMessageTime desc, bean.bizId desc";
	private static final String UPDATE_THREADS = UPDATE + THREADS + " set bean.";
	private static final String SET_LAST_MESSAGE_TIME = UPDATE_THREADS + "lastMessageTime = :" + TIME + WHERE_CUSTOMER + AND_ID +
														" and bean.lastMessageTime < :" + TIME;
	private static final String SET_RECORD_STATE = UPDATE_THREADS + "aboutDeleted = :" + VALUE + ", bean.aboutBizKey = :" + BIZ_KEY +
													WHERE_CUSTOMER + AND_ID;
	private static final String SET_OWNER = UPDATE_THREADS + "ownerUserId = :" + USER_ID + WHERE_CUSTOMER + AND_ID;

	private static final String SELECT_MEMBERSHIP = "select bean.unreadCount, bean.muted, bean.notifyAll, bean.lastReadTime from " + MEMBERS +
														WHERE_CUSTOMER + AND_THREAD + AND_USER;
	private static final String SELECT_MEMBERSHIPS = "select bean.threadId, bean.unreadCount, bean.muted, bean.notifyAll, bean.lastReadTime from " +
														MEMBERS + WHERE_CUSTOMER + AND_USER + AND_THREADS;
	private static final String SELECT_MEMBERS = "select bean.userId, bean.muted, bean.notifyAll from " + MEMBERS + WHERE_CUSTOMER + AND_THREAD;
	private static final String COUNT_MEMBERS = "select bean.threadId, count(bean) from " + MEMBERS + WHERE_CUSTOMER + AND_THREADS +
													" group by bean.threadId";
	private static final String SELECT_OTHER_MEMBERS = "select bean.threadId, bean.userId from " + MEMBERS + WHERE_CUSTOMER + AND_THREADS +
														AND_NOT_USER + USER_ID;
	// the user's unread counters with their threads' kind and record, joined, so that no list of ids is sent
	private static final String SELECT_UNREAD = "select bean.unreadCount, t.kind, t.aboutModuleName, t.aboutDocumentName, t.aboutBizId from " +
												MEMBERS + ", " + ADMIN + AppConstants.MESSAGE_THREAD_DOCUMENT_NAME + "} as t" + WHERE_CUSTOMER + AND_USER +
												" and (bean.muted is null or bean.muted = false) and bean.unreadCount > 0" +
												" and t.bizCustomer = :" + CUSTOMER + " and t.bizId = bean.threadId";
	private static final String UPDATE_MEMBERS = UPDATE + MEMBERS + " set bean.";
	private static final String MARK_MEMBER_READ = UPDATE_MEMBERS + "lastReadTime = :" + TIME + ", bean.unreadCount = 0" +
													WHERE_CUSTOMER + AND_THREAD + AND_USER;
	private static final String COUNT_UNREAD_FOR_OTHERS = UPDATE_MEMBERS + "unreadCount = bean.unreadCount + 1" + WHERE_CUSTOMER +
															AND_THREAD + AND_NOT_USER + AUTHOR;
	// a message that is gone was unread, and counted, for the members who had not read up to it: one created after
	// their last read time, the one rule of unread (members start a second before they were made, so a message of
	// that second is unread for them); the counter never goes below 0
	private static final String UNCOUNT_UNREAD = UPDATE_MEMBERS + "unreadCount = bean.unreadCount - 1" + WHERE_CUSTOMER + AND_THREAD +
													AND_NOT_USER + AUTHOR + " and bean.unreadCount > 0" +
													" and (bean.lastReadTime is null or bean.lastReadTime < :" + CREATED + ')';
	private static final String SET_MUTED = UPDATE_MEMBERS + "muted = :" + VALUE + WHERE_CUSTOMER + AND_THREAD + AND_USER;
	private static final String SET_NOTIFY_ALL = UPDATE_MEMBERS + "notifyAll = :" + VALUE + WHERE_CUSTOMER + AND_THREAD + AND_USER;
	private static final String DELETE_MEMBER = DELETE + MEMBERS + WHERE_CUSTOMER + AND_THREAD + AND_USER;

	private static final String SELECT_MESSAGE = SELECT_BEAN + MESSAGES + WHERE_CUSTOMER + AND_ID;
	private static final String SELECT_DELETED_IDS = "select bean.messageId from " + DELETIONS + WHERE_CUSTOMER + " and bean.messageId in (:" + IDS + ')';
	private static final String COUNT_DELETIONS = "select count(bean) from " + DELETIONS + WHERE_CUSTOMER + " and bean.messageId = :" + BIZ_ID;

	private static final String AND_MESSAGE_NOTIFICATIONS = " and bean.linkMessageId = :" + BIZ_ID;
	private static final String SELECT_MESSAGE_RECIPIENTS = "select bean.recipientUserId from " + NOTIFICATIONS + WHERE_CUSTOMER + AND_MESSAGE_NOTIFICATIONS;
	private static final String SET_EXCERPTS = UPDATE + NOTIFICATIONS + " set bean.text = :" + VALUE + WHERE_CUSTOMER + AND_MESSAGE_NOTIFICATIONS;
	private static final String DELETE_MESSAGE_NOTIFICATIONS = DELETE + NOTIFICATIONS + WHERE_CUSTOMER + AND_MESSAGE_NOTIFICATIONS;
	private static final String AND_THREAD_NOTIFICATIONS_OF_USER = " and bean.recipientUserId = :" + USER_ID + " and bean.linkThreadId = :" + THREAD_ID;
	private static final String MARK_THREAD_NOTIFICATIONS_READ = UPDATE + NOTIFICATIONS + " set bean.readTime = :" + TIME + WHERE_CUSTOMER +
																	AND_THREAD_NOTIFICATIONS_OF_USER + " and bean.readTime is null";
	private static final String DELETE_THREAD_NOTIFICATIONS = DELETE + NOTIFICATIONS + WHERE_CUSTOMER + AND_THREAD_NOTIFICATIONS_OF_USER;

	private static final String SELECT_NAMES = "select bean.bizId, contact." + AppConstants.NAME_ATTRIBUTE_NAME + FROM + USERS +
												WHERE_CUSTOMER + " and bean.bizId in (:" + IDS + ')';
	// the directory (plan "The user directory and mentions"): eligible recipients, the role tested in the query so
	// that the limit counts only people who qualify
	private static final String SELECT_DIRECTORY = "select bean.bizId, contact." + AppConstants.NAME_ATTRIBUTE_NAME + FROM + USERS +
													WHERE_CUSTOMER + " and (bean.inactive is null or bean.inactive = false)" +
													" and bean.bizId <> :" + USER_ID +
													" and (lower(contact." + AppConstants.NAME_ATTRIBUTE_NAME + LIKE_Q + DefaultMessageStore.ESCAPE_CLAUSE +
													" or lower(bean." + AppConstants.USER_NAME_ATTRIBUTE_NAME + LIKE_Q + DefaultMessageStore.ESCAPE_CLAUSE + ')' +
													" and (exists (select r.bizId from " + ADMIN + AppConstants.USER_ROLE_DOCUMENT_NAME +
													"} as r where r.parent.bizId = bean.bizId and r." + AppConstants.ROLE_NAME_ATTRIBUTE_NAME + " in (:" + ROLES + "))" +
													" or exists (select gr.bizId from " + ADMIN + AppConstants.USER_DOCUMENT_NAME + "} as u inner join u." +
													AppConstants.GROUPS_ATTRIBUTE_NAME + " as g inner join g." + AppConstants.ROLES_ATTRIBUTE_NAME +
													" as gr where u.bizId = bean.bizId and gr." + AppConstants.ROLE_NAME_ATTRIBUTE_NAME + " in (:" + ROLES + ")))";
	private static final String AND_NOT_PUBLIC_USER = " and bean." + AppConstants.USER_NAME_ATTRIBUTE_NAME + " <> :" + PUBLIC_USER_NAME;
	private static final String AND_DATA_GROUP = " and bean.dataGroup.bizId = :" + DATA_GROUP_ID;
	private static final String BY_NAME = " order by contact." + AppConstants.NAME_ATTRIBUTE_NAME + ", bean.bizId";

	/** The merged read. */
	private final MessageStore store = new DefaultMessageStore();

	/**
	 * A user's membership of a thread, as its row holds it.
	 *
	 * @param unread	The unread counter.
	 * @param muted	Whether the thread is muted.
	 * @param everyMessage	Whether every message notifies the member ({@code notifyAll}).
	 * @param lastReadTime	When the member last read the thread, or {@code null}.
	 */
	private record Membership(int unread, boolean muted, boolean everyMessage, @Nullable Timestamp lastReadTime) {
		// the values only
	}

	/**
	 * What a user may do with a thread they reach: a member, or a reader of a record thread.
	 *
	 * @param thread	The thread, detached from the session, with its record's state as just found.
	 * @param membership	The user's membership, or {@code null} for a reader of a record thread who has not joined.
	 * @param target	The record of a record thread, or {@code null} for other threads and a record that is gone.
	 */
	private record Access(@Nonnull MessageThread thread, @Nullable Membership membership, @Nullable Bean target) {
		// the values only
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>A record thread whose record the user can no longer read is left out, as the thread is (its next post also
	 * zeroes the counter); one whose record is gone is counted, as its members still read it.
	 *
	 * <p>Cost: one query of the user's unread memberships, joined to their threads; a retrieve of the record of each
	 * unread record thread whose document the user reads only in data group or user scope, or cannot read.
	 */
	@Override
	public long countUnreadMessages(@Nonnull User user) {
		Persistence p = CORE.getPersistence();
		long result = 0L;
		for (Object[] row : tuples(forUser(p.newBizQL(SELECT_UNREAD), user))) {
			int unread = ((Number) row[0]).intValue();
			Object kind = row[1];
			boolean isRecord = (kind == Kind.record) || Kind.record.toCode().equals(kind);
			if ((! isRecord) || isReadable(p, user, (String) row[2], (String) row[3], (String) row[4])) {
				result += unread;
			}
		}
		return result;
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>A record thread whose record the user can no longer read is left out, as the thread answers them 404; the
	 * page is filled from the threads after it, so that {@code more} stays right.
	 *
	 * <p>Cost: one query for each {@code limit + 1} threads read (more when threads are left out), a retrieve of the
	 * record of each record thread read, and four queries for the page's names, counts and memberships.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> threads(@Nonnull User user,
																@Nullable String q,
																@Nullable Timestamp before,
																@Nullable String beforeId,
																int limit) {
		checkPage(before, beforeId, limit);
		String search = Util.processStringValue(q);
		Persistence p = CORE.getPersistence();
		// one more than the page tells whether there are more
		List<MessageThread> threads = new ArrayList<>(limit + 1);
		Timestamp after = before;
		String afterId = beforeId;
		boolean exhausted = false;
		while ((threads.size() <= limit) && (! exhausted)) {
			List<MessageThread> read = beans(threadsQuery(p, user, search, after, afterId).setMaxResults(limit + 1));
			exhausted = read.size() <= limit;
			for (MessageThread thread : read) {
				if (isListed(p, user, thread)) {
					threads.add(thread);
				}
			}
			if (! read.isEmpty()) {
				MessageThread last = read.get(read.size() - 1);
				after = last.getLastMessageTime();
				afterId = last.getBizId();
			}
		}
		boolean more = threads.size() > limit;
		if (more) {
			threads = threads.subList(0, limit);
		}
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(ITEMS, threadJsons(p, user, threads, memberships(p, user, ids(threads))));
		result.put(MORE, Boolean.valueOf(more));
		return CockpitResult.answered(result);
	}

	/**
	 * Builds the query of the user's threads after a thread, most recent message first.
	 *
	 * @param p	The persistence.
	 * @param user	The signed-in user.
	 * @param search	The text to match, not blank, or {@code null}.
	 * @param after	The last time of the thread to continue after, or {@code null} for the first.
	 * @param afterId	That thread's id, or {@code null}.
	 * @return	The query.
	 */
	private static @Nonnull BizQL threadsQuery(@Nonnull Persistence p,
												@Nonnull User user,
												@Nullable String search,
												@Nullable Timestamp after,
												@Nullable String afterId) {
		StringBuilder bizQL = new StringBuilder(1024).append(SELECT_THREADS);
		if (search != null) {
			bizQL.append(AND_NAME_CONTAINS);
		}
		if (after != null) {
			bizQL.append(AND_LAST_AFTER);
		}
		BizQL result = forUser(p.newBizQL(bizQL.append(LAST_FIRST).toString()), user)
						.putParameter(CHANNEL, Kind.channel)
						.putParameter(RECORD, Kind.record);
		if (search != null) {
			result.putParameter(Q, DefaultMessageStore.likeContaining(search));
		}
		if (after != null) {
			result.putParameter(BEFORE, after).putParameter(BEFORE_ID, afterId);
		}
		return result;
	}

	/**
	 * Tells whether a thread the user is a member of is listed and counted for them: not a record thread whose record
	 * exists and they can no longer read. The thread's stored record state is not changed.
	 *
	 * @param p	The persistence.
	 * @param user	The signed-in user.
	 * @param thread	The thread.
	 * @return	{@code false} only for a record thread whose record exists and the user cannot read.
	 */
	private static boolean isListed(@Nonnull Persistence p, @Nonnull User user, @Nonnull MessageThread thread) {
		return (thread.getKind() != Kind.record) ||
				isReadable(p, user, thread.getAboutModuleName(), thread.getAboutDocumentName(), thread.getAboutBizId());
	}

	/**
	 * Tells whether a user may read a record thread's record, or the record is gone (which its members still read),
	 * retrieving the record only when the user's permission on its document leaves it open: a user who reads the
	 * document in global or customer scope reads every record of it that their customer has, so nothing is retrieved.
	 *
	 * <p>Cost: nothing more for a document read in global or customer scope; otherwise a retrieve of the record.
	 *
	 * @param p	The persistence.
	 * @param user	The signed-in user.
	 * @param moduleName	The record's module, as the thread stores it, or {@code null}.
	 * @param documentName	The record's document, or {@code null}.
	 * @param bizId	The record's bizId, or {@code null}.
	 * @return	{@code false} only when the record exists and the user cannot read it.
	 */
	private static boolean isReadable(@Nonnull Persistence p,
										@Nonnull User user,
										@Nullable String moduleName,
										@Nullable String documentName,
										@Nullable String bizId) {
		if ((moduleName != null) && (documentName != null) && isReadInWholeCustomer(user, moduleName, documentName)) {
			return true;
		}
		Bean target = retrieveRecord(p, user.getCustomer(), moduleName, documentName, bizId);
		return (target == null) || canRead(user, target);
	}

	/**
	 * Tells whether a user reads a document in global or customer scope, so every record of it in their customer.
	 *
	 * @param user	The user.
	 * @param moduleName	The document's module.
	 * @param documentName	The document's name.
	 * @return	{@code false} for a narrower scope, no read permission, or a module or document the customer lacks.
	 */
	private static boolean isReadInWholeCustomer(@Nonnull User user, @Nonnull String moduleName, @Nonnull String documentName) {
		Customer customer = user.getCustomer();
		try {
			if (! user.canReadDocument(customer.getModule(moduleName).getDocument(customer, documentName))) {
				return false;
			}
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			// a module or document since removed: the record cannot be found, which retrieving shows
			return false;
		}
		DocumentPermissionScope scope = user.getScope(moduleName, documentName);
		return (scope == DocumentPermissionScope.global) || (scope == DocumentPermissionScope.customer);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> thread(@Nonnull User user, @Nonnull String threadId) {
		Persistence p = CORE.getPersistence();
		Access access = access(p, user, threadId);
		return (access == null) ? noSuchThread() : CockpitResult.answered(threadJson(p, user, access));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> recordThread(@Nonnull User user, @Nonnull RecordReference about) {
		Persistence p = CORE.getPersistence();
		Bean target = readableRecord(p, user, about.moduleName(), about.documentName(), about.bizId());
		if (target == null) {
			return noSuchThread();
		}
		MessageThread thread = recordThreadOf(p, user, target);
		Map<String, Object> result = new LinkedHashMap<>(2);
		if (thread == null) {
			result.put(THREAD, null);
		}
		else {
			noteRecord(p, thread, false, shorten(target.getBizKey(), ABOUT_BIZ_KEY_LENGTH));
			result.put(THREAD, threadJson(p, user, new Access(thread, membership(p, user, thread.getBizId()), target)));
		}
		return CockpitResult.answered(result);
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Cost: for each person named, the eligibility check (a query and a read of their roles); one insert for the
	 * thread and one for each member.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> createThread(@Nonnull User user,
																	@Nonnull Kind kind,
																	@Nullable String title,
																	@Nonnull List<String> userIds) {
		Persistence p = CORE.getPersistence();
		if (kind == Kind.direct) {
			return createDirectThread(p, user, userIds);
		}
		if (kind == Kind.channel) {
			return createChannel(p, user, title, userIds);
		}
		return refused(400, BAD_REQUEST);
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Cost: the access check, the merged read of {@code limit + 1} rows, one query for the page's deletions and one
	 * for its names.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> messages(@Nonnull User user,
																@Nonnull String threadId,
																@Nullable Timestamp before,
																@Nullable String beforeId,
																int limit) {
		checkPage(before, beforeId, limit);
		Persistence p = CORE.getPersistence();
		// access first: neither store is read for a thread the user cannot reach
		Access access = access(p, user, threadId);
		if (access == null) {
			return noSuchThread();
		}
		List<MessageRow> rows = store.page(customerName(user), threadId, before, beforeId, limit + 1);
		boolean more = rows.size() > limit;
		if (more) {
			rows = rows.subList(0, limit);
		}
		Membership membership = access.membership();
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(ITEMS, messageJsons(p, user, rows));
		result.put(MORE, Boolean.valueOf(more));
		result.put("readUpTo", (membership == null) ? null : iso(membership.lastReadTime()));
		return CockpitResult.answered(result);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> markRead(@Nonnull User user, @Nonnull String threadId) {
		Persistence p = CORE.getPersistence();
		Access access = access(p, user, threadId);
		if (access == null) {
			return noSuchThread();
		}
		if (access.membership() == null) {
			return CockpitResult.answered(new LinkedHashMap<>());
		}
		Timestamp now = new Timestamp();
		execute(forUser(p.newBizQL(MARK_MEMBER_READ), user).putParameter(THREAD_ID, threadId).putParameter(TIME, now));
		execute(forUser(p.newBizQL(MARK_THREAD_NOTIFICATIONS_READ), user).putParameter(THREAD_ID, threadId).putParameter(TIME, now));
		List<String> me = List.of(user.getId());
		return CockpitResult.answered(new LinkedHashMap<>(), pushes(threadPush(threadId, me), activityPush(me)));
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Side effects: inserts the message (and, for a first post about a record, its thread), makes the author and
	 * each mentioned person a member of a record thread, raises every other member's unread counter, sets the thread's
	 * last message time and the author's last read time, and inserts the notifications of plan decision 30: for a
	 * direct thread the other member, otherwise each mentioned member and each member who asked for every message,
	 * never the author nor a member who muted the thread, and only an eligible recipient.
	 *
	 * <p>Cost: the access or record check; the eligibility check of each distinct person mentioned (bounded by the
	 * body's size), the record check as each person mentioned in a record thread; one query of the members; an insert
	 * per message, membership and notification; and three update statements.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> post(@Nonnull User user,
															@Nullable String threadId,
															@Nullable RecordReference about,
															@Nonnull String text,
															@Nonnull List<String> mentionedUserIds,
															@Nullable RecordReference link) {
		if ((threadId == null) == (about == null)) {
			return refused(400, ONE_TARGET);
		}
		CockpitResult<Map<String, Object>> badText = checkText(text);
		if (badText != null) {
			return badText;
		}
		Persistence p = CORE.getPersistence();
		Access access = (threadId == null) ? recordAccess(p, user, Objects.requireNonNull(about), true) : access(p, user, threadId);
		if (access == null) {
			return noSuchThread();
		}
		return new Post(p, user, access).post(text, mentionedUserIds, link);
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Side effects: saves the message with its new text and edited time, and replaces the text of its notifications
	 * with the new excerpt.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> edit(@Nonnull User user, @Nonnull String messageId, @Nonnull String text) {
		Persistence p = CORE.getPersistence();
		MessageRow row = DefaultMessageStore.find(customerName(user), messageId, user.getId());
		if ((row == null) || (access(p, user, row.threadId()) == null) || isDeleted(p, user, messageId)) {
			return refused(404, NO_SUCH_MESSAGE);
		}
		if (! user.getId().equals(row.authorUserId())) {
			return refused(403, NOT_AUTHOR);
		}
		if (! isInWindow(row)) {
			return refused(409, WINDOW_CLOSED, String.valueOf(MessageLimits.EDIT_WINDOW_MINUTES));
		}
		CockpitResult<Map<String, Object>> badText = checkText(text);
		if (badText != null) {
			return badText;
		}
		Message message = Objects.requireNonNull(bean(p.newBizQL(SELECT_MESSAGE)
													.putParameter(CUSTOMER, customerName(user))
													.putParameter(BIZ_ID, messageId)));
		message.setText(text);
		message.setEditedTime(new Timestamp());
		message = save(message);

		List<String> notified = recipientsOf(p, user, messageId);
		execute(p.newBizQL(SET_EXCERPTS)
			.putParameter(CUSTOMER, customerName(user))
			.putParameter(BIZ_ID, messageId)
			.putParameter(VALUE, DefaultCockpit.shorten(text, MessageLimits.EXCERPT_LENGTH)));
		MessageRow edited = new MessageRow(row.bizId(), row.threadId(), row.authorUserId(), row.authorName(), text,
											row.mentionedUserIds(), row.aboutModuleName(), row.aboutDocumentName(),
											row.aboutBizId(), row.aboutBizKey(), row.createdTime(), message.getEditedTime(),
											false, null, null, null);
		return CockpitResult.answered(messageJsons(p, user, List.of(edited)).get(0),
										pushes(threadPush(row.threadId(), memberIds(p, user, row.threadId())), activityPush(notified)));
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Side effects: deletes the row or inserts an {@code admin.MessageDeletion}, deletes the message's notifications
	 * and lowers the counters of the members who had not read up to it.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> delete(@Nonnull User user, @Nonnull String messageId) {
		Persistence p = CORE.getPersistence();
		MessageRow row = DefaultMessageStore.find(customerName(user), messageId, user.getId());
		if ((row == null) || (access(p, user, row.threadId()) == null)) {
			return refused(404, NO_SUCH_MESSAGE);
		}
		if (! user.getId().equals(row.authorUserId())) {
			return refused(403, NOT_AUTHOR);
		}
		if (isDeleted(p, user, messageId)) {
			// hidden already: nothing more changes
			return CockpitResult.answered(new LinkedHashMap<>());
		}
		if (isInWindow(row)) {
			// never exported, so it never reaches the archive
			Message message = bean(p.newBizQL(SELECT_MESSAGE)
								.putParameter(CUSTOMER, customerName(user))
								.putParameter(BIZ_ID, messageId));
			delete(Objects.requireNonNull(message));
		}
		else {
			// plan decision 8: hidden from every member's read of either store, the content kept for auditors
			MessageDeletion deletion = MessageDeletion.newInstance(user);
			deletion.setMessageId(messageId);
			deletion.setThreadId(row.threadId());
			deletion.setDeletedByUserId(user.getId());
			deletion.setDeletedByName(shorten(nameOf(user), NAME_LENGTH));
			deletion.setDeletedTime(new Timestamp());
			try {
				p.evictCached(save(deletion));
			}
			catch (@SuppressWarnings("unused") UniqueConstraintViolationException e) {
				// another request deleted it at the same moment and committed first: as a second delete, nothing more
				return CockpitResult.answered(new LinkedHashMap<>());
			}
		}
		List<String> notified = recipientsOf(p, user, messageId);
		execute(p.newBizQL(DELETE_MESSAGE_NOTIFICATIONS).putParameter(CUSTOMER, customerName(user)).putParameter(BIZ_ID, messageId));
		execute(p.newBizQL(UNCOUNT_UNREAD)
			.putParameter(CUSTOMER, customerName(user))
			.putParameter(THREAD_ID, row.threadId())
			.putParameter(AUTHOR, user.getId())
			.putParameter(CREATED, row.createdTime()));
		return CockpitResult.answered(new LinkedHashMap<>(),
										pushes(threadPush(row.threadId(), memberIds(p, user, row.threadId())), activityPush(notified)));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> settings(@Nonnull User user,
																@Nonnull String threadId,
																@Nullable Boolean muted,
																@Nullable Boolean notifyAll) {
		Persistence p = CORE.getPersistence();
		Access access = access(p, user, threadId);
		if ((access == null) || (access.membership() == null)) {
			return noSuchThread();
		}
		if (muted != null) {
			execute(forUser(p.newBizQL(SET_MUTED), user).putParameter(THREAD_ID, threadId).putParameter(VALUE, muted));
		}
		if (notifyAll != null) {
			execute(forUser(p.newBizQL(SET_NOTIFY_ALL), user).putParameter(THREAD_ID, threadId).putParameter(VALUE, notifyAll));
		}
		boolean changed = (muted != null) || (notifyAll != null);
		return CockpitResult.answered(new LinkedHashMap<>(), changed ? pushes(threadPush(threadId, List.of(user.getId()))) : List.of());
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> join(@Nonnull User user, @Nonnull String threadId) {
		Persistence p = CORE.getPersistence();
		Access access = access(p, user, threadId);
		if (access == null) {
			return noSuchThread();
		}
		if (access.thread().getKind() != Kind.record) {
			return refused(400, BAD_REQUEST);
		}
		if (access.membership() == null) {
			addMember(p, user, threadId, user.getId(), new Timestamp());
		}
		return CockpitResult.answered(new LinkedHashMap<>(), pushes(threadPush(threadId, List.of(user.getId()))));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> leave(@Nonnull User user, @Nonnull String threadId) {
		Persistence p = CORE.getPersistence();
		Access access = access(p, user, threadId);
		if ((access == null) || (access.membership() == null)) {
			return noSuchThread();
		}
		MessageThread thread = access.thread();
		if (thread.getKind() == Kind.direct) {
			return refused(400, BAD_REQUEST);
		}
		if (user.getId().equals(thread.getOwnerUserId())) {
			return refused(409, OWNER_CANNOT_LEAVE);
		}
		List<String> members = memberIds(p, user, threadId);
		removeMember(p, user, threadId, user.getId());
		return CockpitResult.answered(new LinkedHashMap<>(), pushes(threadPush(threadId, members)));
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Ordered by name, a member whose user is gone last.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> members(@Nonnull User user, @Nonnull String threadId) {
		Persistence p = CORE.getPersistence();
		Access access = access(p, user, threadId);
		if (access == null) {
			return noSuchThread();
		}
		List<String> memberIds = memberIds(p, user, threadId);
		Map<String, String> names = names(p, user, memberIds);
		memberIds.sort(Comparator.comparing(names::get, Comparator.nullsLast(String.CASE_INSENSITIVE_ORDER)));
		String ownerUserId = access.thread().getOwnerUserId();
		List<Object> items = new ArrayList<>(memberIds.size());
		for (String memberId : memberIds) {
			Map<String, Object> member = new LinkedHashMap<>(4);
			member.put(ID, memberId);
			member.put(NAME, names.get(memberId));
			member.put(OWNER, Boolean.valueOf(memberId.equals(ownerUserId)));
			items.add(member);
		}
		Map<String, Object> result = new LinkedHashMap<>(2);
		result.put(ITEMS, items);
		return CockpitResult.answered(result);
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Cost: the eligibility check of each person added; an insert per member added and a delete per member removed,
	 * with their notifications of the channel.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> changeMembers(@Nonnull User user,
																	@Nonnull String threadId,
																	@Nonnull List<String> add,
																	@Nonnull List<String> remove) {
		Persistence p = CORE.getPersistence();
		CockpitResult<Map<String, Object>> refusal = ownedChannelRefusal(p, user, threadId);
		if (refusal != null) {
			return refusal;
		}
		CockpitEligibility eligibility = new CockpitEligibility(customerName(user));
		for (String userId : add) {
			if (eligibility.recipientChosenBy(user, userId) == null) {
				return refused(400, CANNOT_ADD);
			}
		}
		if (remove.contains(user.getId())) {
			return refused(409, OWNER_CANNOT_LEAVE);
		}
		List<String> before = memberIds(p, user, threadId);
		Set<String> after = new LinkedHashSet<>(before);
		after.addAll(add);
		after.removeAll(remove);
		if (after.size() > MessageLimits.MAX_CHANNEL_MEMBERS) {
			return refused(409, CHANNEL_FULL, String.valueOf(MessageLimits.MAX_CHANNEL_MEMBERS));
		}
		Timestamp justBefore = justBefore(new Timestamp());
		Set<String> current = new HashSet<>(before);
		for (String userId : new LinkedHashSet<>(add)) {
			if (! current.contains(userId)) {
				addMember(p, user, threadId, userId, justBefore);
			}
		}
		for (String userId : new LinkedHashSet<>(remove)) {
			if (current.contains(userId)) {
				removeMember(p, user, threadId, userId);
			}
		}
		Set<String> told = new LinkedHashSet<>(before);
		told.addAll(after);
		return CockpitResult.answered(new LinkedHashMap<>(), pushes(threadPush(threadId, told)));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> handOver(@Nonnull User user,
																@Nonnull String threadId,
																@Nonnull String newOwnerUserId) {
		Persistence p = CORE.getPersistence();
		CockpitResult<Map<String, Object>> refusal = ownedChannelRefusal(p, user, threadId);
		if (refusal != null) {
			return refusal;
		}
		List<String> members = memberIds(p, user, threadId);
		// another member who can still be chosen: one who is inactive or lost the cockpit could manage nothing
		if (newOwnerUserId.equals(user.getId()) || (! members.contains(newOwnerUserId)) ||
				(new CockpitEligibility(customerName(user)).recipientChosenBy(user, newOwnerUserId) == null)) {
			return refused(400, CANNOT_ADD);
		}
		execute(p.newBizQL(SET_OWNER)
			.putParameter(CUSTOMER, customerName(user))
			.putParameter(BIZ_ID, threadId)
			.putParameter(USER_ID, newOwnerUserId));
		return CockpitResult.answered(new LinkedHashMap<>(), pushes(threadPush(threadId, members)));
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Cost: the access or record check; one query of at most {@link MessageLimits#MENTION_LIST_SIZE} people; for a
	 * channel, one query of its members; for a record, the eligibility check and the record check as each person found.
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> users(@Nonnull User user,
															@Nullable String q,
															@Nullable String threadId,
															@Nullable RecordReference about) {
		if ((threadId != null) && (about != null)) {
			return refused(400, BAD_REQUEST);
		}
		Persistence p = CORE.getPersistence();
		Access access = null;
		if (threadId != null) {
			access = access(p, user, threadId);
		}
		else if (about != null) {
			access = recordAccess(p, user, about, false);
		}
		if ((access == null) && ((threadId != null) || (about != null))) {
			return noSuchThread();
		}
		String search = Util.processStringValue(q);
		List<Object> items = new ArrayList<>(MessageLimits.MENTION_LIST_SIZE);
		if (search != null) {
			CockpitEligibility eligibility = new CockpitEligibility(customerName(user));
			Judge judge = (access == null) ? null : new Judge(p, user, access, eligibility);
			for (Object[] person : directory(p, user, eligibility, search)) {
				String personId = (String) person[0];
				String reason = (judge == null) ? null : judge.reason(personId);
				Map<String, Object> entry = new LinkedHashMap<>(8);
				entry.put(ID, personId);
				entry.put(NAME, person[1]);
				entry.put("canMention", Boolean.valueOf((reason == null) && ((access == null) || (access.thread().getKind() != Kind.direct))));
				entry.put("reason", reason);
				items.add(entry);
			}
		}
		Map<String, Object> result = new LinkedHashMap<>(2);
		result.put(ITEMS, items);
		return CockpitResult.answered(result);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> preferences(@Nonnull User user) {
		return CockpitResult.answered(preferencesJson(CORE.getPersistence(), user));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> changePreferences(@Nonnull User user, boolean digest) {
		Persistence p = CORE.getPersistence();
		p.newSQL(UPDATE + userTable(user) + " set " + DIGEST_COLUMN + " = :" + VALUE + ", bizVersion = bizVersion + 1" +
					" where bizId = :" + BIZ_ID + " and bizCustomer = :" + CUSTOMER)
			.putParameter(VALUE, Boolean.valueOf(digest))
			.putParameter(BIZ_ID, user.getId(), false)
			.putParameter(CUSTOMER, customerName(user), false)
			.execute();
		return CockpitResult.answered(preferencesJson(p, user));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull MessageAuditService audit(@Nonnull User auditor) {
		return new MessageAuditServiceImpl(auditor);
	}

	/**
	 * Posts one message, in the steps of plan_c2's "Posting", for {@link #post}.
	 *
	 * <p>Not thread-safe: one instance is one request's post.
	 */
	private static final class Post {
		private final Persistence p;
		private final User author;
		private final Access access;
		private final MessageThread thread;
		private final CockpitEligibility eligibility;

		/**
		 * Starts a post to a thread the author may reach.
		 *
		 * @param p	The persistence, with elevated scopes.
		 * @param author	The signed-in user.
		 * @param access	What the author may do with the thread.
		 */
		Post(@Nonnull Persistence p, @Nonnull User author, @Nonnull Access access) {
			this.p = p;
			this.author = author;
			this.access = access;
			thread = access.thread();
			eligibility = new CockpitEligibility(customerName(author));
		}

		/**
		 * Posts the message.
		 *
		 * @param text	The text, validated.
		 * @param mentionedUserIds	The ids mentioned, as the client sent them.
		 * @param link	The record linked, or {@code null}.
		 * @return	{@code posted}, with its pushes.
		 */
		@Nonnull CockpitResult<Map<String, Object>> post(@Nonnull String text, @Nonnull List<String> mentionedUserIds, @Nullable RecordReference link) {
			String threadId = thread.getBizId();
			Kind kind = thread.getKind();
			List<String> mentioned = new ArrayList<>();
			List<Object> dropped = new ArrayList<>();
			judge(mentionedUserIds, mentioned, dropped);

			Timestamp created = new Timestamp();
			Message message = Message.newInstance(author);
			message.setThreadId(threadId);
			message.setAuthorUserId(author.getId());
			message.setAuthorName(shorten(nameOf(author), NAME_LENGTH));
			message.setText(text);
			message.setMentionedUserIds(mentioned.isEmpty() ? null : String.join(String.valueOf(ID_SEPARATOR), mentioned));
			message.setCreatedTime(created);
			setLink(message, link);
			message = save(message);

			execute(p.newBizQL(SET_LAST_MESSAGE_TIME).putParameter(CUSTOMER, customerName(author)).putParameter(BIZ_ID, threadId).putParameter(TIME, created));
			thread.setLastMessageTime(created);
			Map<String, Membership> members = members();
			if (kind == Kind.record) {
				// the author and each person mentioned become members (plan "Record threads"); a person mentioned has read
				// up to just before the message, so it is unread for them
				if (access.membership() == null) {
					addMember(p, author, threadId, author.getId(), created);
				}
				Timestamp justBefore = justBefore(created);
				for (String userId : mentioned) {
					if (! members.containsKey(userId)) {
						addMember(p, author, threadId, userId, justBefore);
						members.put(userId, new Membership(0, false, false, justBefore));
					}
				}
			}
			execute(p.newBizQL(COUNT_UNREAD_FOR_OTHERS).putParameter(CUSTOMER, customerName(author)).putParameter(THREAD_ID, threadId)
				.putParameter(AUTHOR, author.getId()));
			execute(forUser(p.newBizQL(MARK_MEMBER_READ), author).putParameter(THREAD_ID, threadId).putParameter(TIME, created));
			List<String> notified = notify(message, members, mentioned);

			Set<String> memberIds = new LinkedHashSet<>(members.keySet());
			memberIds.add(author.getId());
			Membership mine = access.membership();
			Map<String, Object> threadJson = threadJson(p, author, new Access(thread, new Membership(0, (mine != null) && mine.muted(),
																											(mine != null) && mine.everyMessage(), created),
																					access.target()));
			Map<String, Object> result = new LinkedHashMap<>(4);
			result.put("message", messageJsons(p, author, List.of(rowOf(message))).get(0));
			result.put(THREAD, threadJson);
			result.put("dropped", dropped);
			return CockpitResult.answered(result, pushes(threadPush(threadId, memberIds), activityPush(notified)));
		}

		/**
		 * Judges each person mentioned again, whatever the client sent (plan decision 48). Only the first
		 * {@link MessageLimits#MAX_MENTIONS} distinct people are judged: the rest are dropped as {@code limit}, with no
		 * name, and cost no lookup, so that a post's cost does not grow with the ids a client sends. The drops are logged
		 * as one warning, which names no user.
		 *
		 * @param mentionedUserIds	The ids mentioned, in the order typed; repeats and the author are ignored.
		 * @param mentioned	Takes the ids that stand, at most {@link MessageLimits#MAX_MENTIONS}.
		 * @param dropped	Takes {@code {"id", "name", "reason"}} for each id dropped.
		 */
		private void judge(@Nonnull List<String> mentionedUserIds, @Nonnull List<String> mentioned, @Nonnull List<Object> dropped) {
			Judge judge = new Judge(p, author, access, eligibility);
			Set<String> distinct = new LinkedHashSet<>(mentionedUserIds);
			distinct.remove(author.getId());
			int judged = 0;
			for (String userId : distinct) {
				if (judged >= MessageLimits.MAX_MENTIONS) {
					dropped.add(drop(userId, null, LIMIT));
					continue;
				}
				judged++;
				String reason = (thread.getKind() == Kind.direct) ? DIRECT : judge.reason(userId);
				if (reason == null) {
					mentioned.add(userId);
				}
				else {
					// the name only of a person the author may choose, so that ids cannot be probed for names
					User chosen = eligibility.recipientChosenBy(author, userId);
					dropped.add(drop(userId, (chosen == null) ? null : chosen.getContactName(), reason));
				}
			}
			if (! dropped.isEmpty()) {
				LOGGER.warn("Cockpit dropped {} of the mentions in a message of thread {}", Integer.valueOf(dropped.size()), thread.getBizId());
			}
		}

		/**
		 * Makes the {@code dropped} entry of a mention.
		 *
		 * @param userId	The id mentioned.
		 * @param name	The person's name, or {@code null} for one the author may not choose or who was not looked up.
		 * @param reason	Why it was dropped.
		 * @return	{@code {"id", "name", "reason"}}.
		 */
		private static @Nonnull Map<String, Object> drop(@Nonnull String userId, @Nullable String name, @Nonnull String reason) {
			Map<String, Object> result = new LinkedHashMap<>(4);
			result.put(ID, userId);
			result.put(NAME, name);
			result.put("reason", reason);
			return result;
		}

		/**
		 * Sets the message's record link, when the author can read the record.
		 *
		 * @param message	The message.
		 * @param link	The record the client linked, or {@code null}.
		 */
		private void setLink(@Nonnull Message message, @Nullable RecordReference link) {
			if (link != null) {
				Bean target = readableRecord(p, author, link.moduleName(), link.documentName(), link.bizId());
				if (target != null) {
					message.setAboutModuleName(target.getBizModule());
					message.setAboutDocumentName(target.getBizDocument());
					message.setAboutBizId(target.getBizId());
					message.setAboutBizKey(shorten(target.getBizKey(), ABOUT_BIZ_KEY_LENGTH));
				}
			}
		}

		/**
		 * Reads the thread's memberships but the author's.
		 *
		 * @return	A new mutable map of them, by user id.
		 */
		private @Nonnull Map<String, Membership> members() {
			List<Object[]> rows = tuples(p.newBizQL(SELECT_MEMBERS)
									.putParameter(CUSTOMER, customerName(author))
									.putParameter(THREAD_ID, thread.getBizId()));
			Map<String, Membership> result = new LinkedHashMap<>(rows.size() * 4 / 3 + 1);
			for (Object[] row : rows) {
				String userId = (String) row[0];
				if (! author.getId().equals(userId)) {
					result.put(userId, new Membership(0, Boolean.TRUE.equals(row[1]), Boolean.TRUE.equals(row[2]), null));
				}
			}
			return result;
		}

		/**
		 * Inserts the message's notifications (plan decision 30), one per person: for a direct thread the other member,
		 * as {@code message}; otherwise each member mentioned, as {@code mention}, and each other member who asked for
		 * every message, as {@code message}; never a member who muted the thread or can no longer read a record thread's
		 * record, and only an eligible recipient, with the recipient's own {@code bizUserId} and {@code bizDataGroupId}.
		 * Their counters are not changed: the list and the badge leave out a record thread its member cannot read.
		 *
		 * <p>Cost: for each person due a notification, the eligibility check and, in a record thread, the read check of
		 * the record already retrieved.
		 *
		 * @param message	The saved message.
		 * @param members	The thread's members but the author.
		 * @param mentioned	The ids mentioned that stand.
		 * @return	The ids of the people notified.
		 */
		private @Nonnull List<String> notify(@Nonnull Message message,
												@Nonnull Map<String, Membership> members,
												@Nonnull List<String> mentioned) {
			Map<String, Notification.Kind> kinds = notificationKinds(members, mentioned);
			String title = (thread.getKind() == Kind.direct) ? message.getAuthorName() : threadName(thread, null);
			String excerpt = DefaultCockpit.shorten(message.getText(), MessageLimits.EXCERPT_LENGTH);
			List<String> result = new ArrayList<>(kinds.size());
			for (Map.Entry<String, Notification.Kind> entry : kinds.entrySet()) {
				String userId = entry.getKey();
				Membership membership = members.get(userId);
				User recipient = ((membership == null) || membership.muted()) ? null : eligibility.recipient(userId);
				Bean target = access.target();
				if ((recipient != null) && ((target == null) || canRead(recipient, target))) {
					Notification notification = Notification.newInstance(recipient);
					notification.setRecipientUserId(userId);
					notification.setKind(entry.getValue());
					notification.setTitle(title);
					notification.setText(excerpt);
					notification.setLinkThreadId(thread.getBizId());
					notification.setLinkMessageId(message.getBizId());
					notification.setFromUserId(author.getId());
					notification.setFromName(message.getAuthorName());
					notification.setCreatedTime(message.getCreatedTime());
					elevated(x -> DefaultCockpit.shortenAndSave(x, notification));
					result.add(userId);
				}
			}
			return result;
		}

		/**
		 * Makes the row of a message just saved.
		 *
		 * @param message	The message.
		 * @return	The row, not archived.
		 */
		@SuppressWarnings("null") // the message was just saved with these set
		private static @Nonnull MessageRow rowOf(@Nonnull Message message) {
			return new MessageRow(message.getBizId(), message.getThreadId(), message.getAuthorUserId(), message.getAuthorName(),
									message.getText(), message.getMentionedUserIds(), message.getAboutModuleName(),
									message.getAboutDocumentName(), message.getAboutBizId(), message.getAboutBizKey(),
									message.getCreatedTime(), message.getEditedTime(), false, null, null, null);
		}

		/**
		 * Decides who a message notifies, and as what, before mutes and eligibility are applied.
		 *
		 * @param members	The thread's members but the author.
		 * @param mentioned	The ids mentioned that stand.
		 * @return	A new map of the kind of each person's notification, by user id, one per person.
		 */
		private @Nonnull Map<String, Notification.Kind> notificationKinds(@Nonnull Map<String, Membership> members, @Nonnull List<String> mentioned) {
			Map<String, Notification.Kind> result = new LinkedHashMap<>();
			if (thread.getKind() == Kind.direct) {
				for (String userId : members.keySet()) {
					result.put(userId, Notification.Kind.message);
				}
				return result;
			}
			for (String userId : mentioned) {
				result.put(userId, Notification.Kind.mention);
			}
			for (Map.Entry<String, Membership> member : members.entrySet()) {
				if (member.getValue().everyMessage()) {
					result.putIfAbsent(member.getKey(), Notification.Kind.message);
				}
			}
			return result;
		}
	}

	/**
	 * Judges whether a person can be mentioned in a thread, or on a record that has no thread yet.
	 *
	 * <p>Not thread-safe: one instance is one request's.
	 */
	private static final class Judge {
		private final User chooser;
		private final Access access;
		private final CockpitEligibility eligibility;
		/** The channel's members, or {@code null} for another kind of thread. */
		private final @Nullable Set<String> channelMembers;

		/**
		 * Starts judging people for a user in a thread.
		 *
		 * @param p	The persistence, with elevated scopes.
		 * @param chooser	The user who mentions.
		 * @param access	What the user may do with the thread, or the record with no thread yet.
		 * @param eligibility	The request's eligibility check.
		 */
		Judge(@Nonnull Persistence p, @Nonnull User chooser, @Nonnull Access access, @Nonnull CockpitEligibility eligibility) {
			this.chooser = chooser;
			this.access = access;
			this.eligibility = eligibility;
			Kind kind = access.thread().getKind();
			channelMembers = (kind == Kind.channel) ? new HashSet<>(memberIds(p, chooser, Objects.requireNonNull(access.thread().getBizId()))) : null;
		}

		/**
		 * Tells why a person cannot be mentioned.
		 *
		 * @param userId	The person's id.
		 * @return	{@code ineligible} for one who is not an eligible recipient in the chooser's data group,
		 * 			{@code not_member} in a channel they are not a member of, {@code cannot_read} for a record they
		 * 			cannot read (or a record that is gone), or {@code null} when they can be mentioned.
		 */
		@Nullable String reason(@Nonnull String userId) {
			User chosen = eligibility.recipientChosenBy(chooser, userId);
			if (chosen == null) {
				return INELIGIBLE;
			}
			if ((channelMembers != null) && (! channelMembers.contains(userId))) {
				return NOT_MEMBER;
			}
			if (access.thread().getKind() == Kind.record) {
				Bean target = access.target();
				if ((target == null) || (! canRead(chosen, target))) {
					return CANNOT_READ;
				}
			}
			return null;
		}
	}

	/**
	 * Creates a direct thread, or answers the one the user has with the other person already.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param userIds	The other person's id, alone.
	 * @return	{@code thread}, or the refusal.
	 */
	private static @Nonnull CockpitResult<Map<String, Object>> createDirectThread(@Nonnull Persistence p, @Nonnull User user, @Nonnull List<String> userIds) {
		if (userIds.size() != 1) {
			return refused(400, BAD_REQUEST);
		}
		String otherId = userIds.get(0);
		if (otherId.equals(user.getId()) || (new CockpitEligibility(customerName(user)).recipientChosenBy(user, otherId) == null)) {
			return refused(400, CANNOT_ADD);
		}
		String userId = user.getId();
		String directKey = (userId.compareTo(otherId) < 0) ? (userId + KEY_SEPARATOR + otherId) : (otherId + KEY_SEPARATOR + userId);
		MessageThread existing = bean(p.newBizQL(SELECT_DIRECT_THREAD).putParameter(CUSTOMER, customerName(user)).putParameter(VALUE, directKey));
		if (existing != null) {
			p.evictCached(existing);
			return CockpitResult.answered(threadJson(p, user, new Access(existing, membership(p, user, existing.getBizId()), null)));
		}
		MessageThread thread = newThread(p, user, Kind.direct, t -> t.setDirectKey(directKey));
		// newThread set the created time
		Timestamp justBefore = justBefore(Objects.requireNonNull(thread.getCreatedTime()));
		addMember(p, user, thread.getBizId(), userId, justBefore);
		addMember(p, user, thread.getBizId(), otherId, justBefore);
		return CockpitResult.answered(threadJson(p, user, new Access(thread, new Membership(0, false, false, justBefore), null)),
										pushes(threadPush(thread.getBizId(), List.of(userId, otherId))));
	}

	/**
	 * Creates a channel the user owns.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param title	The channel's title, or {@code null}.
	 * @param userIds	The members besides the user.
	 * @return	{@code thread}, or the refusal.
	 */
	private static @Nonnull CockpitResult<Map<String, Object>> createChannel(@Nonnull Persistence p,
																		@Nonnull User user,
																		@Nullable String title,
																		@Nonnull List<String> userIds) {
		String trimmed = Util.processStringValue(title);
		if ((trimmed == null) || (trimmed.length() > MessageLimits.MAX_CHANNEL_TITLE_LENGTH)) {
			return refused(400, CHANNEL_TITLE, String.valueOf(MessageLimits.MAX_CHANNEL_TITLE_LENGTH));
		}
		Set<String> others = new LinkedHashSet<>(userIds);
		others.remove(user.getId());
		// the cap first, as it costs nothing and each person's check costs a lookup
		if ((others.size() + 1) > MessageLimits.MAX_CHANNEL_MEMBERS) {
			return refused(409, CHANNEL_FULL, String.valueOf(MessageLimits.MAX_CHANNEL_MEMBERS));
		}
		CockpitEligibility eligibility = new CockpitEligibility(customerName(user));
		for (String otherId : others) {
			if (eligibility.recipientChosenBy(user, otherId) == null) {
				return refused(400, CANNOT_ADD);
			}
		}
		MessageThread thread = newThread(p, user, Kind.channel, t -> {
			t.setTitle(trimmed);
			t.setOwnerUserId(user.getId());
		});
		// newThread set the created time
		Timestamp justBefore = justBefore(Objects.requireNonNull(thread.getCreatedTime()));
		Set<String> members = new LinkedHashSet<>();
		members.add(user.getId());
		members.addAll(others);
		for (String memberId : members) {
			addMember(p, user, thread.getBizId(), memberId, justBefore);
		}
		return CockpitResult.answered(threadJson(p, user, new Access(thread, new Membership(0, false, false, justBefore), null)),
										pushes(threadPush(thread.getBizId(), members)));
	}

	/**
	 * Inserts a new thread, made now, and detaches it.
	 *
	 * @param p	The persistence.
	 * @param user	The signed-in user.
	 * @param kind	The kind.
	 * @param fields	Sets the kind's own fields.
	 * @return	The saved thread, detached from the session.
	 */
	private static @Nonnull MessageThread newThread(@Nonnull Persistence p,
													@Nonnull User user,
													@Nonnull Kind kind,
													@Nonnull Consumer<MessageThread> fields) {
		Timestamp now = new Timestamp();
		MessageThread result = MessageThread.newInstance(user);
		result.setKind(kind);
		result.setAboutDeleted(Boolean.FALSE);
		result.setCreatedTime(now);
		result.setLastMessageTime(now);
		fields.accept(result);
		result = save(result);
		p.evictCached(result);
		return result;
	}

	/**
	 * Refuses a change of a channel by someone who is not its owner.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id.
	 * @return	404 {@code noSuchThread} for a thread the user is not a member of, 403 {@code notOwner} for a member who
	 * 			is not the owner of a channel, or {@code null} when the user owns the channel.
	 */
	private static @Nullable CockpitResult<Map<String, Object>> ownedChannelRefusal(@Nonnull Persistence p, @Nonnull User user, @Nonnull String threadId) {
		Access access = access(p, user, threadId);
		if ((access == null) || (access.membership() == null)) {
			return noSuchThread();
		}
		MessageThread thread = access.thread();
		if ((thread.getKind() != Kind.channel) || (! user.getId().equals(thread.getOwnerUserId()))) {
			return refused(403, NOT_OWNER);
		}
		return null;
	}

	/**
	 * Finds what the user may do with a thread: a member may use any thread they are a member of (a record thread whose
	 * record is gone included), and anyone who can read the record of a record thread may read it. A record thread's
	 * record is retrieved and its state noted on the thread (decision 28).
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id.
	 * @return	The access, or {@code null} for a thread the user cannot reach, the same as for none.
	 */
	private static @Nullable Access access(@Nonnull Persistence p, @Nonnull User user, @Nonnull String threadId) {
		MessageThread thread = bean(p.newBizQL(SELECT_THREAD).putParameter(CUSTOMER, customerName(user)).putParameter(BIZ_ID, threadId));
		if (thread == null) {
			return null;
		}
		p.evictCached(thread);
		Membership membership = membership(p, user, threadId);
		if (thread.getKind() != Kind.record) {
			return (membership == null) ? null : new Access(thread, membership, null);
		}
		Bean target = retrieveRecord(p, user.getCustomer(), thread.getAboutModuleName(), thread.getAboutDocumentName(), thread.getAboutBizId());
		if (target == null) {
			// the target is gone: its members still read the thread, and a reader can no longer show they could
			noteRecord(p, thread, true, thread.getAboutBizKey());
			return (membership == null) ? null : new Access(thread, membership, null);
		}
		if (! canRead(user, target)) {
			// also a member who can no longer read a target that still exists
			return null;
		}
		noteRecord(p, thread, false, shorten(target.getBizKey(), ABOUT_BIZ_KEY_LENGTH));
		return new Access(thread, membership, target);
	}

	/**
	 * Finds what the user may do with a record's thread, to post to it or judge mentions on it: the record must be one
	 * the user can read. A record with no thread yet gets a new one for a post, made now; the directory judges against
	 * a record thread that is not saved.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param about	The record, as the client named it.
	 * @param create	Whether to make the thread when the record has none.
	 * @return	The access, or {@code null} when the user cannot read the record or it is not found.
	 */
	private static @Nullable Access recordAccess(@Nonnull Persistence p, @Nonnull User user, @Nonnull RecordReference about, boolean create) {
		Bean target = readableRecord(p, user, about.moduleName(), about.documentName(), about.bizId());
		if (target == null) {
			return null;
		}
		MessageThread thread = recordThreadOf(p, user, target);
		if ((thread == null) && (! create)) {
			MessageThread unsaved = MessageThread.newInstance(user);
			unsaved.setKind(Kind.record);
			return new Access(unsaved, null, target);
		}
		if (thread == null) {
			// made by the first post; a concurrent first post fails on the unique constraint
			thread = newThread(p, user, Kind.record, t -> {
				t.setAboutModuleName(target.getBizModule());
				t.setAboutDocumentName(target.getBizDocument());
				t.setAboutBizId(target.getBizId());
				t.setAboutBizKey(shorten(target.getBizKey(), ABOUT_BIZ_KEY_LENGTH));
			});
			return new Access(thread, null, target);
		}
		noteRecord(p, thread, false, shorten(target.getBizKey(), ABOUT_BIZ_KEY_LENGTH));
		return new Access(thread, membership(p, user, thread.getBizId()), target);
	}

	/**
	 * Finds a record's thread, by the record's own module, document and bizId.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param target	The record, retrieved.
	 * @return	The thread, detached from the session, or {@code null} when it has none.
	 */
	private static @Nullable MessageThread recordThreadOf(@Nonnull Persistence p, @Nonnull User user, @Nonnull Bean target) {
		MessageThread result = bean(p.newBizQL(SELECT_RECORD_THREAD)
								.putParameter(CUSTOMER, customerName(user))
								.putParameter(RECORD, Kind.record)
								.putParameter(MODULE_NAME, target.getBizModule())
								.putParameter(DOCUMENT_NAME, target.getBizDocument())
								.putParameter(BIZ_ID, target.getBizId()));
		if (result != null) {
			p.evictCached(result);
		}
		return result;
	}

	/**
	 * Saves a record thread's record state when it changed: whether the record is gone, and its bizKey when last seen.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param thread	The thread, detached, which takes the state too.
	 * @param deleted	Whether the record is gone.
	 * @param bizKey	The record's bizKey, or the one stored when it is gone.
	 */
	private static void noteRecord(@Nonnull Persistence p, @Nonnull MessageThread thread, boolean deleted, @Nullable String bizKey) {
		if ((Boolean.TRUE.equals(thread.getAboutDeleted()) != deleted) || (! Objects.equals(bizKey, thread.getAboutBizKey()))) {
			execute(p.newBizQL(SET_RECORD_STATE)
				.putParameter(CUSTOMER, thread.getBizCustomer())
				.putParameter(BIZ_ID, thread.getBizId())
				.putParameter(VALUE, Boolean.valueOf(deleted))
				.putParameter(BIZ_KEY, bizKey));
			thread.setAboutDeleted(Boolean.valueOf(deleted));
			thread.setAboutBizKey(bizKey);
		}
	}

	/**
	 * Retrieves a record the user can read, as opening its edit view checks it.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param moduleName	The record's module, as named.
	 * @param documentName	The record's document, as named.
	 * @param bizId	The record's bizId.
	 * @return	The record, or {@code null} when it is not found or not persistent, or the user cannot read it.
	 */
	private static @Nullable Bean readableRecord(@Nonnull Persistence p,
													@Nonnull User user,
													@Nonnull String moduleName,
													@Nonnull String documentName,
													@Nonnull String bizId) {
		Bean result = retrieveRecord(p, user.getCustomer(), moduleName, documentName, bizId);
		return ((result != null) && canRead(user, result)) ? result : null;
	}

	/**
	 * Retrieves a record, in the customer's scope, checking no read access.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param customer	The customer.
	 * @param moduleName	The record's module, or {@code null}.
	 * @param documentName	The record's document, or {@code null}.
	 * @param bizId	The record's bizId, or {@code null}.
	 * @return	The record, or {@code null} when it is not found, its module or document is unknown or not persistent.
	 */
	private static @Nullable Bean retrieveRecord(@Nonnull Persistence p,
											@Nonnull Customer customer,
											@Nullable String moduleName,
											@Nullable String documentName,
											@Nullable String bizId) {
		if ((moduleName == null) || (documentName == null) || (bizId == null)) {
			return null;
		}
		Document document;
		try {
			document = customer.getModule(moduleName).getDocument(customer, documentName);
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			// named by the client, or a module or document since removed: not found
			return null;
		}
		return document.isPersistable() ? retrieve(document, bizId) : null;
	}

	/**
	 * Asks whether a user can read a record, from the record's own module, document, customer, data group and user.
	 *
	 * @param user	The user.
	 * @param target	The record.
	 * @return	{@code true} when they can.
	 */
	private static boolean canRead(@Nonnull User user, @Nonnull Bean target) {
		return user.canReadBean(target.getBizId(), target.getBizModule(), target.getBizDocument(), target.getBizCustomer(),
								target.getBizDataGroupId(), target.getBizUserId());
	}

	/**
	 * Reads a user's membership of a thread.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The user.
	 * @param threadId	The thread's id.
	 * @return	The membership, or {@code null} when the user is not a member.
	 */
	private static @Nullable Membership membership(@Nonnull Persistence p, @Nonnull User user, @Nonnull String threadId) {
		Object[] row = tuple(forUser(p.newBizQL(SELECT_MEMBERSHIP), user).putParameter(THREAD_ID, threadId));
		return (row == null) ? null : membership(row, 0);
	}

	/**
	 * Reads a user's memberships of some threads.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The user.
	 * @param threadIds	The threads' ids.
	 * @return	A new mutable map of the memberships, by thread id.
	 */
	private static @Nonnull Map<String, Membership> memberships(@Nonnull Persistence p, @Nonnull User user, @Nonnull List<String> threadIds) {
		Map<String, Membership> result = new HashMap<>(threadIds.size() * 4 / 3 + 1);
		if (! threadIds.isEmpty()) {
			for (Object[] row : tuples(forUser(p.newBizQL(SELECT_MEMBERSHIPS), user).putParameter(IDS, threadIds))) {
				result.put((String) row[0], membership(row, 1));
			}
		}
		return result;
	}

	/**
	 * Makes a membership from a row of unread count, muted, notify all and last read time.
	 *
	 * @param row	The row.
	 * @param from	The index of the unread count.
	 * @return	The membership.
	 */
	private static @Nonnull Membership membership(@Nonnull Object[] row, int from) {
		Number unread = (Number) row[from];
		return new Membership((unread == null) ? 0 : unread.intValue(), Boolean.TRUE.equals(row[from + 1]), Boolean.TRUE.equals(row[from + 2]),
								timestamp(row[from + 3]));
	}

	/**
	 * Returns the ids of a thread's members.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user, of the thread's customer.
	 * @param threadId	The thread's id.
	 * @return	A new mutable list of the members' user ids.
	 */
	private static @Nonnull List<String> memberIds(@Nonnull Persistence p, @Nonnull User user, @Nonnull String threadId) {
		List<Object[]> rows = tuples(p.newBizQL(SELECT_MEMBERS).putParameter(CUSTOMER, customerName(user)).putParameter(THREAD_ID, threadId));
		List<String> result = new ArrayList<>(rows.size());
		for (Object[] row : rows) {
			result.add((String) row[0]);
		}
		return result;
	}

	/**
	 * Inserts a membership with its counter 0.
	 *
	 * @param p	The persistence.
	 * @param user	The signed-in user, whose customer the membership is in.
	 * @param threadId	The thread's id.
	 * @param memberId	The member's user id.
	 * @param lastReadTime	The time read up to: messages created after it are unread for the member.
	 */
	private static void addMember(@Nonnull Persistence p,
									@Nonnull User user,
									@Nonnull String threadId,
									@Nonnull String memberId,
									@Nullable Timestamp lastReadTime) {
		MessageThreadMember member = MessageThreadMember.newInstance(user);
		member.setThreadId(threadId);
		member.setUserId(memberId);
		member.setLastReadTime(lastReadTime);
		member.setUnreadCount(Integer.valueOf(0));
		member.setMuted(Boolean.FALSE);
		member.setNotifyAll(Boolean.FALSE);
		p.evictCached(save(member));
	}

	/**
	 * Returns the read time of a member made at a time: a second before it, as times have whole seconds, so that a
	 * message posted in that same second is after it, and so unread for them.
	 *
	 * @param made	When the member is made.
	 * @return	A second before it.
	 */
	private static @Nonnull Timestamp justBefore(@Nonnull Timestamp made) {
		return new Timestamp(made.getTime() - 1000L);
	}

	/**
	 * Deletes a membership and the member's notifications of the thread, so that they lose access at once.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user, of the thread's customer.
	 * @param threadId	The thread's id.
	 * @param memberId	The member's user id.
	 */
	private static void removeMember(@Nonnull Persistence p, @Nonnull User user, @Nonnull String threadId, @Nonnull String memberId) {
		for (String statement : new String[] {DELETE_MEMBER, DELETE_THREAD_NOTIFICATIONS}) {
			execute(p.newBizQL(statement)
				.putParameter(CUSTOMER, customerName(user))
				.putParameter(THREAD_ID, threadId)
				.putParameter(USER_ID, memberId));
		}
	}

	/**
	 * Tells whether a message was deleted after its window.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param messageId	The message's id.
	 * @return	{@code true} when it has an {@code admin.MessageDeletion}.
	 */
	private static boolean isDeleted(@Nonnull Persistence p, @Nonnull User user, @Nonnull String messageId) {
		Number count = scalar(p.newBizQL(COUNT_DELETIONS).putParameter(CUSTOMER, customerName(user)).putParameter(BIZ_ID, messageId), Number.class);
		return (count != null) && (count.longValue() > 0L);
	}

	/**
	 * Tells whether a message is inside its edit window: less than {@link MessageLimits#EDIT_WINDOW_MINUTES} minutes
	 * old, and not exported to the archive (plan "Editing and deleting").
	 *
	 * @param row	The message.
	 * @return	{@code true} when it can still be edited, and a delete removes it.
	 */
	private static boolean isInWindow(@Nonnull MessageRow row) {
		return (! row.archived()) && (System.currentTimeMillis() < (row.createdTime().getTime() + MessageLimits.EDIT_WINDOW_MILLIS));
	}

	/**
	 * Returns the ids of the people a message notified.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param messageId	The message's id.
	 * @return	A new mutable list of the recipients' ids.
	 */
	private static @Nonnull List<String> recipientsOf(@Nonnull Persistence p, @Nonnull User user, @Nonnull String messageId) {
		return scalars(p.newBizQL(SELECT_MESSAGE_RECIPIENTS).putParameter(CUSTOMER, customerName(user)).putParameter(BIZ_ID, messageId), String.class);
	}

	/**
	 * Runs the directory's query.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param eligibility	The request's eligibility check, which knows the public user's name.
	 * @param search	The text typed, not blank.
	 * @return	At most {@link MessageLimits#MENTION_LIST_SIZE} rows of id and contact name, by name.
	 */
	private static @Nonnull List<Object[]> directory(@Nonnull Persistence p,
														@Nonnull User user,
														@Nonnull CockpitEligibility eligibility,
														@Nonnull String search) {
		Set<String> roles = ((CustomerImpl) user.getCustomer()).getCockpitRoles();
		if (roles.isEmpty()) {
			return new ArrayList<>(0);
		}
		String publicUserName = eligibility.getPublicUserName();
		String dataGroupId = user.getDataGroupId();
		StringBuilder bizQL = new StringBuilder(2048).append(SELECT_DIRECTORY);
		if (publicUserName != null) {
			bizQL.append(AND_NOT_PUBLIC_USER);
		}
		if (dataGroupId != null) {
			bizQL.append(AND_DATA_GROUP);
		}
		BizQL query = forUser(p.newBizQL(bizQL.append(BY_NAME).toString()), user)
						.putParameter(Q, DefaultMessageStore.likeContaining(search))
						.putParameter(ROLES, new TreeSet<>(roles));
		if (publicUserName != null) {
			query.putParameter(PUBLIC_USER_NAME, publicUserName);
		}
		if (dataGroupId != null) {
			query.putParameter(DATA_GROUP_ID, dataGroupId);
		}
		return tuples(query.setMaxResults(MessageLimits.MENTION_LIST_SIZE));
	}

	/**
	 * Builds the {@code thread} shape of one thread.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param access	What the user may do with the thread.
	 * @return	The shape.
	 */
	private static @Nonnull Map<String, Object> threadJson(@Nonnull Persistence p, @Nonnull User user, @Nonnull Access access) {
		MessageThread thread = access.thread();
		Map<String, Membership> memberships = new HashMap<>(2);
		Membership membership = access.membership();
		if (membership != null) {
			memberships.put(thread.getBizId(), membership);
		}
		return threadJsons(p, user, List.of(thread), memberships).get(0);
	}

	/**
	 * Builds the {@code thread} shape of some threads.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param threads	The threads.
	 * @param memberships	The user's memberships of them, by thread id.
	 * @return	A new list of the shapes, in the threads' order.
	 */
	private static @Nonnull List<Map<String, Object>> threadJsons(@Nonnull Persistence p,
																	@Nonnull User user,
																	@Nonnull List<MessageThread> threads,
																	@Nonnull Map<String, Membership> memberships) {
		List<String> threadIds = ids(threads);
		Map<String, Long> counts = new HashMap<>(threadIds.size() * 4 / 3 + 1);
		Map<String, String> otherNames = new HashMap<>(threadIds.size() * 4 / 3 + 1);
		if (! threadIds.isEmpty()) {
			for (Object[] row : tuples(p.newBizQL(COUNT_MEMBERS).putParameter(CUSTOMER, customerName(user)).putParameter(IDS, threadIds))) {
				counts.put((String) row[0], Long.valueOf(((Number) row[1]).longValue()));
			}
			Map<String, String> others = new HashMap<>(threadIds.size() * 4 / 3 + 1);
			for (Object[] row : tuples(forUser(p.newBizQL(SELECT_OTHER_MEMBERS), user).putParameter(IDS, threadIds))) {
				others.put((String) row[0], (String) row[1]);
			}
			Map<String, String> names = names(p, user, others.values());
			for (Map.Entry<String, String> other : others.entrySet()) {
				otherNames.put(other.getKey(), names.get(other.getValue()));
			}
		}

		List<Map<String, Object>> result = new ArrayList<>(threads.size());
		for (MessageThread thread : threads) {
			String threadId = thread.getBizId();
			Long count = counts.get(threadId);
			result.add(threadJson(user, thread, memberships.get(threadId), (count == null) ? 0L : count.longValue(), otherNames.get(threadId)));
		}
		return result;
	}

	/**
	 * Builds the {@code thread} shape of one thread.
	 *
	 * @param user	The signed-in user.
	 * @param thread	The thread.
	 * @param membership	The user's membership, or {@code null} for a reader who is not a member.
	 * @param members	The number of its members.
	 * @param otherName	The other person's name, for a direct thread, or {@code null}.
	 * @return	The shape.
	 */
	private static @Nonnull Map<String, Object> threadJson(@Nonnull User user,
															@Nonnull MessageThread thread,
															@Nullable Membership membership,
															long members,
															@Nullable String otherName) {
		Kind kind = thread.getKind();
		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(ID, thread.getBizId());
		result.put("kind", (kind == null) ? null : kind.toCode());
		result.put(NAME, threadName(thread, otherName));
		result.put("members", Long.valueOf(members));
		result.put("member", Boolean.valueOf(membership != null));
		result.put(OWNER, Boolean.valueOf(user.getId().equals(thread.getOwnerUserId())));
		result.put("unread", Integer.valueOf((membership == null) ? 0 : membership.unread()));
		result.put("muted", Boolean.valueOf((membership != null) && membership.muted()));
		result.put("notifyAll", Boolean.valueOf((membership != null) && membership.everyMessage()));
		result.put("last", iso(thread.getLastMessageTime()));
		Map<String, Object> about = null;
		if (kind == Kind.record) {
			about = new LinkedHashMap<>(8);
			about.put(MODULE, thread.getAboutModuleName());
			about.put(DOCUMENT, thread.getAboutDocumentName());
			about.put(BIZ_ID, thread.getAboutBizId());
			about.put(BIZ_KEY, thread.getAboutBizKey());
			about.put(DELETED, Boolean.valueOf(Boolean.TRUE.equals(thread.getAboutDeleted())));
		}
		result.put(ABOUT, about);
		return result;
	}

	/**
	 * Returns a thread's name: a channel's title, the other person's name in a direct thread, or the record's bizKey.
	 *
	 * @param thread	The thread.
	 * @param otherName	The other person's name, for a direct thread, or {@code null}.
	 * @return	The name, or {@code null} when it is not known.
	 */
	private static @Nullable String threadName(@Nonnull MessageThread thread, @Nullable String otherName) {
		Kind kind = thread.getKind();
		if (kind == Kind.direct) {
			return otherName;
		}
		return (kind == Kind.record) ? thread.getAboutBizKey() : thread.getTitle();
	}

	/**
	 * Builds the {@code message} shape of some messages, as a member reads them: the text of a message deleted after
	 * its window is never given, nor its mentions or link.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param rows	The messages.
	 * @return	A new list of the shapes, in the rows' order.
	 */
	private static @Nonnull List<Map<String, Object>> messageJsons(@Nonnull Persistence p, @Nonnull User user, @Nonnull List<MessageRow> rows) {
		List<String> messageIds = new ArrayList<>(rows.size());
		Set<String> userIds = new HashSet<>();
		for (MessageRow row : rows) {
			messageIds.add(row.bizId());
			userIds.add(row.authorUserId());
			userIds.addAll(mentionIds(row));
		}
		Set<String> deleted = messageIds.isEmpty() ?
								Set.of() :
								new HashSet<>(scalars(p.newBizQL(SELECT_DELETED_IDS)
												.putParameter(CUSTOMER, customerName(user))
												.putParameter(IDS, messageIds)
												, String.class));
		Map<String, String> names = names(p, user, userIds);

		List<Map<String, Object>> result = new ArrayList<>(rows.size());
		for (MessageRow row : rows) {
			result.add(messageJson(user, row, deleted.contains(row.bizId()), names));
		}
		return result;
	}

	/**
	 * Builds the {@code message} shape of one message, as a member reads it.
	 *
	 * @param user	The signed-in user.
	 * @param row	The message.
	 * @param isDeleted	Whether it was deleted after its window: then neither its text, its mentions nor its link is
	 * 					given.
	 * @param names	The contact names of its author and the people it mentions, by id, as far as they resolve.
	 * @return	The shape.
	 */
	private static @Nonnull Map<String, Object> messageJson(@Nonnull User user,
															@Nonnull MessageRow row,
															boolean isDeleted,
															@Nonnull Map<String, String> names) {
		String authorId = row.authorUserId();
		Map<String, Object> author = new LinkedHashMap<>(4);
		author.put(ID, authorId);
		String authorName = names.get(authorId);
		author.put(NAME, (authorName == null) ? row.authorName() : authorName);
		List<Object> mentions = new ArrayList<>();
		Map<String, Object> about = null;
		if (! isDeleted) {
			for (String mentionId : mentionIds(row)) {
				Map<String, Object> mention = new LinkedHashMap<>(4);
				mention.put(ID, mentionId);
				mention.put(NAME, names.get(mentionId));
				mentions.add(mention);
			}
			about = messageAbout(row);
		}
		long until = row.createdTime().getTime() + MessageLimits.EDIT_WINDOW_MILLIS;
		boolean editable = (! isDeleted) && user.getId().equals(authorId) && isInWindow(row);
		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(ID, row.bizId());
		result.put(THREAD, row.threadId());
		result.put(AUTHOR, author);
		result.put("text", isDeleted ? null : row.text());
		result.put("mentions", mentions);
		result.put(ABOUT, about);
		result.put(CREATED, iso(row.createdTime()));
		result.put("edited", iso(row.editedTime()));
		result.put(DELETED, Boolean.valueOf(isDeleted));
		result.put("editableUntil", editable ? iso(new Timestamp(until)) : null);
		return result;
	}

	/**
	 * Builds the {@code about} of a message: the record it links to.
	 *
	 * @param row	The message.
	 * @return	{@code {"module", "document", "bizId", "bizKey"}}, or {@code null} when it links to no record.
	 */
	private static @Nullable Map<String, Object> messageAbout(@Nonnull MessageRow row) {
		if (row.aboutModuleName() == null) {
			return null;
		}
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(MODULE, row.aboutModuleName());
		result.put(DOCUMENT, row.aboutDocumentName());
		result.put(BIZ_ID, row.aboutBizId());
		result.put(BIZ_KEY, row.aboutBizKey());
		return result;
	}

	/**
	 * Splits a message's stored mentions.
	 *
	 * @param row	The message.
	 * @return	The ids it mentions, in order.
	 */
	private static @Nonnull List<String> mentionIds(@Nonnull MessageRow row) {
		String ids = row.mentionedUserIds();
		return ((ids == null) || ids.isEmpty()) ? List.of() : List.of(ids.split(String.valueOf(ID_SEPARATOR)));
	}

	/**
	 * Reads the contact names of some users of the user's customer.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @param userIds	The ids.
	 * @return	A new mutable map of the names, by id; an id that does not resolve has none.
	 */
	private static @Nonnull Map<String, String> names(@Nonnull Persistence p, @Nonnull User user, @Nonnull Collection<String> userIds) {
		Map<String, String> result = new HashMap<>(userIds.size() * 4 / 3 + 1);
		if (! userIds.isEmpty()) {
			for (Object[] row : tuples(p.newBizQL(SELECT_NAMES)
									.putParameter(CUSTOMER, customerName(user))
									.putParameter(IDS, new ArrayList<>(userIds)))) {
				result.put((String) row[0], (String) row[1]);
			}
		}
		return result;
	}

	/**
	 * Builds the {@code preferences} shape from the user's row, read by SQL, not through the cached {@code admin.User}.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The signed-in user.
	 * @return	{@code {"digest"}}, true unless the user turned the digest off.
	 */
	private static @Nonnull Map<String, Object> preferencesJson(@Nonnull Persistence p, @Nonnull User user) {
		Object digest = p.newSQL("select " + DIGEST_COLUMN + FROM + userTable(user) + " where bizId = :" + BIZ_ID +
									" and bizCustomer = :" + CUSTOMER)
							.putParameter(BIZ_ID, user.getId(), false)
							.putParameter(CUSTOMER, customerName(user), false)
							.scalarResult(Object.class);
		// null is on (plan decision 17); a database without a boolean type answers a number
		boolean off = Boolean.FALSE.equals(digest) || ((digest instanceof Number number) && (number.intValue() == 0));
		Map<String, Object> result = new LinkedHashMap<>(2);
		result.put("digest", Boolean.valueOf(! off));
		return result;
	}

	/**
	 * Returns the table of {@code admin.User} as the user's customer has it, following a customer override.
	 *
	 * @param user	The signed-in user.
	 * @return	The table's name.
	 */
	private static @Nonnull String userTable(@Nonnull User user) {
		Customer customer = user.getCustomer();
		Document document = customer.getModule(AppConstants.ADMIN_MODULE_NAME).getDocument(customer, AppConstants.USER_DOCUMENT_NAME);
		return Objects.requireNonNull(Objects.requireNonNull(document.getPersistent()).getPersistentIdentifier());
	}

	/**
	 * Checks a message's text (plan "Posting", step 2).
	 *
	 * @param text	The text as typed.
	 * @return	The refusal, or {@code null} when the text can be posted.
	 */
	private static @Nullable CockpitResult<Map<String, Object>> checkText(@Nonnull String text) {
		if (text.isBlank()) {
			return refused(400, MESSAGE_BLANK);
		}
		if (text.codePointCount(0, text.length()) > MessageLimits.MAX_TEXT_LENGTH) {
			return refused(400, MESSAGE_TOO_LONG, String.valueOf(MessageLimits.MAX_TEXT_LENGTH));
		}
		if (text.indexOf('\0') >= 0) {
			return refused(400, BAD_REQUEST);
		}
		return null;
	}

	/**
	 * Checks the arguments of a page.
	 *
	 * @param before	The time of the last item shown, or {@code null}.
	 * @param beforeId	The id of the last item shown, or {@code null}.
	 * @param limit	The page's size.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given, or {@code limit}
	 * 			is not 1 to {@link MessageLimits#MAX_PAGE_SIZE}.
	 */
	private static void checkPage(@Nullable Timestamp before, @Nullable String beforeId, int limit) {
		if ((before == null) != (beforeId == null)) {
			throw new IllegalArgumentException("A page continues from both the time and the id of the last one shown");
		}
		if ((limit < 1) || (limit > MessageLimits.MAX_PAGE_SIZE)) {
			throw new IllegalArgumentException("A page holds 1 to " + MessageLimits.MAX_PAGE_SIZE + " items, not " + limit);
		}
	}

	/**
	 * Makes a push of {@link InternalCockpit#MESSAGES_CHANGED} for a thread to some users.
	 *
	 * @param threadId	The thread's id.
	 * @param userIds	The users' ids.
	 * @return	The push.
	 */
	private static @Nonnull PushMessage threadPush(@Nonnull String threadId, @Nonnull Collection<String> userIds) {
		PushMessage result = new PushMessage().cockpit(InternalCockpit.MESSAGES_CHANGED, threadId);
		for (String userId : userIds) {
			result.user(userId);
		}
		return result;
	}

	/**
	 * Makes a push of {@link Cockpit#ACTIVITY} to some users.
	 *
	 * @param userIds	The users' ids.
	 * @return	The push.
	 */
	private static @Nonnull PushMessage activityPush(@Nonnull Collection<String> userIds) {
		PushMessage result = new PushMessage().cockpit(Cockpit.ACTIVITY);
		for (String userId : userIds) {
			result.user(userId);
		}
		return result;
	}

	/**
	 * Lists the pushes that name users, as a push that names none is refused.
	 *
	 * @param pushes	The pushes.
	 * @return	A new list of those that name users, in order.
	 */
	private static @Nonnull List<PushMessage> pushes(@Nonnull PushMessage... pushes) {
		List<PushMessage> result = new ArrayList<>(pushes.length);
		for (PushMessage push : pushes) {
			if (! push.getUserIds().isEmpty()) {
				result.add(push);
			}
		}
		return result;
	}

	/**
	 * Makes the refusal for a thread the user cannot reach.
	 *
	 * @return	404 {@code noSuchThread}.
	 */
	private static @Nonnull CockpitResult<Map<String, Object>> noSuchThread() {
		return refused(404, NO_SUCH_THREAD);
	}

	/**
	 * Makes a refusal, its text in the language of the thread persistence's user.
	 *
	 * @param status	The status, 400 to 499.
	 * @param key	The text's {@code cockpit.server.*} i18n key.
	 * @param numbers	The text's arguments, numbers only (plan decision 57).
	 * @return	The refusal.
	 */
	private static @Nonnull CockpitResult<Map<String, Object>> refused(int status, @Nonnull String key, @Nonnull String... numbers) {
		return CockpitResult.refused(status, Util.nullSafeI18n(key, numbers));
	}

	/**
	 * Runs a query for beans with customer-wide document permission scopes, which are reset afterwards.
	 *
	 * @param <T>	The beans' type.
	 * @param query	The query, which restricts itself to the user's customer.
	 * @return	The beans.
	 */
	private static @Nonnull <T extends Bean> List<T> beans(@Nonnull BizQL query) {
		return elevated(p -> query.beanResults());
	}

	/**
	 * Runs a query for one bean with customer-wide document permission scopes.
	 *
	 * @param <T>	The bean's type.
	 * @param query	The query, which restricts itself to the user's customer.
	 * @return	The bean, or {@code null} when there is none.
	 */
	private static @Nullable <T extends Bean> T bean(@Nonnull BizQL query) {
		return elevated(p -> query.<T>beanResult());
	}

	/**
	 * Runs a query for rows with customer-wide document permission scopes.
	 *
	 * @param query	The query, which restricts itself to the user's customer.
	 * @return	The rows.
	 */
	private static @Nonnull List<Object[]> tuples(@Nonnull BizQL query) {
		return elevated(p -> query.tupleResults());
	}

	/**
	 * Runs a query for one row with customer-wide document permission scopes.
	 *
	 * @param query	The query, which restricts itself to the user's customer.
	 * @return	The row, or {@code null} when there is none.
	 */
	private static @Nullable Object[] tuple(@Nonnull BizQL query) {
		return elevated(p -> query.tupleResult());
	}

	/**
	 * Runs a query for values with customer-wide document permission scopes.
	 *
	 * @param <T>	The values' type.
	 * @param query	The query, which restricts itself to the user's customer.
	 * @param type	The values' type.
	 * @return	The values.
	 */
	private static @Nonnull <T> List<T> scalars(@Nonnull BizQL query, @Nonnull Class<T> type) {
		return elevated(p -> query.scalarResults(type));
	}

	/**
	 * Runs a query for one value with customer-wide document permission scopes.
	 *
	 * @param <T>	The value's type.
	 * @param query	The query, which restricts itself to the user's customer.
	 * @param type	The value's type.
	 * @return	The value, or {@code null} when there is none.
	 */
	private static @Nullable <T> T scalar(@Nonnull BizQL query, @Nonnull Class<T> type) {
		return elevated(p -> query.scalarResult(type));
	}

	/**
	 * Runs an update or delete statement with customer-wide document permission scopes.
	 *
	 * @param statement	The statement, which restricts itself to the user's customer.
	 * @return	The number of rows changed.
	 */
	private static int execute(@Nonnull BizQL statement) {
		return elevated(p -> Integer.valueOf(statement.execute())).intValue();
	}

	/**
	 * Saves a bean with customer-wide document permission scopes; the save flushes.
	 *
	 * @param <T>	The bean's type.
	 * @param bean	The bean.
	 * @return	The saved bean.
	 */
	private static @Nonnull <T extends PersistentBean> T save(@Nonnull T bean) {
		return elevated(p -> p.save(bean));
	}

	/**
	 * Deletes a bean with customer-wide document permission scopes.
	 *
	 * @param bean	The bean.
	 */
	private static void delete(@Nonnull PersistentBean bean) {
		elevated(p -> {
			p.delete(bean);
			return null;
		});
	}

	/**
	 * Retrieves a record with customer-wide document permission scopes, so that any record of the customer is found.
	 *
	 * @param document	The record's document.
	 * @param bizId	The record's bizId.
	 * @return	The record, or {@code null} when there is none.
	 */
	private static @Nullable Bean retrieve(@Nonnull Document document, @Nonnull String bizId) {
		return elevated(p -> p.retrieve(document, bizId));
	}

	/**
	 * Applies a function to the calling thread's persistence with customer-wide document permission scopes, which are
	 * reset afterwards. One function runs one operation, and calls nothing that applies its own scopes, as the reset
	 * would leave the rest of the function with the user's own scopes, which find none of the messages' documents.
	 *
	 * @param <R>	The function's result type.
	 * @param work	The work, whose queries restrict themselves to the user's customer.
	 * @return	The function's result.
	 */
	private static <R> R elevated(@Nonnull Function<Persistence, R> work) {
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, work);
	}

	/**
	 * Binds the {@code :userId} and {@code :customer} parameters that restrict a query to one user.
	 *
	 * @param query	The query.
	 * @param user	The user.
	 * @return	The query.
	 */
	private static @Nonnull BizQL forUser(@Nonnull BizQL query, @Nonnull User user) {
		return query.putParameter(USER_ID, user.getId()).putParameter(CUSTOMER, customerName(user));
	}

	/**
	 * Returns a user's customer's name.
	 *
	 * @param user	The user.
	 * @return	The name.
	 */
	private static @Nonnull String customerName(@Nonnull User user) {
		return user.getCustomer().getName();
	}

	/**
	 * Returns the name a user is shown by: their contact's name, or their user name when they have no contact, as C1's
	 * notifications do.
	 *
	 * @param user	The user.
	 * @return	The name.
	 */
	private static @Nullable String nameOf(@Nonnull User user) {
		String result = user.getContactName();
		return (result == null) ? user.getName() : result;
	}

	/**
	 * Returns the ids of some threads.
	 *
	 * @param threads	The threads.
	 * @return	A new mutable list of their ids, in order.
	 */
	private static @Nonnull List<String> ids(@Nonnull List<MessageThread> threads) {
		List<String> result = new ArrayList<>(threads.size());
		for (MessageThread thread : threads) {
			result.add(thread.getBizId());
		}
		return result;
	}

	/**
	 * Shortens text to a length, as {@link DefaultCockpit#shorten(String, int)} does.
	 *
	 * @param value	The text, or {@code null}.
	 * @param maxLength	The most characters to keep.
	 * @return	The text, shortened to fit; {@code null} for {@code null}.
	 */
	private static @Nullable String shorten(@Nullable String value, int maxLength) {
		return DefaultCockpit.shorten(value, maxLength);
	}

	/**
	 * Returns a time a query gave as a timestamp.
	 *
	 * @param value	The value, a date or {@code null}.
	 * @return	The timestamp, or {@code null}.
	 */
	private static @Nullable Timestamp timestamp(@Nullable Object value) {
		if (value instanceof Timestamp timestamp) {
			return timestamp;
		}
		return (value instanceof java.util.Date date) ? new Timestamp(date) : null;
	}

	/**
	 * Formats a time as ISO 8601 in UTC, as {@link java.time.Instant#toString()} does.
	 *
	 * @param time	The time.
	 * @return	The formatted time, or {@code null} for {@code null}.
	 */
	private static @Nullable String iso(@Nullable Timestamp time) {
		return (time == null) ? null : time.toInstant().toString();
	}
}
