package org.skyve.impl.cockpit;

import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.function.Consumer;
import java.util.function.Function;

import org.apache.commons.lang3.StringUtils;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.cockpit.InboxLink;
import org.skyve.cockpit.InboxProvider;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.model.document.field.LengthField;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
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
import jakarta.persistence.EntityManager;
import jakarta.persistence.EntityTransaction;

/**
 * Skyve's {@link Cockpit}, and the {@link InternalCockpit} operations its servlet uses: notifications and reminders
 * stored as {@code admin.Notification} and {@code admin.Reminder} rows, and the messages ({@link #messages()}).
 *
 * <p>Every query is BizQL whose {@code where} clause names the user's id and customer (or, for the job's operations,
 * the customer), and runs with customer-wide document permission scopes, because no role has privileges on the
 * documents: with the user's own scopes a query would return nothing.
 *
 * <p>The job's operations ({@link #getDueReminderIds(int)}, {@link #fireReminder(String)},
 * {@link #markFiredWithoutNotification(String)}, {@link #purgeReadNotifications()},
 * {@link #purgeUnreadNotifications()} and {@link #deleteFiredReminders()}) are package-private, for
 * {@link CockpitJob} alone, rather than part of the {@link Cockpit} interface that applications see.
 *
 * <p>The messages of the {@link ValidationException}s it throws, which the cockpit's panel shows as they are, are
 * {@code cockpit.server.*} i18n keys, in the language of the thread persistence's user.
 *
 * <p>The inbox providers and the per-user count cache are in an {@link InboxRegistry}, one for each
 * {@code DefaultCockpit}, so a new one starts with no provider. The inbox's reading methods
 * ({@link #countInbox(User)}, {@link #inboxGroups(User)} and {@link #inboxItems(User, String, int, int)}) are
 * {@link DefaultCockpitInbox}'s, which calls the providers with the user's own document permission scopes.
 *
 * <p>Thread-safe: holds only the inbox registry, which is safe for concurrent use, and the stateless
 * {@code DefaultCockpitInbox} that reads it.
 */
public class DefaultCockpit implements InternalCockpit {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultCockpit.class);

	/** The most user ids one {@link #inboxChanged(Collection)} takes. */
	private static final int MAX_USERS_PER_CHANGE = 1_000;

	// The text attributes shortened to the lengths their documents declare
	private static final String TITLE = "title";
	private static final String TEXT = "text";
	private static final String FROM_NAME = "fromName";
	private static final String LINK_MODULE_NAME = "linkModuleName";
	private static final String LINK_DOCUMENT_NAME = "linkDocumentName";
	private static final String ABOUT_MODULE_NAME = "aboutModuleName";
	private static final String ABOUT_DOCUMENT_NAME = "aboutDocumentName";
	private static final String ABOUT_BIZ_KEY = "aboutBizKey";

	/** How many hours a fired reminder counts towards its owner's {@link Cockpit#MAX_UNFIRED_REMINDERS}. */
	private static final int CAP_WINDOW_HOURS = 24;

	/** Ends text that was shortened to fit. */
	private static final String ELLIPSIS = "…";

	private static final String USER_ID = "userId";
	private static final String CUSTOMER = "customer";
	private static final String BIZ_ID = "bizId";
	private static final String NOW = "now";
	private static final String KIND = "kind";
	private static final String BEFORE = "before";
	private static final String BEFORE_ID = "beforeId";
	private static final String CUTOFF = "cutoff";

	private static final String SELECT = "select bean from ";
	private static final String SELECT_COUNT = "select count(bean) from ";
	private static final String DELETE = "delete from ";
	private static final String WHERE_CUSTOMER = " where bean.bizCustomer = :" + CUSTOMER;
	private static final String NOTIFICATIONS = "{" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.NOTIFICATION_DOCUMENT_NAME + "} as bean";
	private static final String REMINDERS = "{" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.REMINDER_DOCUMENT_NAME + "} as bean";
	private static final String RECIPIENT_IS_USER = " where bean.recipientUserId = :" + USER_ID + " and bean.bizCustomer = :" + CUSTOMER;
	private static final String OWNER_IS_USER = " where bean.ownerUserId = :" + USER_ID + " and bean.bizCustomer = :" + CUSTOMER;
	private static final String AND_ID = " and bean.bizId = :" + BIZ_ID;

	private static final String MESSAGE_KIND = "message";
	private static final String MENTION_KIND = "mention";
	// message and mention notifications are counted, and marked read, with their thread
	private static final String NOT_A_MESSAGE = " and bean.kind <> :" + MESSAGE_KIND + " and bean.kind <> :" + MENTION_KIND;
	private static final String COUNT_UNREAD = SELECT_COUNT + NOTIFICATIONS + RECIPIENT_IS_USER + " and bean.readTime is null" + NOT_A_MESSAGE;
	private static final String SELECT_NOTIFICATIONS = SELECT + NOTIFICATIONS + RECIPIENT_IS_USER;
	// after the last one shown in the order NEWEST_FIRST gives
	private static final String AND_AFTER_IN_NEWEST_FIRST = " and (bean.createdTime < :" + BEFORE +
																" or (bean.createdTime = :" + BEFORE + " and bean.bizId < :" + BEFORE_ID + "))";
	private static final String NEWEST_FIRST = " order by bean.createdTime desc, bean.bizId desc";
	private static final String MARK_ALL_READ = "update " + NOTIFICATIONS + " set bean.readTime = :" + NOW + RECIPIENT_IS_USER + " and bean.readTime is null" +
													NOT_A_MESSAGE;
	private static final String SELECT_REMINDERS = SELECT + REMINDERS + OWNER_IS_USER;
	private static final String UNFIRED_DUE_FIRST = " and bean.firedTime is null order by bean.dueTime, bean.bizId";
	// what counts towards the cap: a user's other unfired reminders, and the reminder
	// notifications they got since the window began, which they cannot delete or re-arm
	private static final String COUNT_OTHER_UNFIRED = SELECT_COUNT + REMINDERS + OWNER_IS_USER +
															" and bean.firedTime is null and bean.bizId <> :" + BIZ_ID;
	private static final String COUNT_RECENT_REMINDER_NOTIFICATIONS = SELECT_COUNT + NOTIFICATIONS + RECIPIENT_IS_USER +
																			" and bean.kind = :" + KIND + " and bean.createdTime >= :" + CUTOFF;
	private static final String SELECT_DUE_REMINDER_IDS = "select bean.bizId from " + REMINDERS + WHERE_CUSTOMER +
															" and bean.firedTime is null and bean.dueTime <= :" + NOW +
															" order by bean.dueTime, bean.bizId";
	private static final String STILL_DUE = " and bean.firedTime is null and bean.dueTime <= :" + NOW;
	private static final String SELECT_DUE_REMINDER = SELECT + REMINDERS + WHERE_CUSTOMER + AND_ID + STILL_DUE;
	private static final String MARK_FIRED = "update " + REMINDERS + " set bean.firedTime = :" + NOW + WHERE_CUSTOMER + AND_ID + STILL_DUE;
	private static final String SELECT_USER_NAME = "select bean." + AppConstants.USER_NAME_ATTRIBUTE_NAME + " from {" +
													AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.USER_DOCUMENT_NAME + "} as bean" +
													WHERE_CUSTOMER + AND_ID;
	private static final String PURGE_READ_NOTIFICATIONS = DELETE + NOTIFICATIONS + WHERE_CUSTOMER +
																" and bean.readTime < :" + CUTOFF;
	private static final String PURGE_UNREAD_NOTIFICATIONS = DELETE + NOTIFICATIONS + WHERE_CUSTOMER +
																" and bean.readTime is null and bean.createdTime < :" + CUTOFF;
	private static final String DELETE_FIRED_REMINDERS = DELETE + REMINDERS + WHERE_CUSTOMER +
															" and bean.firedTime < :" + CUTOFF;

	/** This node's inbox providers and per-user count cache. */
	private final InboxRegistry inboxRegistry = new InboxRegistry();

	/** Calls the providers of {@link #inboxRegistry} for the inbox's reading methods. */
	private final DefaultCockpitInbox inbox = new DefaultCockpitInbox(inboxRegistry);

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull NotificationBuilder notify(@Nonnull User recipient) {
		return new DefaultNotificationBuilder(recipient);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull ReminderBuilder remind(@Nonnull User owner) {
		return new DefaultReminderBuilder(owner);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void addInboxProvider(@Nonnull Customer customer, @Nonnull InboxProvider provider) {
		inboxRegistry.add(customer.getName(), provider);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void removeInboxProvider(@Nonnull Customer customer, @Nonnull String name) {
		inboxRegistry.remove(customer.getName(), name);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void inboxChanged(@Nonnull User user) {
		inboxChanged(List.of(user.getId()));
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>The push waits for the commit when the thread's persistence is in a transaction that
	 * {@link Persistence#addAfterCommit(org.skyve.util.ThrowingRunnable)} can hand over: one that is active, with a
	 * user. It is added with {@link AbstractHibernatePersistence#addAfterCommitWithoutTransaction}, which runs it as
	 * {@code addAfterCommit} would, but with no transaction begun, so a push holds no database connection. The
	 * after-commit action forgets the counts again before it pushes, as a count fetched between the call and the
	 * commit read the rows from before the change.
	 */
	@Override
	public void inboxChanged(@Nonnull Collection<String> userIds) {
		if (userIds.size() > MAX_USERS_PER_CHANGE) {
			throw new IllegalArgumentException("One inboxChanged takes at most " + MAX_USERS_PER_CHANGE + " user ids, not " + userIds.size());
		}
		// every id is checked before any count is forgotten, so that a refusal changes nothing
		for (String userId : userIds) {
			if (StringUtils.isBlank(userId)) {
				throw new IllegalArgumentException("An inboxChanged user id must not be null or blank");
			}
		}
		if (! userIds.isEmpty()) {
			// the caller's collection may change before the commit
			List<String> ids = List.copyOf(userIds);
			forgetCounts(ids);
			AbstractHibernatePersistence committing = committingPersistence();
			if (committing != null) {
				committing.addAfterCommitWithoutTransaction(() -> {
					forgetCounts(ids);
					pushInboxChanged(ids);
				});
			}
			else {
				pushInboxChanged(ids);
			}
		}
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public boolean canOpen(@Nonnull User user, @Nonnull InboxLink link) {
		CockpitLinks.Checked checked = new CockpitLinks(user, null).check(link);
		return (checked != null) && (checked.access() != CockpitLinks.Access.NOWHERE);
	}

	/**
	 * Forgets some users' cached inbox counts.
	 *
	 * @param userIds	The users' ids.
	 */
	private void forgetCounts(@Nonnull List<String> userIds) {
		for (String userId : userIds) {
			inboxRegistry.forgetCount(userId);
		}
	}

	/**
	 * Pushes {@link InternalCockpit#INBOX_CHANGED} to some users, in one push message.
	 *
	 * @param userIds	The users' ids; not empty.
	 */
	private static void pushInboxChanged(@Nonnull List<String> userIds) {
		PushMessage push = new PushMessage().cockpit(INBOX_CHANGED);
		for (String userId : userIds) {
			push.user(userId);
		}
		EXT.push(push);
	}

	/**
	 * Returns the calling thread's persistence when it is in a transaction whose commit would run an action added with
	 * {@link Persistence#addAfterCommit(org.skyve.util.ThrowingRunnable)}: a persistence is bound (none is made here),
	 * it has a user, whom the action runs as, and its transaction is active, as Skyve's {@code commit} checks before it
	 * hands the actions over. A rollback-only transaction counts: its commit drops the action, as nothing changed.
	 *
	 * @return	The persistence, or {@code null} when a push cannot wait for a commit.
	 */
	@SuppressWarnings({"resource", "null", "java:S2583", "java:S2589"}) // getUser() and the entity manager are annotated non-null, but either can be null
	private static @Nullable AbstractHibernatePersistence committingPersistence() {
		if (! (AbstractPersistence.isPresent() && (AbstractPersistence.get() instanceof AbstractHibernatePersistence p))) {
			return null;
		}
		EntityManager em = p.getEntityManager();
		EntityTransaction transaction = (em == null) ? null : em.getTransaction();
		return ((p.getUser() != null) && (transaction != null) && transaction.isActive()) ? p : null;
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public long countInbox(@Nonnull User user) {
		return inbox.countInbox(user);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<InboxGroup> inboxGroups(@Nonnull User user) {
		return inbox.inboxGroups(user);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nullable InboxItems inboxItems(@Nonnull User user, @Nonnull String provider, int offset, int limit) {
		return inbox.inboxItems(user, provider, offset, limit);
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Cost: a new {@code DefaultCockpitMessages}, which holds no state.
	 */
	@Override
	public @Nonnull CockpitMessages messages() {
		return new DefaultCockpitMessages();
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>The {@link Kind#message} and {@link Kind#mention} notifications are left out: each such message is counted
	 * once, in its thread's unread counter, the Messages tab's part of the badge.
	 */
	@Override
	public long countUnreadNotifications(@Nonnull User user) {
		Number result = elevated(p -> notMessages(forUser(p.newBizQL(COUNT_UNREAD), user)).scalarResult(Number.class));
		return (result == null) ? 0L : result.longValue();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<Notification> getNotifications(@Nonnull User user,
															@Nullable Timestamp before,
															@Nullable String beforeId,
															int maxResults) {
		if ((before == null) != (beforeId == null)) {
			throw new IllegalArgumentException("A page continues from both the created time and the bizId of the last one shown");
		}
		return elevated(p -> {
			BizQL query;
			if (before == null) {
				query = p.newBizQL(SELECT_NOTIFICATIONS + NEWEST_FIRST);
			}
			else {
				query = p.newBizQL(SELECT_NOTIFICATIONS + AND_AFTER_IN_NEWEST_FIRST + NEWEST_FIRST);
				query.putParameter(BEFORE, before);
				query.putParameter(BEFORE_ID, beforeId);
			}
			return forUser(query, user).setMaxResults(maxResults).beanResults();
		});
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public boolean markNotificationRead(@Nonnull User user, @Nonnull String notificationId) {
		return elevated(p -> {
			Notification notification = notification(p, user, notificationId);
			if (notification == null) {
				return Boolean.FALSE;
			}
			markRead(p, notification);
			return Boolean.TRUE;
		}).booleanValue();
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>The {@link Kind#message} and {@link Kind#mention} notifications are left as they are: reading their thread
	 * marks them read.
	 */
	@Override
	public int markAllNotificationsRead(@Nonnull User user) {
		return elevated(p -> Integer.valueOf(notMessages(forUser(p.newBizQL(MARK_ALL_READ), user)).putParameter(NOW, new Timestamp()).execute())).intValue();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<Reminder> getUnfiredReminders(@Nonnull User user) {
		return elevated(p -> forUser(p.newBizQL(SELECT_REMINDERS + UNFIRED_DUE_FIRST), user).beanResults());
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nullable Reminder getReminder(@Nonnull User owner, @Nonnull String reminderId) {
		return elevated(p -> reminder(p, owner, reminderId));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull Reminder newReminder(@Nonnull User owner) {
		Reminder result = Reminder.newInstance(owner);
		result.setOwnerUserId(owner.getId());
		return result;
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull Reminder saveReminder(@Nonnull User owner, @Nonnull Reminder reminder) {
		if ((! owner.getId().equals(reminder.getOwnerUserId())) || (! Objects.equals(owner.getCustomerName(), reminder.getBizCustomer()))) {
			throw new IllegalArgumentException("The reminder is not this user's");
		}
		return elevated(p -> shortenAndSave(p, reminder));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public boolean deleteReminder(@Nonnull User owner, @Nonnull String reminderId) {
		return elevated(p -> {
			Reminder reminder = reminder(p, owner, reminderId);
			if (reminder == null) {
				return Boolean.FALSE;
			}
			p.delete(reminder);
			return Boolean.TRUE;
		}).booleanValue();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nullable Reminder remindAgain(@Nonnull User user, @Nonnull String notificationId, @Nonnull Timestamp due) {
		return elevated(p -> {
			Notification notification = notification(p, user, notificationId);
			if (notification == null) {
				return null;
			}
			if (notification.getKind() != Kind.reminder) {
				throw new ValidationException(new Message(Util.nullSafeI18n("cockpit.server.notAReminder")));
			}

			Reminder result = newReminder(user);
			result.setDueTime(due);
			result.setText(notification.getTitle());
			String moduleName = notification.getLinkModuleName();
			if (moduleName != null) {
				result.setAboutModuleName(moduleName);
				result.setAboutDocumentName(notification.getLinkDocumentName());
				result.setAboutBizId(notification.getLinkBizId());
				result.setAboutBizKey(notification.getText());
			}
			result = shortenAndSave(p, result);
			markRead(p, notification);
			return result;
		});
	}

	/**
	 * Returns the ids of the reminders of the customer of the persistence's user that are due (at or before now) and
	 * have not fired, due first, for {@link CockpitJob}, which runs as each customer's super user and fires each in a
	 * transaction of its own.
	 *
	 * @param maxResults	The most ids to return, so that one run's work is bounded.
	 * @return	A new mutable list; never {@code null}.
	 */
	static @Nonnull List<String> getDueReminderIds(int maxResults) {
		return elevated(p -> p.newBizQL(SELECT_DUE_REMINDER_IDS)
								.putParameter(CUSTOMER, p.getUser().getCustomerName())
								.putParameter(NOW, new Timestamp())
								.setMaxResults(maxResults)
								.scalarResults(String.class));
	}

	/**
	 * Fires a reminder of the customer of the persistence's user, for {@link CockpitJob}: creates its
	 * {@link Kind#reminder} notification and sets its fired time.
	 *
	 * <p>The notification is for the reminder's owner, with the owner's {@code bizUserId} and
	 * {@code bizDataGroupId}. Its title is the reminder's text, its text the bizKey of the record the reminder is
	 * about, its link that record, and its created time now, when it fires: a reminder can fire long after it was due
	 * (one made with a past due time, or after the job was not running), and a notification created at that due time
	 * would sort below newer ones and could be purged unread by the same run. The caller commits and then pushes
	 * {@link #ACTIVITY} to the owner.
	 *
	 * <p>It fires only while the reminder is still unfired and due: one the user moved into the future, fired
	 * elsewhere or deleted since its id was read is left alone. When its owner can no longer use the cockpit (they
	 * lost their cockpit role, are the customer's public user, or are gone or inactive), it is marked fired without a
	 * notification, as a reminder that fails is, since nobody could see one.
	 *
	 * <p>Cost: whether the owner can still use the cockpit is decided once per owner per run and kept in
	 * {@code owners}: the first of an owner's reminders costs a query for their user name, one for their roles (on a
	 * connection of the repository's own) and, for one who can, the public-user check
	 * ({@link org.skyve.metadata.repository.ProvidedRepository#retrievePublicUserName(String)}); the rest cost nothing
	 * more.
	 *
	 * @param reminderId	The reminder's bizId, from {@link #getDueReminderIds(int)}.
	 * @param owners	The run's answers so far, by owner id: whether the owner can still be given a notification.
	 * @return	The fired reminder, or {@code null} when it is no longer unfired and due, or was marked fired without a
	 * 			notification because its owner can no longer use the cockpit.
	 * @throws org.skyve.domain.messages.OptimisticLockException	when the user saved the reminder while it was being
	 * 			fired, so that the user's version stands.
	 * @throws PublicUserUnknownException	when whether the owner is the public user cannot be found out, so that the
	 * 			reminder is left unfired for the next run.
	 */
	static @Nullable Reminder fireReminder(@Nonnull String reminderId, @Nonnull Map<String, Boolean> owners) {
		return elevated(p -> {
			Reminder reminder = p.newBizQL(SELECT_DUE_REMINDER)
									.putParameter(CUSTOMER, p.getUser().getCustomerName())
									.putParameter(BIZ_ID, reminderId)
									.putParameter(NOW, new Timestamp())
									.beanResult();
			if (reminder == null) {
				return null;
			}
			Timestamp now = new Timestamp();
			String ownerId = reminder.getOwnerUserId();
			Boolean ownerCan = owners.get(ownerId);
			if (ownerCan == null) {
				ownerCan = Boolean.valueOf(canOwnerBeGivenAnything(p, reminder));
				owners.put(ownerId, ownerCan);
			}
			if (! ownerCan.booleanValue()) {
				LOGGER.info("The cockpit job marked reminder {} fired without a notification, as its owner {} can no longer use the cockpit",
								reminderId, reminder.getOwnerUserId());
				reminder.setFiredTime(now);
				p.save(reminder);
				return null;
			}

			// The notification is the owner's: take their id and data group from the reminder
			Notification notification = Notification.newInstance(p.getUser());
			String ownerUserId = reminder.getOwnerUserId();
			if (ownerUserId != null) {
				notification.setBizUserId(ownerUserId);
			}
			notification.setBizDataGroupId(reminder.getBizDataGroupId());
			notification.setRecipientUserId(ownerUserId);
			notification.setKind(Kind.reminder);
			notification.setTitle(reminder.getText());
			notification.setText(reminder.getAboutBizKey());
			notification.setLinkModuleName(reminder.getAboutModuleName());
			notification.setLinkDocumentName(reminder.getAboutDocumentName());
			notification.setLinkBizId(reminder.getAboutBizId());
			notification.setCreatedTime(now);
			shortenAndSave(p, notification);

			reminder.setFiredTime(now);
			return p.save(reminder);
		});
	}

	/**
	 * Tells whether a reminder's owner can still be given a notification ({@link #canBeGivenAnything(User)}), from
	 * their user and roles as they are now, not as a session holds them.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param reminder	The reminder.
	 * @return	{@code false} when the owner is no longer a user of the reminder's customer, is inactive or has no roles,
	 * 			cannot use the cockpit, or is the public user.
	 * @throws PublicUserUnknownException	when whether the owner is the public user cannot be found out.
	 */
	private static boolean canOwnerBeGivenAnything(@Nonnull Persistence p, @Nonnull Reminder reminder) {
		String userName = p.newBizQL(SELECT_USER_NAME)
							.putParameter(BIZ_ID, reminder.getOwnerUserId())
							.putParameter(CUSTOMER, reminder.getBizCustomer())
							.scalarResult(String.class);
		if (userName == null) {
			return false;
		}
		UserImpl owner = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal(reminder.getBizCustomer() + '/' + userName);
		if ((owner == null) || (! ProvidedRepositoryFactory.getNullSafe().populatePermissions(owner))) {
			return false;
		}
		try {
			return canBeGivenAnything(owner);
		}
		catch (DomainException e) {
			throw new PublicUserUnknownException(e);
		}
	}

	/**
	 * Thrown when firing a reminder cannot find out whether its owner is the customer's public user, which the next
	 * run may well find out, so {@link CockpitJob} leaves the reminder unfired instead of marking it fired.
	 */
	static final class PublicUserUnknownException extends RuntimeException {
		private static final long serialVersionUID = 6530118230791841347L;

		/**
		 * Creates one for the lookup's failure.
		 *
		 * @param cause	The lookup's failure.
		 */
		PublicUserUnknownException(@Nonnull DomainException cause) {
			super(cause);
		}
	}

	/**
	 * Marks a reminder of the customer of the persistence's user fired without a notification, for {@link CockpitJob},
	 * when firing it failed, so that it is not tried again every minute. Only a reminder that is still unfired and due
	 * is marked, so one the user has moved meanwhile is left alone. The caller commits.
	 *
	 * @param reminderId	The reminder's bizId.
	 * @return	The number of reminders marked, 0 or 1.
	 */
	static int markFiredWithoutNotification(@Nonnull String reminderId) {
		return elevated(p -> Integer.valueOf(p.newBizQL(MARK_FIRED)
												.putParameter(CUSTOMER, p.getUser().getCustomerName())
												.putParameter(BIZ_ID, reminderId)
												.putParameter(NOW, new Timestamp())
												.execute())).intValue();
	}

	/**
	 * Deletes the notifications of the customer of the persistence's user that were read more than
	 * {@code cockpit.notificationRetentionDays} ago, for {@link CockpitJob}.
	 *
	 * @return	The number of notifications deleted.
	 */
	static int purgeReadNotifications() {
		return deleteBefore(PURGE_READ_NOTIFICATIONS, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS);
	}

	/**
	 * Deletes the unread notifications of the customer of the persistence's user that were created more than
	 * {@code cockpit.unreadNotificationRetentionDays} ago, for {@link CockpitJob}, so that notifications nobody reads
	 * cannot fill the table for ever.
	 *
	 * @return	The number of notifications deleted.
	 */
	static int purgeUnreadNotifications() {
		return deleteBefore(PURGE_UNREAD_NOTIFICATIONS, UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS);
	}

	/**
	 * Deletes the reminders of the customer of the persistence's user that fired more than
	 * {@code cockpit.notificationRetentionDays} ago, for {@link CockpitJob}. Their notifications do not need them.
	 *
	 * @return	The number of reminders deleted.
	 */
	static int deleteFiredReminders() {
		return deleteBefore(DELETE_FIRED_REMINDERS, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS);
	}

	/**
	 * Runs a bulk delete for the customer of the persistence's user, with a cutoff some days ago.
	 *
	 * @param bizQL	The delete statement, with {@code :customer} and {@code :cutoff} parameters.
	 * @param days	How many days ago the cutoff is.
	 * @return	The number of rows deleted.
	 */
	private static int deleteBefore(@Nonnull String bizQL, int days) {
		// TimeUnit converts in long arithmetic: int days * 86,400,000 would overflow at 25 days
		Timestamp cutoff = new Timestamp(System.currentTimeMillis() - TimeUnit.DAYS.toMillis(days));
		return elevated(p -> Integer.valueOf(p.newBizQL(bizQL)
												.putParameter(CUSTOMER, p.getUser().getCustomerName())
												.putParameter(CUTOFF, cutoff)
												.execute())).intValue();
	}

	/**
	 * Applies a function to the calling thread's persistence with customer-wide document permission scopes, which are
	 * reset afterwards.
	 *
	 * @param <R>	The function's result type.
	 * @param work	The work, whose queries restrict themselves to a user or customer.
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
		return query.putParameter(USER_ID, user.getId()).putParameter(CUSTOMER, user.getCustomerName());
	}

	/**
	 * Binds the {@code :message} and {@code :mention} parameters of the condition that leaves out message notifications.
	 *
	 * @param query	The query.
	 * @return	The query.
	 */
	private static @Nonnull BizQL notMessages(@Nonnull BizQL query) {
		return query.putParameter(MESSAGE_KIND, Kind.message).putParameter(MENTION_KIND, Kind.mention);
	}

	/**
	 * Finds one of a user's notifications.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param user	The user the notification must be for.
	 * @param notificationId	The notification's bizId.
	 * @return	The notification, or {@code null} when the user has no such notification.
	 */
	private static @Nullable Notification notification(@Nonnull Persistence p, @Nonnull User user, @Nonnull String notificationId) {
		return forUser(p.newBizQL(SELECT_NOTIFICATIONS + AND_ID), user).putParameter(BIZ_ID, notificationId).beanResult();
	}

	/**
	 * Finds one of a user's reminders.
	 *
	 * @param p	The persistence, with elevated scopes.
	 * @param owner	The user the reminder must be for.
	 * @param reminderId	The reminder's bizId.
	 * @return	The reminder, or {@code null} when the user has no such reminder.
	 */
	private static @Nullable Reminder reminder(@Nonnull Persistence p, @Nonnull User owner, @Nonnull String reminderId) {
		return forUser(p.newBizQL(SELECT_REMINDERS + AND_ID), owner).putParameter(BIZ_ID, reminderId).beanResult();
	}

	/**
	 * Sets a notification's read time to now and saves it, unless it is read already.
	 *
	 * @param p	The persistence.
	 * @param notification	The notification.
	 */
	private static void markRead(@Nonnull Persistence p, @Nonnull Notification notification) {
		if (notification.getReadTime() == null) {
			notification.setReadTime(new Timestamp());
			p.save(notification);
		}
	}

	/**
	 * Shortens a notification's text fields to the lengths its document declares and saves it, on the persistence
	 * given and in its transaction: {@link NotificationBuilder#send()}'s own, or the servlet's for a message's
	 * notifications ({@link DefaultCockpitMessages}). Whether the recipient may be given it is the caller's check.
	 *
	 * @param p	The persistence.
	 * @param notification	The notification.
	 * @return	The saved notification.
	 */
	static @Nonnull Notification shortenAndSave(@Nonnull Persistence p, @Nonnull Notification notification) {
		Document document = document(p, notification);
		notification.setTitle(shorten(notification.getTitle(), length(document, TITLE)));
		notification.setText(shorten(notification.getText(), length(document, TEXT)));
		notification.setFromName(shorten(notification.getFromName(), length(document, FROM_NAME)));
		notification.setLinkModuleName(shorten(notification.getLinkModuleName(), length(document, LINK_MODULE_NAME)));
		notification.setLinkDocumentName(shorten(notification.getLinkDocumentName(), length(document, LINK_DOCUMENT_NAME)));
		return p.save(notification);
	}

	/**
	 * Shortens a reminder's text fields to the lengths its document declares and saves it. A reminder that has not
	 * fired (one being created or updated) is refused unless it is due in the future, and when its owner's other
	 * unfired reminders and the reminder notifications they got in the last {@value #CAP_WINDOW_HOURS} hours come to
	 * {@link Cockpit#MAX_UNFIRED_REMINDERS}, so a user gets at most about that many reminder
	 * notifications a day. The notifications are counted, not fired reminders, so deleting a fired reminder frees no
	 * place; and a notification created in the window outlives it, as users cannot delete one and neither purge reaches
	 * it (both retentions are at least a day).
	 *
	 * @param p	The persistence.
	 * @param reminder	The reminder.
	 * @return	The saved reminder.
	 * @throws ValidationException	when the reminder is not due in the future, or the owner has too many reminders.
	 */
	private static @Nonnull Reminder shortenAndSave(@Nonnull Persistence p, @Nonnull Reminder reminder) {
		if (reminder.getFiredTime() == null) {
			long now = System.currentTimeMillis();
			Timestamp due = reminder.getDueTime();
			if ((due != null) && (due.getTime() <= now)) {
				throw new ValidationException(new Message(Util.nullSafeI18n("cockpit.server.dueInFuture")));
			}
			Number unfired = p.newBizQL(COUNT_OTHER_UNFIRED)
								.putParameter(USER_ID, reminder.getOwnerUserId())
								.putParameter(CUSTOMER, reminder.getBizCustomer())
								.putParameter(BIZ_ID, reminder.getBizId())
								.scalarResult(Number.class);
			Number fired = p.newBizQL(COUNT_RECENT_REMINDER_NOTIFICATIONS)
								.putParameter(USER_ID, reminder.getOwnerUserId())
								.putParameter(CUSTOMER, reminder.getBizCustomer())
								.putParameter(KIND, Kind.reminder)
								.putParameter(CUTOFF, new Timestamp(now - TimeUnit.HOURS.toMillis(CAP_WINDOW_HOURS)))
								.scalarResult(Number.class);
			long counted = ((unfired == null) ? 0L : unfired.longValue()) + ((fired == null) ? 0L : fired.longValue());
			if (counted >= MAX_UNFIRED_REMINDERS) {
				throw new ValidationException(new Message(Util.nullSafeI18n("cockpit.server.tooManyReminders",
																			String.valueOf(MAX_UNFIRED_REMINDERS))));
			}
		}
		Document document = document(p, reminder);
		reminder.setText(shorten(reminder.getText(), length(document, TEXT)));
		reminder.setAboutModuleName(shorten(reminder.getAboutModuleName(), length(document, ABOUT_MODULE_NAME)));
		reminder.setAboutDocumentName(shorten(reminder.getAboutDocumentName(), length(document, ABOUT_DOCUMENT_NAME)));
		reminder.setAboutBizKey(shorten(reminder.getAboutBizKey(), length(document, ABOUT_BIZ_KEY)));
		return p.save(reminder);
	}

	/**
	 * Returns a bean's document, as the customer of the persistence's user has it.
	 *
	 * @param p	The persistence.
	 * @param bean	The bean.
	 * @return	The document.
	 */
	private static @Nonnull Document document(@Nonnull Persistence p, @Nonnull Bean bean) {
		Customer customer = p.getUser().getCustomer();
		return customer.getModule(bean.getBizModule()).getDocument(customer, bean.getBizDocument());
	}

	/**
	 * Returns the length a document declares for a text attribute.
	 *
	 * @param document	The document.
	 * @param attributeName	The attribute.
	 * @return	Its length.
	 * @throws IllegalStateException	when the document has no such text attribute, so that a renamed attribute fails
	 * 									loudly rather than turning shortening off.
	 */
	private static int length(@Nonnull Document document, @Nonnull String attributeName) {
		Attribute attribute = document.getAttribute(attributeName);
		if (attribute instanceof LengthField field) {
			return field.getLength();
		}
		throw new IllegalStateException(document.getOwningModuleName() + '.' + document.getName() + " has no text attribute " + attributeName);
	}

	/**
	 * Shortens text to a length, ending it in an ellipsis when it is cut.
	 *
	 * @param value	The text, or {@code null}.
	 * @param maxLength	The most characters to keep, the ellipsis included.
	 * @return	The text unchanged when it fits, otherwise its shortened form; {@code null} for {@code null}.
	 */
	static @Nullable String shorten(@Nullable String value, int maxLength) {
		return (value == null) ? null : StringUtils.abbreviate(value, ELLIPSIS, maxLength);
	}

	/**
	 * Tells whether a user can be given notifications and reminders: one who can use the cockpit and is not their
	 * customer's public user, whom the cockpit's panel and endpoint refuse, so that nobody could ever see them.
	 *
	 * <p>Cost: for a user who can use the cockpit, one
	 * {@link org.skyve.metadata.repository.ProvidedRepository#retrievePublicUserName(String)}.
	 *
	 * @param user	The recipient or owner.
	 * @return	{@code true} when a notification or reminder may be written for the user.
	 * @throws org.skyve.domain.messages.DomainException	when the customer's public user cannot be found out, so that
	 * 			nothing is written.
	 */
	private static boolean canBeGivenAnything(@Nonnull User user) {
		return user.canUseCockpit() && (! ProvidedRepositoryFactory.isPublicUser(user, ProvidedRepositoryFactory.getNullSafe()));
	}

	/**
	 * Saves a notification or reminder in a transaction of its own, as a super user copied from the user it is for,
	 * then pushes {@link Cockpit#ACTIVITY} to that user.
	 *
	 * <p>The new persistence is not bound to the thread, and closing it leaves the caller's thread-bound persistence
	 * in place. A failure of the save is rolled back and thrown, and nothing is pushed; saves flush, so a database
	 * error surfaces there. The push is sent after the commit returns. A failure to roll back or close is logged, so
	 * that it does not hide the first failure.
	 *
	 * @param user	The user the notification or reminder is for.
	 * @param save	Saves the notification or reminder with the persistence it is given.
	 * @throws IllegalStateException	when the calling thread's persistence has no user, which saving needs.
	 */
	@SuppressWarnings({"null", "java:S2589"}) // getUser() is annotated non-null, but a persistence made for a thread with no Skyve user has none
	private static void saveOnItsOwn(@Nonnull User user, @Nonnull Consumer<Persistence> save) {
		// saving validates as the thread's user, so say so rather than fail inside the validation
		if ((! AbstractPersistence.isPresent()) || (AbstractPersistence.get().getUser() == null)) {
			throw new IllegalStateException("The cockpit needs the calling thread's persistence to have a user, " +
												"as it has in a Skyve request, job or background task");
		}
		AbstractHibernatePersistence p = null;
		try {
			p = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
			p.setUser(new SuperUser(user));
			p.begin();
			save.accept(p);
			p.commit(false);
		}
		catch (RuntimeException e) {
			rollbackQuietly(p);
			throw e;
		}
		finally {
			closeQuietly(p);
		}
		EXT.push(new PushMessage().cockpit(ACTIVITY).user(user));
	}

	/**
	 * Tells whether a persistence's transaction can only roll back, as after a failure that something caught. Skyve's
	 * {@code commit} would then roll it back and return as if it had committed, so a caller that must know checks this
	 * first: the cockpit's servlet, job and message audit log.
	 *
	 * <p>The entity manager is annotated non-null, but Skyve's {@code commit} notes that it can be null after a relogin,
	 * and checks, as this does.
	 *
	 * @param p	The persistence.
	 * @return	{@code true} when its transaction is active and rollback-only.
	 */
	@SuppressWarnings({"resource", "null", "java:S2583"}) // the persistence owns its entity manager, which can be null
	public static boolean isRollbackOnly(@Nonnull AbstractPersistence p) {
		EntityManager em = p.getEntityManager();
		EntityTransaction transaction = (em == null) ? null : em.getTransaction();
		return (transaction != null) && transaction.isActive() && transaction.getRollbackOnly();
	}

	/**
	 * Ends a persistence's transaction with a rollback, whatever its state, logging rather than throwing a failure, so
	 * that it does not hide the failure that caused it. Package-private, for the cockpit's own persistences
	 * ({@link MessageAuditServiceImpl}'s too).
	 *
	 * <p>Not {@code rollback()}: a failed flush leaves Hibernate's transaction rollback-only, which Skyve's
	 * {@code rollback()} leaves active, so closing would hand the connection back mid-transaction. Committing a
	 * rollback-only transaction rolls it back and ends it, and {@code commit(false)} leaves the caller's thread-bound
	 * persistence alone.
	 *
	 * @param p	The persistence, or {@code null} when it was never made.
	 */
	static void rollbackQuietly(@Nullable AbstractHibernatePersistence p) {
		if (p != null) {
			try {
				p.setRollbackOnly();
				p.commit(false);
			}
			catch (Exception e) {
				LOGGER.error("Failed to roll back a cockpit transaction", e);
			}
		}
	}

	/**
	 * Closes a persistence, logging rather than throwing a failure. Package-private, for the cockpit's own
	 * persistences ({@link MessageAuditServiceImpl}'s too).
	 *
	 * @param p	The persistence, or {@code null} when it was never made.
	 */
	static void closeQuietly(@Nullable AbstractHibernatePersistence p) {
		if (p != null) {
			try {
				p.close();
			}
			catch (Exception e) {
				LOGGER.error("Failed to close a cockpit persistence", e);
			}
		}
	}

	/**
	 * Builds a notification for {@link Cockpit#notify(User)}.
	 */
	private static final class DefaultNotificationBuilder implements NotificationBuilder {
		private final User recipient;
		private final Notification notification;

		/**
		 * Creates a {@link Kind#system} notification for the recipient.
		 *
		 * @param recipient	The user to notify.
		 */
		private DefaultNotificationBuilder(@Nonnull User recipient) {
			this.recipient = recipient;
			notification = Notification.newInstance(recipient);
			notification.setRecipientUserId(recipient.getId());
			notification.setKind(Kind.system);
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public @Nonnull NotificationBuilder title(@Nonnull String title) {
			notification.setTitle(title);
			return this;
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public @Nonnull NotificationBuilder text(@Nullable String text) {
			notification.setText(text);
			return this;
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public @Nonnull NotificationBuilder link(@Nonnull Bean bean) {
			notification.setLinkModuleName(bean.getBizModule());
			notification.setLinkDocumentName(bean.getBizDocument());
			notification.setLinkBizId(bean.getBizId());
			return this;
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public @Nonnull NotificationBuilder from(@Nonnull User user) {
			notification.setFromUserId(user.getId());
			String name = user.getContactName();
			notification.setFromName((name == null) ? user.getName() : name);
			return this;
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public void send() {
			if (canBeGivenAnything(recipient)) {
				notification.setCreatedTime(new Timestamp());
				saveOnItsOwn(recipient, p -> shortenAndSave(p, notification));
			}
			else {
				LOGGER.debug("Cockpit notification not sent: user {} cannot use the cockpit or is the public user", recipient.getId());
			}
		}
	}

	/**
	 * Builds a reminder for {@link Cockpit#remind(User)}.
	 */
	private final class DefaultReminderBuilder implements ReminderBuilder {
		private final User owner;
		private final Reminder reminder;

		/**
		 * Creates a reminder for its owner.
		 *
		 * @param owner	The user to remind.
		 */
		private DefaultReminderBuilder(@Nonnull User owner) {
			this.owner = owner;
			reminder = newReminder(owner);
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public @Nonnull ReminderBuilder at(@Nonnull Timestamp due) {
			reminder.setDueTime(new Timestamp(due.getTime()));
			return this;
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public @Nonnull ReminderBuilder text(@Nonnull String text) {
			reminder.setText(text);
			return this;
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public @Nonnull ReminderBuilder about(@Nonnull Bean bean) {
			reminder.setAboutModuleName(bean.getBizModule());
			reminder.setAboutDocumentName(bean.getBizDocument());
			reminder.setAboutBizId(bean.getBizId());
			reminder.setAboutBizKey(bean.getBizKey());
			return this;
		}

		/**
		 * {@inheritDoc}
		 */
		@Override
		public void save() {
			if (canBeGivenAnything(owner)) {
				saveOnItsOwn(owner, p -> shortenAndSave(p, reminder));
			}
			else {
				LOGGER.debug("Cockpit reminder not saved: user {} cannot use the cockpit or is the public user", owner.getId());
			}
		}
	}
}
