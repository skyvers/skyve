package org.skyve.impl.cockpit;

import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.function.Consumer;
import java.util.function.Function;

import org.apache.commons.lang3.StringUtils;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.BizQL;
import org.skyve.persistence.Persistence;
import org.skyve.util.PushMessage;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's {@link Cockpit}: notifications and reminders stored as {@code admin.Notification} and
 * {@code admin.Reminder} rows.
 *
 * <p>Every query is BizQL whose {@code where} clause names the user's id and customer (or, for the job's methods,
 * the customer), and runs with customer-wide document permission scopes, because no role has privileges on the
 * documents: with the user's own scopes a query would return nothing.
 *
 * <p>Thread-safe: holds no state.
 */
public class DefaultCockpit implements Cockpit {
	/** The longest notification title, as {@code admin.Notification.title} holds. */
	private static final int TITLE_LENGTH = 200;
	/** The longest notification or reminder text, as {@code admin.Notification.text} and {@code admin.Reminder.text} hold. */
	private static final int TEXT_LENGTH = 500;
	/** The longest sender name, as {@code admin.Notification.fromName} holds. */
	private static final int FROM_NAME_LENGTH = 200;
	/** The longest module or document name, as the link and about name fields hold. */
	private static final int NAME_LENGTH = 128;
	/** The longest bizKey, as {@code admin.Reminder.aboutBizKey} holds. */
	private static final int BIZ_KEY_LENGTH = 1024;
	/** Ends text that was shortened to fit. */
	private static final String ELLIPSIS = "…";

	private static final String USER_ID = "userId";
	private static final String CUSTOMER = "customer";
	private static final String BIZ_ID = "bizId";
	private static final String NOW = "now";
	private static final String BEFORE = "before";
	private static final String CUTOFF = "cutoff";

	private static final String SELECT = "select bean from ";
	private static final String WHERE_CUSTOMER = " where bean.bizCustomer = :" + CUSTOMER;
	private static final String NOTIFICATIONS = "{" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.NOTIFICATION_DOCUMENT_NAME + "} as bean";
	private static final String REMINDERS = "{" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.REMINDER_DOCUMENT_NAME + "} as bean";
	private static final String RECIPIENT_IS_USER = " where bean.recipientUserId = :" + USER_ID + " and bean.bizCustomer = :" + CUSTOMER;
	private static final String OWNER_IS_USER = " where bean.ownerUserId = :" + USER_ID + " and bean.bizCustomer = :" + CUSTOMER;
	private static final String AND_ID = " and bean.bizId = :" + BIZ_ID;

	private static final String COUNT_UNREAD = "select count(bean) from " + NOTIFICATIONS + RECIPIENT_IS_USER + " and bean.readTime is null";
	private static final String SELECT_NOTIFICATIONS = SELECT + NOTIFICATIONS + RECIPIENT_IS_USER;
	private static final String AND_CREATED_AT_OR_BEFORE = " and bean.createdTime <= :" + BEFORE;
	private static final String NEWEST_FIRST = " order by bean.createdTime desc, bean.bizId desc";
	private static final String MARK_ALL_READ = "update " + NOTIFICATIONS + " set bean.readTime = :" + NOW + RECIPIENT_IS_USER + " and bean.readTime is null";
	private static final String SELECT_REMINDERS = SELECT + REMINDERS + OWNER_IS_USER;
	private static final String UNFIRED_DUE_FIRST = " and bean.firedTime is null order by bean.dueTime, bean.bizId";
	private static final String SELECT_DUE_REMINDERS = SELECT + REMINDERS + WHERE_CUSTOMER +
															" and bean.firedTime is null and bean.dueTime <= :" + NOW +
															" order by bean.dueTime, bean.bizId";
	private static final String PURGE_READ_NOTIFICATIONS = "delete from " + NOTIFICATIONS + WHERE_CUSTOMER +
																" and bean.readTime < :" + CUTOFF;
	private static final String DELETE_FIRED_REMINDERS = "delete from " + REMINDERS + WHERE_CUSTOMER +
															" and bean.firedTime < :" + CUTOFF;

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
	public long countUnreadNotifications(@Nonnull User user) {
		Number result = elevated(p -> forUser(p.newBizQL(COUNT_UNREAD), user).scalarResult(Number.class));
		return (result == null) ? 0L : result.longValue();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<Notification> getNotifications(@Nonnull User user, @Nullable Timestamp before, int maxResults) {
		return elevated(p -> {
			BizQL query;
			if (before == null) {
				query = p.newBizQL(SELECT_NOTIFICATIONS + NEWEST_FIRST);
			}
			else {
				query = p.newBizQL(SELECT_NOTIFICATIONS + AND_CREATED_AT_OR_BEFORE + NEWEST_FIRST);
				query.putParameter(BEFORE, before);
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
	 */
	@Override
	public int markAllNotificationsRead(@Nonnull User user) {
		return elevated(p -> Integer.valueOf(forUser(p.newBizQL(MARK_ALL_READ), user).putParameter(NOW, new Timestamp()).execute())).intValue();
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
	public @Nonnull Reminder saveReminder(@Nonnull Reminder reminder) {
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
				throw new ValidationException(new Message("Only a reminder can remind you again."));
			}
			if (due.getTime() <= System.currentTimeMillis()) {
				throw new ValidationException(new Message("A reminder must be due in the future."));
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
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<Reminder> getDueReminders() {
		return elevated(p -> p.newBizQL(SELECT_DUE_REMINDERS)
								.putParameter(CUSTOMER, p.getUser().getCustomerName())
								.putParameter(NOW, new Timestamp())
								.beanResults());
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull Notification fireReminder(@Nonnull Reminder reminder) {
		return elevated(p -> {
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
			notification.setCreatedTime(reminder.getDueTime());
			notification = shortenAndSave(p, notification);

			reminder.setFiredTime(new Timestamp());
			p.save(reminder);
			return notification;
		});
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public int purgeReadNotifications() {
		return deleteBefore(PURGE_READ_NOTIFICATIONS);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public int deleteFiredReminders() {
		return deleteBefore(DELETE_FIRED_REMINDERS);
	}

	/**
	 * Runs a bulk delete for the customer of the persistence's user, with a cutoff of
	 * {@link UtilImpl#COCKPIT_NOTIFICATION_RETENTION_DAYS} ago.
	 *
	 * @param bizQL	The delete statement, with {@code :customer} and {@code :cutoff} parameters.
	 * @return	The number of rows deleted.
	 */
	private static int deleteBefore(@Nonnull String bizQL) {
		// TimeUnit converts in long arithmetic: int days * 86,400,000 would overflow at 25 days
		Timestamp cutoff = new Timestamp(System.currentTimeMillis() - TimeUnit.DAYS.toMillis(UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS));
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
	 * Shortens a notification's text fields to fit and saves it.
	 *
	 * @param p	The persistence.
	 * @param notification	The notification.
	 * @return	The saved notification.
	 */
	private static @Nonnull Notification shortenAndSave(@Nonnull Persistence p, @Nonnull Notification notification) {
		notification.setTitle(shorten(notification.getTitle(), TITLE_LENGTH));
		notification.setText(shorten(notification.getText(), TEXT_LENGTH));
		notification.setFromName(shorten(notification.getFromName(), FROM_NAME_LENGTH));
		notification.setLinkModuleName(shorten(notification.getLinkModuleName(), NAME_LENGTH));
		notification.setLinkDocumentName(shorten(notification.getLinkDocumentName(), NAME_LENGTH));
		return p.save(notification);
	}

	/**
	 * Shortens a reminder's text fields to fit and saves it.
	 *
	 * @param p	The persistence.
	 * @param reminder	The reminder.
	 * @return	The saved reminder.
	 */
	private static @Nonnull Reminder shortenAndSave(@Nonnull Persistence p, @Nonnull Reminder reminder) {
		reminder.setText(shorten(reminder.getText(), TEXT_LENGTH));
		reminder.setAboutModuleName(shorten(reminder.getAboutModuleName(), NAME_LENGTH));
		reminder.setAboutDocumentName(shorten(reminder.getAboutDocumentName(), NAME_LENGTH));
		reminder.setAboutBizKey(shorten(reminder.getAboutBizKey(), BIZ_KEY_LENGTH));
		return p.save(reminder);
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
	 * Saves a notification or reminder in a transaction of its own, as a super user copied from the user it is for,
	 * then pushes {@link Cockpit#ACTIVITY} to that user.
	 *
	 * <p>The new persistence is not bound to the thread, and closing it leaves the caller's thread-bound persistence
	 * in place. The push is made only once the commit has worked; a failure is rolled back and thrown.
	 *
	 * @param user	The user the notification or reminder is for.
	 * @param save	Saves the notification or reminder with the persistence it is given.
	 */
	private static void saveOnItsOwn(@Nonnull User user, @Nonnull Consumer<Persistence> save) {
		AbstractHibernatePersistence p = null;
		try {
			p = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
			p.setUser(new SuperUser(user));
			p.begin();
			save.accept(p);
			p.commit(false);
		}
		catch (RuntimeException e) {
			if (p != null) {
				p.rollback();
			}
			throw e;
		}
		finally {
			if (p != null) {
				p.close();
			}
		}
		EXT.push(new PushMessage().cockpit(ACTIVITY).user(user));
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
			if (recipient.canUseCockpit()) {
				notification.setCreatedTime(new Timestamp());
				saveOnItsOwn(recipient, p -> shortenAndSave(p, notification));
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
			if (owner.canUseCockpit()) {
				saveOnItsOwn(owner, p -> shortenAndSave(p, reminder));
			}
		}
	}
}
