package org.skyve.cockpit;

import java.util.List;

import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The cockpit service: a user's notifications and reminders, shown in the cockpit panel's Activity tab.
 *
 * <p>Obtained through {@link org.skyve.EXT#getCockpit()}, or injected as {@code @Inject Cockpit cockpit;}.
 * Application code uses {@link #notify(User)} and {@link #remind(User)}, which write in a transaction of their own.
 * Every other method runs in the calling thread's persistence and transaction ({@link org.skyve.CORE#getPersistence()}):
 * the caller commits, and pushes {@link #ACTIVITY} to the user after its commit. Those methods read and write the
 * cockpit's documents with customer-wide document permission scopes, because no role has privileges on them, and
 * restrict every read and write to the given user's id and customer (or, for the job's methods, to the customer of
 * the persistence's user).
 *
 * <p>Notifications and reminders are written only for users who can use the cockpit
 * ({@link User#canUseCockpit()}); for any other user {@link NotificationBuilder#send()} and
 * {@link ReminderBuilder#save()} do nothing, as nobody could ever see what they wrote.
 *
 * <p>Text longer than a field holds is shortened to fit, ending in an ellipsis, rather than refused: a title to 200
 * characters, a notification's text, a reminder's text and a sender's name as their documents allow.
 *
 * <p>Thread-safe: implementations hold no mutable state.
 */
public interface Cockpit {
	/**
	 * The {@code what} of the cockpit push item ({@link org.skyve.util.PushMessage#cockpit(String)}) sent when a user's
	 * notifications or reminders change. The panel fetches the counts when it arrives.
	 */
	public static final String ACTIVITY = "activity";

	/**
	 * Starts a notification for a user, to be sent with {@link NotificationBuilder#send()}.
	 *
	 * <p>For example {@code EXT.getCockpit().notify(user).title("Timesheet approved").link(timesheet).send();}
	 *
	 * @param recipient	The user to notify; the notification takes this user's {@code bizUserId},
	 * 					{@code bizDataGroupId} and customer.
	 * @return	A new builder; not thread-safe.
	 */
	@Nonnull NotificationBuilder notify(@Nonnull User recipient);

	/**
	 * Starts a reminder for a user, to be saved with {@link ReminderBuilder#save()}.
	 *
	 * <p>For example {@code EXT.getCockpit().remind(user).at(due).text("Chase the invoice").about(invoice).save();}
	 *
	 * @param owner	The user to remind; the reminder takes this user's {@code bizUserId}, {@code bizDataGroupId}
	 * 				and customer.
	 * @return	A new builder; not thread-safe.
	 */
	@Nonnull ReminderBuilder remind(@Nonnull User owner);

	/**
	 * Counts the user's unread notifications, which is the Activity tab's part of the cockpit's badge.
	 *
	 * @param user	The user whose notifications to count.
	 * @return	The number of the user's notifications that have no read time.
	 */
	long countUnreadNotifications(@Nonnull User user);

	/**
	 * Returns a page of the user's notifications, newest first.
	 *
	 * <p>Notifications created at the same time are in a stable order, by bizId descending, so that a page that ends
	 * among equal times is continued by asking again with {@code before} set to that time and dropping the ids
	 * already shown.
	 *
	 * @param user	The user whose notifications to return.
	 * @param before	Only notifications created at or before this time (inclusive), or {@code null} for the newest.
	 * @param maxResults	The most notifications to return; at least 1.
	 * @return	A new mutable list, at most {@code maxResults} long; never {@code null}.
	 */
	@Nonnull List<Notification> getNotifications(@Nonnull User user, @Nullable Timestamp before, int maxResults);

	/**
	 * Marks one of the user's notifications read, if it is unread.
	 *
	 * @param user	The user the notification must be for.
	 * @param notificationId	The notification's bizId.
	 * @return	{@code true} when the user has the notification (read now or already), {@code false} when there is
	 * 			no such notification for this user.
	 */
	boolean markNotificationRead(@Nonnull User user, @Nonnull String notificationId);

	/**
	 * Marks every one of the user's unread notifications read, with one update statement.
	 *
	 * @param user	The user whose notifications to mark.
	 * @return	The number of notifications marked.
	 */
	int markAllNotificationsRead(@Nonnull User user);

	/**
	 * Returns the user's reminders that have not fired, due first (then by bizId).
	 *
	 * @param user	The user whose reminders to return.
	 * @return	A new mutable list; never {@code null}.
	 */
	@Nonnull List<Reminder> getUnfiredReminders(@Nonnull User user);

	/**
	 * Returns one of the user's reminders, fired or not.
	 *
	 * @param owner	The user the reminder must be for.
	 * @param reminderId	The reminder's bizId.
	 * @return	The reminder, or {@code null} when there is no such reminder for this user in their customer.
	 */
	@Nullable Reminder getReminder(@Nonnull User owner, @Nonnull String reminderId);

	/**
	 * Creates a new, unsaved reminder for a user, with its owner set; save it with {@link #saveReminder(Reminder)}.
	 *
	 * @param owner	The user to remind; the reminder takes this user's {@code bizUserId}, {@code bizDataGroupId}
	 * 				and customer.
	 * @return	The new reminder.
	 */
	@Nonnull Reminder newReminder(@Nonnull User owner);

	/**
	 * Saves a reminder that came from {@link #newReminder(User)} or {@link #getReminder(User, String)}, shortening its
	 * text to fit.
	 *
	 * @param reminder	The reminder to save.
	 * @return	The saved reminder, which may be another instance.
	 * @throws ValidationException	when the reminder has no due time or text.
	 */
	@Nonnull Reminder saveReminder(@Nonnull Reminder reminder);

	/**
	 * Deletes one of the user's reminders.
	 *
	 * @param owner	The user the reminder must be for.
	 * @param reminderId	The reminder's bizId.
	 * @return	{@code true} when it was deleted, {@code false} when there is no such reminder for this user.
	 */
	boolean deleteReminder(@Nonnull User owner, @Nonnull String reminderId);

	/**
	 * Makes a new reminder from one of the user's {@link Notification.Kind#reminder} notifications ("Remind me
	 * again"), and marks the notification read.
	 *
	 * <p>The new reminder's text is the notification's title, and it is about the record the notification links to,
	 * with the notification's text as that record's bizKey (or about nothing when the notification links to no
	 * record). Reminding again from a read notification, or more than once, is allowed.
	 *
	 * @param user	The user the notification must be for.
	 * @param notificationId	The notification's bizId.
	 * @param due	When the new reminder is due; it must be in the future.
	 * @return	The new, saved reminder, or {@code null} when there is no such notification for this user.
	 * @throws ValidationException	when the notification is not a reminder's or {@code due} is not in the future.
	 */
	@Nullable Reminder remindAgain(@Nonnull User user, @Nonnull String notificationId, @Nonnull Timestamp due);

	/**
	 * Returns the reminders of the customer of the persistence's user that are due (at or before now) and have not
	 * fired, due first. Used by the cockpit's job, which runs as each customer's super user.
	 *
	 * @return	A new mutable list; never {@code null}.
	 */
	@Nonnull List<Reminder> getDueReminders();

	/**
	 * Fires a reminder: creates its {@link Notification.Kind#reminder} notification and sets its fired time.
	 *
	 * <p>The notification is for the reminder's owner, with the owner's {@code bizUserId} and
	 * {@code bizDataGroupId}. Its title is the reminder's text, its text the bizKey of the record the reminder is
	 * about, its link that record, and its created time the reminder's due time. The caller commits and then pushes
	 * {@link #ACTIVITY} to the owner.
	 *
	 * @param reminder	The reminder to fire, from {@link #getDueReminders()}.
	 * @return	The saved notification.
	 */
	@Nonnull Notification fireReminder(@Nonnull Reminder reminder);

	/**
	 * Deletes the notifications of the customer of the persistence's user that were read more than
	 * {@code cockpit.notificationRetentionDays} ago. Unread notifications are kept, however old.
	 *
	 * @return	The number of notifications deleted.
	 */
	int purgeReadNotifications();

	/**
	 * Deletes the reminders of the customer of the persistence's user that fired more than
	 * {@code cockpit.notificationRetentionDays} ago. Their notifications do not need them.
	 *
	 * @return	The number of reminders deleted.
	 */
	int deleteFiredReminders();

	/**
	 * Builds and sends one notification; from {@link Cockpit#notify(User)}. Not thread-safe.
	 */
	public static interface NotificationBuilder {
		/**
		 * Sets the notification's title, which is required.
		 *
		 * @param title	The title; shortened to 200 characters.
		 * @return	This builder.
		 */
		@Nonnull NotificationBuilder title(@Nonnull String title);

		/**
		 * Sets the notification's short text.
		 *
		 * @param text	The text, or {@code null} for none; shortened to 500 characters.
		 * @return	This builder.
		 */
		@Nonnull NotificationBuilder text(@Nullable String text);

		/**
		 * Links the notification to a record, by its module, document and bizId.
		 *
		 * @param bean	The record; it need not be committed, but a link to a record that never is shows as gone.
		 * @return	This builder.
		 */
		@Nonnull NotificationBuilder link(@Nonnull Bean bean);

		/**
		 * Sets the user who caused the notification, by their id and contact name (or user name when they have no
		 * contact name).
		 *
		 * @param user	The user.
		 * @return	This builder.
		 */
		@Nonnull NotificationBuilder from(@Nonnull User user);

		/**
		 * Writes the notification in a transaction of its own, commits it and then pushes {@link Cockpit#ACTIVITY}
		 * to the recipient. Does nothing when the recipient cannot use the cockpit.
		 *
		 * <p>Like sending an email, a notification is sent when this method returns: it is not undone if the caller's
		 * transaction later rolls back, so notify once the work it is about has succeeded. The caller's own
		 * persistence stays bound to the thread and usable. The separate transaction cannot see the caller's
		 * uncommitted rows, which is why a link is stored as names and an id, not a foreign key.
		 *
		 * <p>Precondition: the calling thread's persistence has a user, as it has in any Skyve request, job or
		 * background task; saving validates the notification as that user's customer.
		 *
		 * @throws ValidationException	when the notification has no title.
		 * @throws RuntimeException	when it cannot be written; nothing is pushed.
		 */
		void send();
	}

	/**
	 * Builds and saves one reminder; from {@link Cockpit#remind(User)}. Not thread-safe.
	 */
	public static interface ReminderBuilder {
		/**
		 * Sets when the reminder is due, which is required. A reminder due in the past fires within a minute.
		 *
		 * @param due	The due time; copied.
		 * @return	This builder.
		 */
		@Nonnull ReminderBuilder at(@Nonnull Timestamp due);

		/**
		 * Sets what to remind the user of, which is required.
		 *
		 * @param text	The text; shortened to 500 characters.
		 * @return	This builder.
		 */
		@Nonnull ReminderBuilder text(@Nonnull String text);

		/**
		 * Sets the record the reminder is about, by its module, document, bizId and current bizKey.
		 *
		 * @param bean	The record.
		 * @return	This builder.
		 */
		@Nonnull ReminderBuilder about(@Nonnull Bean bean);

		/**
		 * Writes the reminder in a transaction of its own, commits it and then pushes {@link Cockpit#ACTIVITY} to
		 * its owner. Does nothing when the owner cannot use the cockpit.
		 *
		 * <p>The reminder is saved when this method returns: it is not undone if the caller's transaction later rolls
		 * back. The caller's own persistence stays bound to the thread and usable.
		 *
		 * <p>Precondition: the calling thread's persistence has a user, as it has in any Skyve request, job or
		 * background task; saving validates the reminder as that user's customer.
		 *
		 * @throws ValidationException	when the reminder has no due time or text.
		 * @throws RuntimeException	when it cannot be written; nothing is pushed.
		 */
		void save();
	}
}
