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
 * restrict every read and write to the given user's id and customer. The cockpit's job (firing reminders and purging)
 * is not part of this interface.
 *
 * <p>Notifications and reminders are written only for users who can use the cockpit
 * ({@link User#canUseCockpit()}) and are not their customer's public user; for any other user
 * {@link NotificationBuilder#send()} and {@link ReminderBuilder#save()} do nothing, as nobody could ever see what they
 * wrote.
 *
 * <p>Text longer than a field holds is shortened to fit, ending in an ellipsis, rather than refused, to the lengths
 * the {@code admin.Notification} and {@code admin.Reminder} documents declare (a title 200 characters, a text 500).
 * A user has at most {@value #MAX_UNFIRED_REMINDERS} reminders that have not fired; saving another is refused.
 *
 * <p>Reminders are fired by Skyve's cockpit job, which runs every minute only on an instance whose job scheduler runs
 * ({@code jobScheduler} is true) and only for customers with cockpit roles.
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
	 * The most reminders that have not fired that one user can have; saving another throws a
	 * {@link ValidationException}.
	 */
	public static final int MAX_UNFIRED_REMINDERS = 200;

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
	 * <p>The order is by created time, then by bizId, both descending, and the next page starts after the last
	 * notification shown: pass its created time and bizId as {@code before} and {@code beforeId}. Times have whole
	 * seconds and reminders fall due on whole minutes, so many notifications can share one created time; the bizId
	 * keeps such a run from repeating a page or stalling the paging.
	 *
	 * @param user	The user whose notifications to return.
	 * @param before	The created time of the last notification shown, or {@code null} for the first page.
	 * @param beforeId	The bizId of the last notification shown, or {@code null} for the first page; given exactly
	 * 					when {@code before} is.
	 * @param maxResults	The most notifications to return; at least 1.
	 * @return	A new mutable list of the notifications after that one in this order, at most {@code maxResults} long;
	 * 			never {@code null}.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given.
	 */
	@Nonnull List<Notification> getNotifications(@Nonnull User user,
													@Nullable Timestamp before,
													@Nullable String beforeId,
													int maxResults);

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
	 * Creates a new, unsaved reminder for a user, with its owner set; save it with {@link #saveReminder(User, Reminder)}.
	 *
	 * @param owner	The user to remind; the reminder takes this user's {@code bizUserId}, {@code bizDataGroupId}
	 * 				and customer.
	 * @return	The new reminder.
	 */
	@Nonnull Reminder newReminder(@Nonnull User owner);

	/**
	 * Saves one of the user's reminders, from {@link #newReminder(User)} or {@link #getReminder(User, String)},
	 * shortening its text to fit.
	 *
	 * @param owner	The user the reminder must be for.
	 * @param reminder	The reminder to save.
	 * @return	The saved reminder, which may be another instance.
	 * @throws IllegalArgumentException	when the reminder is not the owner's (another user's or another customer's).
	 * @throws ValidationException	when the reminder has no due time or text, or it has not fired and the owner has
	 * 									{@value #MAX_UNFIRED_REMINDERS} other reminders that have not fired.
	 */
	@Nonnull Reminder saveReminder(@Nonnull User owner, @Nonnull Reminder reminder);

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
	 * @throws ValidationException	when the notification is not a reminder's, {@code due} is not in the future, or
	 * 									the user has {@value #MAX_UNFIRED_REMINDERS} reminders that have not fired.
	 */
	@Nullable Reminder remindAgain(@Nonnull User user, @Nonnull String notificationId, @Nonnull Timestamp due);

	/**
	 * Builds and sends one notification; from {@link Cockpit#notify(User)}. Single use: call {@link #send()} once.
	 * Not thread-safe.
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
		 * to the recipient. Does nothing when the recipient cannot use the cockpit or is the customer's public user.
		 *
		 * <p>Like sending an email, a notification is sent when this method returns: it is not undone if the caller's
		 * transaction later rolls back, so notify once the work it is about has succeeded. The caller's own
		 * persistence stays bound to the thread and usable. The separate transaction cannot see the caller's
		 * uncommitted rows, which is why a link is stored as names and an id, not a foreign key.
		 *
		 * <p>Precondition: the calling thread's persistence has a user in the recipient's customer, as it has in any
		 * Skyve request, job or background task: saving validates the notification against that user's customer's
		 * metadata.
		 *
		 * <p>Cost: for each call, a second database connection and transaction, and before them a query for the
		 * customer's public user on a connection of its own; so do not call it in a long loop.
		 *
		 * @throws IllegalStateException	when the calling thread's persistence has no user.
		 * @throws ValidationException	when the notification has no title.
		 * @throws RuntimeException	when the save fails; saves flush, so a database error surfaces here, before the
		 * 							commit, and nothing is pushed. A failure inside the commit itself is only logged by
		 * 							Skyve's persistence, and the push still goes.
		 */
		void send();
	}

	/**
	 * Builds and saves one reminder; from {@link Cockpit#remind(User)}. Single use: call {@link #save()} once.
	 * Not thread-safe.
	 */
	public static interface ReminderBuilder {
		/**
		 * Sets when the reminder is due, which is required. A reminder due in the past fires within a minute, on an
		 * instance whose job scheduler runs.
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
		 * its owner. Does nothing when the owner cannot use the cockpit or is the customer's public user.
		 *
		 * <p>The reminder is saved when this method returns: it is not undone if the caller's transaction later rolls
		 * back. The caller's own persistence stays bound to the thread and usable.
		 *
		 * <p>Precondition: the calling thread's persistence has a user in the owner's customer, as it has in any
		 * Skyve request, job or background task: saving validates the reminder against that user's customer's
		 * metadata.
		 *
		 * <p>Cost: for each call, a second database connection and transaction, and before them a query for the
		 * customer's public user on a connection of its own; so do not call it in a long loop.
		 *
		 * @throws IllegalStateException	when the calling thread's persistence has no user.
		 * @throws ValidationException	when the reminder has no due time or text, or the owner has
		 * 									{@value Cockpit#MAX_UNFIRED_REMINDERS} reminders that have not fired.
		 * @throws RuntimeException	when the save fails; saves flush, so a database error surfaces here, before the
		 * 							commit, and nothing is pushed. A failure inside the commit itself is only logged by
		 * 							Skyve's persistence, and the push still goes.
		 */
		void save();
	}
}
