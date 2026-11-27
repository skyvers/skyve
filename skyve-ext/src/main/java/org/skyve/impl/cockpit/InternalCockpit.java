package org.skyve.impl.cockpit;

import java.util.List;

import org.skyve.cockpit.Cockpit;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The cockpit's own operations, for Skyve's {@code CockpitServlet}: what the panel reads and changes of a user's
 * notifications and reminders. Not for applications, which use {@link Cockpit}; these change as the panel does.
 *
 * <p>Every method runs in the calling thread's persistence and transaction ({@link org.skyve.CORE#getPersistence()}):
 * the caller commits, and pushes {@link Cockpit#ACTIVITY} to the user after its commit. They read and write the
 * cockpit's documents with customer-wide document permission scopes, because no role has privileges on them, and
 * restrict every read and write to the given user's id and customer. The messages ({@link #messages()}) follow the
 * same contract, and return the pushes for the caller to send after its commit; message auditing alone commits its own
 * log ({@link MessageAuditService}).
 *
 * <p>{@link CockpitStaticSingleton} holds the implementation, which {@link org.skyve.EXT#getCockpit()} gives
 * applications as a {@link Cockpit}.
 *
 * <p>Thread-safe: implementations hold no mutable state.
 */
public interface InternalCockpit extends Cockpit {
	/**
	 * The {@code what} of the cockpit push item ({@link org.skyve.util.PushMessage#cockpit(String, String)}, with the
	 * thread's id) sent to a thread's members when its messages or membership change. The panel fetches the counts
	 * when it arrives, and the thread's newest messages when that thread is open.
	 */
	public static final String MESSAGES_CHANGED = "messages";

	/**
	 * Returns the cockpit's messages: threads, posting, reading, the user directory and message auditing.
	 *
	 * @return	The messaging service; never {@code null}.
	 */
	@Nonnull CockpitMessages messages();

	/**
	 * Counts the user's unread notifications, which is the Activity tab's part of the cockpit's badge.
	 *
	 * @param user	The user whose notifications to count.
	 * @return	The number of the user's notifications that have no read time, but those about messages
	 * 			({@link Notification.Kind#message} and {@link Notification.Kind#mention}), which their thread counts.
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
	 * Marks every one of the user's unread notifications read, with one update statement, but those about messages
	 * ({@link Notification.Kind#message} and {@link Notification.Kind#mention}), which reading their thread marks.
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
	 * @throws ValidationException	when the reminder has no due time or text, or it has not fired and either is not
	 * 									due in the future or the owner's other unfired reminders and the reminder
	 * 									notifications they got in the last 24 hours come to
	 * 									{@value Cockpit#MAX_UNFIRED_REMINDERS} already.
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
	 * 									the user's unfired reminders and the reminder notifications they got in the last
	 * 									24 hours come to {@value Cockpit#MAX_UNFIRED_REMINDERS} already.
	 */
	@Nullable Reminder remindAgain(@Nonnull User user, @Nonnull String notificationId, @Nonnull Timestamp due);
}
