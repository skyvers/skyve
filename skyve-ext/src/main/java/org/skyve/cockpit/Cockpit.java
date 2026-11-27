package org.skyve.cockpit;

import org.skyve.domain.Bean;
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
 * What the cockpit's panel reads and changes through its servlet, and the cockpit's job (firing reminders and
 * purging), are not part of this interface.
 *
 * <p>Notifications and reminders are written only for users who can use the cockpit
 * ({@link User#canUseCockpit()}) and are not their customer's public user; for any other user
 * {@link NotificationBuilder#send()} and {@link ReminderBuilder#save()} do nothing, as nobody could ever see what they
 * wrote.
 *
 * <p>Text longer than a field holds is shortened to fit, ending in an ellipsis, rather than refused, to the lengths
 * the {@code admin.Notification} and {@code admin.Reminder} documents declare (a title 200 characters, a text 500).
 * A user's unfired reminders and the reminder notifications they got in the last 24 hours may come to at most
 * {@value #MAX_UNFIRED_REMINDERS}, so a user gets at most about that many reminder notifications a day; saving another
 * reminder is refused, as is one that is not due in the future (plan decision 64): something due now is a
 * notification.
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
	 * The most that one user's unfired reminders and the reminder notifications they got in the last 24 hours can come
	 * to; saving another reminder throws a {@link ValidationException}.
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
		 * <p>Cost: for each call, a second database connection and transaction, and before them a check for the
		 * customer's public user ({@link org.skyve.metadata.repository.ProvidedRepository#retrievePublicUserName(String)});
		 * so do not call it in a long loop.
		 *
		 * @throws IllegalStateException	when the calling thread's persistence has no user.
		 * @throws ValidationException	when the notification has no title.
		 * @throws org.skyve.domain.messages.DomainException	when the customer's public user cannot be found out;
		 * 							nothing is written.
		 * @throws RuntimeException	when the save fails; saves flush, so a database error surfaces here, and nothing
		 * 							is pushed. The push is sent after the commit returns.
		 */
		void send();
	}

	/**
	 * Builds and saves one reminder; from {@link Cockpit#remind(User)}. Single use: call {@link #save()} once.
	 * Not thread-safe.
	 */
	public static interface ReminderBuilder {
		/**
		 * Sets when the reminder is due, which is required and must be in the future when it is saved: for something
		 * due now, send a notification ({@link Cockpit#notify(User)}). It fires within a minute of then, on an instance
		 * whose job scheduler runs.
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
		 * <p>Cost: for each call, a second database connection and transaction, and before them a check for the
		 * customer's public user ({@link org.skyve.metadata.repository.ProvidedRepository#retrievePublicUserName(String)});
		 * so do not call it in a long loop.
		 *
		 * @throws IllegalStateException	when the calling thread's persistence has no user.
		 * @throws ValidationException	when the reminder has no due time or text, is not due in the future (send a
		 * 									notification for something due now), or the owner's unfired reminders and the
		 * 									reminder notifications they got in the last 24 hours come to
		 * 									{@value Cockpit#MAX_UNFIRED_REMINDERS} already.
		 * @throws org.skyve.domain.messages.DomainException	when the customer's public user cannot be found out;
		 * 							nothing is written.
		 * @throws RuntimeException	when the save fails; saves flush, so a database error surfaces here, and nothing
		 * 							is pushed. The push is sent after the commit returns.
		 */
		void save();
	}
}
