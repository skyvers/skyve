package org.skyve.cockpit;

import java.util.Collection;

import org.skyve.domain.Bean;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The cockpit service: a user's notifications and reminders, shown in the cockpit panel's Activity tab, and the
 * inbox providers whose items the Inbox tab shows.
 *
 * <p>Obtained through {@link org.skyve.EXT#getCockpit()}, or injected as {@code @Inject Cockpit cockpit;}.
 * Application code uses {@link #notify(User)} and {@link #remind(User)}, which write in a transaction of their own,
 * registers its {@link InboxProvider}s with {@link #addInboxProvider(Customer, InboxProvider)}, and tells the cockpit
 * that a user's inbox items changed with {@link #inboxChanged(User)}. What the cockpit's panel reads and changes
 * through its servlet, and the cockpit's job (firing reminders and purging), are not part of this interface.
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
 * reminder is refused, as is one that is not due in the future: something due now is a notification.
 *
 * <p>Reminders are fired by Skyve's cockpit job, which runs every minute only on an instance whose job scheduler runs
 * ({@code jobScheduler} is true) and only for customers with cockpit roles.
 *
 * <p>Thread-safe: Skyve's implementation holds the inbox providers and a per-user cache of the inbox count, both safe
 * for concurrent use, and no other state.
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
	 * Registers an inbox provider for a customer, whose users' Inbox tab then shows its items.
	 *
	 * <p>Call it from an {@link org.skyve.metadata.controller.Observer}'s {@code startup(customer)}, which runs once
	 * for each customer, before metadata validation and with no persistence; registering touches no database. Register
	 * once for each customer: a provider is never shown to another customer's users. The Inbox tab shows a customer's
	 * groups in the order their providers were registered. A provider registered again under the same
	 * {@link InboxProvider#name()} for the same customer replaces the earlier one and keeps its place in that order.
	 * There is no limit on the number of providers.
	 *
	 * <p>Side effects: forgets every user's cached inbox count on this server, so that the badge does not count a
	 * replaced provider's items.
	 *
	 * <p>Complexity: O(c + p) in the number of customers with providers and of this customer's providers.
	 *
	 * @param customer	The customer whose users see the provider.
	 * @param provider	The provider; thread-safe (see {@link InboxProvider}).
	 * @throws IllegalArgumentException	when the provider's name is blank; thrown from {@code startup}, it stops the
	 * 									application starting.
	 */
	void addInboxProvider(@Nonnull Customer customer, @Nonnull InboxProvider provider);

	/**
	 * Removes a customer's inbox provider; an unknown name does nothing. Call it from the
	 * {@link org.skyve.metadata.controller.Observer}'s {@code shutdown(customer)}.
	 *
	 * <p>Side effects: when a provider was removed, forgets every user's cached inbox count on this server, so that
	 * the badge does not count its items.
	 *
	 * @param customer	The customer the provider was registered for.
	 * @param name	The provider's {@link InboxProvider#name()}.
	 * @throws IllegalArgumentException	when the name is blank.
	 */
	void removeInboxProvider(@Nonnull Customer customer, @Nonnull String name);

	/**
	 * Tells the cockpit that a user's inbox items changed: forgets that user's cached inbox count on this server and
	 * pushes {@code inbox} to the user, so that the panel fetches again. The push carries no content.
	 *
	 * <p>Call it when a user's items change, from an action, a Bizlet, a job or anywhere else. Inside a transaction,
	 * the count is forgotten at once and the push is sent once the transaction commits
	 * ({@link org.skyve.persistence.Persistence#addAfterCommit(org.skyve.util.ThrowingRunnable)}), so the panel fetches
	 * after the change is visible and the badge is right once the change commits; a rollback sends no push. Outside a
	 * transaction (no persistence on the thread, none begun, or one with no user) it pushes at once. Call it in the
	 * transaction that makes the change: a call after your own commit waits for your next commit.
	 *
	 * <p>Like every push, it reaches only the user's panels connected to this server, and the cached count of another
	 * server expires in 60 seconds.
	 *
	 * @param user	The user whose items changed.
	 */
	void inboxChanged(@Nonnull User user);

	/**
	 * Tells the cockpit that some users' inbox items changed: forgets each one's cached inbox count on this server and
	 * pushes {@code inbox} to them, in one push message, so that their panels fetch again. Does nothing for an empty
	 * collection. The ids are checked at once; see {@link #inboxChanged(User)} for when to call it and when the push is
	 * sent.
	 *
	 * <p>Complexity: O(n) in the number of ids, at most 1,000.
	 *
	 * @param userIds	The ids of the users whose items changed (each a {@link User#getId()}, not blank); at most 1,000.
	 * @throws IllegalArgumentException	when there are more than 1,000 ids, or one is {@code null} or blank; nothing is
	 * 									forgotten or pushed.
	 */
	void inboxChanged(@Nonnull Collection<String> userIds);

	/**
	 * Tells an inbox provider whether a user can open a link: it is valid for the user's customer (see
	 * {@link InboxLink}), and the user can open its target, a document's records or a list, in at least one UX/UI.
	 *
	 * <p>An {@link InboxProvider} leaves out what the user can open in no UX/UI, in both its count and its items, as
	 * such an item is not theirs to act on. What it answers does not depend on the UX/UI in use: an item that only
	 * another UX/UI opens is still the user's, and the panel says so.
	 *
	 * <p>It checks the user's accesses and the permission on the target's document, as the target's page does, and
	 * never the record: a record link's answer is the same for every record of the document, and which records the user
	 * may see is for the provider's own query. So call it once for each distinct target (a document, or a query), never
	 * for each row, and put the answer in the query:
	 *
	 * <pre>
	 * if (EXT.getCockpit().canOpen(user, InboxLink.edit(Leave.MODULE_NAME, Leave.DOCUMENT_NAME, "any"))) {
	 * 	documents.add(Leave.DOCUMENT_NAME); // for the where clause, in both count() and items()
	 * }
	 * </pre>
	 *
	 * <p>Threading: any thread whose persistence has the user, as a provider's call has; it needs no request. It writes
	 * nothing and reads nothing from the database.
	 *
	 * <p>Complexity: O(1), but for a list of a document that declares no default query, whose columns are worked out.
	 * The user's accesses are determined on first use in their session; in dev mode a refusal determines them again.
	 *
	 * @param user	The user who would open the link.
	 * @param link	The link; a record link's bizId need not be a record's, but must be like one.
	 * @return	{@code true} when the link is valid and the user can open its target in some UX/UI.
	 */
	boolean canOpen(@Nonnull User user, @Nonnull InboxLink link);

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
