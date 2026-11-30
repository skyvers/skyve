package org.skyve.cockpit;

import java.util.List;

import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;

/**
 * Tells the cockpit what waits for a user to act on. The cockpit shows its items in the Inbox tab, grouped under the
 * provider's name, and counts them in the badge.
 *
 * <p><b>Where it runs.</b> On a request thread of the signed-in user, in that request's persistence and transaction,
 * with the user's own document permission scopes. The cockpit does not elevate: a query written with
 * {@code CORE.getPersistence().newDocumentQuery(...)} sees what that user's roles let them see, as a list view does.
 * Many threads call a provider at once, so it must be thread-safe, and it must not keep the {@link User} or any
 * persistence object after the call.
 *
 * <p><b>What it must not do.</b> A provider must not write. The cockpit's {@code GET} calls reach it, and a request
 * from another site can too, so a provider that changes data on a read is a fault. A provider must not catch a
 * persistence exception and carry on: let it propagate. The cockpit catches it (or a {@link LinkageError}, from a
 * provider class that failed to load), shows the group as not loaded, logs it with the provider's name, and then
 * begins its transaction again so that the request can go on. When the failure came from the database, it rolls the
 * transaction back first, as the database may have aborted it; what the request had written before the call is then
 * lost. A provider that catches a persistence exception and returns leaves the transaction rollback-only, which the
 * cockpit logs and replaces, losing the same.
 *
 * <p><b>Whose work it is.</b> The user's roles decide, and never the UX/UI in use. A provider leaves out what the user
 * can open in no UX/UI ({@link Cockpit#canOpen(User, InboxLink)} answers {@code false}), and does so in both
 * {@link #count(User)} and {@link #items(User, InboxPage)}, or the badge and the list disagree. What the user can open
 * in some UX/UI, whichever is in use, is theirs and is not left out: the panel says when it may not be available in the
 * view they are in. Call {@code canOpen} once for each distinct target (a document or a query), never for each row, and
 * put its answer in the SQL. It does not check the record: which records are the user's to act on, and the data scope,
 * are the provider's query's job.
 *
 * <p><b>Be quick.</b> Use an indexed query and make no remote call. A call that takes more than 2 seconds is logged.
 * The cockpit has no timeout: a slow provider holds a request thread until it returns.
 *
 * <p><b>Registering.</b> {@code EXT.getCockpit().addInboxProvider(customer, provider)} from an
 * {@link org.skyve.metadata.controller.Observer}'s {@code startup}, which runs once for each customer, before metadata
 * validation and with no persistence, so registering touches no database. A provider registered again under the same
 * name for the same customer replaces the earlier one and keeps its place. A blank name throws
 * {@link IllegalArgumentException}, which stops the application starting. {@code removeInboxProvider(customer, name)}
 * belongs in {@code shutdown}; an unknown name does nothing. Register once for each customer: a provider is never
 * shown to another customer's users. See {@link Cockpit#addInboxProvider(org.skyve.metadata.customer.Customer,
 * InboxProvider)}.
 *
 * <p><b>Telling the cockpit that items changed.</b> Call {@link Cockpit#inboxChanged(User)} or
 * {@link Cockpit#inboxChanged(java.util.Collection)} when a user's items change.
 *
 */
public interface InboxProvider {
	/**
	 * Returns the provider's name: stable, and unique among a customer's providers. It must not be blank.
	 *
	 * <p>It is the registry key, it is sent to the panel, and it is the group's heading after an i18n lookup,
	 * {@code Util.nullSafeI18n(name, user.getLocale())}, so it may be plain text or a key in the application's
	 * {@code resources/i18n.properties}. The heading is cut to 100 characters.
	 *
	 * @return	The name; the same on every call.
	 */
	@Nonnull String name();

	/**
	 * Counts how many items wait for this user. This is the group's count and the badge's part, so it counts what
	 * {@link #items(User, InboxPage)} lists.
	 *
	 * <p>Never negative: a negative count is a failure. A count above 1,000,000 is treated as 1,000,000.
	 *
	 * @param user	The signed-in user, in whose persistence and transaction the call runs; not to be kept.
	 * @return	The number of the user's items, at least 0.
	 */
	long count(@Nonnull User user);

	/**
	 * Returns a page of the items that wait for this user, in the order the user should see them.
	 *
	 * <p>The items from {@code page.offset()}, at most {@code page.limit()} of them. The cockpit asks for one more than
	 * it shows, to learn whether there are more, so honour {@code limit} exactly. Extra items are dropped.
	 *
	 * <p>Each item's {@code id} and {@code title} must not be blank, and its {@code id} is at most 36 characters: an
	 * item with a blank one or a longer id is dropped and logged. Its text is plain text, and its link is checked
	 * against the customer's metadata and the user's access (see {@link InboxItem} and {@link InboxLink}).
	 *
	 * @param user	The signed-in user, in whose persistence and transaction the call runs; not to be kept.
	 * @param page	Which items to return.
	 * @return	The items; never {@code null} (a {@code null} list is a failure). The cockpit does not change it.
	 */
	@Nonnull List<InboxItem> items(@Nonnull User user, @Nonnull InboxPage page);
}
