/**
 * Provides Skyve's implementation of the cockpit service, its singleton holder, its job and its messages.
 *
 * <p>{@link org.skyve.impl.cockpit.DefaultCockpit} stores notifications and reminders as {@code admin.Notification}
 * and {@code admin.Reminder} rows, and implements {@link org.skyve.impl.cockpit.InternalCockpit}, the operations Skyve's
 * cockpit servlet uses. {@link org.skyve.impl.cockpit.CockpitStaticSingleton} holds the implementation that
 * {@link org.skyve.EXT#getCockpit()} returns. {@link org.skyve.impl.cockpit.CockpitJob} runs every minute on an
 * instance that schedules jobs ({@code jobScheduler} is true) when any customer has cockpit roles: it fires due
 * reminders, purges old notifications and fired reminders, and sends the email digest of unread messages.
 *
 * <p>The messages (direct threads, private channels and record threads, with mentions, unread counters and the user
 * directory) are {@link org.skyve.impl.cockpit.CockpitMessages}, reached through
 * {@link org.skyve.impl.cockpit.InternalCockpit#messages()} and not by applications. Its calls run in the servlet's
 * transaction and return their answer and the pushes to send after the commit as a
 * {@link org.skyve.impl.cockpit.CockpitResult}. {@code CockpitEligibility} is the one check of who may be chosen,
 * notified or mailed. {@code MessageStore} reads a thread, or an auditor's search, across the database and the archive
 * the messages are exported to; {@link org.skyve.impl.cockpit.MessageAuditService} reads for message auditors and logs
 * every read. {@link org.skyve.impl.cockpit.MessageLimits} holds the fixed limits.
 *
 * <p>The inbox is the applications' {@link org.skyve.cockpit.InboxProvider}s, which
 * {@code InboxRegistry} holds for each customer, in registration order, with a per-user cache of the inbox count kept
 * for 60 seconds or until {@link org.skyve.cockpit.Cockpit#inboxChanged(org.skyve.metadata.user.User)}.
 * {@code DefaultCockpitInbox} answers the inbox's reading methods of
 * {@link org.skyve.impl.cockpit.InternalCockpit}: it calls the signed-in user's customer's providers, guards and times
 * each call, checks what it answers, and begins the transaction again after it (rolling it back first when the call
 * failed in the database), so that a provider's failed statement cannot fail the request.
 *
 * <p>{@link org.skyve.impl.cockpit.CockpitLinks} checks the links to records and lists, for the servlet and for
 * {@link org.skyve.cockpit.Cockpit#canOpen(org.skyve.metadata.user.User, org.skyve.cockpit.InboxLink)}: whether each is
 * valid, its URL, and in which UX/UIs the user can open it.
 *
 * <p>No role has privileges on the cockpit's documents: every read and write here runs with customer-wide document
 * permission scopes and restricts itself to the user's customer and to what the user may see. Those scopes do not
 * nest: leaving one restores the user's own, so each elevated operation runs alone. The inbox reads no cockpit
 * document and elevates nothing: its providers run with the user's own scopes.
 */
package org.skyve.impl.cockpit;
