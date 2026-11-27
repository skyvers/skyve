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
 * <p>No role has privileges on the cockpit's documents: every read and write here runs with customer-wide document
 * permission scopes and restricts itself to the user's customer and to what the user may see. Those scopes do not
 * nest: leaving one restores the user's own, so each elevated operation runs alone.
 */
package org.skyve.impl.cockpit;
