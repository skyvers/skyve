/**
 * Provides Skyve's implementation of the cockpit service, its singleton holder and its job.
 *
 * <p>{@link org.skyve.impl.cockpit.DefaultCockpit} stores notifications and reminders as {@code admin.Notification}
 * and {@code admin.Reminder} rows, and implements {@link org.skyve.impl.cockpit.InternalCockpit}, the operations Skyve's
 * cockpit servlet uses. {@link org.skyve.impl.cockpit.CockpitStaticSingleton} holds the implementation that
 * {@link org.skyve.EXT#getCockpit()} returns. {@link org.skyve.impl.cockpit.CockpitJob} runs every minute on an
 * instance that schedules jobs ({@code jobScheduler} is true) when any customer has cockpit roles: it fires due
 * reminders and purges old notifications and fired reminders.
 */
package org.skyve.impl.cockpit;
