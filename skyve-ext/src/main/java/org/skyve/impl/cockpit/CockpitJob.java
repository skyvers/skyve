package org.skyve.impl.cockpit;

import java.util.ArrayList;
import java.util.List;

import org.quartz.DisallowConcurrentExecution;
import org.quartz.Job;
import org.quartz.JobExecutionContext;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.util.PushMessage;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The cockpit's job, which {@link org.skyve.impl.job.QuartzJobScheduler} runs every minute, but only on an instance
 * that schedules jobs ({@code jobScheduler} is true, so that one node of a cluster fires each reminder) and only when
 * some customer has cockpit roles. The customers are read at startup, so a customer given cockpit roles later needs a
 * restart.
 *
 * <p>For each customer with cockpit roles, as that customer's super user, it fires at most
 * {@value #MAX_REMINDERS_PER_RUN} of the reminders that are due, the earliest first, each retrieved and fired in a
 * transaction of its own that pushes {@link Cockpit#ACTIVITY} to the reminder's owner after its commit; the rest wait
 * for the next run, so one customer's backlog cannot hold back the others. A reminder fires only while it is still
 * unfired and due, so one the user moved meanwhile is left alone, and one the user saves while it fires (an optimistic
 * lock failure) is skipped, so the user's version stands. A reminder that fails to fire is rolled back, logged once
 * with its id and marked fired without a notification, so that it is not tried again (if marking it fails too, it is
 * tried at the next run). After {@value #MAX_FAILURES_IN_A_ROW} failures in a row the customer's run stops, unmarked
 * reminders waiting for the next run, so that a fault that is not one reminder's (a schema or database problem) cannot
 * mark them all fired; the run goes on to the next customer.
 *
 * <p>Then, unless the customer's run stopped, it deletes in a transaction of its own the notifications read, and the
 * reminders fired, more than {@code cockpit.notificationRetentionDays} ago, even when some reminders failed. A purge
 * that fails is rolled back and logged, and the run goes on. Anything else that fails, such as reading the due
 * reminders or pushing, is thrown to Quartz and ends the run, and the next run starts again.
 *
 * <p>A reminder is fired at least once: a failure inside the commit itself is only logged by Skyve's persistence, so
 * such a reminder is counted and pushed, stays unfired, and is fired again at the next run. The job uses
 * {@link DefaultCockpit}'s package-private operations, not the {@link Cockpit} interface.
 *
 * <p>Runs are never concurrent, so a reminder is not fired twice by overlapping runs.
 */
@DisallowConcurrentExecution
public class CockpitJob implements Job {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(CockpitJob.class);

	/** The most reminders one run fires for one customer; the rest wait for the next run. */
	static final int MAX_REMINDERS_PER_RUN = 1000;

	/** How many reminders may fail in a row before a customer's run stops. */
	static final int MAX_FAILURES_IN_A_ROW = 3;

	/** The name and id of the super user the job runs as in each customer. */
	private static final String JOB_USER_NAME = "cockpitJob";

	/**
	 * Fires due reminders and purges old notifications and reminders in every customer with cockpit roles.
	 *
	 * @param context	The Quartz context, which is not used.
	 */
	@Override
	public void execute(@Nullable JobExecutionContext context) {
		for (String customerName : getCockpitCustomerNames()) {
			execute(customerName);
		}
	}

	/**
	 * Fires due reminders and purges old notifications and reminders in one customer, with the thread's persistence,
	 * which is closed and removed from the thread at the end. Reading the due reminders, each reminder, and the purge
	 * each have a transaction of their own, so the last transaction holds nothing that is meant to be kept: it is rolled
	 * back, so that an {@code Error} thrown part way through a reminder cannot have half its work committed.
	 *
	 * @param customerName	The customer.
	 */
	private static void execute(@Nonnull String customerName) {
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			SuperUser user = new SuperUser();
			user.setCustomerName(customerName);
			user.setName(JOB_USER_NAME);
			user.setId(JOB_USER_NAME);
			persistence.setUser(user);
			persistence.begin();

			List<String> reminderIds = DefaultCockpit.getDueReminderIds(MAX_REMINDERS_PER_RUN);
			commit(persistence);
			if (fire(persistence, customerName, reminderIds)) {
				purge(persistence, customerName);
			}
		}
		finally {
			persistence.setRollbackOnly();
			persistence.commit(true);
		}
	}

	/**
	 * What happened to one reminder the job tried to fire.
	 */
	private enum Outcome {
		/** It fired, or was no longer due: either way not a failure. */
		DONE,
		/** Its owner saved it while it fired, so their version stands: neither a success nor a failure. */
		CHANGED,
		/** It failed, and was marked fired without a notification if that could be done. */
		FAILED
	}

	/**
	 * Fires the due reminders, each in a transaction of its own, and stops after {@value #MAX_FAILURES_IN_A_ROW}
	 * failures in a row.
	 *
	 * @param persistence	The thread's persistence, in a new transaction.
	 * @param customerName	The customer, for the log.
	 * @param reminderIds	The due reminders' bizIds, earliest first.
	 * @return	{@code false} when the run stopped after too many failures in a row.
	 */
	private static boolean fire(@Nonnull AbstractPersistence persistence, @Nonnull String customerName, @Nonnull List<String> reminderIds) {
		int failuresInARow = 0;
		for (String reminderId : reminderIds) {
			Outcome outcome = fire(persistence, reminderId);
			if (outcome == Outcome.DONE) {
				failuresInARow = 0;
			}
			else if ((outcome == Outcome.FAILED) && (++failuresInARow >= MAX_FAILURES_IN_A_ROW)) {
				LOGGER.error("The cockpit job stops customer {}'s run after {} failures in a row; its other reminders wait for the next run",
								customerName, Integer.valueOf(failuresInARow));
				return false;
			}
		}
		return true;
	}

	/**
	 * Fires one reminder in a transaction of its own, pushing {@link Cockpit#ACTIVITY} to its owner after the commit.
	 *
	 * @param persistence	The thread's persistence, in a new transaction.
	 * @param reminderId	The reminder's bizId.
	 * @return	What happened to it.
	 */
	private static @Nonnull Outcome fire(@Nonnull AbstractPersistence persistence, @Nonnull String reminderId) {
		Reminder reminder;
		try {
			reminder = DefaultCockpit.fireReminder(reminderId);
			commit(persistence);
		}
		catch (OptimisticLockException e) {
			// the user saved the reminder meanwhile: not the reminder's failure, and the user's version stands
			LOGGER.info("The cockpit job left reminder {} as its owner changed it while it fired", reminderId, e);
			abandon(persistence);
			return Outcome.CHANGED;
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job could not fire reminder {}, which is to be marked fired without a notification", reminderId, e);
			abandon(persistence);
			markFailedReminder(persistence, reminderId);
			return Outcome.FAILED;
		}
		String ownerUserId = (reminder == null) ? null : reminder.getOwnerUserId();
		if (ownerUserId != null) {
			EXT.push(new PushMessage().cockpit(Cockpit.ACTIVITY).user(ownerUserId));
		}
		return Outcome.DONE;
	}

	/**
	 * Marks a reminder that failed to fire as fired without a notification, so that it is not tried again, in a
	 * transaction of its own. When that fails too, the reminder stays unfired and is tried at the next run.
	 *
	 * @param persistence	The thread's persistence, in a new transaction.
	 * @param reminderId	The reminder's bizId.
	 */
	private static void markFailedReminder(@Nonnull AbstractPersistence persistence, @Nonnull String reminderId) {
		try {
			DefaultCockpit.markFiredWithoutNotification(reminderId);
			commit(persistence);
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job could not mark reminder {} fired either, so it is tried again at the next run", reminderId, e);
			abandon(persistence);
		}
	}

	/**
	 * Deletes the customer's old read notifications and fired reminders in a transaction of its own; a failure is
	 * logged and rolled back, and the run goes on to the next customer.
	 *
	 * @param persistence	The thread's persistence, in a new transaction.
	 * @param customerName	The customer, for the log.
	 */
	private static void purge(@Nonnull AbstractPersistence persistence, @Nonnull String customerName) {
		try {
			DefaultCockpit.purgeReadNotifications();
			DefaultCockpit.deleteFiredReminders();
			commit(persistence);
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job could not purge customer {}'s old notifications and reminders", customerName, e);
			abandon(persistence);
		}
	}

	/**
	 * Commits the transaction, forgets the beans it loaded and begins the next, refusing one that is rollback-only:
	 * Skyve's commit would roll it back and return as if it had committed. A failure inside the commit itself is only
	 * logged by Skyve's persistence, so this returns as if it had committed (see the class Javadoc).
	 *
	 * @param persistence	The thread's persistence.
	 * @throws IllegalStateException	when the transaction is rollback-only, which is then still to be abandoned.
	 */
	@SuppressWarnings("resource") // the persistence owns its entity manager
	private static void commit(@Nonnull AbstractPersistence persistence) {
		if (persistence.getEntityManager().getTransaction().getRollbackOnly()) {
			throw new IllegalStateException("The transaction is rollback-only");
		}
		persistence.commit(false);
		persistence.evictAllCached();
		persistence.begin();
	}

	/**
	 * Ends a failed transaction, whatever its state (rolling back an active or rollback-only transaction alike),
	 * forgets the beans it loaded, so the next transaction cannot flush their changes, and begins the next.
	 *
	 * @param persistence	The thread's persistence.
	 */
	private static void abandon(@Nonnull AbstractPersistence persistence) {
		persistence.setRollbackOnly();
		persistence.commit(false);
		persistence.evictAllCached();
		persistence.begin();
	}

	/**
	 * Returns the customers that have cockpit roles: of every customer, or only of {@code UtilImpl.CUSTOMER} when the
	 * installation is for one customer.
	 *
	 * <p>Complexity: O(c) customer lookups, which the repository caches.
	 *
	 * @return	A new list of customer names, empty when no customer uses the cockpit.
	 */
	public static @Nonnull List<String> getCockpitCustomerNames() {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		String installationCustomerName = UtilImpl.CUSTOMER;
		List<String> customerNames = (installationCustomerName == null) ?
										repository.getAllCustomerNames() :
										List.of(installationCustomerName);
		List<String> result = new ArrayList<>(customerNames.size());
		for (String customerName : customerNames) {
			Customer customer = repository.getCustomer(customerName);
			if ((customer instanceof CustomerImpl impl) && (! impl.getCockpitRoles().isEmpty())) {
				result.add(customerName);
			}
		}
		return result;
	}
}
