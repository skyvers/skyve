package org.skyve.impl.cockpit;

import java.util.ArrayList;
import java.util.List;

import org.quartz.DisallowConcurrentExecution;
import org.quartz.Job;
import org.quartz.JobExecutionContext;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.domain.app.admin.Reminder;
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
 * for the next run, so one customer's backlog cannot hold back the others. A reminder that fails to fire is rolled
 * back, logged once with its id and marked fired without a notification, so that it is not tried again; if even that
 * fails, the database is likely down and the run ends, rather than log the same failure for every reminder. Then, in
 * a transaction of its own, it deletes the notifications read, and the reminders fired, more than
 * {@code cockpit.notificationRetentionDays} ago, whatever happened to the reminders. It uses
 * {@link DefaultCockpit}'s package-private operations, not the {@link Cockpit} interface.
 *
 * <p>Runs are never concurrent, so a reminder is not fired twice by overlapping runs.
 */
@DisallowConcurrentExecution
public class CockpitJob implements Job {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(CockpitJob.class);

	/** The most reminders one run fires for one customer; the rest wait for the next run. */
	static final int MAX_REMINDERS_PER_RUN = 1000;

	/** The name and id of the super user the job runs as in each customer. */
	private static final String JOB_USER_NAME = "cockpitJob";

	/**
	 * Fires due reminders and purges old notifications and reminders in every customer with cockpit roles, ending the
	 * run early when the database looks to be down.
	 *
	 * @param context	The Quartz context, which is not used.
	 */
	@Override
	public void execute(@Nullable JobExecutionContext context) {
		for (String customerName : getCockpitCustomerNames()) {
			if (! execute(customerName)) {
				return;
			}
		}
	}

	/**
	 * Fires due reminders and purges old notifications and reminders in one customer, with the thread's persistence,
	 * which is closed and removed from the thread at the end. Each reminder, and then the purge, has a transaction
	 * of its own.
	 *
	 * @param customerName	The customer.
	 * @return	{@code false} when the run should end, as the database could not even mark a failed reminder fired.
	 */
	private static boolean execute(@Nonnull String customerName) {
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
			int fired = 0;
			for (String reminderId : reminderIds) {
				Reminder reminder;
				try {
					reminder = DefaultCockpit.fireReminder(reminderId);
					commit(persistence);
				}
				catch (RuntimeException e) {
					abandon(persistence);
					LOGGER.error("The cockpit job could not fire reminder {}, so it is marked fired without a notification", reminderId, e);
					if (! markFired(persistence, reminderId)) {
						return false;
					}
					continue;
				}
				if (reminder != null) {
					fired++;
					String ownerUserId = reminder.getOwnerUserId();
					if (ownerUserId != null) {
						EXT.push(new PushMessage().cockpit(Cockpit.ACTIVITY).user(ownerUserId));
					}
				}
			}

			try {
				DefaultCockpit.purgeReadNotifications();
				DefaultCockpit.deleteFiredReminders();
				commit(persistence);
			}
			catch (RuntimeException e) {
				abandon(persistence);
				LOGGER.error("The cockpit job could not purge customer {}'s old notifications and reminders", customerName, e);
			}
			LOGGER.debug("Cockpit job for customer {}: fired {} reminders", customerName, Integer.valueOf(fired));
			return true;
		}
		finally {
			persistence.commit(true);
		}
	}

	/**
	 * Marks a reminder that failed to fire as fired, so that it is not tried again, in a transaction of its own.
	 *
	 * @param persistence	The thread's persistence, in a new transaction.
	 * @param reminderId	The reminder's bizId.
	 * @return	{@code false} when that failed too, which means the database is likely down.
	 */
	private static boolean markFired(@Nonnull AbstractPersistence persistence, @Nonnull String reminderId) {
		try {
			DefaultCockpit.markFired(reminderId);
			commit(persistence);
			return true;
		}
		catch (RuntimeException e) {
			abandon(persistence);
			LOGGER.error("The cockpit job could not mark reminder {} fired either, so it ends this run", reminderId, e);
			return false;
		}
	}

	/**
	 * Commits the transaction and begins the next, refusing one that is rollback-only: Skyve's commit would roll it
	 * back and return as if it had committed.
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
