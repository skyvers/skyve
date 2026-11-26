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
 * {@value #MAX_REMINDERS_PER_RUN} of the reminders that are due, the earliest first, each in a transaction of its own
 * that pushes {@link Cockpit#ACTIVITY} to the reminder's owner after its commit; the rest wait for the next run, so
 * one customer's backlog cannot hold back the others. A reminder that fails to fire is rolled back, logged by its id
 * and skipped. Then, in a transaction of its own, it deletes the notifications read, and the reminders fired, more
 * than {@code cockpit.notificationRetentionDays} ago, whatever happened to the reminders. Anything else that fails,
 * such as the database itself, ends the run, and the next run starts again.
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
	 * which is closed and removed from the thread at the end. Each reminder and the purge commit on their own, so a
	 * failure of one costs only that one.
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

			int fired = 0;
			for (Reminder reminder : DefaultCockpit.getDueReminders(MAX_REMINDERS_PER_RUN)) {
				String ownerUserId = reminder.getOwnerUserId();
				if (commitOnItsOwn(persistence, () -> DefaultCockpit.fireReminder(reminder), "fire reminder " + reminder.getBizId())) {
					fired++;
					if (ownerUserId != null) {
						EXT.push(new PushMessage().cockpit(Cockpit.ACTIVITY).user(ownerUserId));
					}
				}
			}
			commitOnItsOwn(persistence,
							() -> {
								DefaultCockpit.purgeReadNotifications();
								DefaultCockpit.deleteFiredReminders();
							},
							"purge old notifications and reminders");
			LOGGER.debug("Cockpit job for customer {}: fired {} reminders", customerName, Integer.valueOf(fired));
		}
		finally {
			persistence.commit(true);
		}
	}

	/**
	 * Does some work and commits it, or rolls it back and logs the failure; either way a new transaction is begun.
	 *
	 * @param persistence	The thread's persistence.
	 * @param work	The work.
	 * @param what	What the work is, for the log; no personal data.
	 * @return	Whether the work was committed.
	 */
	private static boolean commitOnItsOwn(@Nonnull AbstractPersistence persistence, @Nonnull Runnable work, @Nonnull String what) {
		try {
			work.run();
			persistence.commit(false);
			return true;
		}
		catch (RuntimeException e) {
			persistence.rollback();
			LOGGER.error("The cockpit job could not {}", what, e);
			return false;
		}
		finally {
			persistence.begin();
		}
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
