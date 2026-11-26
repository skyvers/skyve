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
 * The cockpit's job, which {@link org.skyve.impl.job.QuartzJobScheduler} runs every minute when any customer has
 * cockpit roles.
 *
 * <p>For each customer with cockpit roles, as that customer's super user, it fires the reminders that are due (each
 * in a transaction of its own, pushing {@link Cockpit#ACTIVITY} to the reminder's owner after its commit), then
 * deletes the notifications read, and the reminders fired, more than {@code cockpit.notificationRetentionDays} ago.
 * A failure for one customer is logged and rolled back, and the job carries on with the next; what it did not do is
 * done on the next run.
 *
 * <p>Runs are never concurrent, so a reminder is not fired twice by overlapping runs.
 */
@DisallowConcurrentExecution
public class CockpitJob implements Job {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(CockpitJob.class);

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
			try {
				execute(customerName);
			}
			catch (Exception e) {
				LOGGER.error("The cockpit job failed for customer {}", customerName, e);
			}
		}
	}

	/**
	 * Fires due reminders and purges old notifications and reminders in one customer, with the thread's persistence,
	 * which is closed and removed from the thread at the end.
	 *
	 * @param customerName	The customer.
	 */
	private static void execute(@Nonnull String customerName) {
		Cockpit cockpit = EXT.getCockpit();
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			SuperUser user = new SuperUser();
			user.setCustomerName(customerName);
			user.setName(JOB_USER_NAME);
			user.setId(JOB_USER_NAME);
			persistence.setUser(user);
			persistence.begin();

			int fired = 0;
			for (Reminder reminder : cockpit.getDueReminders()) {
				String ownerUserId = reminder.getOwnerUserId();
				cockpit.fireReminder(reminder);
				persistence.commit(false);
				if (ownerUserId != null) {
					EXT.push(new PushMessage().cockpit(Cockpit.ACTIVITY).user(ownerUserId));
				}
				persistence.begin();
				fired++;
			}

			int purged = cockpit.purgeReadNotifications();
			int deleted = cockpit.deleteFiredReminders();
			persistence.commit(false);
			LOGGER.debug("Cockpit job for customer {}: fired {} reminders, purged {} notifications, deleted {} fired reminders",
							customerName, Integer.valueOf(fired), Integer.valueOf(purged), Integer.valueOf(deleted));
		}
		catch (RuntimeException e) {
			persistence.rollback();
			throw e;
		}
		finally {
			persistence.commit(true);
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
