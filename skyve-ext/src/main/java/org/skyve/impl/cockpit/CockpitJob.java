package org.skyve.impl.cockpit;

import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;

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
 * some customer has cockpit roles. The customers with cockpit roles are worked out once, at startup, and given to the
 * job in its data ({@link #CUSTOMER_NAMES}), so each run does not scan every customer's metadata; a customer given
 * its first cockpit roles needs a restart before its reminders fire.
 *
 * <p>For each customer with cockpit roles, as that customer's super user, it fires at most
 * {@value #MAX_REMINDERS_PER_RUN} of the reminders that are due, the earliest first, each retrieved and fired in a
 * transaction of its own that pushes {@link Cockpit#ACTIVITY} to the reminder's owner after its commit; the rest wait
 * for the next run, so one customer's backlog cannot hold back the others. A reminder fires only while it is still
 * unfired and due, so one the user moved meanwhile is left alone, and one the user saves while it fires (an optimistic
 * lock failure) is skipped, so the user's version stands. A reminder that fails to fire is rolled back, logged once
 * with its id and marked fired without a notification, so that it is not tried again (if marking it fails too, it is
 * tried at the next run). After {@value #MAX_FAILURES_IN_A_ROW} failures in a row the customer's run stops, with one
 * log line naming the reminders it marked, and its other reminders wait unmarked for the next run, so that a fault that
 * is not one reminder's (a schema or database problem) marks at most {@value #MAX_FAILURES_IN_A_ROW} per customer per
 * run; the run goes on to the next customer. A skipped reminder (moved or saved meanwhile) neither counts as a failure
 * nor resets the count. A reminder whose owner can no longer use the cockpit (no cockpit role any more, the public
 * user, or gone) is marked fired without a notification and pushes nothing; that is not a failure.
 *
 * <p>Then, unless the customer's run stopped, it deletes in a transaction of its own the notifications read, and the
 * reminders fired, more than {@code cockpit.notificationRetentionDays} ago, and the unread notifications created more
 * than {@code cockpit.unreadNotificationRetentionDays} ago, even when some reminders failed. A purge
 * that fails is rolled back and logged, and the run goes on. Anything else that fails in a customer's run, such as
 * reading its due reminders or pushing, ends that customer's run with a log line, and the job goes on to the next
 * customer; what was not done is done at the next run.
 *
 * <p>Once every customer's reminders have fired and been purged, it runs the email digest of unread messages
 * ({@link CockpitDigest}) of each customer whose run did not stop or fail, so that one customer's emails never delay
 * another customer's reminders. A customer's digest runs when {@code cockpit.digestIntervalMinutes}, less
 * {@link #DIGEST_GRACE} so that a run a few seconds early is not put off by a whole minute, have passed since it last
 * ran on this node, or when it has not run since start-up. Each customer keeps its own time, so the first customer of
 * a run does not use up the others' turn. The time is kept in memory rather than taken from the clock's minute, so
 * that a run that Quartz missed does not skip a digest; a digest marks what it sends, so an extra run sends nothing
 * twice. A digest tries to send at most {@value #MAX_DIGEST_RECIPIENTS_PER_RUN} emails, and the rest wait for the
 * customer's next digest, so that a long run of emails cannot hold back the reminders of the next minute. A digest
 * that fails is logged, and the job goes on to the next customer's digest.
 *
 * <p>A reminder is never fired twice: each fires in a transaction of its own, only while it is still unfired and due,
 * and its owner is pushed after that commit returns. The job uses {@link DefaultCockpit}'s package-private
 * operations, not the {@link Cockpit} interface.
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

	/**
	 * The most emails one customer's digest tries to send in one run, whether or not each send works; the other
	 * recipients wait for its next run.
	 */
	static final int MAX_DIGEST_RECIPIENTS_PER_RUN = 100;

	/**
	 * How much less than {@code cockpit.digestIntervalMinutes} may have passed when a customer's digest is due: the
	 * job's runs are a minute apart, but each customer's digest starts some milliseconds later or earlier in its run.
	 */
	static final Duration DIGEST_GRACE = Duration.ofSeconds(30);

	/**
	 * When each customer's digest last ran on this node, by customer name; a customer with no entry has not run since
	 * start-up, so its digest is due. Runs are never concurrent, but follow one another on Quartz's threads, so the map
	 * is concurrent for its visibility between them.
	 */
	private static final Map<String, Instant> LAST_DIGEST_RUNS = new ConcurrentHashMap<>();

	/**
	 * The key, in the job's data, of the names of the customers with cockpit roles, as {@link #getCockpitCustomerNames()}
	 * worked them out at startup: a {@code List<String>}.
	 */
	public static final String CUSTOMER_NAMES = "cockpitCustomerNames";

	/** Whether the warning about job data without {@link #CUSTOMER_NAMES} has been logged. */
	private static final AtomicBoolean WARNED_NO_CUSTOMER_NAMES = new AtomicBoolean();

	/** The name and id of the super user the job runs as in each customer. */
	private static final String JOB_USER_NAME = "cockpitJob";

	/**
	 * Fires due reminders and purges old notifications and reminders in every customer that had cockpit roles at
	 * startup, then runs the email digest of each of those customers whose run completed, where it is due.
	 *
	 * <p>When the job's data has no {@link #CUSTOMER_NAMES} (a job detail kept by a persistent job store from an older
	 * build, or a job scheduled by hand), the customers are worked out from the metadata on each run, as before, and a
	 * warning is logged once.
	 *
	 * @param context	The Quartz context, whose job data holds {@link #CUSTOMER_NAMES}.
	 */
	@Override
	public void execute(@Nullable JobExecutionContext context) {
		Object given = (context == null) ? null : context.getMergedJobDataMap().get(CUSTOMER_NAMES);
		List<String> customerNames;
		if (given instanceof List<?> list) {
			@SuppressWarnings("unchecked")
			List<String> names = (List<String>) list;
			customerNames = names;
		}
		else {
			if (WARNED_NO_CUSTOMER_NAMES.compareAndSet(false, true)) {
				LOGGER.warn("The cockpit job has no {} in its job data, so it works out the customers with cockpit roles on each run",
								CUSTOMER_NAMES);
			}
			customerNames = getCockpitCustomerNames();
		}
		List<String> completed = new ArrayList<>(customerNames.size());
		for (String customerName : customerNames) {
			try {
				if (remind(customerName)) {
					completed.add(customerName);
				}
			}
			catch (RuntimeException e) {
				LOGGER.error("The cockpit job's run for customer {} failed and ends there; the job goes on to the next customer",
								customerName, e);
			}
		}
		// every customer's reminders first, so that one customer's emails never delay another's reminders
		for (String customerName : completed) {
			try {
				digest(customerName);
			}
			catch (RuntimeException e) {
				LOGGER.error("The cockpit job's email digest for customer {} failed and ends there; the job goes on to the next customer",
								customerName, e);
			}
		}
	}

	/**
	 * Fires due reminders and purges old notifications and reminders in one customer, with the thread's persistence,
	 * which is closed and removed from the thread at the end. Reading the due reminders, each reminder, and the purge
	 * each have a transaction of their own, so the last transaction holds nothing that is meant to be kept: it is rolled
	 * back, so that an {@code Error} thrown part way through a reminder cannot have half its work committed.
	 *
	 * @param customerName	The customer.
	 * @return	{@code false} when the customer's run stopped after too many reminders failed in a row, so that its
	 * 			digest waits for a run that completes.
	 */
	private static boolean remind(@Nonnull String customerName) {
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			begin(persistence, customerName);
			List<String> reminderIds = DefaultCockpit.getDueReminderIds(MAX_REMINDERS_PER_RUN);
			commit(persistence);
			if (fireAll(persistence, customerName, reminderIds)) {
				purge(persistence, customerName);
				return true;
			}
			return false;
		}
		finally {
			end(persistence);
		}
	}

	/**
	 * Sets the customer's super user on the thread's persistence and begins a transaction.
	 *
	 * @param persistence	The thread's persistence.
	 * @param customerName	The customer.
	 */
	private static void begin(@Nonnull AbstractPersistence persistence, @Nonnull String customerName) {
		SuperUser user = new SuperUser();
		user.setCustomerName(customerName);
		user.setName(JOB_USER_NAME);
		user.setId(JOB_USER_NAME);
		persistence.setUser(user);
		persistence.begin();
	}

	/**
	 * Rolls back what the last transaction holds, which is nothing meant to be kept, and closes the thread's
	 * persistence, removing it from the thread. {@code rollback()} and not {@code setRollbackOnly()}, as committing a
	 * rollback-only transaction warns of lost work, and every run ends here. A transaction that a failure left
	 * rollback-only, which {@code rollback()} leaves active, is ended by the commit, with that warning.
	 *
	 * @param persistence	The thread's persistence.
	 */
	private static void end(@Nonnull AbstractPersistence persistence) {
		try {
			persistence.rollback();
		}
		finally {
			persistence.commit(true);
		}
	}

	/**
	 * What happened to one reminder the job tried to fire.
	 */
	private enum Outcome {
		/**
		 * It fired, was no longer due, or was marked fired without a notification as its owner can no longer use the
		 * cockpit: none is a failure, so the count of failures in a row restarts.
		 */
		DONE,
		/** It was changed or deleted while it fired, so it was left as it is: the count of failures is unchanged. */
		CHANGED,
		/**
		 * It failed and is left unfired, to be tried at the next run: marking it fired without a notification failed
		 * too, or whether its owner is the public user could not be found out.
		 */
		FAILED,
		/** It failed, and was marked fired without a notification. */
		FAILED_AND_MARKED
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
	private static boolean fireAll(@Nonnull AbstractPersistence persistence, @Nonnull String customerName, @Nonnull List<String> reminderIds) {
		int failuresInARow = 0;
		List<String> marked = new ArrayList<>(MAX_FAILURES_IN_A_ROW);
		// whether each owner can still use the cockpit, decided once per run
		Map<String, Boolean> owners = new HashMap<>();
		for (String reminderId : reminderIds) {
			Outcome outcome = fireOne(persistence, reminderId, owners);
			if (outcome == Outcome.DONE) {
				failuresInARow = 0;
				marked.clear();
			}
			else if (outcome != Outcome.CHANGED) {
				if (outcome == Outcome.FAILED_AND_MARKED) {
					marked.add(reminderId);
				}
				if (++failuresInARow >= MAX_FAILURES_IN_A_ROW) {
					LOGGER.error("The cockpit job stops customer {}'s run after {} failures in a row, having marked reminders {} fired " +
									"without a notification; its other reminders wait for the next run",
									customerName, Integer.valueOf(failuresInARow), marked);
					return false;
				}
			}
		}
		return true;
	}

	/**
	 * Fires one reminder in a transaction of its own, pushing {@link Cockpit#ACTIVITY} to its owner after the commit.
	 *
	 * @param persistence	The thread's persistence, in a new transaction.
	 * @param reminderId	The reminder's bizId.
	 * @param owners	The run's answers so far, by owner id: whether the owner can still use the cockpit.
	 * @return	What happened to it.
	 */
	private static @Nonnull Outcome fireOne(@Nonnull AbstractPersistence persistence,
												@Nonnull String reminderId,
												@Nonnull Map<String, Boolean> owners) {
		Reminder reminder;
		try {
			reminder = DefaultCockpit.fireReminder(reminderId, owners);
			commit(persistence);
		}
		catch (OptimisticLockException e) {
			// changed or deleted meanwhile (by its owner, or fired elsewhere): not the reminder's failure, and the change
			// stands; Skyve's persistence has logged the stack already
			LOGGER.info("The cockpit job left reminder {} as it was changed or deleted while it fired: {}", reminderId, e.getMessage());
			abandon(persistence);
			return Outcome.CHANGED;
		}
		catch (DefaultCockpit.PublicUserUnknownException e) {
			// the lookup may well work at the next run, so the reminder is not given up on
			LOGGER.warn("The cockpit job left reminder {} unfired as it could not find out whether its owner is the public user",
							reminderId, e.getCause());
			abandon(persistence);
			return Outcome.FAILED;
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job could not fire reminder {}, which is to be marked fired without a notification", reminderId, e);
			abandon(persistence);
			return markFailedReminder(persistence, reminderId) ? Outcome.FAILED_AND_MARKED : Outcome.FAILED;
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
	 * @return	Whether it was marked.
	 */
	private static boolean markFailedReminder(@Nonnull AbstractPersistence persistence, @Nonnull String reminderId) {
		try {
			DefaultCockpit.markFiredWithoutNotification(reminderId);
			commit(persistence);
			return true;
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job could not mark reminder {} fired either, so it is tried again at the next run", reminderId, e);
			abandon(persistence);
			return false;
		}
	}

	/**
	 * Deletes the customer's old read and unread notifications and fired reminders in a transaction of its own; a failure is
	 * logged and rolled back, and the run goes on to the next customer.
	 *
	 * @param persistence	The thread's persistence, in a new transaction.
	 * @param customerName	The customer, for the log.
	 */
	private static void purge(@Nonnull AbstractPersistence persistence, @Nonnull String customerName) {
		try {
			DefaultCockpit.purgeReadNotifications();
			DefaultCockpit.purgeUnreadNotifications();
			DefaultCockpit.deleteFiredReminders();
			commit(persistence);
		}
		catch (RuntimeException e) {
			LOGGER.error("The cockpit job could not purge customer {}'s old notifications and reminders", customerName, e);
			abandon(persistence);
		}
	}

	/**
	 * Runs the customer's email digest ({@link CockpitDigest#run(String, Instant)}) as the customer's super user, with
	 * the thread's persistence, which is closed and removed from the thread at the end, when
	 * {@code cockpit.digestIntervalMinutes} less {@link #DIGEST_GRACE} have passed since it last ran on this node, or it
	 * has not run since start-up, and records that it ran. The time is recorded before the digest runs, so a digest
	 * that fails is tried again after the interval rather than every minute.
	 *
	 * @param customerName	The customer.
	 */
	private static void digest(@Nonnull String customerName) {
		Instant now = Instant.now();
		Instant lastRun = LAST_DIGEST_RUNS.get(customerName);
		if ((lastRun != null) &&
				now.isBefore(lastRun.plus(Duration.ofMinutes(UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES)).minus(DIGEST_GRACE))) {
			return;
		}
		LAST_DIGEST_RUNS.put(customerName, now);
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			begin(persistence, customerName);
			CockpitDigest.run(customerName, now);
		}
		finally {
			end(persistence);
		}
	}

	/**
	 * Commits the transaction, forgets the beans it loaded and begins the next, refusing one that is rollback-only:
	 * Skyve's commit would roll it back and return as if it had committed. Package-private, for the digest's
	 * transaction per recipient ({@link CockpitDigest}).
	 *
	 * @param persistence	The thread's persistence.
	 * @throws IllegalStateException	when the transaction is rollback-only, which is then still to be abandoned.
	 */
	static void commit(@Nonnull AbstractPersistence persistence) {
		if (DefaultCockpit.isRollbackOnly(persistence)) {
			throw new IllegalStateException("The transaction is rollback-only");
		}
		persistence.commit(false);
		persistence.evictAllCached();
		persistence.begin();
	}

	/**
	 * Ends a transaction that is not to be kept, whatever its state (rolling back an active or rollback-only transaction
	 * alike, as {@link #end(AbstractPersistence)} does), forgets the beans it loaded, so the next transaction cannot flush
	 * their changes, and begins the next.
	 * Package-private, for the digest's transaction per recipient ({@link CockpitDigest}).
	 *
	 * @param persistence	The thread's persistence.
	 */
	static void abandon(@Nonnull AbstractPersistence persistence) {
		persistence.rollback();
		persistence.commit(false);
		persistence.evictAllCached();
		persistence.begin();
	}

	/**
	 * Returns the customers that have cockpit roles: of every customer, or only of {@code UtilImpl.CUSTOMER} when the
	 * installation is for one customer. Called once, at startup, to schedule the job and give it {@link #CUSTOMER_NAMES}.
	 *
	 * <p>Complexity: O(c) customer lookups, which loads every customer's metadata.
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
