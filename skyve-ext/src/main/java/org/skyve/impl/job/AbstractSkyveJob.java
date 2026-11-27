package org.skyve.impl.job;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

import org.quartz.InterruptableJob;
import org.quartz.JobExecutionContext;
import org.quartz.JobExecutionException;
import org.quartz.UnableToInterruptJobException;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.job.Job;
import org.skyve.job.JobStatus;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Base implementation for all Skyve background jobs.
 *
 * <p>Implements Quartz {@link org.quartz.InterruptableJob} and the Skyve
 * {@link org.skyve.metadata.MetaData} contract; subclasses override
 * {@link #execute()} to provide job logic and may call {@link #checkCancelled()}
 * to honour cancellation requests.
 */
public abstract class AbstractSkyveJob implements InterruptableJob, MetaData {
	public static final String DISPLAY_NAME_JOB_PARAMETER_KEY = "displayName";
	public static final String BEAN_JOB_PARAMETER_KEY = "bean";
	public static final String USER_JOB_PARAMETER_KEY = "user";
	public static final String SLEEP_JOB_PARAMETER_KEY = "sleep";
	private static final String JOB_FAILED_PREFIX = "Job Failed :- ";

	private String displayName;
	private Timestamp startTime = new Timestamp();
	private Timestamp endTime;
	private int percentComplete = 0;
	private volatile JobStatus status = null;
	private List<String> log = Collections.synchronizedList(new ArrayList<>());
	private Bean bean;
	
    /**
     * Logger suitable for use by extending classes. Category name will match the implementing
     * classes' name.
     */
	// NB An instance member LOGGER is OK here as this is not Serializable
    protected final Logger LOGGER = SkyveLoggerFactory.getLogger(getClass());

	/**
	 * Returns the displayName.
	 */
	public @Nullable String getDisplayName() {
		return displayName;
	}

	/**
	 * Sets the displayName.
	 */
	public void setDisplayName(@Nullable String displayName) {
		this.displayName = displayName;
	}

	/**
	 * Returns the percentComplete.
	 */
	public final int getPercentComplete() {
		return percentComplete;
	}

	/**
	 * Sets the percentComplete.
	 */
	public final void setPercentComplete(int percentComplete) {
		this.percentComplete = percentComplete;
	}

	/**
	 * Sets the percentComplete.
	 */
	public final void setPercentComplete(int totalProcessed, int totalSize) {
		setPercentComplete((int) (((float) totalProcessed) / ((float) totalSize) * 100F));
	}

	/**
	 * Returns the startTime.
	 */
	public final @Nonnull Timestamp getStartTime() {
		return startTime;
	}

	/**
	 * Returns the endTime.
	 */
	public final @Nullable Timestamp getEndTime() {
		return endTime;
	}

	/**
	 * Returns the status.
	 */
	public final @Nullable JobStatus getStatus() {
		return status;
	}

	/**
	 * Returns the log.
	 */
	public final @Nonnull List<String> getLog() {
		return log;
	}

	/**
	 * Sets the log.
	 */
	protected final void setLog(@Nonnull List<String> log) {
		this.log = log;
	}

	/**
	 * Creates the logDescriptionString.
	 */
	public final @Nonnull String createLogDescriptionString() {
		StringBuilder sb = new StringBuilder(256);
		synchronized (log) {
			for (String logEntry : log) {
				sb.append(logEntry).append('\n');
			}
		}

		return sb.toString();
	}

	/**
	 * Returns the bean.
	 */
	public final @Nullable Bean getBean() {
		return bean;
	}

	/**
	 * Sets the bean.
	 */
	public final void setBean(@Nullable Bean bean) {
		this.bean = bean;
	}

	public abstract void execute() throws Exception;

	public abstract void execute(@Nonnull Job job) throws Exception;

	public abstract @Nullable String cancel();
	
	public abstract boolean shouldRollbackOnCancel();
	
	public abstract boolean shouldBeSilent();

	/**
	 * Return true to persist the job execution into admin.Job when successful, or
	 * false to only persist failed job executions.
	 * @return	true by default
	 */
	@SuppressWarnings("static-method")
	public boolean persistJobExecutionOnSuccess() {
		return true;
	}

	@Override
	public final void interrupt()
	throws UnableToInterruptJobException {
		String cantCancelReason = cancel();
		if (cantCancelReason != null) {
			throw new UnableToInterruptJobException(cantCancelReason);
		}
		status = JobStatus.cancelled;
	}

	@Override
	@SuppressWarnings({"java:S1143", "java:S1163", "java:S3776"}) // OK to throw in the finally block here as it stops deployment; Complexity OK
	public final void execute(@SuppressWarnings("null") @Nonnull JobExecutionContext context)
	throws JobExecutionException {
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = null;
		Customer customer = null;
		displayName = (String) context.getMergedJobDataMap().get(DISPLAY_NAME_JOB_PARAMETER_KEY);
		Integer sleepInSeconds = (Integer) context.getMergedJobDataMap().get(SLEEP_JOB_PARAMETER_KEY);

		try {
			bean = (Bean) context.getMergedJobDataMap().get(BEAN_JOB_PARAMETER_KEY);
			user = (User) context.getMergedJobDataMap().get(USER_JOB_PARAMETER_KEY);
			customer = user.getCustomer();
			persistence.setUser(user);
			persistence.setAsyncThread(true);
			persistence.begin();
			UtilImpl.inject(this);
			if (! shouldBeSilent()) {
				LOGGER.info("Execute job {}", displayName);
			}
			execute();
			if (JobStatus.cancelled == status) { // job was cancelled - log and rollback
				if (! shouldBeSilent()) {
					LOGGER.info("Cancelled job {}", displayName);
				}
				if (shouldRollbackOnCancel()) {
					persistence.rollback();
				}
			}
			else {
				if (! shouldBeSilent()) {
					LOGGER.info("Completed job {}", displayName);
				}
				if (status == null) { // job completed but it may not have set the completed status
					status = JobStatus.complete;
				}
			}
		}
		catch (Throwable t) {
			status = JobStatus.failed;
			persistence.rollback();

			if (t instanceof MessageException messageException) {
				getLog().add(JOB_FAILED_PREFIX);
				for (Message em : messageException.getMessages()) {
					// the log is plain text, and a message is markup
					getLog().add(OWASP.messageText(em.getText()));
				}
			}
			else if (t.getMessage() != null) {
				getLog().add(JOB_FAILED_PREFIX + t.getMessage());
			} else {
				// for any other exceptions, just log that it happened
				getLog().add(JOB_FAILED_PREFIX + t.toString());
			}

			throw new JobExecutionException("Job failed", t);
		}
		finally {
			endTime = new Timestamp();

			try {
				persistence.evictAllCached();
				persistence.commit(false);

				persistence.setAsyncThread(false);
				persistence.begin();

				if (persistJobExecutionOnSuccess() || status != JobStatus.complete) {
					// save the job to the database
					if ((customer == null) || (user == null)) {
						throw new JobExecutionException("Could not insert completed job in the database as customer or user is undefined");
					}

					try {
						Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
						Document document = module.getDocument(customer, AppConstants.JOB_DOCUMENT_NAME);
						PersistentBean job = document.newInstance(user);

						BindUtil.set(job, AppConstants.START_TIME_ATTRIBUTE_NAME, getStartTime());
						BindUtil.set(job, AppConstants.DISPLAY_NAME_ATTRIBUTE_NAME, getDisplayName());
						BindUtil.set(job, AppConstants.STATUS_ATTRIBUTE_NAME, status.toString());
						BindUtil.set(job, AppConstants.END_TIME_ATTRIBUTE_NAME, getEndTime());
						BindUtil.set(job, AppConstants.PERCENTAGE_COMPLETE_ATTRIBUTE_NAME, Integer.valueOf(getPercentComplete()));
						BindUtil.set(job, AppConstants.LOG_ATTRIBUTE_NAME, createLogDescriptionString());
						if (bean != null) {
							BindUtil.set(job, AppConstants.BEAN_BIZID_ATTRIBUTE_NAME, bean.getBizId());
							BindUtil.set(job, AppConstants.BEAN_MODULE_NAME_ATTRIBUTE_NAME, bean.getBizModule());
							BindUtil.set(job, AppConstants.BEAN_DOCUMENT_NAME_ATTRIBUTE_NAME, bean.getBizDocument());
						}

						persistence.save(document, job);
					}
					catch (Exception e) {
						throw new JobExecutionException("Could not insert completed job in the database", e);
					}
				}

				persistence.evictAllCached();
			}
			catch (Throwable t) {
				// Roll back a partly recorded job so the commit(true) below doesn't commit it
				persistence.rollback();
				throw t;
			}
			finally {
				// Always close the persistence and remove it from this thread, even if the steps above threw,
				// otherwise the next job on this pooled Quartz thread inherits it and its (possibly dead) connection.
				persistence.commit(true);
			}

			if ((sleepInSeconds != null) && (sleepInSeconds.intValue() > 0)) {
				try {
					Thread.sleep(sleepInSeconds.intValue() * 1000L);
				}
				catch (@SuppressWarnings("unused") InterruptedException e) {
					// Restore the interrupted status, but don't do anything - its all too late.
				    Thread.currentThread().interrupt();
				}
			}
		}
	}
}
