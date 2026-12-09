package modules.admin.Job.actions;

import java.util.List;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.job.JobDescription;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.Job.JobExtension;
import modules.admin.domain.Job;

/**
 * Re-runs a completed job when a unique metadata job definition can be resolved, and the job was started without a bean.
 * A job started with a bean is refused, as its bean cannot be given back to it (see {@link JobExtension#startedWithABean()}).
 */
public class RerunJob implements ServerSideAction<Job> {
    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(RerunJob.class);

	/**
	 * Resolves the metadata job by display name and runs it immediately, without a bean, as it first ran.
	 * A job that was started with a bean is not run: a warning growl says why.
	 *
	 * @param bean
	 *        the selected historical job entry
	 * @param webContext
	 *        the current web context used for growl feedback
	 * @return a result wrapping {@code bean}
	 */
	@Override
	public ServerSideActionResult<Job> execute(Job bean, WebContext webContext) {
		if (((JobExtension) bean).startedWithABean()) {
			if (webContext != null) {
				webContext.growl(MessageSeverity.warn,
									"This job can't be re-run, as the values it was started with are not kept. Start it again where it was started.");
			}
			return new ServerSideActionResult<>(bean);
		}

		// try to find the job to re-run, based on unique display name
		JobMetaData jobToRerun = findJob(bean.getDisplayName());
		if (jobToRerun != null) {
			if (isJobAlreadyActive(jobToRerun)) {
				webContext.growl(MessageSeverity.warn, "This job is already running");
			} else {
				// start the job immediately as the current user, without a bean as it first ran
				EXT.getJobScheduler().runOneShotJob(jobToRerun, null, CORE.getUser());
				webContext.growl(MessageSeverity.info, "Started " + OWASP.escapeHtml(jobToRerun.getDisplayName()));
			}
		} else {
			webContext.growl(MessageSeverity.warn, "Unable to find this job to re-run");
		}

		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Finds the first of the customer's jobs, module by module, with a display name.
	 *
	 * @param displayName	the display name
	 * @return the job, or {@code null} if no job has the name
	 */
	private static @Nullable JobMetaData findJob(@Nullable String displayName) {
		Customer c = CORE.getCustomer();
		List<org.skyve.metadata.module.Module> modules = c.getModules();
		for (org.skyve.metadata.module.Module m : modules) {
			List<JobMetaData> jobs = m.getJobs();
			for (JobMetaData j : jobs) {
				if (j.getDisplayName().equals(displayName)) {
					return j;
				}
			}
		}
		return null;
	}

	/**
	 * Checks if the current job is currently running.
	 *
	 * @param job
	 *        the job metadata to test
	 *
	 * @return {@code true} if the job is running, otherwise {@code false}
	 */
	private static boolean isJobAlreadyActive(final JobMetaData job) {
		try {
			List<JobDescription> runningJobs = EXT.getJobScheduler().getCustomerRunningJobs();
			for (JobDescription jd : runningJobs) {
				if (job.getDisplayName().equals(jd.getName())) {
					return true;
				}
			}
		} catch (Exception e) {
			LOGGER.warn("Error getting running jobs", e);
		}

		return false;
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
