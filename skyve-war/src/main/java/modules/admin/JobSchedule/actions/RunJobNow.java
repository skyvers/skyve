package modules.admin.JobSchedule.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.web.WebContext;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import modules.admin.domain.JobSchedule;

/**
 * Runs a configured scheduled job immediately as a one-shot execution.
 */
public class RunJobNow implements ServerSideAction<JobSchedule> {
    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(RunJobNow.class);

	/**
	 * Validates the selected job name and triggers immediate execution.
	 *
	 * @param bean
	 *        the selected schedule bean
	 * @param webContext
	 *        the current web context
	 * @return a result wrapping {@code bean}
	 * @throws Exception
	 *         if validation or scheduling fails
	 */
	@Override
	public ServerSideActionResult<JobSchedule> execute(JobSchedule bean, WebContext webContext) throws Exception {

		// validate that a job is selected
		if (bean.getJobName() == null) {
			throw new ValidationException(JobSchedule.jobNamePropertyName,
					Util.nullSafeI18n("admin.jobSchedule.jobName.displayName") + " is required");
		}

		Persistence persistence = CORE.getPersistence();
		User user = persistence.getUser();
		Customer customer = user.getCustomer();

		// don't know which module this is in
		LOGGER.info("Job requested for immediate execution: {}", bean.getJobName());

		String[] parts = bean.getJobName().split("\\.");
		if (parts.length < 2) {
			StringBuilder sb = new StringBuilder();
			sb.append("The Job you've selected ");
			sb.append(OWASP.escapeHtml(bean.getJobName()));
			sb.append(" can't be identified.");

			throw new ValidationException(new Message(JobSchedule.jobNamePropertyName, sb.toString()));
		}

		Module module = customer.getModule(parts[0]);
		JobMetaData job = module.getJob(parts[1]);

		// run as the current user
		EXT.getJobScheduler().runOneShotJob(job, bean, user);

		// Used to update the UI.
		bean.setJobScheduledImmediately(Boolean.TRUE);

		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
