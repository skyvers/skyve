package modules.admin.ControlPanel.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.ControlPanel.ControlPanelExtension;
import modules.admin.domain.AdminJob;

/**
 * Runs the expression scan ({@link org.skyve.impl.job.ExpressionScanJob}) for the user's customer, as a job: it lists the stored rows
 * whose expressions the expression gate refuses in its log, which the Jobs list shows.
 */
public class ScanExpressions implements ServerSideAction<ControlPanelExtension> {
	/** The growl that says the scan has started and where its log is. */
	static final String STARTED_KEY = "admin.controlPanel.actions.scanExpressions.started";

	/**
	 * Starts the scan as a one-shot job of the user's, and says where its log will be.
	 *
	 * @param bean the control panel
	 * @param webContext the web context, for the growl, or {@code null} when there is none (nothing is growled)
	 * @return the control panel, unchanged
	 */
	@Override
	public ServerSideActionResult<ControlPanelExtension> execute(ControlPanelExtension bean, WebContext webContext) {
		EXT.getJobScheduler().runOneShotJob(AdminJob.J_EXPRESSION_SCAN.toJob(CORE.getCustomer()), null, CORE.getUser());
		if (webContext != null) {
			webContext.growl(MessageSeverity.info, Util.nullSafeI18n(STARTED_KEY));
		}
		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns {@link AgentPolicy#never}: the Control Panel's tools are for a person, in Skyve.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.never;
	}
}
