package modules.admin.Communication.actions;

import org.skyve.domain.app.admin.Communication.ActionType;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.util.CommunicationUtil;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.domain.Communication;

/**
 * Generates output files for the configured communication batch.
 */
public class CreateFiles implements ServerSideAction<Communication> {
	/**
	 * Kick off the job to generate email files for bulk send.
	 */
	@Override
	public ServerSideActionResult<Communication> execute(Communication communication, WebContext webContext) throws Exception {

		communication.setActionType(ActionType.saveForBulkSend);
		
		Communication result = CommunicationUtil.kickOffJob(communication);
		result.setRefreshBatches(Boolean.TRUE);
		
		return new ServerSideActionResult<>(result);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
