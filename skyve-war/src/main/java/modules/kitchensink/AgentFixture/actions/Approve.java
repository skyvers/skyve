package modules.kitchensink.AgentFixture.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.AgentFixture;

/**
 * Approves the agent fixture. The toolbar offers it only while the fixture's {@code approvable} condition holds.
 */
public class Approve implements ServerSideAction<AgentFixture> {
	/**
	 * Sets Approved.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 */
	@Override
	public ServerSideActionResult<AgentFixture> execute(AgentFixture bean, WebContext webContext) {
		bean.setApproved(Boolean.TRUE);
		return new ServerSideActionResult<>(bean);
	}
}
