package modules.kitchensink.AgentGridFixture.actions;

import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.AgentGridFixture;

/**
 * Counts a run of an action the agent may run only after a human confirms it; its triggers are a button, Run Human's
 * change handler and the Lines grid's selected handler.
 */
@AgentPolicy(AgentPolicy.Kind.human)
public class HumanAction implements ServerSideAction<AgentGridFixture> {
	/**
	 * Adds one to Human Count.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 */
	@Override
	public ServerSideActionResult<AgentGridFixture> execute(AgentGridFixture bean, WebContext webContext) {
		Integer count = bean.getHumanCount();
		bean.setHumanCount(Integer.valueOf((count == null) ? 1 : (count.intValue() + 1)));
		return new ServerSideActionResult<>(bean);
	}
}
