package modules.kitchensink.AgentGridFixture.actions;

import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.AgentGridFixture;

/**
 * Counts a run of an action the agent may never run; its triggers are a button, Run Never's change handler and the
 * second Categories list grid's selected handler.
 */
@AgentPolicy(AgentPolicy.Kind.never)
public class NeverAction implements ServerSideAction<AgentGridFixture> {
	/**
	 * Adds one to Never Count.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 */
	@Override
	public ServerSideActionResult<AgentGridFixture> execute(AgentGridFixture bean, WebContext webContext) {
		Integer count = bean.getNeverCount();
		bean.setNeverCount(Integer.valueOf((count == null) ? 1 : (count.intValue() + 1)));
		return new ServerSideActionResult<>(bean);
	}
}
