package modules.kitchensink.AgentFrameFixture.actions;

import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.kitchensink.domain.AgentFrameFixture;

/**
 * Counts a run of a handler the agent may run only after a person confirms it; its triggers are the Rows grid's
 * edited and removed handlers and the Item lookup's edited and added handlers.
 */
public class HumanHandler implements ServerSideAction<AgentFrameFixture> {
	/**
	 * Adds one to Human Count.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 */
	@Override
	public ServerSideActionResult<AgentFrameFixture> execute(AgentFrameFixture bean, WebContext webContext) {
		Integer count = bean.getHumanCount();
		bean.setHumanCount(Integer.valueOf(count.intValue() + 1));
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
