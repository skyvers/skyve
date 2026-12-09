package modules.kitchensink.AgentGridFixture.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.AgentGridFixture;

/**
 * Counts a new Category made through its lookup; its trigger is the lookup's added handler.
 */
public class LookupAdded implements ServerSideAction<AgentGridFixture> {
	/**
	 * Adds one to Lookup Added Count.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 */
	@Override
	public ServerSideActionResult<AgentGridFixture> execute(AgentGridFixture bean, WebContext webContext) {
		Integer count = bean.getLookupAddedCount();
		bean.setLookupAddedCount(Integer.valueOf((count == null) ? 1 : (count.intValue() + 1)));
		return new ServerSideActionResult<>(bean);
	}
}
