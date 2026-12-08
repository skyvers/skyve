package modules.kitchensink.AgentFixture.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.AgentFixture;

/**
 * Counts a review of the agent fixture; its trigger is the change handler of Flagged.
 */
public class MarkReviewed implements ServerSideAction<AgentFixture> {
	/**
	 * Adds one to Reviewed Count.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 */
	@Override
	public ServerSideActionResult<AgentFixture> execute(AgentFixture bean, WebContext webContext) {
		Integer count = bean.getReviewedCount();
		bean.setReviewedCount(Integer.valueOf((count == null) ? 1 : (count.intValue() + 1)));
		return new ServerSideActionResult<>(bean);
	}
}
