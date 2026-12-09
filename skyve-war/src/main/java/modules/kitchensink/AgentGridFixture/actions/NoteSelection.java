package modules.kitchensink.AgentGridFixture.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.AgentGridFixture;

/**
 * Counts a selection; its triggers are the selected handlers of Rows and of the first Categories list grid.
 */
public class NoteSelection implements ServerSideAction<AgentGridFixture> {
	/**
	 * Adds one to Selected Count.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 */
	@Override
	public ServerSideActionResult<AgentGridFixture> execute(AgentGridFixture bean, WebContext webContext) {
		Integer count = bean.getSelectedCount();
		bean.setSelectedCount(Integer.valueOf((count == null) ? 1 : (count.intValue() + 1)));
		return new ServerSideActionResult<>(bean);
	}
}
