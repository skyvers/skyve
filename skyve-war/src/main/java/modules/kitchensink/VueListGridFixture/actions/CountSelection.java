package modules.kitchensink.VueListGridFixture.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.VueListGridFixture;

/**
 * The selected action of the grid with a selected action: counts each run, so a test sees that both a selection and an
 * unselection ran it.
 */
public class CountSelection implements ServerSideAction<VueListGridFixture> {
	/**
	 * Adds one to the fixture's selections.
	 *
	 * @param bean	the fixture
	 * @param webContext	the current web context
	 * @return	the fixture
	 */
	@Override
	public ServerSideActionResult<VueListGridFixture> execute(VueListGridFixture bean, WebContext webContext) {
		Integer selections = bean.getSelections();
		bean.setSelections(Integer.valueOf((selections == null) ? 1 : selections.intValue() + 1));
		return new ServerSideActionResult<>(bean);
	}
}
