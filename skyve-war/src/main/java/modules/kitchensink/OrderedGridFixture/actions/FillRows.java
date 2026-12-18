package modules.kitchensink.OrderedGridFixture.actions;

import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.OrderedGridFixture;
import modules.kitchensink.domain.OrderedGridFixtureRow;

/**
 * Adds {@value #ROW_COUNT} rows to the fixture's Rows grid, named {@code Row 01} to {@code Row 55}, after any it has.
 * That is more rows than an agent's observation of the grid shows (50), so a SAIL script that zooms into the last
 * of them, in a record it did not make, makes the engine executor read the grid's rows with the {@code rows} tool, as
 * the SAIL-to-task converter does.
 */
public class FillRows implements ServerSideAction<OrderedGridFixture> {
	/** How many rows it adds. */
	static final int ROW_COUNT = 55;

	/**
	 * Adds the rows, not saved: the view's Save saves them with the fixture.
	 *
	 * @param bean	The fixture.
	 * @param webContext	The current web context.
	 * @return	The fixture, with the rows added.
	 */
	@Override
	public ServerSideActionResult<OrderedGridFixture> execute(OrderedGridFixture bean, WebContext webContext) {
		for (int n = 1; n <= ROW_COUNT; n++) {
			OrderedGridFixtureRow row = OrderedGridFixtureRow.newInstance();
			row.setName(String.format("Row %02d", Integer.valueOf(n)));
			bean.addRowsElement(row);
		}
		return new ServerSideActionResult<>(bean);
	}
}
