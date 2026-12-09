package modules.kitchensink.AgentGridFixtureRow;

import org.skyve.domain.Bean;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;

/**
 * Counts, on the parent agent grid fixture, each Add, Edit, Remove and ZoomOut of a row of its Rows grid, so a test
 * sees which hooks ran.
 */
public class AgentGridFixtureRowBizlet extends Bizlet<AgentGridFixtureRow> {
	/**
	 * Adds one to the fixture's Add Count, Edit Count, Remove Count or Zoom Out Count. The fixture is the parent bean
	 * when the caller gives one (Add and Edit do), otherwise the row's parent (PrimeFaces gives no parent bean for
	 * Remove and ZoomOut). Other actions count nothing.
	 *
	 * @param actionName	The implicit action being run.
	 * @param bean	The row.
	 * @param parentBean	The fixture, if the caller gives it.
	 * @param webContext	The current web context.
	 * @return	The row.
	 * @throws Exception	if the base class's processing fails.
	 */
	@Override
	public @Nonnull AgentGridFixtureRow preExecute(@Nonnull ImplicitActionName actionName,
													@Nonnull AgentGridFixtureRow bean,
													@Nullable Bean parentBean,
													@Nonnull WebContext webContext)
	throws Exception {
		AgentGridFixture fixture = (parentBean instanceof AgentGridFixture parent) ? parent : bean.getParent();
		if (fixture != null) {
			switch (actionName) {
				case Add -> fixture.setAddCount(next(fixture.getAddCount()));
				case Edit -> fixture.setEditCount(next(fixture.getEditCount()));
				case Remove -> fixture.setRemoveCount(next(fixture.getRemoveCount()));
				case ZoomOut -> fixture.setZoomOutCount(next(fixture.getZoomOutCount()));
				default -> {
					// nothing to count
				}
			}
		}
		return super.preExecute(actionName, bean, parentBean, webContext);
	}

	/**
	 * Returns a count plus one.
	 *
	 * @param count	The count, or null for none.
	 * @return	The count plus one.
	 */
	private static @Nonnull Integer next(@Nullable Integer count) {
		return Integer.valueOf((count == null) ? 1 : (count.intValue() + 1));
	}
}
