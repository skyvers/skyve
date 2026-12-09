package modules.kitchensink.AgentFrameFixtureRow;

import org.skyve.domain.Bean;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureRow;

/**
 * Replaces a row of the agent frame fixture's Rows grid with a copy while the fixture's Replace Beans is set, as
 * application code may, so a test sees which instance the engine keeps.
 */
public class AgentFrameFixtureRowBizlet extends Bizlet<AgentFrameFixtureRow> {
	/**
	 * Returns a copy of the row for Add, Edit and ZoomOut while the fixture's Replace Beans is set: the same bizId and
	 * parent, a new instance, and Copy Count one more. The fixture is the parent bean when the caller gives one (Add
	 * and Edit do), otherwise the row's parent. Otherwise returns the row.
	 *
	 * @param actionName	The implicit action being run.
	 * @param bean	The row.
	 * @param parentBean	The fixture, if the caller gives it.
	 * @param webContext	The current web context.
	 * @return	The row or its copy.
	 * @throws Exception	if the base class's processing fails.
	 */
	@Override
	public @Nonnull AgentFrameFixtureRow preExecute(@Nonnull ImplicitActionName actionName,
													@Nonnull AgentFrameFixtureRow bean,
													@Nullable Bean parentBean,
													@Nonnull WebContext webContext)
	throws Exception {
		AgentFrameFixtureRow result = super.preExecute(actionName, bean, parentBean, webContext);
		AgentFrameFixture rowParent = result.getParent();
		AgentFrameFixture fixture = (parentBean instanceof AgentFrameFixture parent) ? parent : rowParent;
		boolean replaced = (ImplicitActionName.Add == actionName) ||
							(ImplicitActionName.Edit == actionName) ||
							(ImplicitActionName.ZoomOut == actionName);
		if (replaced && (fixture != null) && Boolean.TRUE.equals(fixture.getReplaceBeans())) {
			AgentFrameFixtureRow copy = Util.cloneBySerialization(result);
			// the clone's parent is a clone too
			copy.setParent(rowParent);
			Integer count = copy.getCopyCount();
			copy.setCopyCount(Integer.valueOf(count.intValue() + 1));
			result = copy;
		}
		return result;
	}
}
