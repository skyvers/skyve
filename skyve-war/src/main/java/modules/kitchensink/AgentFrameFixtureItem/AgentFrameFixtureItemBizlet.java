package modules.kitchensink.AgentFrameFixtureItem;

import org.skyve.domain.Bean;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureItem;

/**
 * Replaces the agent frame fixture's Item with a copy, as application code may, so a test sees which instance the
 * engine keeps: for Edit and ZoomOut while the item's own Replace Beans is set, and for Add (a lookup's New) while
 * the fixture's is.
 */
public class AgentFrameFixtureItemBizlet extends Bizlet<AgentFrameFixtureItem> {
	/**
	 * Returns a copy of the item (the same bizId, a new instance, Copy Count one more) for Edit and ZoomOut while the
	 * item's Replace Beans is set, and for Add while the parent fixture's is. Otherwise returns the item.
	 *
	 * @param actionName	The implicit action being run.
	 * @param bean	The item.
	 * @param parentBean	The fixture, if the caller gives it (Add and Edit do).
	 * @param webContext	The current web context.
	 * @return	The item or its copy.
	 * @throws Exception	if the base class's processing fails.
	 */
	@Override
	public @Nonnull AgentFrameFixtureItem preExecute(@Nonnull ImplicitActionName actionName,
														@Nonnull AgentFrameFixtureItem bean,
														@Nullable Bean parentBean,
														@Nonnull WebContext webContext)
	throws Exception {
		AgentFrameFixtureItem result = super.preExecute(actionName, bean, parentBean, webContext);
		boolean replaced = switch (actionName) {
			case Edit, ZoomOut -> Boolean.TRUE.equals(result.getReplaceBeans());
			case Add -> (parentBean instanceof AgentFrameFixture fixture) && Boolean.TRUE.equals(fixture.getReplaceBeans());
			default -> false;
		};
		if (replaced) {
			result = Util.cloneBySerialization(result);
			Integer count = result.getCopyCount();
			result.setCopyCount(Integer.valueOf(count.intValue() + 1));
		}
		return result;
	}
}
