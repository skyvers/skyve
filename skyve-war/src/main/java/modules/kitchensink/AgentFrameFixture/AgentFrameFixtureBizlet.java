package modules.kitchensink.AgentFrameFixture;

import org.skyve.domain.Bean;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.kitchensink.domain.AgentFrameFixture;

/**
 * Replaces the agent frame fixture with a copy before OK and Save while its Replace Beans is set, as application code may,
 * so a test sees which instance the engine keeps.
 */
public class AgentFrameFixtureBizlet extends Bizlet<AgentFrameFixture> {
	/**
	 * Returns a copy of the fixture (the same bizId, a new instance with copies of its rows, Copy Count one more) for
	 * OK and Save while Replace Beans is set. Otherwise returns the fixture.
	 *
	 * @param actionName	The implicit action being run.
	 * @param bean	The fixture.
	 * @param parentBean	Not used.
	 * @param webContext	The current web context.
	 * @return	The fixture or its copy.
	 * @throws Exception	if the base class's processing fails.
	 */
	@Override
	public @Nonnull AgentFrameFixture preExecute(@Nonnull ImplicitActionName actionName,
													@Nonnull AgentFrameFixture bean,
													@Nullable Bean parentBean,
													@Nonnull WebContext webContext)
	throws Exception {
		AgentFrameFixture result = super.preExecute(actionName, bean, parentBean, webContext);
		if (((ImplicitActionName.OK == actionName) || (ImplicitActionName.Save == actionName)) &&
				Boolean.TRUE.equals(result.getReplaceBeans())) {
			result = Util.cloneBySerialization(result);
			Integer count = result.getCopyCount();
			result.setCopyCount(Integer.valueOf(count.intValue() + 1));
		}
		return result;
	}
}
