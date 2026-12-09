package modules.kitchensink.AgentGridFixture;

import org.skyve.domain.Bean;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.kitchensink.domain.AgentGridFixture;

/**
 * Counts each OK of the agent grid fixture, so a test sees that the hook ran.
 */
public class AgentGridFixtureBizlet extends Bizlet<AgentGridFixture> {
	/**
	 * Adds one to OK Count before OK. Other actions count nothing.
	 *
	 * @param actionName	The implicit action being run.
	 * @param bean	The fixture.
	 * @param parentBean	Not used.
	 * @param webContext	The current web context.
	 * @return	The fixture.
	 * @throws Exception	if the base class's processing fails.
	 */
	@Override
	public @Nonnull AgentGridFixture preExecute(@Nonnull ImplicitActionName actionName,
												@Nonnull AgentGridFixture bean,
												@Nullable Bean parentBean,
												@Nonnull WebContext webContext)
	throws Exception {
		if (ImplicitActionName.OK.equals(actionName)) {
			Integer count = bean.getOkCount();
			bean.setOkCount(Integer.valueOf((count == null) ? 1 : (count.intValue() + 1)));
		}
		return super.preExecute(actionName, bean, parentBean, webContext);
	}
}
