package modules.kitchensink.AgentFrameFixture.actions;

import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.KitchensinkDocument;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class HumanHandlerTest extends AbstractActionTest<AgentFrameFixture, HumanHandler> {

	@Override
	protected HumanHandler getAction() {
		return new HumanHandler();
	}

	@Override
	protected AgentFrameFixture getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.AGENT_FRAME_FIXTURE);
	}
}