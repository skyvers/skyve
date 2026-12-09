package modules.kitchensink.AgentGridFixture.actions;

import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.KitchensinkDocument;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class NeverActionTest extends AbstractActionTest<AgentGridFixture, NeverAction> {

	@Override
	protected NeverAction getAction() {
		return new NeverAction();
	}

	@Override
	protected AgentGridFixture getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.AGENT_GRID_FIXTURE);
	}
}