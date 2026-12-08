package modules.kitchensink.AgentFixture.actions;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.KitchensinkDocument;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class MarkReviewedTest extends AbstractActionTest<AgentFixture, MarkReviewed> {

	@Override
	protected MarkReviewed getAction() {
		return new MarkReviewed();
	}

	@Override
	protected AgentFixture getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.AGENT_FIXTURE);
	}
}