package modules.kitchensink.domain;

import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractDomainTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractDomainTest} to create your own tests for this document.
 */
public class AgentFrameFixtureItemTest extends AbstractDomainTest<AgentFrameFixtureItem> {

	@Override
	protected AgentFrameFixtureItem getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.AGENT_FRAME_FIXTURE_ITEM);
	}
}