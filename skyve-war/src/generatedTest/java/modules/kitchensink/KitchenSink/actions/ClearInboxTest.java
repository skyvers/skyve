package modules.kitchensink.KitchenSink.actions;

import modules.kitchensink.domain.KitchenSink;
import modules.kitchensink.domain.KitchensinkDocument;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class ClearInboxTest extends AbstractActionTest<KitchenSink, ClearInbox> {

	@Override
	protected ClearInbox getAction() {
		return new ClearInbox();
	}

	@Override
	protected KitchenSink getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.KITCHEN_SINK);
	}
}