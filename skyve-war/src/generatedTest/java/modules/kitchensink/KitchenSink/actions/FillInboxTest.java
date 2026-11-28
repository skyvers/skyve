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
public class FillInboxTest extends AbstractActionTest<KitchenSink, FillInbox> {

	@Override
	protected FillInbox getAction() {
		return new FillInbox();
	}

	@Override
	protected KitchenSink getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.KITCHEN_SINK);
	}
}