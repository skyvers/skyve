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
public class NotifyMeTest extends AbstractActionTest<KitchenSink, NotifyMe> {

	@Override
	protected NotifyMe getAction() {
		return new NotifyMe();
	}

	@Override
	protected KitchenSink getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.KITCHEN_SINK);
	}
}