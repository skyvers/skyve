package modules.kitchensink.OrderedGridFixture.actions;

import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.OrderedGridFixture;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class FillRowsTest extends AbstractActionTest<OrderedGridFixture, FillRows> {

	@Override
	protected FillRows getAction() {
		return new FillRows();
	}

	@Override
	protected OrderedGridFixture getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.ORDERED_GRID_FIXTURE);
	}
}
