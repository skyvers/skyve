package modules.kitchensink.VueListGridFixture.actions;

import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.VueListGridFixture;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class DeleteRowsTest extends AbstractActionTest<VueListGridFixture, DeleteRows> {

	@Override
	protected DeleteRows getAction() {
		return new DeleteRows();
	}

	@Override
	protected VueListGridFixture getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(KitchensinkDocument.VUE_LIST_GRID_FIXTURE);
	}
}