package modules.admin.MessageAudit.actions;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.MessageAudit;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class SearchTest extends AbstractActionTest<MessageAudit, Search> {

	@Override
	protected Search getAction() {
		return new Search();
	}

	@Override
	protected MessageAudit getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(AdminDocument.MESSAGE_AUDIT);
	}
}