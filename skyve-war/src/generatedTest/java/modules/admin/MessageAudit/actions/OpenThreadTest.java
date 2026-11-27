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
public class OpenThreadTest extends AbstractActionTest<MessageAudit, OpenThread> {

	@Override
	protected OpenThread getAction() {
		return new OpenThread();
	}

	@Override
	protected MessageAudit getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(AdminDocument.MESSAGE_AUDIT);
	}
}