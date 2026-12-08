package modules.admin.AgentToken.actions;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.AgentToken;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import util.AbstractActionTest;

/**
 * Generated - local changes will be overwritten.
 * Extend {@link AbstractActionTest} to create your own tests for this action.
 */
public class IssueTest extends AbstractActionTest<AgentToken, Issue> {

	@Override
	protected Issue getAction() {
		return new Issue();
	}

	@Override
	protected AgentToken getBean() throws Exception {
		return new DataBuilder()
			.fixture(FixtureType.crud)
			.build(AdminDocument.AGENT_TOKEN);
	}
}