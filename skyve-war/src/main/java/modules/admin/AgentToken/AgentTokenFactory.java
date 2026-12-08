package modules.admin.AgentToken;

import org.skyve.CORE;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFactory;
import org.skyve.util.test.SkyveFixture;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AgentToken;

/**
 * Builds agent token fixtures for tests: a token of the thread's persistence user, before it is issued.
 *
 * <p>No generated domain test: a token is saved only by issuing it and never changed after (its bizlet refuses the
 * generic save and update the domain test makes); {@code AgentTokenH2Test} tests its persistence instead.
 */
@SkyveFactory(testDomain = false)
public class AgentTokenFactory {
	/**
	 * Builds an unsaved agent token, with random values but a valid lifetime, of the thread's persistence user.
	 *
	 * @return	The token.
	 */
	@SkyveFixture(types = FixtureType.crud)
	@SuppressWarnings("static-method")
	public AgentToken crudInstance() {
		AgentToken result = new DataBuilder().fixture(FixtureType.crud).domain(false).factoryBuild(AdminDocument.AGENT_TOKEN);
		Persistence p = CORE.getPersistence();
		UserExtension user = p.retrieve(AdminDocument.USER, p.getUser().getId());
		result.setUser(user);
		result.setDays(Integer.valueOf(30));
		return result;
	}
}
