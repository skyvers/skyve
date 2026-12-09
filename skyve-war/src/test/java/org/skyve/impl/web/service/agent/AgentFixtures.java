package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import modules.admin.domain.UserRole;

/**
 * Users and calls for the agent service's H2 tests: security users committed to H2 with chosen roles, resolved by the
 * real repository (with their menus, permissions and data scope) as a token request resolves its user, and tool calls
 * through {@link EXT#getAgentService()} with the user as the thread's persistence user, whose results are checked
 * against the tool's output schema.
 */
final class AgentFixtures {
	/** The H2 tests' customer. */
	static final String CUSTOMER = "bizhub";
	/** The role with a user-scoped Tag list. */
	static final String BASIC_USER = "admin.BasicUser";
	/** The front-office role with almost no lists. */
	static final String APP_USER = "admin.AppUser";
	/** The role that administers users. */
	static final String SECURITY_ADMINISTRATOR = "admin.SecurityAdministrator";
	/** The kitchen sink's role, whose documents are data-group scoped. */
	static final String DEV = "kitchensink.dev";

	private AgentFixtures() {
	}

	/**
	 * Builds a security user with roles, unsaved.
	 */
	static UserExtension user(String userName, String... roleNames) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		for (String roleName : roleNames) {
			UserRole role = UserRole.newInstance();
			role.setRoleName(roleName);
			result.addRolesElement(role);
		}
		return result;
	}

	/**
	 * Saves a data group.
	 */
	static DataGroup dataGroup(String name) {
		DataGroup result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.DATA_GROUP);
		result.setName(name);
		return CORE.getPersistence().save(result);
	}

	/**
	 * Saves and commits a bean, so that the repository's own connection sees it, and begins again.
	 */
	static <T extends PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	/**
	 * Commits what was saved, and begins again.
	 */
	static void commit() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * Issues a token of a scope ({@link AgentTokens#READ_SCOPE} or {@link AgentTokens#WRITE_SCOPE}) to a committed user
	 * who may use agents, as the user would, commits it, and returns the token, for a test that authenticates it to make
	 * a principal with the token's scopes.
	 */
	static String issue(UserExtension user, String scope) {
		UserImpl resolved = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + user.getUserName());
		assertNotNull(resolved, user.getUserName());
		String result = AgentTokens.issue(resolved, "agent test", 30, scope).token();
		commit();
		return result;
	}

	/**
	 * Resolves a committed user as a token request does, a fresh copy with roles, menus and data scope, and makes it a
	 * principal with the read scope.
	 */
	static AgentPrincipal principal(UserExtension user) {
		UserImpl resolved = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + user.getUserName());
		assertNotNull(resolved, user.getUserName());
		return new AgentPrincipal(resolved, "test:" + user.getBizId(), "agent test", Set.of(AgentScope.read));
	}

	/**
	 * Calls a tool as the principal's agent, with the principal's user as the thread's persistence user, and returns
	 * the answer, whatever it is.
	 */
	static AgentAnswer call(AgentPrincipal principal, String tool, Map<String, Object> arguments) {
		AbstractPersistence p = AbstractPersistence.get();
		User previous = p.getUser();
		p.setUser(principal.user());
		try {
			return EXT.getAgentService().call(principal, tool, arguments);
		}
		finally {
			p.setUser(Objects.requireNonNull(previous));
		}
	}

	/**
	 * Calls a tool that must answer a result, checks the result against the tool's output schema, as an MCP client
	 * may, and returns it.
	 */
	static Map<String, Object> result(AgentPrincipal principal, String tool, Map<String, Object> arguments) {
		AgentAnswer answer = call(principal, tool, arguments);
		assertNull(answer.code(), answer.code() + ": " + answer.message());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(tool), tool).outputSchema(), tool);
		return result;
	}

	/**
	 * Returns a list in a result.
	 */
	@SuppressWarnings("unchecked")
	static List<Map<String, Object>> list(Map<String, Object> result, String key) {
		return (List<Map<String, Object>>) Objects.requireNonNull(result.get(key), key);
	}
}
