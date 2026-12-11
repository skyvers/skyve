package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.spy;

import java.lang.reflect.Field;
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
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.customer.InterceptorMetaDataImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.DocumentPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import modules.admin.domain.UserRole;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;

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
	 * Saves and commits a security user with roles, named uniquely.
	 */
	static UserExtension agentUser(String... roleNames) {
		return commit(user("agent" + System.nanoTime(), roleNames));
	}

	/**
	 * Saves and commits an agent fixture category with a tax rate of 10%, for a conversation's own persistence to
	 * read.
	 */
	static AgentFixtureCategory category(String name, AgentFixtureCategory.Kind kind, boolean taxable, boolean active) {
		AgentFixtureCategory result = AgentFixtureCategory.newInstance();
		result.setName(name);
		result.setKind(kind);
		result.setTaxRate(new Decimal5("0.10000"));
		result.setTaxable(Boolean.valueOf(taxable));
		result.setActive(Boolean.valueOf(active));
		return commit(result);
	}

	/**
	 * Saves and commits an approvable travel claim of 22.00 in a category, for a conversation's own persistence to
	 * read.
	 */
	static AgentFixture claim(AgentFixtureCategory category) {
		AgentFixture result = AgentFixture.newInstance();
		result.setKind(AgentFixture.Kind.travel);
		result.setCategory(category);
		result.setAmount(new Decimal2("22.00"));
		return commit(result);
	}

	/**
	 * Gives a user, as an agent's principal holds it, a role with a permission on a kitchen sink document and no
	 * action privileges or menu item.
	 */
	static void permit(User user, String documentName, DocumentPermission permission) {
		UserImpl impl = (UserImpl) user;
		DocumentPrivilege privilege = new DocumentPrivilege();
		privilege.setName(documentName);
		privilege.setPermission(permission);
		RoleImpl role = new RoleImpl();
		role.setName(documentName + "Permitted");
		role.setOwningModule(impl.getCustomer().getModule(AgentConversationClient.KITCHEN_SINK));
		role.getPrivileges().add(privilege);
		impl.addRole(role);
	}

	/**
	 * Deletes, or changes the reference of, a claim in a transaction of its own, as another user's request would, and
	 * gives the thread's next persistence to the test's user.
	 */
	static void elsewhere(User testUser, String bizId, boolean delete) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(testUser);
		persistence.begin();
		AgentFixture claim = Objects.requireNonNull(persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId));
		if (delete) {
			persistence.delete(claim);
		}
		else {
			claim.setReference("Changed elsewhere");
			persistence.save(claim);
		}
		persistence.commit(true);
		// another instance: the commit closed this one and took it off the thread
		AbstractPersistence.get().setUser(testUser);
	}

	/**
	 * Retrieves a claim in a transaction of its own, as another user's request would, and gives the thread's next
	 * persistence to the test's user.
	 *
	 * @return the claim, or {@code null} if it is not in the database
	 */
	static AgentFixture retrieve(User testUser, String bizId) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(testUser);
		persistence.begin();
		persistence.evictAllCached();
		AgentFixture result = persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId);
		persistence.commit(true);
		// another instance: the commit closed this one and took it off the thread
		AbstractPersistence.get().setUser(testUser);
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
		String userName = user.getUserName();
		UserImpl resolved = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + userName);
		assertNotNull(resolved, userName);
		String result = AgentTokens.issue(resolved, "agent test", 30, scope).token();
		commit();
		return result;
	}

	/**
	 * Resolves a committed user as a token request does, a fresh copy with roles, menus and data scope, and makes it a
	 * principal with the read scope.
	 */
	static AgentPrincipal principal(UserExtension user) {
		String userName = user.getUserName();
		UserImpl resolved = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + userName);
		assertNotNull(resolved, userName);
		return new AgentPrincipal(resolved, "test:" + user.getBizId(), "agent test", Set.of(AgentScope.read));
	}

	/**
	 * Calls a tool as the principal's agent, with the principal's user as the thread's persistence user, and returns
	 * the answer, whatever it is. A conversation tool rolls back the thread's transaction, where the transport's
	 * request would then end; the thread's persistence is begun again for the test's next step.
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
			p.begin();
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

	/**
	 * Puts a Mockito spy of the repository in its place, for a test to make answer metadata built in code; the caller
	 * restores the original with {@link ProvidedRepositoryFactory#set} in a {@code finally}.
	 *
	 * @return the original repository
	 */
	static ProvidedRepository spyRepository() {
		ProvidedRepository result = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(spy(result));
		return result;
	}

	/**
	 * Makes the spied repository ({@link #spyRepository()}) answer an action instance for a document's action class.
	 *
	 * @param documentName the document
	 * @param className the action's class name
	 * @param action the instance to answer
	 */
	static void substituteAction(String documentName, String className, ServerSideAction<?> action) {
		doReturn(action).when(ProvidedRepositoryFactory.get()).getServerSideAction(any(), named(documentName), eq(className), anyBoolean());
	}

	/**
	 * Makes the spied repository ({@link #spyRepository()}) answer a view built in code for a document's views.
	 *
	 * @param documentName the document
	 * @param view the view
	 */
	static void substituteView(String documentName, ViewImpl view) {
		doReturn(view).when(ProvidedRepositoryFactory.get()).getView(anyString(), any(), named(documentName), anyString());
	}

	/**
	 * Makes the spied repository ({@link #spyRepository()}) answer a view, written in view XML (the body inside the
	 * {@code view} element), for a document's views, resolved for agents.
	 *
	 * @param customer the customer
	 * @param moduleName the document's module
	 * @param documentName the document
	 * @param body the view's widgets and actions
	 */
	static void substituteView(Customer customer, String moduleName, String documentName, String body) {
		substituteView(documentName, agentView(customer, moduleName, documentName, "edit", body));
	}

	/**
	 * Makes the spied repository ({@link #spyRepository()}) answer a view, written in view XML (the body inside the
	 * {@code view} element), for one of a document's views by name, resolved for agents.
	 *
	 * @param customer the customer
	 * @param moduleName the document's module
	 * @param documentName the document
	 * @param viewName the view's name, such as {@code create} or {@code edit}
	 * @param body the view's widgets and actions
	 */
	static void substituteView(Customer customer, String moduleName, String documentName, String viewName, String body) {
		ViewImpl view = agentView(customer, moduleName, documentName, viewName, body);
		doReturn(view).when(ProvidedRepositoryFactory.get()).getView(anyString(), any(), named(documentName), eq(viewName));
	}

	/** Builds a view from view XML (the body inside the {@code view} element), resolved for agents. */
	private static ViewImpl agentView(Customer customer, String moduleName, String documentName, String viewName, String body) {
		String xml = "<view name=\"" + viewName + "\" title=\"" + documentName + "\" xmlns=\"http://www.skyve.org/xml/view\">" + body + "</view>";
		ViewImpl result = XMLMetaData.unmarshalViewString(xml).convert(documentName + "'s " + viewName + " view in a test");
		Module module = customer.getModule(moduleName);
		result.resolve(UxUi.AGENT_NAME, customer, module, module.getDocument(customer, documentName), false);
		return result;
	}

	/**
	 * Makes the spied repository ({@link #spyRepository()}) answer a bizlet for a document.
	 *
	 * @param documentName the document
	 * @param bizlet the bizlet
	 */
	static void substituteBizlet(String documentName, Bizlet<?> bizlet) {
		doReturn(bizlet).when(ProvidedRepositoryFactory.get()).getBizlet(any(), named(documentName), anyBoolean());
	}

	/**
	 * Makes the spied repository ({@link #spyRepository()}) answer a list model for a document's model of a name.
	 *
	 * @param documentName the document
	 * @param modelName the model's name
	 * @param model the list model to answer
	 */
	static void substituteListModel(String documentName, String modelName, ListModel<?> model) {
		doReturn(model).when(ProvidedRepositoryFactory.get()).getListModel(any(), named(documentName), eq(modelName), anyBoolean());
	}

	/**
	 * Makes the spied repository ({@link #spyRepository()}) fail to load a document's action class, as a class that is
	 * missing or does not load would.
	 *
	 * @param documentName the document
	 * @param className the action's class name
	 */
	static void unreadableAction(String documentName, String className) {
		doThrow(new MetaDataException(className + " does not load")).when(ProvidedRepositoryFactory.get())
																		.getServerSideAction(any(), named(documentName), eq(className), anyBoolean());
	}

	/** Matches a document by its name. */
	private static Document named(String documentName) {
		return argThat(document -> (document != null) && documentName.equals(document.getName()));
	}

	/**
	 * Takes an interceptor out of a customer again, which has no method to do so.
	 *
	 * @param customer the customer
	 * @param interceptor the interceptor put into it
	 * @throws ReflectiveOperationException if the customer's interceptor fields cannot be read
	 */
	@SuppressWarnings("java:S3011") // the customer's interceptors have no remover; tests must leave the customer as it was
	static void removeInterceptor(CustomerImpl customer, InterceptorMetaDataImpl interceptor) throws ReflectiveOperationException {
		Field interceptors = CustomerImpl.class.getDeclaredField("interceptors");
		interceptors.setAccessible(true);
		((Map<?, ?>) interceptors.get(customer)).remove(interceptor.getClassName());
		Field reversed = CustomerImpl.class.getDeclaredField("reversedInterceptors");
		reversed.setAccessible(true);
		((List<?>) reversed.get(customer)).remove(interceptor);
	}
}
