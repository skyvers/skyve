package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentFixtures.BASIC_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.SECURITY_ADMINISTRATOR;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.security.Principal;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpSession;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.impl.metadata.repository.router.Direct;
import org.skyve.impl.metadata.repository.router.Route;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.repository.router.UxUiMetadata;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.UserAccess;
import org.skyve.web.UserAgentType;

import modules.test.AbstractSkyveTest;
import router.DefaultUxUiSelector;

/**
 * Access per UX/UI for agents, with access control on: an agent works in the {@value UxUi#AGENT_NAME} UX/UI, so a menu
 * item (or role access) whose {@code <uxui>} list leaves {@code agent} out does not reach it, though the person reaches
 * it in a UX/UI the list names; an item that names {@code agent}, or names no UX/UI, does. The five checks: opening a
 * record (the conversation engine), describing a document (its singular access, or its list's), listing a query, and
 * listing a document's default list. A module with nothing an agent can open or list is left out of
 * {@value AgentToolNames#DESCRIBE_SYSTEM}. The router names the UX/UI, and no person is ever put in it.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentAccessH2Test extends AbstractSkyveTest {
	private static final String ADMIN = "admin";

	private boolean originalAccessControl;
	private boolean addedAgentRole;

	/**
	 * Switches access control on, and lets the customer's users use agents.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = true;
		addedAgentRole = AgentConversationClient.allowAgents(c);
	}

	/**
	 * Restores access control and the customer's agent roles, and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Tags and Snapshots are desktop-only admin menu items, and Report Schedules a desktop-only list: an agent can
	 * neither open, describe nor list them, nor sees them in {@value AgentToolNames#DESCRIBE_SYSTEM}, though the person
	 * reaches them on the desktop.
	 */
	@Test
	void aDesktopOnlyMenuItemIsNotAnAgents() {
		AgentConversationClient basic = new AgentConversationClient(u, agentUser(AGENT_USER, BASIC_USER));
		AgentConversationClient administrator = new AgentConversationClient(u, agentUser(AGENT_USER, SECURITY_ADMINISTRATOR));
		AgentAnswer openTag = basic.open(open(ADMIN, "Tag", null));
		AgentAnswer openSnapshots = basic.open(open(ADMIN, "Snapshots", null));
		AgentAnswer describeTag = basic.call(AgentToolNames.DESCRIBE_DOCUMENT, Map.of(AgentToolNames.MODULE_KEY, ADMIN, AgentToolNames.DOCUMENT_KEY, "Tag"));
		AgentAnswer listTags = basic.call(AgentToolNames.QUERY, Map.of(AgentToolNames.MODULE_KEY, ADMIN, AgentToolNames.DOCUMENT_KEY, "Tag"));
		AgentAnswer schedules = administrator.call(AgentToolNames.QUERY, Map.of(AgentToolNames.MODULE_KEY, ADMIN, AgentToolNames.QUERY_KEY, "qReportSchedules"));
		List<Object> shown = shown(result(basic.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of())), ADMIN);

		UserImpl person = (UserImpl) basic.principal().user();
		UserImpl administratorPerson = (UserImpl) administrator.principal().user();
		assertAll(() -> assertRefused(openTag, AgentRefusal.SECURITY),
					() -> assertRefused(openSnapshots, AgentRefusal.SECURITY),
					() -> assertRefused(describeTag, AgentRefusal.NOT_FOUND),
					() -> assertRefused(listTags, AgentRefusal.NOT_FOUND),
					() -> assertRefused(schedules, AgentRefusal.NOT_FOUND),
					() -> assertFalse(shown.contains("Tag"), shown.toString()),
					() -> assertFalse(shown.contains("Snapshots"), shown.toString()),
					() -> assertFalse(shown.contains("qReportSchedules"), shown.toString()),
					() -> assertTrue(person.canAccess(UserAccess.singular(ADMIN, "Tag"), UxUi.DESKTOP_NAME), "the person's"),
					() -> assertTrue(person.canAccess(UserAccess.singular(ADMIN, "Snapshots"), UxUi.DESKTOP_NAME), "the person's"),
					() -> assertTrue(administratorPerson.canAccess(UserAccess.queryAggregate(ADMIN, "qReportSchedules"), UxUi.DESKTOP_NAME), "the person's"));
	}

	/**
	 * The Reports list and the Data Groups list name {@code agent} in their {@code <uxui>} lists, and Document Numbers
	 * (a security administrator's) names no UX/UI: an agent lists, describes and opens them.
	 */
	@Test
	void anItemThatNamesAgentOrNoUxUiIsAnAgents() {
		AgentConversationClient basic = new AgentConversationClient(u, agentUser(AGENT_USER, BASIC_USER));
		AgentConversationClient administrator = new AgentConversationClient(u, agentUser(AGENT_USER, SECURITY_ADMINISTRATOR));
		AgentAnswer reports = basic.call(AgentToolNames.QUERY, Map.of(AgentToolNames.MODULE_KEY, ADMIN, AgentToolNames.QUERY_KEY, "qEnabledReports"));
		AgentAnswer numbers = administrator.call(AgentToolNames.QUERY, Map.of(AgentToolNames.MODULE_KEY, ADMIN, AgentToolNames.DOCUMENT_KEY, "DocumentNumber"));
		AgentAnswer describeNumbers = administrator.call(AgentToolNames.DESCRIBE_DOCUMENT, Map.of(AgentToolNames.MODULE_KEY, ADMIN, AgentToolNames.DOCUMENT_KEY, "DocumentNumber"));
		AgentAnswer openNumber = administrator.open(open(ADMIN, "DocumentNumber", null));
		AgentAnswer dataGroups = administrator.call(AgentToolNames.QUERY, Map.of(AgentToolNames.MODULE_KEY, ADMIN, AgentToolNames.DOCUMENT_KEY, "DataGroup"));
		List<Object> shown = shown(result(basic.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of())), ADMIN);
		List<Object> administratorShown = shown(result(administrator.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of())), ADMIN);
		assertAll(() -> assertAnswered(reports),
					() -> assertAnswered(numbers),
					() -> assertAnswered(describeNumbers),
					() -> assertAnswered(openNumber),
					() -> assertAnswered(dataGroups),
					() -> assertTrue(shown.contains("qEnabledReports"), shown.toString()),
					() -> assertTrue(administratorShown.contains("DocumentNumber"), administratorShown.toString()),
					() -> assertTrue(administratorShown.contains("DataGroup"), administratorShown.toString()));
	}

	/**
	 * A module whose menu reaches an agent nothing it can open or list (as a downstream module whose every item lists
	 * only {@code desktop}; the H2 customer has none, so the kitchen sink stands in, its user's accesses refused in the
	 * agent UX/UI) is left out of {@value AgentToolNames#DESCRIBE_SYSTEM}, and its documents are not found, while the person
	 * keeps them on the desktop.
	 */
	@Test
	void aModuleWithNothingForAnAgentIsLeftOut() {
		AgentConversationClient dev = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		AgentPrincipal agent = dev.principal();
		List<Object> before = names(result(dev.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of())));
		UserImpl desktopOnly = spy((UserImpl) agent.user());
		doAnswer(invocation -> {
			UserAccess access = invocation.getArgument(0);
			if (KITCHEN_SINK.equals(access.getModuleName()) && UxUi.AGENT_NAME.equals(invocation.getArgument(1))) {
				return Boolean.FALSE;
			}
			return invocation.callRealMethod();
		}).when(desktopOnly).canAccess(any(UserAccess.class), anyString());
		dev.actAs(new AgentPrincipal(desktopOnly, agent.key(), agent.actedBy(), agent.scopes()));
		List<Object> after = names(result(dev.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of())));
		AgentAnswer described = dev.call(AgentToolNames.DESCRIBE_DOCUMENT, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, "ListAttributes"));
		AgentAnswer listed = dev.call(AgentToolNames.QUERY, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, "ListAttributes"));
		assertAll(() -> assertTrue(before.contains(KITCHEN_SINK), before.toString()),
					() -> assertFalse(after.contains(KITCHEN_SINK), after.toString()),
					() -> assertTrue(after.contains(ADMIN), after.toString()),
					() -> assertRefused(described, AgentRefusal.NOT_FOUND),
					() -> assertRefused(listed, AgentRefusal.NOT_FOUND),
					() -> assertTrue(desktopOnly.canAccess(UserAccess.documentAggregate(KITCHEN_SINK, "ListAttributes"), UxUi.DESKTOP_NAME),
										"the person's"));
	}

	/**
	 * A module whose menu reaches an agent only lists of its own queries (here the kitchen sink, its user's document
	 * accesses refused in the agent UX/UI but not its queries') is kept in {@value AgentToolNames#DESCRIBE_SYSTEM}, with
	 * no document to open and no list but of a query.
	 */
	@Test
	void aModuleWithOnlyAQueryForAnAgentIsKept() {
		AgentConversationClient dev = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		AgentPrincipal agent = dev.principal();
		UserImpl queriesOnly = spy((UserImpl) agent.user());
		doAnswer(invocation -> {
			UserAccess access = invocation.getArgument(0);
			if (KITCHEN_SINK.equals(access.getModuleName()) && (! access.isQueryAggregate()) && UxUi.AGENT_NAME.equals(invocation.getArgument(1))) {
				return Boolean.FALSE;
			}
			return invocation.callRealMethod();
		}).when(queriesOnly).canAccess(any(UserAccess.class), anyString());
		dev.actAs(new AgentPrincipal(queriesOnly, agent.key(), agent.actedBy(), agent.scopes()));
		Map<String, Object> system = result(dev.call(AgentToolNames.DESCRIBE_SYSTEM, Map.of()));
		List<Object> modules = names(system);
		List<Map<String, Object>> lists = new ArrayList<>();
		List<Map<String, Object>> documents = new ArrayList<>();
		for (Map<String, Object> module : list(system, AgentToolNames.MODULES_KEY)) {
			if (KITCHEN_SINK.equals(module.get(AgentToolNames.NAME_KEY))) {
				lists.addAll(list(module, AgentToolNames.LISTS_KEY));
				documents.addAll(list(module, AgentToolNames.DOCUMENTS_KEY));
			}
		}
		AgentAnswer described = dev.call(AgentToolNames.DESCRIBE_DOCUMENT, Map.of(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, "ListAttributes"));
		assertAll(() -> assertTrue(modules.contains(KITCHEN_SINK), modules.toString()),
					() -> assertTrue(lists.stream().allMatch(entry -> entry.containsKey(AgentToolNames.QUERY_KEY)), lists.toString()),
					() -> assertEquals(List.of(), documents, "no document of its own to open"),
					() -> assertRefused(described, AgentRefusal.NOT_FOUND));
	}

	/**
	 * The router has the {@value UxUi#AGENT_NAME} UX/UI, with one route, to the external home page, whose criteria
	 * name the admin module, and no direct path selects it; the selector never puts a person in it: not by a preference
	 * stored in the session, not for any user agent, not when emulating, and it is not offered to switch to; resolving
	 * it by name fails, as for any name the selector does not configure.
	 */
	@Test
	@SuppressWarnings("static-method") // a JUnit test method cannot be static
	void theRouterNamesTheAgentUxUiForNoPerson() {
		Router router = Objects.requireNonNull(CORE.getRepository().getRouter(), "the router");
		UxUiMetadata agent = null;
		for (UxUiMetadata uxui : router.getUxUis()) {
			if (UxUi.AGENT_NAME.equals(uxui.getName())) {
				agent = uxui;
			}
		}
		assertNotNull(agent, "the agent UX/UI");
		List<Route> routes = agent.getRoutes();
		Route route = routes.get(0);

		DefaultUxUiSelector selector = new DefaultUxUiSelector();
		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpSession session = mock(HttpSession.class);
		Principal principal = mock(Principal.class);
		when(request.getUserPrincipal()).thenReturn(principal);
		when(request.getSession(false)).thenReturn(session);
		when(session.getAttribute(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME)).thenReturn(UxUi.AGENT_NAME);
		List<Executable> checks = new ArrayList<>();
		checks.add(() -> assertEquals(1, routes.size()));
		checks.add(() -> assertEquals("/external/home.xhtml", route.getOutcomeUrl()));
		checks.add(() -> assertEquals(ADMIN, route.getCriteria().get(0).getModuleName()));
		for (Direct direct : router.getDirects()) {
			checks.add(() -> assertNotEquals(UxUi.AGENT_NAME, direct.getUxui(), direct.getPath()));
		}
		for (UserAgentType type : UserAgentType.values()) {
			checks.add(() -> assertNotEquals(UxUi.AGENT_NAME, selector.select(type, request).getName(), type.name()));
			checks.add(() -> assertNotEquals(UxUi.AGENT_NAME, selector.emulate(type, request).getName(), type.name()));
			checks.add(() -> assertFalse(selector.switchable(type, request).contains(UxUi.AGENT_NAME), type.name()));
		}
		checks.add(() -> assertThrows(MetaDataException.class, () -> selector.resolve(UxUi.AGENT_NAME)));
		assertAll(checks);
	}

	// harness

	/** Asserts an answer is a result, and returns it. */
	private static Map<String, Object> result(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message());
		return Objects.requireNonNull(answer.result());
	}

	/** Asserts an answer is a result. */
	private static void assertAnswered(AgentAnswer answer) {
		result(answer);
	}

	/** Returns the names of the modules {@value AgentToolNames#DESCRIBE_SYSTEM} shows. */
	private static List<Object> names(Map<String, Object> system) {
		List<Object> result = new ArrayList<>();
		for (Map<String, Object> module : list(system, AgentToolNames.MODULES_KEY)) {
			result.add(module.get(AgentToolNames.NAME_KEY));
		}
		return result;
	}

	/**
	 * Returns the documents and queries {@value AgentToolNames#DESCRIBE_SYSTEM} shows of a module: its lists' documents and
	 * queries, and its documents' names.
	 */
	private static List<Object> shown(Map<String, Object> system, String moduleName) {
		List<Object> result = new ArrayList<>();
		for (Map<String, Object> module : list(system, AgentToolNames.MODULES_KEY)) {
			if (moduleName.equals(module.get(AgentToolNames.NAME_KEY))) {
				for (Map<String, Object> entry : list(module, AgentToolNames.LISTS_KEY)) {
					result.add(entry.get(AgentToolNames.DOCUMENT_KEY));
					result.add(entry.get(AgentToolNames.QUERY_KEY));
				}
				for (Map<String, Object> document : list(module, AgentToolNames.DOCUMENTS_KEY)) {
					result.add(document.get(AgentToolNames.NAME_KEY));
				}
			}
		}
		return result;
	}
}
