package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.skyve.impl.web.service.agent.AgentFixtures.APP_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.BASIC_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.SECURITY_ADMINISTRATOR;
import static org.skyve.impl.web.service.agent.AgentFixtures.call;
import static org.skyve.impl.web.service.agent.AgentFixtures.commit;
import static org.skyve.impl.web.service.agent.AgentFixtures.dataGroup;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;
import static org.skyve.impl.web.service.agent.AgentFixtures.principal;
import static org.skyve.impl.web.service.agent.AgentFixtures.result;
import static org.skyve.impl.web.service.agent.AgentFixtures.user;

import java.io.IOException;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.security.Principal;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.service.smartclient.SmartClientListServlet;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebContext;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import modules.admin.domain.Tag;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.ListAttributes;
import util.AbstractH2TestTruncate;

/**
 * Tests that an agent can read nothing its user cannot, for users of four real roles. Every document and every list
 * of every module of the customer is asked for: a document the agent may describe is one the user can read in a
 * module the user can see, and is among those {@value AgentTools#DESCRIBE_SYSTEM} shows; every list the agent may
 * query, the user can list in some UX/UI, and SmartClient's list servlet answers the user the same rows, in the same
 * order, and the same total. The lists the user's menu shows can all be queried, or are unsupported.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentParityH2Test extends AbstractH2TestTruncate {
	/** The UX/UIs of the H2 tests' router, in which a list may be listed. */
	private static final List<String> UX_UIS = List.of(UxUi.DESKTOP_NAME, "external", "tablet", "phone");
	/** As many rows as the query tool answers at once. */
	private static final int ROWS = AgentTools.MAX_QUERY_LIMIT;

	private static final ObjectMapper JSON = new ObjectMapper();

	@Test
	void anAppUsersAgentReadsNothingTheUserCannot() throws Exception {
		Parity parity = parity(principal(commit(user("appUser", APP_USER))));

		assertAll(() -> assertEquals(Set.of("admin.qMyLoginHistory"), parity.served(), "only the login history a view lists; no menu list"),
					() -> assertTrue(parity.described() > 0, "an app user reads some documents"));
	}

	@Test
	void aBasicUsersAgentReadsNothingTheUserCannot() throws Exception {
		UserExtension basic = commit(user("basicUser", BASIC_USER));
		UserExtension other = commit(user("otherUser", BASIC_USER));
		commit(tag("my tag", basic));
		commit(tag("their tag", other));

		Set<String> served = parity(principal(basic)).served();

		assertTrue(served.containsAll(Set.of("admin.Tag", "admin.qEnabledReports")), served.toString());
	}

	@Test
	void aSecurityAdministratorsAgentReadsNothingTheUserCannot() throws Exception {
		commit(user("someUser", BASIC_USER));

		Parity parity = parity(principal(commit(user("adminUser", SECURITY_ADMINISTRATOR))));

		Set<String> served = parity.served();
		assertAll(() -> assertTrue(served.containsAll(Set.of("admin.Contact", "admin.qUsers", "admin.qLoginHistory")), served.toString()),
					() -> assertTrue(parity.unsupported() > 0, "qUsersInGroup takes a parameter"));
	}

	@Test
	void aDataGroupMembersAgentReadsNothingTheUserCannot() throws Exception {
		DataGroup ours = dataGroup("ours");
		DataGroup others = dataGroup("others");
		UserExtension member = user("devUser", DEV);
		member.setDataGroup(ours);
		member = commit(member);
		commit(listAttributes("in group", ours));
		commit(listAttributes("in other group", others));
		commit(listAttributes("in no group", null));

		Set<String> served = parity(principal(member)).served();

		assertTrue(served.containsAll(Set.of("kitchensink.ListAttributes", "kitchensink.qAgentFixtureCategories")), served.toString());
	}

	/**
	 * What a parity check saw.
	 *
	 * @param described how many documents the agent could describe
	 * @param served the lists the agent could query, as module.name
	 * @param unsupported how many lists the user can reach that the agent cannot query
	 */
	private record Parity(int described, Set<String> served, int unsupported) {
		// nothing more
	}

	/**
	 * Asks for every document and list of the customer as the principal's agent, and checks each answer against what
	 * the user can do.
	 */
	private static Parity parity(AgentPrincipal principal) throws Exception {
		User user = principal.user();
		Customer customer = user.getCustomer();
		Set<String> moduleNames = user.getAccessibleModuleNames();
		Map<String, Object> system = result(principal, AgentTools.DESCRIBE_SYSTEM, Map.of());
		Set<String> shownDocuments = new LinkedHashSet<>();
		Set<String> shownLists = new LinkedHashSet<>();
		for (Map<String, Object> module : list(system, "modules")) {
			for (Map<String, Object> document : list(module, "documents")) {
				shownDocuments.add(document.get("module") + "." + document.get("name"));
			}
			for (Map<String, Object> entry : list(module, "lists")) {
				Object query = entry.get("query");
				shownLists.add(entry.get("module") + "." + ((query == null) ? entry.get("document") : query));
			}
		}

		List<Executable> checks = new ArrayList<>();
		Set<String> queried = new LinkedHashSet<>();
		int described = 0;
		Set<String> served = new LinkedHashSet<>();
		int unsupported = 0;
		for (Module module : customer.getModules()) {
			String moduleName = module.getName();
			for (String documentName : module.getDocumentRefs().keySet()) {
				Document document = module.getDocument(customer, documentName);
				String owningModuleName = document.getOwningModuleName();
				AgentAnswer answer = ask(principal, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", moduleName, "document", documentName));
				String code = answer.code();
				String name = owningModuleName + "." + documentName;
				if (code == null) {
					described++;
					checks.add(() -> assertTrue(moduleNames.contains(owningModuleName) &&
														user.canReadDocument(document) &&
														(user.canAccess(UserAccess.singular(owningModuleName, documentName)) ||
															user.canAccess(UserAccess.documentAggregate(owningModuleName, documentName))),
												"described " + name));
					checks.add(() -> assertTrue(shownDocuments.contains(name), "described but not shown " + name));
				}
				else {
					checks.add(() -> assertEquals(AgentRefusal.NOT_FOUND, code, name));
				}

				Outcome outcome = queryList(principal, moduleName, "document", documentName, UserAccess.documentAggregate(moduleName, documentName), checks);
				if (outcome == Outcome.SERVED) {
					served.add(moduleName + "." + documentName);
					queried.add(moduleName + "." + documentName);
				}
			}
			for (QueryDefinition definition : module.getMetadataQueries()) {
				if (definition instanceof MetaDataQueryDefinition query) {
					String queryName = query.getName();
					Outcome outcome = queryList(principal, moduleName, "query", queryName, UserAccess.queryAggregate(moduleName, queryName), checks);
					if (outcome == Outcome.SERVED) {
						served.add(moduleName + "." + queryName);
						queried.add(moduleName + "." + queryName);
					}
					else if (outcome == Outcome.UNSUPPORTED) {
						unsupported++;
						queried.add(moduleName + "." + queryName);
					}
				}
			}
		}
		for (String shown : shownLists) {
			checks.add(() -> assertTrue(queried.contains(shown), "shown but not queryable " + shown));
		}
		assertAll(checks);
		return new Parity(described, served, unsupported);
	}

	/** How the agent answered a list. */
	private enum Outcome {
		/** It answered rows. */
		SERVED,
		/** The user can reach it, but the agent cannot query it. */
		UNSUPPORTED,
		/** It is not found. */
		NOT_FOUND
	}

	/**
	 * Queries one list as the principal's agent and, if it answers rows, the same list as the user through
	 * SmartClient's list servlet, adding the checks.
	 */
	private static Outcome queryList(AgentPrincipal principal,
										String moduleName,
										String kind,
										String name,
										UserAccess access,
										List<Executable> checks) throws Exception {
		User user = principal.user();
		String label = moduleName + "." + name;
		AgentAnswer answer = ask(principal, AgentTools.QUERY, Map.of("module", moduleName, kind, name, "limit", Long.valueOf(ROWS)));
		String code = answer.code();
		if (AgentRefusal.NOT_FOUND.equals(code)) {
			return Outcome.NOT_FOUND;
		}
		if (AgentRefusal.UNSUPPORTED.equals(code)) {
			checks.add(() -> assertTrue(user.canAccess(access), "unsupported but unreachable " + label));
			return Outcome.UNSUPPORTED;
		}
		if (code != null) {
			checks.add(() -> fail(label + " answered " + code + ": " + answer.message()));
			return Outcome.NOT_FOUND;
		}

		String uxui = null;
		for (String candidate : UX_UIS) {
			if ((uxui == null) && user.canAccess(access, candidate)) {
				uxui = candidate;
			}
		}
		checks.add(assertListed(label, uxui));
		if (uxui != null) {
			Map<String, Object> result = Objects.requireNonNull(answer.result());
			List<Object> agentIds = new ArrayList<>();
			for (Map<String, Object> row : list(result, "rows")) {
				agentIds.add(row.get("bizId"));
			}
			Object agentTotal = result.get("totalRows");
			JsonNode servlet = fetch(user, uxui, moduleName + '_' + name);
			List<Object> servletIds = new ArrayList<>();
			for (JsonNode row : servlet.path("data")) {
				servletIds.add(row.path("bizId").asText());
			}
			long servletTotal = servlet.path("totalRows").asLong(-1);
			int status = servlet.path("status").asInt(-1);
			checks.add(() -> assertEquals(0, status, label + " by the servlet: " + servlet));
			checks.add(() -> assertEquals(servletIds, agentIds, label + " rows"));
			checks.add(() -> assertEquals(Long.valueOf(servletTotal), agentTotal, label + " total"));
		}
		return Outcome.SERVED;
	}

	/**
	 * Calls a tool as the principal's agent under a key of its own: a sweep of a whole customer makes more calls than
	 * the rate limit allows one key a minute.
	 */
	private static AgentAnswer ask(AgentPrincipal principal, String tool, Map<String, Object> arguments) {
		AgentPrincipal fresh = new AgentPrincipal(principal.user(),
													principal.key() + ':' + UUID.randomUUID(),
													principal.actedBy(),
													principal.scopes());
		return call(fresh, tool, arguments);
	}

	/**
	 * Checks that a list the agent queried is one the user can list in some UX/UI.
	 */
	private static Executable assertListed(String label, String uxui) {
		return () -> assertNotNull(uxui, "queried but listed in no UX/UI " + label);
	}

	/**
	 * Fetches the first page of a list as SmartClient's list servlet answers the user in a UX/UI, and restores the
	 * test's persistence.
	 */
	@SuppressWarnings("resource") // the mocked getWriter() answers the writer this method closes
	private static JsonNode fetch(User user, String uxui, String dataSource) throws ServletException, IOException {
		AbstractPersistence before = AbstractPersistence.get();
		User previous = Objects.requireNonNull(before.getUser());

		Map<String, Object> attributes = new HashMap<>();
		HttpSession session = mock(HttpSession.class);
		when(session.getId()).thenReturn("agent-parity-session-" + System.nanoTime());
		attributes.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		when(session.getAttribute(anyString())).thenAnswer(i -> attributes.get(i.getArgument(0)));
		doAnswer(i -> attributes.put(i.getArgument(0), i.getArgument(1))).when(session).setAttribute(anyString(), any());
		StateUtil.addSession(user.getId(), session);

		Map<String, String[]> parameters = new LinkedHashMap<>();
		parameters.put("_operationType", new String[] {"fetch"});
		parameters.put("_dataSource", new String[] {dataSource});
		parameters.put("_startRow", new String[] {"0"});
		parameters.put("_endRow", new String[] {String.valueOf(ROWS)});
		HttpServletRequest request = mock(HttpServletRequest.class);
		when(request.getMethod()).thenReturn("GET");
		when(request.getParameterNames()).thenReturn(Collections.enumeration(List.copyOf(parameters.keySet())));
		when(request.getParameterMap()).thenReturn(Collections.unmodifiableMap(parameters));
		when(request.getSession()).thenReturn(session);
		when(request.getSession(false)).thenReturn(session);
		when(request.getUserPrincipal()).thenReturn((Principal) null);
		when(request.getLocale()).thenReturn(Locale.ENGLISH);
		when(request.getHeader("User-Agent")).thenReturn("Mozilla/5.0");
		when(request.getAttribute(UserAgent.class.getName() + ".selection"))
			.thenReturn(new RequestUxUiSelection(UserAgentType.desktop, false, UxUi.newSmartClient(uxui, "Cerulean", "omega")));
		for (Map.Entry<String, String[]> entry : parameters.entrySet()) {
			String[] values = entry.getValue();
			when(request.getParameter(entry.getKey())).thenReturn(values[0]);
			when(request.getParameterValues(entry.getKey())).thenReturn(values);
		}
		StringWriter sink = new StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		try (PrintWriter writer = new PrintWriter(sink, true)) {
			doReturn(writer).when(response).getWriter();
			new TestableSmartClientListServlet().doGet(request, response);
		}
		finally {
			// the servlet commits and ends the thread's persistence
			AbstractPersistence after = AbstractPersistence.get();
			after.setUser(previous);
			after.begin();
		}
		String body = sink.toString();
		JsonNode result = JSON.readTree(body).path("response");
		assertFalse(result.isMissingNode(), body);
		return result;
	}

	/**
	 * SmartClient's list servlet, with its GET handler callable.
	 */
	private static final class TestableSmartClientListServlet extends SmartClientListServlet {
		private static final long serialVersionUID = 1L;

		@Override
		public void doGet(HttpServletRequest request, HttpServletResponse response) throws ServletException, IOException {
			super.doGet(request, response);
		}
	}

	/**
	 * Builds a tag owned by a user, unsaved.
	 */
	private static Tag tag(String name, UserExtension owner) {
		Tag result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.TAG);
		result.setName(name);
		result.setBizUserId(owner.getBizId());
		result.setBizDataGroupId(null);
		return result;
	}

	/**
	 * Builds a ListAttributes row in a data group, unsaved.
	 */
	private static ListAttributes listAttributes(String text, DataGroup group) {
		ListAttributes result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LIST_ATTRIBUTES);
		result.setText(text);
		result.setBizDataGroupId((group == null) ? null : group.getBizId());
		return result;
	}
}
