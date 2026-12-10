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

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.service.smartclient.SmartClientListServlet;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.persistence.Persistence;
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
import modules.admin.domain.Contact;
import modules.admin.domain.DataGroup;
import modules.admin.domain.Snapshot;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.ListAttributes;
import util.AbstractH2TestTruncate;

/**
 * Tests that an agent can read nothing its user cannot, for users of four real roles. Every document and every list
 * of every module of the customer is asked for: a document the agent may describe is one the user can read in a
 * module the user can see, and is among those {@value AgentToolNames#DESCRIBE_SYSTEM} shows; every list the agent may
 * query, the user can list in some UX/UI, and SmartClient's list servlet answers the user the same rows and the same
 * total, in the same order where the list's sort keys differ (the agent breaks their ties by bizId, the servlet does
 * not), each agent row's columns among the servlet row's with the same values. The lists the user's menu shows can all
 * be queried, or are unsupported. Rows are seeded in the users' own data and in another customer's, which neither
 * answers.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentParityH2Test extends AbstractH2TestTruncate {
	/** The UX/UIs of the H2 tests' router, in which a list may be listed. */
	private static final List<String> UX_UIS = List.of(UxUi.DESKTOP_NAME, "external", "tablet", "phone");
	/** As many rows as the query tool answers at once. */
	private static final int ROWS = AgentToolNames.MAX_QUERY_LIMIT;

	private static final ObjectMapper JSON = new ObjectMapper();
	/** The customer whose rows no user of the H2 tests' customer may read. */
	private static final String OTHER_CUSTOMER = "other";

	/**
	 * The rows {@link #foreign(PersistentBean, String)} moved to {@value #OTHER_CUSTOMER}, as table and bizId: the
	 * truncate deletes only the H2 tests' customer's rows, so these would outlive the test in the fork's database.
	 */
	private final List<String[]> foreignRows = new ArrayList<>();

	/**
	 * Deletes the rows moved to {@value #OTHER_CUSTOMER}, in a transaction of its own, latest first, so that no later
	 * test in the fork reads them.
	 */
	@AfterEach
	void deleteForeignRows() {
		Persistence p = CORE.getPersistence();
		p.rollback();
		p.begin();
		for (int i = foreignRows.size() - 1; i >= 0; i--) {
			String[] row = foreignRows.get(i);
			p.newSQL("delete from " + row[0] + " where bizCustomer = :customer and bizId = :bizId")
				.putParameter("customer", OTHER_CUSTOMER, false)
				.putParameter("bizId", row[1], false)
				.execute();
		}
		p.commit(false);
	}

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
		String mine = commit(snapshot("my snapshot", basic)).getBizId();
		commit(snapshot("my other snapshot", basic));
		commit(snapshot("their snapshot", other));
		String foreign = foreign(commit(snapshot("my snapshot elsewhere", basic)), "ADM_Snapshot");

		Parity parity = parity(principal(basic));

		Set<String> served = parity.served();
		List<Object> snapshots = parity.rows().get("admin.qSnapshots");
		// Tags is a desktop-only menu item; the Snapshots view's list is reached in every UX/UI, as its view is
		assertAll(() -> assertTrue(served.containsAll(Set.of("admin.qSnapshots", "admin.qEnabledReports")), served.toString()),
					() -> assertFalse(served.contains("admin.Tag"), "desktop only"),
					() -> assertEquals(2, snapshots.size(), snapshots.toString()),
					() -> assertTrue(snapshots.contains(mine), snapshots.toString()),
					() -> assertFalse(snapshots.contains(foreign), "another customer's snapshot"));
	}

	@Test
	void aSecurityAdministratorsAgentReadsNothingTheUserCannot() throws Exception {
		commit(user("someUser", BASIC_USER));
		commit(contact("Some Contact"));
		commit(contact("Another Contact"));
		String foreign = foreign(commit(contact("Foreign Contact")), "ADM_Contact");

		Parity parity = parity(principal(commit(user("adminUser", SECURITY_ADMINISTRATOR))));

		Set<String> served = parity.served();
		Map<String, List<Object>> rows = parity.rows();
		List<Object> contacts = rows.get("admin.Contact");
		List<Object> users = rows.get("admin.qUsers");
		assertAll(() -> assertTrue(served.containsAll(Set.of("admin.Contact", "admin.qUsers", "admin.qLoginHistory")), served.toString()),
					() -> assertTrue(parity.unsupported() > 0, "qUsersInGroup takes a parameter"),
					() -> assertTrue(contacts.size() >= 4, "the users' contacts and the two: " + contacts),
					() -> assertFalse(contacts.contains(foreign), "another customer's contact"),
					() -> assertEquals(3, users.size(), "the two and the H2 tests' own user: " + users));
	}

	@Test
	void aDataGroupMembersAgentReadsNothingTheUserCannot() throws Exception {
		DataGroup ours = dataGroup("ours");
		DataGroup others = dataGroup("others");
		UserExtension member = user("devUser", DEV);
		member.setDataGroup(ours);
		member = commit(member);
		commit(listAttributes("in group", ours));
		commit(listAttributes("also in group", ours));
		commit(listAttributes("in other group", others));
		commit(listAttributes("in no group", null));
		String foreign = foreign(commit(listAttributes("in group elsewhere", ours)), "KS_ListAttributes");
		commit(category("in group", ours));
		commit(category("also in group", ours));
		commit(category("in other group", others));
		String foreignCategory = foreign(commit(category("in group elsewhere", ours)), "KS_AgentFixtureCategory");

		Parity parity = parity(principal(member));

		Set<String> served = parity.served();
		Map<String, List<Object>> rows = parity.rows();
		List<Object> listAttributes = rows.get("kitchensink.ListAttributes");
		List<Object> categories = rows.get("kitchensink.qAgentFixtureCategories");
		assertAll(() -> assertTrue(served.containsAll(Set.of("kitchensink.ListAttributes", "kitchensink.qAgentFixtureCategories")), served.toString()),
					() -> assertEquals(2, listAttributes.size(), listAttributes.toString()),
					() -> assertFalse(listAttributes.contains(foreign), "another customer's row"),
					() -> assertEquals(2, categories.size(), categories.toString()),
					() -> assertFalse(categories.contains(foreignCategory), "another customer's row"));
	}

	/**
	 * What a parity check saw.
	 *
	 * @param described how many documents the agent could describe
	 * @param served the lists the agent could query, as module.name
	 * @param unsupported how many lists the user can reach that the agent cannot query
	 * @param rows the bizIds of the rows of each list the agent and the servlet answered alike, as module.name
	 */
	private record Parity(int described, Set<String> served, int unsupported, Map<String, List<Object>> rows) {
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
		Map<String, Object> system = result(principal, AgentToolNames.DESCRIBE_SYSTEM, Map.of());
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
		Map<String, List<Object>> rows = new HashMap<>();
		for (Module module : customer.getModules()) {
			String moduleName = module.getName();
			for (String documentName : module.getDocumentRefs().keySet()) {
				Document document = module.getDocument(customer, documentName);
				String owningModuleName = document.getOwningModuleName();
				AgentAnswer answer = ask(principal, AgentToolNames.DESCRIBE_DOCUMENT, Map.of("module", moduleName, "document", documentName));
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

				Outcome outcome = queryList(principal, module, "document", documentName, UserAccess.documentAggregate(moduleName, documentName), checks, rows);
				if (outcome == Outcome.SERVED) {
					served.add(moduleName + "." + documentName);
					queried.add(moduleName + "." + documentName);
				}
			}
			for (QueryDefinition definition : module.getMetadataQueries()) {
				if (definition instanceof MetaDataQueryDefinition query) {
					String queryName = query.getName();
					Outcome outcome = queryList(principal, module, "query", queryName, UserAccess.queryAggregate(moduleName, queryName), checks, rows);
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
		return new Parity(described, served, unsupported, rows);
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
	 * SmartClient's list servlet, adding the checks and the agent's bizIds.
	 *
	 * @param module the module the agent names the list in
	 * @param kind {@code query} or {@code document}, as the agent names the list
	 * @param name the query's or the document's name
	 */
	private static Outcome queryList(AgentPrincipal principal,
										Module module,
										String kind,
										String name,
										UserAccess access,
										List<Executable> checks,
										Map<String, List<Object>> rows) throws Exception {
		User user = principal.user();
		String moduleName = module.getName();
		String label = moduleName + "." + name;
		AgentAnswer answer = ask(principal, AgentToolNames.QUERY, Map.of("module", moduleName, kind, name, "limit", Long.valueOf(ROWS)));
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
			Map<String, String> types = new HashMap<>();
			for (Map<String, Object> column : list(result, "columns")) {
				types.put((String) column.get("name"), (String) column.get("type"));
			}
			Map<Object, Map<?, ?>> agentRows = new LinkedHashMap<>();
			for (Map<String, Object> row : list(result, "rows")) {
				agentRows.put(row.get("bizId"), (Map<?, ?>) row.get("values"));
			}
			List<Object> agentIds = new ArrayList<>(agentRows.keySet());
			Object agentTotal = result.get("totalRows");
			JsonNode servlet = fetch(user, uxui, moduleName + '_' + name);
			Map<Object, JsonNode> servletRows = new LinkedHashMap<>();
			for (JsonNode row : servlet.path("data")) {
				servletRows.put(row.path("bizId").asText(), row);
			}
			List<Object> servletIds = new ArrayList<>(servletRows.keySet());
			long servletTotal = servlet.path("totalRows").asLong(-1);
			int status = servlet.path("status").asInt(-1);
			MetaDataQueryDefinition query = "query".equals(kind) ?
												module.getMetaDataQuery(name) :
												module.getDocumentDefaultQuery(user.getCustomer(), name);
			List<String> sortKeys = sortKeys(Objects.requireNonNull(query, label));
			checks.add(() -> assertEquals(0, status, label + " by the servlet: " + servlet));
			checks.add(() -> assertEquals(new LinkedHashSet<>(servletIds), new LinkedHashSet<>(agentIds), label + " rows"));
			checks.add(() -> assertEquals(sortKeyValues(servletIds, agentRows, sortKeys), sortKeyValues(agentIds, agentRows, sortKeys), label + " order"));
			checks.add(() -> assertEquals(Long.valueOf(servletTotal), agentTotal, label + " total"));
			for (Map.Entry<Object, Map<?, ?>> agentRow : agentRows.entrySet()) {
				JsonNode servletRow = servletRows.get(agentRow.getKey());
				if (servletRow != null) {
					checks.add(() -> assertSameValues(label, agentRow.getValue(), servletRow, types));
				}
			}
			rows.put(label, agentIds);
		}
		return Outcome.SERVED;
	}

	/**
	 * The keys a list sorts by when a call asks for no sort: its columns with a sort order, in order.
	 */
	private static List<String> sortKeys(MetaDataQueryDefinition query) {
		List<String> result = new ArrayList<>();
		for (MetaDataQueryColumn column : query.getColumns()) {
			if (column.getSortOrder() != null) {
				String binding = column.getBinding();
				result.add((binding == null) ? column.getName() : binding);
			}
		}
		return result;
	}

	/**
	 * The values of the sort keys of rows, in the order given: two orders that differ only among rows whose sort keys
	 * tie have the same values. A key a row does not show is {@code null}.
	 */
	private static List<List<Object>> sortKeyValues(List<Object> ids, Map<Object, Map<?, ?>> agentRows, List<String> sortKeys) {
		List<List<Object>> result = new ArrayList<>(ids.size());
		for (Object id : ids) {
			Map<?, ?> values = agentRows.get(id);
			List<Object> key = new ArrayList<>(sortKeys.size());
			for (String sortKey : sortKeys) {
				key.add((values == null) ? id : values.get(sortKey));
			}
			result.add(key);
		}
		return result;
	}

	/**
	 * Asserts that each of an agent row's columns is in the servlet's row, with the same value once the servlet's is
	 * read as its type and encoded as the agent encodes it. A {@code null} value may be left out by the servlet.
	 */
	private static void assertSameValues(String label, Map<?, ?> agentRow, JsonNode servletRow, Map<String, String> types) throws Exception {
		List<Executable> checks = new ArrayList<>();
		for (Map.Entry<?, ?> value : agentRow.entrySet()) {
			String key = (String) value.getKey();
			Object agentValue = value.getValue();
			JsonNode servletValue = servletRow.get(BindUtil.sanitiseBinding(key));
			String where = label + ' ' + servletRow.path("bizId").asText() + ' ' + key;
			if (agentValue == null) {
				checks.add(() -> assertTrue((servletValue == null) || servletValue.isNull(), where + " is " + servletValue));
			}
			else if (servletValue == null) {
				checks.add(() -> fail(where + " is not in the servlet's row " + servletRow));
			}
			else {
				Object expected = encoded(types.get(key), servletValue);
				checks.add(() -> assertEquals(String.valueOf(expected), String.valueOf(agentValue), where));
			}
		}
		assertAll(checks);
	}

	/**
	 * A servlet's value as the agent encodes it: read as the column's type, if it has one, and encoded with
	 * {@link AgentValues}; a number or boolean as it is; anything else as its text.
	 */
	private static Object encoded(String type, JsonNode value) throws Exception {
		String text = value.asText();
		if (type == null) {
			return value.isNumber() ? value.numberValue() : text;
		}
		AttributeType attributeType = AttributeType.valueOf(type);
		return switch (attributeType) {
			case date -> AgentValues.encode(attributeType, new DateOnly(text));
			case dateTime -> AgentValues.encode(attributeType, new DateTime(text));
			case timestamp -> AgentValues.encode(attributeType, new Timestamp(text));
			case time -> AgentValues.encode(attributeType, new TimeOnly(text));
			case decimal2, decimal5, decimal10 -> AgentValues.encode(attributeType, value.decimalValue());
			case integer, longInteger -> Long.valueOf(value.asLong());
			case bool -> Boolean.valueOf(value.asBoolean());
			default -> text;
		};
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
	 * Builds a snapshot owned by a user, unsaved.
	 */
	private static Snapshot snapshot(String name, UserExtension owner) {
		Snapshot result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.SNAPSHOT);
		result.setName(name);
		result.setBizUserId(owner.getBizId());
		result.setBizDataGroupId(null);
		return result;
	}

	/**
	 * Builds a contact, unsaved.
	 */
	private static Contact contact(String name) {
		Contact result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		result.setName(name);
		result.setBizDataGroupId(null);
		return result;
	}

	/**
	 * Builds an active AgentFixtureCategory in a data group, unsaved.
	 */
	private static AgentFixtureCategory category(String name, DataGroup group) {
		AgentFixtureCategory result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.AGENT_FIXTURE_CATEGORY);
		result.setName(name);
		result.setActive(Boolean.TRUE);
		result.setBizDataGroupId(group.getBizId());
		return result;
	}

	/**
	 * Moves a committed row to another customer, as if that customer had saved it, and answers its bizId; the row is
	 * deleted after the test.
	 */
	private String foreign(PersistentBean bean, String table) {
		String result = bean.getBizId();
		foreignRows.add(new String[] {table, result});
		Persistence p = CORE.getPersistence();
		p.newSQL("update " + table + " set bizCustomer = :customer where bizId = :bizId")
			.putParameter("customer", OTHER_CUSTOMER, false)
			.putParameter("bizId", result, false)
			.execute();
		commit();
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
