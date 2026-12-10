package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentFixtures.APP_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.BASIC_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.SECURITY_ADMINISTRATOR;
import static org.skyve.impl.web.service.agent.AgentFixtures.call;
import static org.skyve.impl.web.service.agent.AgentFixtures.commit;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;
import static org.skyve.impl.web.service.agent.AgentFixtures.principal;
import static org.skyve.impl.web.service.agent.AgentFixtures.result;
import static org.skyve.impl.web.service.agent.AgentFixtures.user;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.Attribute.UsageType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.UserAccess;
import org.skyve.util.JSON;

import modules.admin.domain.User;
import modules.admin.domain.UserProxy;
import modules.kitchensink.domain.ListAttributes;
import util.AbstractH2TestTruncate;

/**
 * Tests the discover tools through the agent service: {@value AgentTools#DESCRIBE_SYSTEM},
 * {@value AgentTools#DESCRIBE_DOCUMENT} and {@value AgentTools#SEARCH_METADATA}, as users with real roles resolved by
 * the repository. What a user cannot see answers {@code notFound} exactly as what does not exist; no {@code secret}
 * attribute is described or found; the arguments are checked.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentDiscoveryH2Test extends AbstractH2TestTruncate {
	@Test
	void describeSystemShowsTheUsersModulesListsAndDocuments() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		AgentPrincipal administrator = principal(commit(user("securityUser", SECURITY_ADMINISTRATOR)));

		Map<String, Object> system = result(basic, AgentTools.DESCRIBE_SYSTEM, Map.of());
		List<Map<String, Object>> administratorLists = list(module(list(result(administrator, AgentTools.DESCRIBE_SYSTEM, Map.of()), "modules"), "admin"), "lists");

		List<Map<String, Object>> modules = list(system, "modules");
		Map<String, Object> admin = module(modules, "admin");
		List<Map<String, Object>> lists = list(admin, "lists");
		Map<String, Object> numbers = entry(administratorLists, "document", "DocumentNumber");
		Map<String, Object> reports = entry(lists, "query", "qEnabledReports");
		assertAll(() -> assertEquals(CUSTOMER, system.get("customer")),
					() -> assertEquals("basicUser", ((Map<?, ?>) system.get("user")).get("name")),
					() -> assertEquals(AgentTools.INSTRUCTIONS, system.get("instructions")),
					() -> assertEquals(List.of("admin"), names(modules), "the only module with menu items for the role"),
					() -> assertNull(entry(lists, "document", "Tag"), "a desktop-only menu item"),
					() -> assertEquals("admin", numbers.get("module")),
					() -> assertNull(numbers.get("path"), "not in a group"),
					() -> assertEquals("Reports", reports.get("path"), "in the Reports group, which names the agent UX/UI"),
					() -> assertEquals("ReportTemplate", reports.get("document")),
					() -> assertNull(entry(lists, "document", "Contact"), "only contact roles list contacts"),
					() -> assertNull(entry(list(admin, "documents"), "name", "DataGroup"), "only security administrators"));
	}

	@Test
	void anAppUserSeesAdminWithNoLists() {
		AgentPrincipal app = principal(commit(user("appUser", APP_USER)));

		Map<String, Object> system = result(app, AgentTools.DESCRIBE_SYSTEM, Map.of());

		Map<String, Object> admin = module(list(system, "modules"), "admin");
		assertEquals(List.of(), list(admin, "lists"));
	}

	@Test
	void describeSystemTakesNoArguments() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		assertRefused(AgentRefusal.BAD_REQUEST, call(basic, AgentTools.DESCRIBE_SYSTEM, Map.of("module", "admin")));
	}

	/**
	 * A document is described with Skyve's type names, the scale of decimals, lengths, enumeration and constant domain
	 * values, without view-only attributes, and with the lists over it the user can query, columns and all.
	 */
	@Test
	void describeDocumentGivesTypesScalesValuesAndQueries() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));

		Map<String, Object> document = result(dev, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "kitchensink", "document", "ListAttributes"));

		List<Map<String, Object>> attributes = list(document, "attributes");
		Map<String, Object> decimal2 = entry(attributes, "name", ListAttributes.decimal2PropertyName);
		Map<String, Object> decimal10 = entry(attributes, "name", ListAttributes.decimal10PropertyName);
		Map<String, Object> text = entry(attributes, "name", ListAttributes.textPropertyName);
		Map<String, Object> constantEnum = entry(attributes, "name", ListAttributes.constantEnumPropertyName);
		Map<String, Object> constantDomain = entry(attributes, "name", ListAttributes.constantDomainPropertyName);
		List<Map<String, Object>> queries = list(document, "queries");
		Map<String, Object> defaultList = entry(queries, "document", "ListAttributes");
		assertAll(() -> assertEquals("kitchensink", document.get("module")),
					() -> assertEquals("decimal2", decimal2.get("type")),
					() -> assertEquals(Integer.valueOf(2), decimal2.get("scale")),
					() -> assertEquals(Integer.valueOf(10), decimal10.get("scale")),
					() -> assertEquals("text", text.get("type")),
					() -> assertEquals(Boolean.TRUE, text.get("required")),
					() -> assertNotNull(text.get("length")),
					() -> assertEquals("enumeration", constantEnum.get("type")),
					() -> assertFalse(list(constantEnum, "values").isEmpty()),
					() -> assertFalse(list(constantDomain, "values").isEmpty()),
					() -> assertNotNull(defaultList, "the default list"),
					() -> assertNotNull(entry(queries, "query", "qEscapingFixture"), "a module query over it"),
					() -> assertNotNull(entry(list(defaultList, "columns"), "name", ListAttributes.textPropertyName)));
	}

	/**
	 * A hidden column is in the list's data, which a SmartClient user can show in the record's detail, so an agent
	 * gets it too, marked hidden.
	 */
	@Test
	void aHiddenColumnIsDescribedAndMarkedHidden() {
		AgentPrincipal admin = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));

		Map<String, Object> document = result(admin, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "admin", "document", "User"));

		Map<String, Object> users = entry(list(document, "queries"), "query", "qUsers");
		assertNotNull(users, "qUsers");
		List<Map<String, Object>> columns = list(users, "columns");
		Map<String, Object> inactive = entry(columns, "name", "inactive");
		Map<String, Object> userName = entry(columns, "name", "userName");
		assertNotNull(inactive, columns.toString());
		assertNotNull(userName, columns.toString());
		assertAll(() -> assertEquals(Boolean.TRUE, inactive.get("hidden")),
					() -> assertEquals(Boolean.TRUE, inactive.get("filterable"), "as in SmartClient's list"),
					() -> assertFalse(userName.containsKey("hidden"), "shown"),
					() -> assertFalse(users.containsKey("unsupported"), "qUsers can be queried"));
	}

	/**
	 * A list the query tool refuses is described with why, and offers no column to filter or sort on.
	 */
	@Test
	void aListThatCannotBeQueriedSaysWhyAndOffersNoFilterOrSort() {
		AgentPrincipal admin = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));
		// no role in the H2 customer reaches an aggregate list, so the administrator is granted one
		UserImpl granted = spy((UserImpl) admin.user());
		doReturn(Boolean.TRUE).when(granted).canAccess(UserAccess.queryAggregate("admin", "qContactsByContactType"), UxUi.AGENT_NAME);
		AgentPrincipal aggregator = new AgentPrincipal(granted, admin.key(), admin.actedBy(), admin.scopes());

		Map<String, Object> users = entry(list(result(admin, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "admin", "document", "User")), "queries"),
											"query", "qUsersInGroup");
		Map<String, Object> contacts = entry(list(result(aggregator, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "admin", "document", "Contact")), "queries"),
												"query", "qContactsByContactType");

		assertNotNull(users, "qUsersInGroup");
		assertNotNull(contacts, "qContactsByContactType");
		assertAll(() -> assertEquals("A list that takes parameters cannot be queried", users.get("unsupported")),
					() -> assertEquals("An aggregate list cannot be queried", contacts.get("unsupported")),
					() -> assertNothingToFilterOrSort(users),
					() -> assertNothingToFilterOrSort(contacts));
	}

	/**
	 * An attribute for views only is not described: it holds nothing an agent can read.
	 */
	@Test
	void describeDocumentLeavesOutViewOnlyAttributes() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));

		Map<String, Object> document = result(dev, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "kitchensink", "document", "EscapingFixture"));

		List<String> names = names(list(document, "attributes"));
		assertAll(() -> assertTrue(names.contains("text1"), names.toString()),
					() -> assertFalse(names.contains("zoomTarget"), names.toString()),
					() -> assertFalse(names.contains("gridRows"), names.toString()));
	}

	/**
	 * A document's attributes and its lists' columns never include a {@code secret} attribute, though the user may
	 * read the document and its list projects one.
	 */
	@Test
	void describeDocumentLeavesOutSecretAttributes() {
		AgentPrincipal administrator = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));
		Set<String> secret = secretAttributeNames();
		assertTrue(secret.contains(User.passwordExpiredPropertyName), "qUsers projects this secret attribute");

		Map<String, Object> document = result(administrator, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "admin", "document", "User"));

		String json = JSON.marshall(document);
		Set<String> names = new HashSet<>(names(list(document, "attributes")));
		Map<String, Object> users = entry(list(document, "queries"), "query", "qUsers");
		assertNotNull(users, json);
		Set<String> columns = new HashSet<>(names(list(users, "columns")));
		assertAll(() -> assertTrue(names.contains(UserProxy.userNamePropertyName), json),
					() -> assertTrue(columns.contains(UserProxy.userNamePropertyName), json),
					() -> assertTrue(disjoint(secret, names), "attributes " + names),
					() -> assertTrue(disjoint(secret, columns), "columns " + columns));
	}

	/**
	 * A document the user cannot see, in a module the user can see or one the user cannot, answers exactly as a
	 * document or module that does not exist.
	 */
	@Test
	void whatTheUserCannotSeeIsNotFoundAsWhatDoesNotExist() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));

		AgentAnswer hidden = call(basic, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "admin", "document", "DataGroup"));
		AgentAnswer missing = call(basic, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "admin", "document", "NoSuchDocument"));
		AgentAnswer hiddenModule = call(basic, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "kitchensink", "document", "ListAttributes"));
		AgentAnswer missingModule = call(basic, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "nosuchmodule", "document", "ListAttributes"));

		assertAll(() -> assertRefused(AgentRefusal.NOT_FOUND, hidden),
					() -> assertEquals("There is no document DataGroup in module admin", hidden.message()),
					() -> assertRefused(AgentRefusal.NOT_FOUND, missing),
					() -> assertEquals("There is no document NoSuchDocument in module admin", missing.message()),
					() -> assertRefused(AgentRefusal.NOT_FOUND, hiddenModule),
					() -> assertEquals("There is no module kitchensink", hiddenModule.message()),
					() -> assertRefused(AgentRefusal.NOT_FOUND, missingModule),
					() -> assertEquals("There is no module nosuchmodule", missingModule.message()));
	}

	/**
	 * A document the user may read but neither open nor list in any UX/UI, such as admin's Configuration for a basic
	 * user, is not found, and describeSystem does not show it.
	 */
	@Test
	void aDocumentTheUserCanReadButNotOpenOrListIsNotFound() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		org.skyve.metadata.user.User user = basic.user();
		Customer customer = user.getCustomer();
		Document configuration = customer.getModule("admin").getDocument(customer, "Configuration");

		AgentAnswer answer = call(basic, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "admin", "document", "Configuration"));
		Map<String, Object> admin = module(list(result(basic, AgentTools.DESCRIBE_SYSTEM, Map.of()), "modules"), "admin");

		assertAll(() -> assertTrue(user.canReadDocument(configuration), "the role reads it"),
					() -> assertRefused(AgentRefusal.NOT_FOUND, answer),
					() -> assertEquals("There is no document Configuration in module admin", answer.message()),
					() -> assertNull(entry(list(admin, "documents"), "name", "Configuration")));
	}

	@Test
	void describeDocumentChecksItsArguments() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		assertAll(() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "kitchensink"))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "kitchensink", "document", Long.valueOf(1)))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(dev, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "kitchensink", "document", "ListAttributes", "other", "x"))));
	}

	/**
	 * A search finds modules, then documents, then queries, then attributes, each in name order, up to the limit.
	 */
	@Test
	void searchFindsEachKindInOrder() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));

		List<Map<String, Object>> hits = list(result(dev, AgentTools.SEARCH_METADATA, Map.of("text", "LIST", "limit", Long.valueOf(50))), "hits");
		List<Map<String, Object>> two = list(result(dev, AgentTools.SEARCH_METADATA, Map.of("text", "list", "limit", Long.valueOf(2))), "hits");
		Map<String, Object> decimal2 = entry(list(result(dev, AgentTools.SEARCH_METADATA, Map.of("text", "Decimal2")), "hits"),
												"name", ListAttributes.decimal2PropertyName);
		Map<String, Object> module = list(result(dev, AgentTools.SEARCH_METADATA, Map.of("text", "Kitchen")), "hits").get(0);

		List<String> order = List.of("module", "document", "query", "attribute");
		List<String> sorted = new ArrayList<>();
		for (Map<String, Object> hit : hits) {
			sorted.add(order.indexOf(hit.get("kind")) + " " + hit.get("name") + " " + hit.get("module"));
		}
		List<String> expected = new ArrayList<>(sorted);
		expected.sort(java.util.Comparator.comparing((String hit) -> Integer.valueOf(hit.substring(0, hit.indexOf(' '))))
											.thenComparing(hit -> hit.substring(hit.indexOf(' ') + 1)));
		assertAll(() -> assertEquals(expected, sorted, "each kind in order, each in name order"),
					() -> assertNotNull(entry(hits, "name", "ListAttributes"), "a document, by name, ignoring case"),
					() -> assertNotNull(decimal2, "an attribute"),
					() -> assertEquals("ListAttributes", (decimal2 == null) ? null : decimal2.get("document")),
					() -> assertEquals(hits.subList(0, 2), two, "the limit"),
					() -> assertEquals(Map.of("kind", "module", "module", "kitchensink", "name", "kitchensink", "title", "Kitchen Sink"),
										module,
										"a module, by title, first"));
	}

	/**
	 * A search finds nothing the user cannot see: no other role's document, and no {@code secret} attribute.
	 */
	@Test
	void searchFindsNothingTheUserCannotSee() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		AgentPrincipal administrator = principal(commit(user("adminUser", SECURITY_ADMINISTRATOR)));

		List<Map<String, Object>> groups = list(result(basic, AgentTools.SEARCH_METADATA, Map.of("text", "DataGroup")), "hits");
		List<Map<String, Object>> kitchen = list(result(basic, AgentTools.SEARCH_METADATA, Map.of("text", "Kitchen")), "hits");
		List<Map<String, Object>> passwords = list(result(administrator, AgentTools.SEARCH_METADATA,
																	Map.of("text", "password", "limit", Long.valueOf(50))),
														"hits");

		Set<String> secret = secretAttributeNames();
		List<String> found = new ArrayList<>();
		for (Map<String, Object> hit : passwords) {
			if ("attribute".equals(hit.get("kind")) && "User".equals(hit.get("document"))) {
				found.add((String) hit.get("name"));
			}
		}
		assertAll(() -> assertNull(entry(groups, "name", "DataGroup"), groups.toString()),
					() -> assertEquals(List.of(), kitchen, "no module, document or list of a module the user cannot see"),
					() -> assertTrue(disjoint(secret, new HashSet<>(found)), found.toString()));
	}

	@Test
	void searchChecksItsArguments() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		assertAll(() -> assertRefused(AgentRefusal.BAD_REQUEST, call(basic, AgentTools.SEARCH_METADATA, Map.of("text", "a"))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(basic, AgentTools.SEARCH_METADATA, Map.of("text", "a".repeat(101)))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(basic, AgentTools.SEARCH_METADATA, Map.of("text", "tag", "limit", Long.valueOf(51)))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(basic, AgentTools.SEARCH_METADATA, Map.of("text", "tag", "limit", Long.valueOf(0)))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(basic, AgentTools.SEARCH_METADATA, Map.of("text", "tag", "limit", "5"))),
					() -> assertRefused(AgentRefusal.BAD_REQUEST, call(basic, AgentTools.SEARCH_METADATA, Map.of())));
	}

	/**
	 * Skyve's refusal of the user answers {@code security}, not an error.
	 */
	@Test
	void aSecurityExceptionFromSkyveIsRefusedAsSecurity() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		UserImpl refused = spy((UserImpl) dev.user());
		doThrow(new SecurityException("this data", "devUser")).when(refused).canReadDocument(any());
		AgentPrincipal principal = new AgentPrincipal(refused, dev.key(), dev.actedBy(), dev.scopes());

		AgentAnswer answer = call(principal, AgentTools.DESCRIBE_DOCUMENT, Map.of("module", "kitchensink", "document", "ListAttributes"));

		assertRefused(AgentRefusal.SECURITY, answer);
	}

	/**
	 * Returns the names of the {@code secret} attributes of admin.User, independently of the tools.
	 */
	private static Set<String> secretAttributeNames() {
		Customer customer = CORE.getCustomer();
		Module admin = customer.getModule("admin");
		Document document = admin.getDocument(customer, "User");
		Set<String> result = new HashSet<>();
		for (Attribute attribute : document.getAllAttributes(customer)) {
			if ((attribute.getSensitivity() == Sensitivity.secret) && (attribute.getUsage() != UsageType.view)) {
				result.add(attribute.getName());
			}
		}
		return result;
	}

	private static boolean disjoint(Set<String> a, Set<String> b) {
		Set<String> both = new HashSet<>(a);
		both.retainAll(b);
		return both.isEmpty();
	}

	private static Map<String, Object> module(List<Map<String, Object>> modules, String name) {
		Map<String, Object> result = entry(modules, "name", name);
		assertNotNull(result, name + " in " + modules);
		return result;
	}

	private static Map<String, Object> entry(List<Map<String, Object>> entries, String key, String value) {
		for (Map<String, Object> entry : entries) {
			if (value.equals(entry.get(key))) {
				return entry;
			}
		}
		return null;
	}

	private static List<String> names(List<Map<String, Object>> entries) {
		List<String> result = new ArrayList<>(entries.size());
		for (Map<String, Object> entry : entries) {
			result.add((String) entry.get("name"));
		}
		return result;
	}

	/**
	 * Asserts that a list has columns, none of them filterable or sortable.
	 */
	private static void assertNothingToFilterOrSort(Map<String, Object> entry) {
		List<Map<String, Object>> columns = list(entry, "columns");
		assertFalse(columns.isEmpty(), entry.toString());
		for (Map<String, Object> column : columns) {
			assertEquals(Boolean.FALSE, column.get("filterable"), column.toString());
			assertEquals(Boolean.FALSE, column.get("sortable"), column.toString());
		}
	}

	static void assertRefused(String code, AgentAnswer answer) {
		Map<String, Object> shown = new LinkedHashMap<>();
		shown.put("code", answer.code());
		shown.put("message", answer.message());
		assertAll(() -> assertEquals(code, answer.code(), shown.toString()),
					() -> assertNull(answer.result()));
	}
}
