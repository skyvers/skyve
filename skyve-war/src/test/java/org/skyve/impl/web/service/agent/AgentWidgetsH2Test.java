package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.field;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.SECURITY_ADMINISTRATOR;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.repository.ProvidedRepository;

import modules.kitchensink.domain.ActionsFixture;
import modules.kitchensink.domain.ConditionsFixture;
import modules.kitchensink.domain.ListAttributes;
import modules.kitchensink.domain.LookupDescription;
import modules.kitchensink.domain.OrderedGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * The widgets 2b adds to what an agent can use, on the kitchen sink's fixtures: a list or check membership is set to
 * a list of bizIds its candidates give (a lookup value's list), in the given order for an ordered collection, and
 * refused one they do not give; a geometry is set and read as WKT through its converter, and malformed WKT refused; and
 * blurbs, labels, links and progress bars are shown in the observation's {@value AgentToolNames#DISPLAY_KEY}, as plain
 * text, and refused to {@code set}; and the view's tabs are listed in its {@value AgentToolNames#TABS_KEY}, with their
 * state.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentWidgetsH2Test extends AbstractSkyveTest {
	private static final String CONDITIONS = ConditionsFixture.DOCUMENT_NAME;
	private static final String LIST_MEMBERSHIP = ConditionsFixture.listMembership1PropertyName;
	private static final String CHECK_MEMBERSHIP = ConditionsFixture.checkMembership1PropertyName;
	private static final String GEOMETRY = ConditionsFixture.geometry1PropertyName;
	private static final String PROGRESS_BAR = ConditionsFixture.progressBar1PropertyName;

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixtures' views, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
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
	 * A list membership takes lookup values, its candidates, as members, listed in its field with the candidates as
	 * options; it is emptied with no members; a bizId the candidates do not give (another document's row), a bizId
	 * given twice, a value instead of members, members and a value at once, members that are not bizIds, or not a
	 * list, are refused and change nothing; a get says to observe it. A check membership is set the same way, and a
	 * null value clears it.
	 */
	@Test
	void aMembershipIsSetToItsCandidates() {
		String first = lookupValue("First");
		String second = lookupValue("Second");
		ListAttributes other = ListAttributes.newInstance();
		other.setText("Not a candidate " + System.nanoTime());
		String stranger = AgentFixtures.commit(other).getBizId();

		String conversation = client.conversation(CONDITIONS);
		Map<String, Object> set = ok(members(conversation, LIST_MEMBERSHIP, List.of(first, second)));
		AgentAnswer notOffered = members(c(set), LIST_MEMBERSHIP, List.of(first, stranger));
		AgentAnswer twice = members(c(set), LIST_MEMBERSHIP, List.of(first, first));
		AgentAnswer scalar = client.set(c(set), LIST_MEMBERSHIP, first);
		AgentAnswer both = client.call(AgentToolNames.SET, args(c(set), AgentToolNames.BINDING_KEY, LIST_MEMBERSHIP, AgentToolNames.VALUE_KEY, first,
															AgentToolNames.MEMBERS_KEY, List.of(first)));
		AgentAnswer got = client.get(c(set), LIST_MEMBERSHIP);
		AgentAnswer notABizId = client.call(AgentToolNames.SET, args(c(set), AgentToolNames.BINDING_KEY, LIST_MEMBERSHIP, AgentToolNames.MEMBERS_KEY, List.of(Long.valueOf(1))));
		AgentAnswer notAList = client.call(AgentToolNames.SET, args(c(set), AgentToolNames.BINDING_KEY, LIST_MEMBERSHIP, AgentToolNames.MEMBERS_KEY, first));
		Map<String, Object> unchanged = ok(client.observe(c(set)));
		Map<String, Object> emptied = ok(members(c(set), LIST_MEMBERSHIP, List.of()));
		Map<String, Object> checked = ok(members(c(emptied), CHECK_MEMBERSHIP, List.of(second)));
		Map<String, Object> cleared = ok(client.set(c(checked), CHECK_MEMBERSHIP, null));

		Map<String, Object> membership = field(set, LIST_MEMBERSHIP);
		assertNotNull(membership, LIST_MEMBERSHIP);
		List<Object> options = codes(membership);
		assertAll(() -> assertEquals(List.of(first, second), membership.get(AgentToolNames.MEMBERS_KEY)),
					() -> assertEquals("collection", membership.get(AgentToolNames.TYPE_KEY)),
					() -> assertFalse(membership.containsKey(AgentToolNames.VALUE_KEY), "members, not a value"),
					() -> assertTrue(options.contains(first) || Boolean.TRUE.equals(membership.get(AgentToolNames.OPTIONS_TRUNCATED_KEY)), options.toString()),
					() -> assertFalse(options.contains(stranger), "not a candidate"),
					() -> assertRefused(notOffered, AgentRefusal.NOT_OFFERED),
					() -> assertRefused(twice, AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(scalar, AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(both, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(got, AgentRefusal.UNSUPPORTED),
					() -> assertRefused(notABizId, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(notAList, AgentRefusal.BAD_REQUEST),
					() -> assertEquals(List.of(first, second), field(unchanged, LIST_MEMBERSHIP).get(AgentToolNames.MEMBERS_KEY)),
					() -> assertEquals(List.of(), field(emptied, LIST_MEMBERSHIP).get(AgentToolNames.MEMBERS_KEY)),
					() -> assertEquals(List.of(second), field(checked, CHECK_MEMBERSHIP).get(AgentToolNames.MEMBERS_KEY)),
					() -> assertEquals(List.of(), field(cleared, CHECK_MEMBERSHIP).get(AgentToolNames.MEMBERS_KEY), "a null value clears it"));
	}

	/**
	 * A membership's candidates need read access to their document, as a lookup's do: for a user who cannot read it, the
	 * field lists its members but no candidates, a set that keeps only current members works, and one that adds a member
	 * is refused, as is the lookup's set.
	 */
	@Test
	void aMembershipsCandidatesNeedReadAccess() {
		String first = lookupValue("Readable");
		String second = lookupValue("Unreadable");
		String conversation = c(ok(members(client.conversation(CONDITIONS), LIST_MEMBERSHIP, List.of(first))));
		AgentPrincipal agent = client.principal();
		UserImpl noRead = spy((UserImpl) agent.user());
		doAnswer(invocation -> {
			Document document = invocation.getArgument(0);
			return LookupDescription.DOCUMENT_NAME.equals(document.getName()) ? Boolean.FALSE : invocation.callRealMethod();
		}).when(noRead).canReadDocument(any(Document.class));
		client.actAs(new AgentPrincipal(noRead, agent.key(), agent.actedBy(), agent.scopes()));

		Map<String, Object> observed = ok(client.observe(conversation));
		Map<String, Object> kept = ok(members(conversation, LIST_MEMBERSHIP, List.of()));
		AgentAnswer added = members(c(kept), LIST_MEMBERSHIP, List.of(second));
		AgentAnswer lookup = client.set(c(kept), "lookupDescription1", second);

		Map<String, Object> membership = field(observed, LIST_MEMBERSHIP);
		assertNotNull(membership, LIST_MEMBERSHIP);
		assertAll(() -> assertEquals(List.of(first), membership.get(AgentToolNames.MEMBERS_KEY)),
					() -> assertEquals(List.of(), membership.get(AgentToolNames.OPTIONS_KEY), "no candidates"),
					() -> assertEquals(List.of(), field(kept, LIST_MEMBERSHIP).get(AgentToolNames.MEMBERS_KEY), "a removal needs no candidate"),
					() -> assertRefused(added, AgentRefusal.SECURITY),
					() -> assertRefused(lookup, AgentRefusal.SECURITY));
	}

	/**
	 * An ordered collection's members take the order they are given in, as SmartClient's apply puts them, and those
	 * no longer given are removed; an unordered one keeps its members where they are and adds the new ones after them.
	 */
	@Test
	void anOrderedMembershipTakesTheGivenOrder() {
		String first = lookupValue("First");
		String second = lookupValue("Second");
		String third = lookupValue("Third");
		String ordered = client.conversation(OrderedGridFixture.DOCUMENT_NAME);
		Map<String, Object> given = ok(members(ordered, OrderedGridFixture.membersPropertyName, List.of(second, first)));
		Map<String, Object> reordered = ok(members(c(given), OrderedGridFixture.membersPropertyName, List.of(first, third, second)));
		Map<String, Object> shortened = ok(members(c(reordered), OrderedGridFixture.membersPropertyName, List.of(third)));
		String unordered = client.conversation(CONDITIONS);
		Map<String, Object> kept = ok(members(c(ok(members(unordered, LIST_MEMBERSHIP, List.of(second, first)))), LIST_MEMBERSHIP,
												List.of(third, first, second)));
		assertAll(() -> assertEquals(List.of(second, first), field(given, OrderedGridFixture.membersPropertyName).get(AgentToolNames.MEMBERS_KEY)),
					() -> assertEquals(List.of(first, third, second), field(reordered, OrderedGridFixture.membersPropertyName).get(AgentToolNames.MEMBERS_KEY)),
					() -> assertEquals(List.of(third), field(shortened, OrderedGridFixture.membersPropertyName).get(AgentToolNames.MEMBERS_KEY), "those after it removed"),
					() -> assertEquals(List.of(second, first, third), field(kept, LIST_MEMBERSHIP).get(AgentToolNames.MEMBERS_KEY)));
	}

	/**
	 * A geometry is set as WKT, observed and got as WKT, and cleared; malformed WKT, or a WKT value of the wrong JSON
	 * type, is refused and changes nothing.
	 */
	@Test
	void aGeometryIsSetAndReadAsWkt() {
		String polygon = "POLYGON ((0 0, 0 1, 1 1, 1 0, 0 0))";
		String conversation = client.conversation(CONDITIONS);
		Map<String, Object> point = ok(client.set(conversation, GEOMETRY, "POINT (1 2)"));
		Map<String, Object> shape = ok(client.set(c(point), GEOMETRY, polygon));
		Map<String, Object> got = ok(client.get(c(shape), GEOMETRY));
		AgentAnswer malformed = client.set(c(shape), GEOMETRY, "POINT (1");
		AgentAnswer number = client.set(c(shape), GEOMETRY, Integer.valueOf(1));
		Map<String, Object> unchanged = ok(client.observe(c(shape)));
		Map<String, Object> cleared = ok(client.set(c(shape), GEOMETRY, null));
		assertAll(() -> assertEquals("POINT (1 2)", value(point, GEOMETRY)),
					() -> assertEquals("geometry", field(point, GEOMETRY).get(AgentToolNames.TYPE_KEY)),
					() -> assertEquals(polygon, value(shape, GEOMETRY)),
					() -> assertEquals(polygon, got.get(AgentToolNames.VALUE_KEY)),
					() -> assertRefused(malformed, AgentRefusal.TYPE_MISMATCH),
					() -> assertRefused(number, AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals(polygon, value(unchanged, GEOMETRY)),
					() -> assertNull(value(cleared, GEOMETRY)));
	}

	/**
	 * A membership bound through an association that is empty reaches no collection to set, and is refused.
	 */
	@Test
	void aMembershipThroughAnEmptyAssociationIsRefused() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, CONDITIONS, """
					<listMembership binding="nested.listMembership1" />
					<actions>
						<defaults />
					</actions>""");
			assertRefused(members(client.conversation(CONDITIONS), "nested.listMembership1", List.of()), AgentRefusal.UNSUPPORTED);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A label bound to a {@code secret} attribute (a user's password) is not listed as a display widget, while one
	 * bound to a plain attribute is (to a security administrator's agent, who can open users).
	 */
	@Test
	void aDisplayOfASecretAttributeIsLeftOut() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, "admin", "User", """
					<form>
						<column />
						<row>
							<item>
								<label binding="userName" />
							</item>
						</row>
						<row>
							<item>
								<label binding="password" />
							</item>
						</row>
					</form>
					<actions>
						<defaults />
					</actions>""");
			AgentConversationClient administrator = new AgentConversationClient(u, agentUser(AGENT_USER, SECURITY_ADMINISTRATOR));
			Map<String, Object> observed = ok(administrator.open(AgentConversationClient.open("admin", "User", null)));
			List<Object> bindings = new ArrayList<>();
			for (Map<String, Object> display : list(observed, AgentToolNames.DISPLAY_KEY)) {
				bindings.add(display.get(AgentToolNames.BINDING_KEY));
			}
			assertEquals(List.of("userName"), bindings);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * The first tab's blurb, label, link and progress bar are listed as display widgets, with their text as the browser
	 * shows it; the progress bar, bound, shows its value as text, empty for none; it is refused to {@code set}, as shown
	 * read-only, and is not a field; once Show is unticked, those Show hides leave the list.
	 */
	@Test
	void displayWidgetsAreShownReadOnly() {
		String conversation = client.conversation(CONDITIONS);
		Map<String, Object> observed = ok(client.observe(conversation));
		AgentAnswer set = client.set(conversation, PROGRESS_BAR, Integer.valueOf(5));
		Map<String, Object> hidden = ok(client.set(conversation, ConditionsFixture.showPropertyName, Boolean.FALSE));

		List<Map<String, Object>> displays = list(observed, AgentToolNames.DISPLAY_KEY);
		List<Object> kinds = new ArrayList<>();
		for (Map<String, Object> display : displays) {
			kinds.add(display.get(AgentToolNames.KIND_KEY));
		}
		Map<String, Object> progress = display(displays, PROGRESS_BAR);
		Object hiddenDisplays = hidden.get(AgentToolNames.DISPLAY_KEY);
		assertAll(() -> assertTrue(shows(displays, "blurb", "blurb"), displays.toString()),
					() -> assertTrue(shows(displays, "label", "label"), displays.toString()),
					() -> assertTrue(shows(displays, "link", "link"), displays.toString()),
					() -> assertTrue(kinds.contains("progressBar"), kinds.toString()),
					() -> assertEquals("", progress.get(AgentToolNames.TEXT_KEY), "no value"),
					() -> assertNull(field(observed, PROGRESS_BAR), "not a field"),
					() -> assertRefused(set, "disabled"),
					() -> assertTrue(set.message().contains("progressBar"), set.message()),
					() -> assertTrue((hiddenDisplays == null) || (((List<?>) hiddenDisplays).size() < displays.size()),
										"Show hides some: " + hiddenDisplays));
	}

	/**
	 * The observation lists the visible tabs, in view order, an outer tab before the tabs inside it, each with its title
	 * and its group, which tells the four inner tabs titled "tab" apart by their outer tab. Allow unticked disables the
	 * inner tabs and their tab panes, which are then listed {@code disabled}; Show unticked hides them, and they are
	 * left out; the Actions Fixture's Disable Tab disables its tab by the tab's own condition; and a view with no tab
	 * has no {@value AgentToolNames#TABS_KEY}.
	 */
	@Test
	void theObservationListsTheVisibleTabsWithTheirState() {
		String conversation = client.conversation(CONDITIONS);
		Map<String, Object> observed = ok(client.observe(conversation));
		Map<String, Object> disallowed = ok(client.set(conversation, ConditionsFixture.allowPropertyName, Boolean.FALSE));
		Map<String, Object> hidden = ok(client.set(c(disallowed), ConditionsFixture.showPropertyName, Boolean.FALSE));
		String actions = client.conversation(ActionsFixture.DOCUMENT_NAME);
		Map<String, Object> tabEnabled = ok(client.observe(actions));
		Map<String, Object> tabDisabled = ok(client.set(actions, ActionsFixture.disableTabPropertyName, Boolean.TRUE));
		Map<String, Object> noTabs = ok(client.observe(client.conversation(LookupDescription.DOCUMENT_NAME)));

		String positive = "Positive attributes, condition names";
		String positiveInline = "Positive attributes, inline expressions";
		String negative = "Negative attributes, condition names";
		String negativeInline = "Negative attributes, inline expressions";
		String forms = "Condition forms";
		Map<String, Object> enabledInner = Map.of(AgentToolNames.TITLE_KEY, "tab", AgentToolNames.GROUP_KEY, List.of(positive));
		Map<String, Object> disabledInner = Map.of(AgentToolNames.TITLE_KEY, "tab", AgentToolNames.GROUP_KEY, List.of(positive), AgentToolNames.DISABLED_KEY, Boolean.TRUE);
		List<Map<String, Object>> tabs = list(observed, AgentToolNames.TABS_KEY);
		List<Map<String, Object>> disallowedTabs = list(disallowed, AgentToolNames.TABS_KEY);
		assertAll(() -> assertEquals(List.of(positive, "tab", positiveInline, "tab", negative, "tab", negativeInline, "tab", forms), titles(tabs)),
					() -> assertEquals(Map.of(AgentToolNames.TITLE_KEY, positive), tabs.get(0), "an outer tab has no group"),
					() -> assertEquals(enabledInner, tabs.get(1)),
					() -> assertEquals(List.of(negativeInline), tabs.get(7).get(AgentToolNames.GROUP_KEY)),
					() -> assertEquals(titles(tabs), titles(disallowedTabs)),
					() -> assertEquals(Map.of(AgentToolNames.TITLE_KEY, positive), disallowedTabs.get(0), "its outer tab stays enabled"),
					() -> assertEquals(disabledInner, disallowedTabs.get(1)),
					() -> assertEquals(Boolean.TRUE, disallowedTabs.get(7).get(AgentToolNames.DISABLED_KEY)),
					() -> assertEquals(List.of(positive, positiveInline, negative, negativeInline, forms), titles(list(hidden, AgentToolNames.TABS_KEY))),
					() -> assertEquals(Map.of(AgentToolNames.TITLE_KEY, "Tab button"), list(tabEnabled, AgentToolNames.TABS_KEY).get(0)),
					() -> assertEquals(Map.of(AgentToolNames.TITLE_KEY, "Tab button", AgentToolNames.DISABLED_KEY, Boolean.TRUE),
										list(tabDisabled, AgentToolNames.TABS_KEY).get(0)),
					() -> assertFalse(noTabs.containsKey(AgentToolNames.TABS_KEY), noTabs.keySet().toString()));
	}

	// harness

	/** Returns the titles of observed tabs, in order. */
	private static List<Object> titles(List<Map<String, Object>> tabs) {
		List<Object> result = new ArrayList<>(tabs.size());
		for (Map<String, Object> tab : tabs) {
			result.add(tab.get(AgentToolNames.TITLE_KEY));
		}
		return result;
	}

	/** Commits a lookup value, a membership candidate, and returns its bizId. */
	private static String lookupValue(String description) {
		LookupDescription result = LookupDescription.newInstance();
		result.setDescription(description + ' ' + System.nanoTime());
		return AgentFixtures.commit(result).getBizId();
	}

	/** Sets a membership's members. */
	private AgentAnswer members(String conversation, String binding, List<String> members) {
		return client.call(AgentToolNames.SET, args(conversation, AgentToolNames.BINDING_KEY, binding, AgentToolNames.MEMBERS_KEY, members));
	}

	/** Returns the codes of a field's options. */
	private static List<Object> codes(Map<String, Object> field) {
		List<Object> result = new ArrayList<>();
		for (Map<String, Object> option : list(field, AgentToolNames.OPTIONS_KEY)) {
			result.add(option.get(AgentToolNames.CODE_KEY));
		}
		return result;
	}

	/** Indicates whether a display entry of a kind, with no binding, shows a text. */
	private static boolean shows(List<Map<String, Object>> displays, String kind, String text) {
		for (Map<String, Object> display : displays) {
			if (kind.equals(display.get(AgentToolNames.KIND_KEY)) && text.equals(display.get(AgentToolNames.TEXT_KEY)) &&
					(! display.containsKey(AgentToolNames.BINDING_KEY))) {
				return true;
			}
		}
		return false;
	}

	/** Returns the display entry of a binding, which must be listed. */
	private static Map<String, Object> display(List<Map<String, Object>> displays, String binding) {
		for (Map<String, Object> display : displays) {
			if (binding.equals(display.get(AgentToolNames.BINDING_KEY))) {
				return display;
			}
		}
		throw new AssertionError(binding + " is not in " + displays);
	}
}
