package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.ConditionsFixture;
import modules.test.AbstractSkyveTest;

/**
 * {@code observe} with {@code changes}: every changed bean of the conversation's graph, its changed values (from and
 * to, as the wire writes them) and the rows its collections gained and lost against the stored rows, with
 * {@code created} for a new bean; a change no view shows is counted under {@code hiddenChanges}, never listed.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentObserveChangesH2Test extends AbstractSkyveTest {
	private static final String ROWS = "rows";
	private static final String CONDITIONS_GRID = "dataGrid1";

	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;

	/**
	 * Lets the customer's users use agents, switches access control off, and makes a client for an agent of a user
	 * with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A new claim with its kind, category and amount set lists one change, {@code created}, whose values include the
	 * amount and the tax split the view worked out (22.00 at 10 percent: 20.00 and 2.00), each from {@code null}.
	 */
	@Test
	void aNewRecordsChangedValuesAreListed() {
		String fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, "Travel");
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares);
		conversation = client.setOk(conversation, AgentFixture.amountPropertyName, new BigDecimal("22.00"));

		Map<String, Object> observed = observeChanges(conversation);
		List<Map<String, Object>> changes = changes(observed);
		Map<String, Object> claim = changes.get(0);
		String values = String.valueOf(claim.get(AgentToolNames.VALUES_KEY));

		assertAll(() -> assertEquals(1, changes.size(), changes.toString()),
					() -> assertEquals(AgentFixture.DOCUMENT_NAME, claim.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals("kitchensink", claim.get(AgentToolNames.MODULE_KEY)),
					() -> assertEquals(Boolean.TRUE, claim.get(AgentToolNames.CREATED_KEY)),
					() -> assertEquals(bizId(observed), claim.get(Bean.DOCUMENT_ID)),
					() -> assertTrue(values.contains("binding=amount, from=null, to=22.00"), values),
					() -> assertTrue(values.contains("binding=amountExTax, from=null, to=20.00"), values),
					() -> assertTrue(values.contains("binding=amountTax, from=null, to=2.00"), values),
					() -> assertEquals(Integer.valueOf(0), observed.get(AgentToolNames.HIDDEN_CHANGES_KEY)));
	}

	/**
	 * A stored grid fixture, renamed, with a row added and its stored row removed, lists its rename (from the stored
	 * name), the row added and the row removed, against the rows it was loaded with; it is not {@code created}, and the
	 * new row is listed as a created bean of its own. Zoomed into the new row, both are listed.
	 */
	@Test
	void rowsAddedAndRemovedAreListedAgainstTheStoredRows() {
		String conversation = client.conversation(AgentGridFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentGridFixture.namePropertyName, "Stored");
		Map<String, Object> first = ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, ROWS)));
		String firstRow = bizId(first);
		conversation = client.setOk(c(first), "name", "First");
		conversation = c(ok(client.call(AgentToolNames.ZOOM_OUT, args(conversation))));
		String stored = bizId(ok(client.call(AgentToolNames.SAVE, args(conversation))));
		client.call(AgentToolNames.CANCEL, args(conversation));

		String reopened = c(ok(client.open(AgentConversationClient.open("kitchensink", AgentGridFixture.DOCUMENT_NAME, stored))));
		reopened = client.setOk(reopened, AgentGridFixture.namePropertyName, "Renamed");
		Map<String, Object> second = ok(client.call(AgentToolNames.ADD, args(reopened, AgentToolNames.BINDING_KEY, ROWS)));
		String secondRow = bizId(second);
		reopened = client.setOk(c(second), "name", "Second");
		List<Map<String, Object>> zoomed = changes(observeChanges(reopened));
		reopened = c(ok(client.call(AgentToolNames.ZOOM_OUT, args(reopened))));
		reopened = c(ok(client.call(AgentToolNames.REMOVE, args(reopened, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, firstRow))));

		Map<String, Object> observed = observeChanges(reopened);
		List<Map<String, Object>> changes = changes(observed);
		Map<String, Object> fixture = change(changes, stored);
		Map<String, Object> row = change(changes, secondRow);
		client.call(AgentToolNames.CANCEL, args(reopened));

		assertAll(() -> assertEquals(Boolean.FALSE, fixture.get(AgentToolNames.CREATED_KEY)),
					() -> assertTrue(((List<?>) fixture.get(AgentToolNames.VALUES_KEY))
											.contains(Map.of(AgentToolNames.BINDING_KEY, AgentGridFixture.namePropertyName, AgentToolNames.FROM_KEY, "Stored", AgentToolNames.TO_KEY, "Renamed")),
										fixture.toString()),
					() -> assertTrue(((List<?>) fixture.get(AgentToolNames.VALUES_KEY))
											.contains(Map.of(AgentToolNames.BINDING_KEY, "removeCount", AgentToolNames.FROM_KEY, Integer.valueOf(0), AgentToolNames.TO_KEY, Integer.valueOf(1))),
										"the view's counters are shown, so listed: " + fixture),
					() -> assertEquals(List.of(Map.of(AgentToolNames.BINDING_KEY, ROWS, Bean.DOCUMENT_ID, secondRow)), fixture.get(AgentToolNames.ADDED_KEY)),
					() -> assertTrue(String.valueOf(change(zoomed, secondRow).get(AgentToolNames.VALUES_KEY)).contains("to=Second"),
										"zoomed into the row, its change is listed: " + zoomed),
					() -> assertTrue(String.valueOf(change(zoomed, stored).get(AgentToolNames.VALUES_KEY)).contains("to=Renamed"),
										"and the record's below it: " + zoomed),
					() -> assertEquals(List.of(Map.of(AgentToolNames.BINDING_KEY, ROWS, Bean.DOCUMENT_ID, firstRow)), fixture.get(AgentToolNames.REMOVED_KEY)),
					() -> assertEquals(Boolean.TRUE, row.get(AgentToolNames.CREATED_KEY)));
	}

	/**
	 * A change no view shows (Notes, set while Show Notes was on, then hidden by turning it off) is counted under
	 * {@code hiddenChanges} and not listed.
	 */
	@Test
	void aChangeNoViewShowsIsCountedNotListed() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.showNotesPropertyName, Boolean.TRUE);
		conversation = client.setOk(conversation, AgentFixture.notesPropertyName, "Not for every eye");
		conversation = client.setOk(conversation, AgentFixture.showNotesPropertyName, Boolean.FALSE);

		Map<String, Object> observed = observeChanges(conversation);
		String listed = String.valueOf(changes(observed));

		assertAll(() -> assertFalse(listed.contains("binding=notes"), listed),
					() -> assertTrue(((Integer) observed.get(AgentToolNames.HIDDEN_CHANGES_KEY)).intValue() >= 1, observed.toString()));
	}

	/**
	 * A row added to a collection no view shows as a grid (Data Grid 1, hidden by turning Show off after the row was
	 * added) is counted under {@code hiddenChanges} and never listed: the agent sees no added row of it, nor the row's
	 * own change, while with the grid shown both are listed.
	 */
	@Test
	void aRowOfACollectionNoViewShowsIsCountedNotListed() {
		String conversation = client.setOk(client.conversation(ConditionsFixture.DOCUMENT_NAME), ConditionsFixture.showPropertyName, Boolean.TRUE);
		Map<String, Object> added = ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, CONDITIONS_GRID)));
		String row = bizId(added);
		conversation = c(ok(client.call(AgentToolNames.ZOOM_OUT, args(c(added)))));

		Map<String, Object> shown = observeChanges(conversation);
		conversation = client.setOk(conversation, ConditionsFixture.showPropertyName, Boolean.FALSE);
		Map<String, Object> hidden = observeChanges(conversation);
		String listed = String.valueOf(changes(hidden));
		client.call(AgentToolNames.CANCEL, args(conversation));

		assertAll(() -> assertTrue(String.valueOf(changes(shown)).contains("binding=" + CONDITIONS_GRID + ", bizId=" + row), "listed while shown: " + shown),
					() -> assertFalse(listed.contains(row), "the row is not listed, as an added row or a change of its own: " + listed),
					() -> assertFalse(listed.contains(CONDITIONS_GRID), listed),
					() -> assertTrue(((Integer) hidden.get(AgentToolNames.HIDDEN_CHANGES_KEY)).intValue() > ((Integer) shown.get(AgentToolNames.HIDDEN_CHANGES_KEY)).intValue(),
										"counted: " + shown.get(AgentToolNames.HIDDEN_CHANGES_KEY) + " then " + hidden.get(AgentToolNames.HIDDEN_CHANGES_KEY)));
	}

	/**
	 * {@code observe} without {@code changes} lists none; {@code changes} must be a boolean.
	 */
	@Test
	void observeListsChangesOnlyWhenAsked() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);

		Map<String, Object> plain = ok(client.observe(conversation));
		Map<String, Object> notAsked = ok(client.call(AgentToolNames.OBSERVE, args(conversation, AgentToolNames.CHANGES_KEY, Boolean.FALSE)));

		assertAll(() -> assertFalse(plain.containsKey(AgentToolNames.CHANGES_KEY), plain.toString()),
					() -> assertFalse(notAsked.containsKey(AgentToolNames.CHANGES_KEY), notAsked.toString()),
					() -> assertRefused(client.call(AgentToolNames.OBSERVE, args(conversation, AgentToolNames.CHANGES_KEY, "yes")), AgentRefusal.BAD_REQUEST));
	}

	/** Observes a conversation with its changes, checking the answer against {@code observe}'s output schema. */
	private Map<String, Object> observeChanges(String conversation) {
		return ok(client.call(AgentToolNames.OBSERVE, args(conversation, AgentToolNames.CHANGES_KEY, Boolean.TRUE)));
	}

	/** Returns an observation's changes. */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> changes(Map<String, Object> observed) {
		return (List<Map<String, Object>>) Objects.requireNonNull(observed.get(AgentToolNames.CHANGES_KEY), observed::toString);
	}

	/** Returns the change of a bean, by its bizId. */
	private static Map<String, Object> change(List<Map<String, Object>> changes, String bizId) {
		for (Map<String, Object> change : changes) {
			if (bizId.equals(change.get(Bean.DOCUMENT_ID))) {
				return change;
			}
		}
		throw new AssertionError("No change of " + bizId + " in " + changes);
	}
}
