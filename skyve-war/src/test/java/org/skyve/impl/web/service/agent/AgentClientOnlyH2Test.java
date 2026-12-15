package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.field;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.domain.Bean;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebContainer;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.repository.ProvidedRepository;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.ConditionsFixture;
import modules.kitchensink.domain.ConditionsFixtureNode;
import modules.kitchensink.domain.ConditionsFixtureRow;
import modules.kitchensink.domain.DialogsFixture;
import modules.kitchensink.domain.ListAttributes;
import modules.kitchensink.domain.LookupDescription;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Drives SmartClient's client-only event actions ({@code setDisabled}, {@code setInvisible}, {@code toggleDisabled},
 * {@code toggleVisibility}) through the agent service, and checks each against what SmartClient did with the same
 * gesture (the oracle, {@code gates/2b-client/sc-oracle.md} of the agent programme's 2b): each of the Conditions
 * Fixture's handlers an agent can reach, on each of its four attribute tabs, disables and hides Event Target as the
 * conditions stood at the view's last server answer; a toggle flips its target's current state; the record of what they
 * did is the frame's own, kept until the view's next server answer, which forgets it (a rerender, an action, a save,
 * an inline grid's add, a select whose handler runs a server action, zooming in and zooming out); a list grid's record
 * opened in the conversation keeps the record below it, and its own across the re-read of the records below; a list
 * whose server action follows client-only ones is still held for the person, or refused; a field an action shows or
 * enables over its own condition is read and set, as SmartClient's server takes it, but a {@code <server>} handler on
 * a widget only an action shows is refused, as SmartClient's server refuses it; and a new frame's actions read its
 * first answer.
 *
 * <p>Not reached through the agent, as SmartClient does not run them either, or runs them only to be forgotten: a data
 * grid's added handlers (no caller in SmartClient); the list grid's and tree grid's edited and deleted handlers (their
 * records open in a new conversation, as SmartClient opens them in a new window); and the lookup's edited and added
 * handlers, and a zoomed data grid row's edited ones, which run on zoom out just before the view's server answer
 * forgets them (checked here as wiped). Only Show and Allow both ticked is reached: otherwise the widgets that hold the
 * handlers are hidden or disabled, and refused to an agent ({@code ViewGuardTest} covers the other three rows).
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentClientOnlyH2Test extends AbstractSkyveTest {
	private static final String CONDITIONS = ConditionsFixture.DOCUMENT_NAME;
	private static final String GRID_FIXTURE = AgentGridFixture.DOCUMENT_NAME;
	private static final String TARGET = ConditionsFixture.eventTargetPropertyName;
	private static final String CHOICE = ConditionsFixture.choicePropertyName;
	private static final String CATEGORIES = "qAgentFixtureCategories";
	private static final String LIST_GRID = "listGrid";
	private static final String TREE_GRID = "treeGrid";
	private static final String WKT = "POINT (1 2)";
	private static final int TABS = 4;

	/** The agent grid fixture's view: Name toggles Lock Rows; selecting a row runs a server action; a list grid continues. */
	private static final String GRID_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<toggleDisabled binding="lockRows" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="lockRows" triState="false" />
					</item>
				</row>
			</form>
			<dataGrid binding="rows" title="Rows">
				<boundColumn binding="name" />
				<onSelectedHandlers>
					<server action="NoteSelection" />
				</onSelectedHandlers>
			</dataGrid>
			<listGrid query="qAgentFixtureCategories" title="Categories" continueConversation="true" />
			<actions>
				<defaults />
				<action className="NoteSelection" displayName="Note Selection" inActionPanel="false" />
			</actions>
			""";

	/** A category's view: Name toggles Taxable; a list grid continues the conversation. */
	private static final String CATEGORY_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<toggleDisabled binding="taxable" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="taxable" triState="false" />
					</item>
				</row>
			</form>
			<listGrid query="qAgentFixtureCategories" title="Categories" continueConversation="true" />
			<actions>
				<defaults />
			</actions>
			""";

	/**
	 * The dialogs fixture's view with Text's change handler toggling Action Text's disabled state, and Ask Once, whose
	 * question the agent answers.
	 */
	private static final String DIALOGS_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="text">
							<onChangedHandlers>
								<toggleDisabled binding="actionText" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<textField binding="actionText" />
					</item>
				</row>
				<row>
					<item>
						<textField binding="outcome" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="AskOnce" displayName="Ask Once" />
			</actions>""";

	/** A conditions fixture row's view: Text toggles Flag. */
	private static final String ROW_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="text">
							<onChangedHandlers>
								<toggleDisabled binding="flag" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="flag" triState="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
			</actions>
			""";

	/** The agent grid fixture's view: Lock Rows is disabled by its own condition, and Name's change handler toggles it. */
	private static final String TOGGLE_ENABLED_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<toggleDisabled binding="lockRows" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="lockRows" triState="false" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
			</actions>
			""";

	/** As {@link #TOGGLE_ENABLED_VIEW}, with Name's change handler setting Lock Rows enabled. */
	private static final String SET_ENABLED_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<setDisabled binding="lockRows" disabled="false" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="lockRows" triState="false" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
			</actions>
			""";

	/** The agent grid fixture's view: Lock Rows is hidden by its own condition, and Name's change handler toggles it. */
	private static final String TOGGLE_SHOWN_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<toggleVisibility binding="lockRows" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="lockRows" triState="false" visible="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
			</actions>
			""";

	/**
	 * The agent grid fixture's view: Run Human is hidden while the fixture is not saved and runs a server action when
	 * changed; Name's change handler shows it while the fixture is not saved.
	 */
	private static final String SHOWN_HANDLER_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<setInvisible binding="runHuman" invisible="persisted" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runHuman" triState="false" invisible="notPersisted">
							<onChangedHandlers>
								<server action="NoteSelection" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<spinner binding="selectedCount" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="NoteSelection" displayName="Note Selection" inActionPanel="false" />
			</actions>
			""";

	/**
	 * The agent grid fixture's view: Run Human is disabled while the fixture is not saved and runs a server action when
	 * changed; Name's change handler enables it while the fixture is not saved.
	 */
	private static final String ENABLED_HANDLER_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<setDisabled binding="runHuman" disabled="persisted" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runHuman" triState="false" enabled="persisted">
							<onChangedHandlers>
								<server action="NoteSelection" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<spinner binding="selectedCount" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="NoteSelection" displayName="Note Selection" inActionPanel="false" />
			</actions>
			""";

	/**
	 * The agent grid fixture's view: Run Human is hidden while the fixture is not saved and runs Human Action (tagged
	 * {@code human}) when changed; Name's change handler shows it while the fixture is not saved.
	 */
	private static final String SHOWN_HUMAN_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<setInvisible binding="runHuman" invisible="persisted" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runHuman" triState="false" invisible="notPersisted">
							<onChangedHandlers>
								<server action="HumanAction" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<spinner binding="humanCount" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="HumanAction" displayName="Human Action" inActionPanel="false" />
			</actions>
			""";

	/**
	 * As {@link #SHOWN_HANDLER_VIEW}, but Run Human's change runs Note Selection, which a visible button also offers, and
	 * its blur runs Lookup Edited, which nothing else offers.
	 */
	private static final String SHOWN_TWO_LISTS_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<setInvisible binding="runHuman" invisible="persisted" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runHuman" triState="false" invisible="notPersisted">
							<onBlurHandlers>
								<server action="LookupEdited" />
							</onBlurHandlers>
							<onChangedHandlers>
								<server action="NoteSelection" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<button action="NoteSelection" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="NoteSelection" displayName="Note Selection" inActionPanel="false" />
				<action className="LookupEdited" displayName="Lookup Edited" inActionPanel="false" />
			</actions>
			""";

	/**
	 * The agent grid fixture's view: Name's change handler sets Run Never's disabled state (enabled, while the fixture is
	 * not saved), an override unrelated to Run Human, which is shown only while Lock Rows is set and runs Note Selection, its only
	 * trigger, when changed.
	 */
	private static final String LIVE_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<setDisabled binding="runNever" disabled="persisted" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="lockRows" triState="false" />
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runHuman" triState="false" visible="rowsLocked">
							<onChangedHandlers>
								<server action="NoteSelection" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runNever" triState="false" />
					</item>
				</row>
				<row>
					<item>
						<spinner binding="selectedCount" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="NoteSelection" displayName="Note Selection" inActionPanel="false" />
			</actions>
			""";

	/** A conditions fixture row's view: Text disables Flag while the row is not saved. */
	private static final String ROW_SNAPSHOT_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="text">
							<onChangedHandlers>
								<setDisabled binding="flag" disabled="notPersisted" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="flag" triState="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
			</actions>
			""";

	/** A category's view: Name disables Taxable while the category is not saved; a list grid continues. */
	private static final String CATEGORY_SNAPSHOT_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<setDisabled binding="taxable" disabled="notPersisted" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="taxable" triState="false" />
					</item>
				</row>
			</form>
			<listGrid query="qAgentFixtureCategories" title="Categories" continueConversation="true" />
			<actions>
				<defaults />
			</actions>
			""";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;
	/** Whether Choice was last set to one, so that the next flip sets it to the other value. */
	private boolean choiceOne;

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
	 * The oracle's table, Show and Allow ticked: on each of the four attribute tabs, Event Target is flipped (Choice's
	 * toggles disable and hide it), then each handler an agent reaches runs, and leaves it enabled and shown, as it does
	 * in SmartClient: the text field's focus, change and blur, the lookup's pick and clear, the geometry map's and list
	 * membership's change, the data grid's select and remove, and the list grid's and tree grid's select. The lookup's
	 * Edit and New, and a data grid row zoomed into, are each zoomed out of, which the view's server answer follows: the
	 * record is wiped.
	 */
	@Test
	@SuppressWarnings("java:S5961") // the whole oracle table, each row checked
	void eachHandlerMatchesTheOracle() {
		LookupDescription description = LookupDescription.newInstance();
		description.setDescription("Picked " + System.nanoTime());
		String picked = AgentFixtures.commit(description).getBizId();
		ListAttributes attributes = ListAttributes.newInstance();
		attributes.setText("Listed " + System.nanoTime());
		String listed = AgentFixtures.commit(attributes).getBizId();
		ConditionsFixtureNode node = ConditionsFixtureNode.newInstance();
		node.setText("Node " + System.nanoTime());
		String noded = AgentFixtures.commit(node).getBizId();

		List<Executable> checks = new ArrayList<>();
		String conversation = client.conversation(CONDITIONS);
		Map<String, Object> opened = ok(client.observe(conversation));
		List<String> listGrids = gridNames(opened, LIST_GRID);
		List<String> treeGrids = gridNames(opened, TREE_GRID);
		checks.add(() -> assertEquals(TABS, listGrids.size(), listGrids.toString()));
		checks.add(() -> assertEquals(TABS, treeGrids.size(), treeGrids.toString()));
		for (int tab = 1; tab <= TABS; tab++) {
			String textField = "textField" + tab;
			String lookup = "lookupDescription" + tab;
			String geometryMap = "geometryMap" + tab;
			String membership = "listMembership" + tab;
			String dataGrid = "dataGrid" + tab;
			String listGrid = listGrids.get(tab - 1);
			String treeGrid = treeGrids.get(tab - 1);

			conversation = flip(checks, conversation);
			conversation = forced(checks, textField + " focus, change and blur", client.set(conversation, textField, "x"));
			conversation = flip(checks, conversation);
			conversation = forced(checks, lookup + " picked", client.set(conversation, lookup, picked));
			conversation = flip(checks, conversation);
			conversation = forced(checks, lookup + " cleared", client.set(conversation, lookup, null));
			conversation = flip(checks, conversation);
			conversation = forced(checks, geometryMap + " changed", client.set(conversation, geometryMap, WKT));
			conversation = flip(checks, conversation);
			conversation = forced(checks, membership + " changed",
									client.call(AgentToolNames.SET, args(conversation, AgentToolNames.BINDING_KEY, membership,
																		AgentToolNames.MEMBERS_KEY, List.of(picked))));

			// the lookup's Edit and New: zoomed into and out of, the view's answer wipes what the handlers did
			conversation = flip(checks, client.setOk(conversation, lookup, picked));
			conversation = wiped(checks, lookup + " edited", zoomOut(c(ok(zoomIn(conversation, lookup, null)))));
			conversation = flip(checks, conversation);
			String added = client.setOk(c(ok(add(conversation, lookup))), LookupDescription.descriptionPropertyName, "New " + tab);
			conversation = wiped(checks, lookup + " added", zoomOut(added));

			// a data grid's row: added in its zoom, and zoomed out of, then selected and removed
			conversation = flip(checks, conversation);
			Map<String, Object> grown = ok(zoomOut(c(ok(add(conversation, dataGrid)))));
			conversation = wiped(checks, dataGrid + " zoomed out", grown);
			String row = rowId(grown, dataGrid);
			conversation = flip(checks, conversation);
			conversation = forced(checks, dataGrid + " selected", select(conversation, dataGrid, row));
			conversation = flip(checks, conversation);
			conversation = forced(checks, listGrid + " selected", select(conversation, listGrid, listed));
			conversation = flip(checks, conversation);
			conversation = forced(checks, treeGrid + " selected", select(conversation, treeGrid, noded));
			conversation = flip(checks, conversation);
			conversation = forced(checks, dataGrid + " removed",
									client.call(AgentToolNames.REMOVE, args(conversation, AgentToolNames.BINDING_KEY, dataGrid, AgentToolNames.ROW_KEY, row)));
		}
		assertAll(checks);
	}

	/**
	 * The snapshot: a condition reads the bean as at the view's last server answer, not as it is now. Text is set (no
	 * handler), then Number, whose handler disables Event Target when Text is x: Text was empty at the last
	 * answer, so Event Target is enabled; once a rerender has answered with Text set, Number's handler disables it.
	 */
	@Test
	void aConditionReadsTheBeanAsAtTheLastAnswer() {
		String conversation = client.setOk(client.conversation(CONDITIONS), ConditionsFixture.textPropertyName, "x");
		Map<String, Object> before = ok(client.set(conversation, ConditionsFixture.numberPropertyName, Long.valueOf(3)));
		String answered = client.setOk(c(before), ConditionsFixture.showPropertyName, Boolean.TRUE);
		Map<String, Object> after = ok(client.set(answered, ConditionsFixture.numberPropertyName, Long.valueOf(4)));
		assertAll(() -> assertEquals(List.of(entry(TARGET, Boolean.FALSE, null)), before.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
					() -> assertEquals(Boolean.FALSE, field(before, TARGET).get(AgentToolNames.DISABLED_KEY)),
					() -> assertEquals(List.of(entry(TARGET, Boolean.TRUE, null)), after.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
					() -> assertEquals(Boolean.TRUE, field(after, TARGET).get(AgentToolNames.DISABLED_KEY)));
	}

	/**
	 * Choice's {@code toggleDisabled} and {@code toggleVisibility} each flip Event Target's current state: once
	 * disabled and hidden (left out of the observation, and refused to {@code set}), then enabled and shown again; a
	 * {@code setDisabled} and {@code setInvisible} after a toggle replace its state, and a toggle after them flips theirs.
	 */
	@Test
	void eachToggleFlipsItsTargetsCurrentState() {
		String conversation = client.conversation(CONDITIONS);
		Map<String, Object> one = ok(client.set(conversation, CHOICE, "one"));
		AgentAnswer hidden = client.set(c(one), TARGET, Boolean.TRUE);
		Map<String, Object> two = ok(client.set(c(one), CHOICE, "two"));
		Map<String, Object> toggled = ok(client.set(c(two), CHOICE, "one"));
		Map<String, Object> set = ok(client.set(c(toggled), "textField1", "x"));
		Map<String, Object> again = ok(client.set(c(set), CHOICE, "two"));
		assertAll(() -> assertEquals(List.of(entry(TARGET, Boolean.TRUE, Boolean.TRUE)), one.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
					() -> assertNull(field(one, TARGET), "hidden"),
					() -> assertRefused(hidden, "invisible"),
					() -> assertEquals(List.of(entry(TARGET, Boolean.FALSE, Boolean.FALSE)), two.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
					() -> assertEquals(Boolean.FALSE, field(two, TARGET).get(AgentToolNames.DISABLED_KEY)),
					() -> assertEquals(List.of(entry(TARGET, Boolean.FALSE, Boolean.FALSE)), set.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
					() -> assertEquals(List.of(entry(TARGET, Boolean.TRUE, Boolean.TRUE)), again.get(AgentToolNames.CLIENT_OVERRIDES_KEY)));
	}

	/**
	 * Each server answer to the view forgets what the client-only event actions did: a rerender, a server action, an
	 * inline grid's add (a server hit in SmartClient), and zooming out of a data grid's row (whose edited handlers run
	 * first, only to be forgotten).
	 */
	@Test
	void theConditionsFixturesAnswersForgetTheRecord() {
		List<Executable> checks = new ArrayList<>();
		String conversation = flip(checks, client.conversation(CONDITIONS));
		conversation = flip(checks, wiped(checks, "rerender", client.set(conversation, ConditionsFixture.showPropertyName, Boolean.TRUE)));
		conversation = flip(checks, wiped(checks, "action", client.action(conversation, "ConditionsAction1")));
		conversation = flip(checks, wiped(checks, "inline add", add(conversation, "inlineGrid1")));
		wiped(checks, "zoom out", zoomOut(c(ok(add(conversation, "dataGrid1")))));
		assertAll(checks);
	}

	/**
	 * A save, a select whose handler runs a server action, and zooming in each answer the view and forget the record:
	 * the zoom in is seen through the zoomed row's Remove, which goes back without an answer.
	 */
	@Test
	void aSaveASelectAndAZoomInForgetTheRecord() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, GRID_VIEW);
			String lockRows = AgentGridFixture.lockRowsPropertyName;
			String name = AgentGridFixture.namePropertyName;
			Map<String, Object> marked = ok(client.set(client.conversation(GRID_FIXTURE), name, "Saved"));
			Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(c(marked))));
			String conversation = c(saved);
			Map<String, Object> zoomed = ok(add(client.setOk(conversation, name, "Zoomed"), AgentGridFixture.rowsPropertyName));
			Map<String, Object> removed = ok(client.call(AgentToolNames.REMOVE, args(c(zoomed))));
			String row = c(ok(zoomOut(client.setOk(c(ok(add(conversation, AgentGridFixture.rowsPropertyName))), "name", "Row"))));
			Map<String, Object> grown = ok(client.observe(row));
			Map<String, Object> remarked = ok(client.set(row, name, "Selected"));
			Map<String, Object> selected = ok(select(c(remarked), AgentGridFixture.rowsPropertyName, rowId(grown, AgentGridFixture.rowsPropertyName)));
			assertAll(() -> assertEquals(List.of(entry(lockRows, Boolean.TRUE, null)), marked.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertFalse(saved.containsKey(AgentToolNames.CLIENT_OVERRIDES_KEY), "the save forgot it"),
						() -> assertNull(zoomed.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "the zoomed row has none"),
						() -> assertNull(removed.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "the zoom in forgot it"),
						() -> assertEquals(List.of(entry(lockRows, Boolean.TRUE, null)), remarked.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertNull(selected.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "the select's server action forgot it"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A zoomed row's record is its own: what its view's toggle did is not on the view below once the row's Remove goes
	 * back to it, which shows only the grid's removed handlers; a row zoomed into again starts with none, and zooming
	 * out of it clears the record below, with what the grid's edited handlers did.
	 */
	@Test
	void aZoomedRowsRecordDoesNotLeakToTheViewBelow() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, ConditionsFixtureRow.DOCUMENT_NAME, ROW_VIEW);
			String flag = ConditionsFixtureRow.flagPropertyName;
			String text = ConditionsFixtureRow.textPropertyName;
			String conversation = c(ok(client.set(client.conversation(CONDITIONS), CHOICE, "one")));
			Map<String, Object> zoomed = ok(add(conversation, "dataGrid1"));
			Map<String, Object> toggled = ok(client.set(c(zoomed), text, "t"));
			Map<String, Object> removed = ok(client.call(AgentToolNames.REMOVE, args(c(toggled))));
			Map<String, Object> again = ok(add(c(removed), "dataGrid1"));
			Map<String, Object> retoggled = ok(client.set(c(again), text, "u"));
			Map<String, Object> out = ok(zoomOut(c(retoggled)));
			assertAll(() -> assertNull(zoomed.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "nothing from below"),
						() -> assertEquals(List.of(entry(flag, Boolean.TRUE, null)), toggled.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertEquals(List.of(entry(TARGET, Boolean.FALSE, Boolean.FALSE)), removed.get(AgentToolNames.CLIENT_OVERRIDES_KEY),
											"only the removed handlers"),
						() -> assertNull(again.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "a new zoom starts with none"),
						() -> assertEquals(List.of(entry(flag, Boolean.TRUE, null)), retoggled.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertNull(out.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "the zoom out forgot it"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A list grid's record opened in the conversation is not an answer to the view below, which keeps its record; the
	 * record opened keeps its own while a second one, opened from it, is cancelled and the records below are read again;
	 * neither record shows on the other. {@code observe} with {@code changes} walks the listed record's graph too.
	 */
	@Test
	void aListedRecordKeepsItsRecordAcrossTheRereadBelow() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, GRID_VIEW);
			AgentFixtures.substituteView(c, KITCHEN_SINK, AgentFixtureCategory.DOCUMENT_NAME, CATEGORY_VIEW);
			String name = AgentGridFixture.namePropertyName;
			String categoryName = "Listed " + System.nanoTime();
			String listed = category(categoryName, AgentFixtureCategory.Kind.travel, true, true).getBizId();
			String conversation = c(ok(client.call(AgentToolNames.SAVE, args(client.setOk(client.conversation(GRID_FIXTURE), name, "Listing")))));
			// the same value: the handler runs, and the record stays without unsaved changes
			Map<String, Object> marked = ok(client.set(conversation, name, "Listing"));
			Map<String, Object> opened = ok(zoomIn(c(marked), CATEGORIES, listed));
			Map<String, Object> inner = ok(client.set(c(opened), AgentFixtureCategory.namePropertyName, categoryName));
			Map<String, Object> created = ok(add(c(inner), CATEGORIES));
			Map<String, Object> createdChanges = ok(client.call(AgentToolNames.OBSERVE, args(c(created), AgentToolNames.CHANGES_KEY, Boolean.TRUE)));
			ok(client.call(AgentToolNames.CANCEL, args(c(created))));
			Map<String, Object> back = ok(client.observe(conversation));
			ok(client.call(AgentToolNames.CANCEL, args(conversation)));
			Map<String, Object> below = ok(client.observe(conversation));

			Map<String, Object> lockRows = entry(AgentGridFixture.lockRowsPropertyName, Boolean.TRUE, null);
			Map<String, Object> taxable = entry(AgentFixtureCategory.taxablePropertyName, Boolean.TRUE, null);
			assertAll(() -> assertEquals(List.of(lockRows), marked.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertNull(opened.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "nothing from below"),
						() -> assertEquals(List.of(taxable), inner.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertTrue(String.valueOf(createdChanges.get(AgentToolNames.CHANGES_KEY))
												.contains("document=" + AgentFixtureCategory.DOCUMENT_NAME + ", bizId=" + createdChanges.get(Bean.DOCUMENT_ID) + ", created=true"),
											"the listed record's graph is walked: " + createdChanges),
						() -> assertNull(created.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "nothing from below"),
						() -> assertEquals(AgentFixtureCategory.DOCUMENT_NAME, back.get(AgentToolNames.DOCUMENT_KEY)),
						() -> assertEquals(listed, back.get(Bean.DOCUMENT_ID)),
						() -> assertEquals(List.of(taxable), back.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "kept across the re-read"),
						() -> assertEquals(GRID_FIXTURE, below.get(AgentToolNames.DOCUMENT_KEY)),
						() -> assertEquals(List.of(lockRows), below.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "kept, and nothing from above"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * An action that asks a question keeps nothing of its call, so the record is as before it while the question waits;
	 * the answer runs the action again, whose server answer forgets the record, as SmartClient's answer to the action
	 * the person confirmed would.
	 */
	@Test
	@SuppressWarnings("unchecked")
	void anAnsweredQuestionsReplayForgetsTheRecord() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		DialogsStaticSingleton.setDefault();
		WebContainer.setHttpServletRequestResponse(new MockHttpServletRequest("POST", "/mcp"), new MockHttpServletResponse());
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, DialogsFixture.DOCUMENT_NAME, DIALOGS_VIEW);
			String conversation = client.setOk(client.conversation(DialogsFixture.DOCUMENT_NAME), DialogsFixture.textPropertyName, "x");
			Map<String, Object> detail = assertRefused(client.action(conversation, "AskOnce"), AgentRefusal.QUESTION_PENDING);
			Map<String, Object> question = (Map<String, Object>) Objects.requireNonNull(detail.get(AgentRefusal.PENDING_QUESTION_KEY), detail.toString());
			Map<String, Object> waiting = ok(client.observe(conversation));
			Map<String, Object> answered = ok(client.answer(conversation, (String) question.get(AgentToolNames.ID_KEY), "OK"));
			List<Map<String, Object>> toggled = List.of(entry(DialogsFixture.actionTextPropertyName, Boolean.TRUE, null));
			assertAll(() -> assertEquals(toggled, waiting.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "the asking call kept nothing"),
						() -> assertEquals("Ask once answered OK", value(answered, DialogsFixture.outcomePropertyName)),
						() -> assertNull(answered.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "the replayed action's answer forgot it"));
		}
		finally {
			WebContainer.clear();
			DialogsStaticSingleton.set(new TestDialogs());
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A {@code toggleDisabled} or a {@code setDisabled} that enables a field its own condition disables lets the agent
	 * set it, and the save stores it, as SmartClient's server takes every client-only action's target whatever its own
	 * condition says ({@code ViewJSONManipulator}).
	 */
	@Test
	void anActionEnablesAFieldItsConditionDisablesForASet() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			List<Executable> checks = new ArrayList<>();
			enabledByTheBrowser(checks, TOGGLE_ENABLED_VIEW, "toggleDisabled");
			enabledByTheBrowser(checks, SET_ENABLED_VIEW, "setDisabled");
			assertAll(checks);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A {@code toggleVisibility} that shows a field its own condition hides puts it in the observation with its value,
	 * and lets the agent get and set it, as SmartClient's server sends and takes every client-only action's target
	 * whatever its own condition says ({@code ViewJSONManipulator}).
	 */
	@Test
	void anActionShowsAFieldItsConditionHidesForAGetAndASet() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, TOGGLE_SHOWN_VIEW);
			String lockRows = AgentGridFixture.lockRowsPropertyName;
			AgentGridFixture fixture = AgentGridFixture.newInstance();
			fixture.setName("Hidden " + System.nanoTime());
			fixture.setLockRows(Boolean.TRUE);
			String bizId = AgentFixtures.commit(fixture).getBizId();
			Map<String, Object> opened = ok(client.open(AgentConversationClient.open(KITCHEN_SINK, GRID_FIXTURE, bizId)));
			AgentAnswer before = client.get(c(opened), lockRows);
			Map<String, Object> shown = ok(client.set(c(opened), AgentGridFixture.namePropertyName, "Shown"));
			Map<String, Object> got = ok(client.get(c(shown), lockRows));
			Map<String, Object> set = ok(client.set(c(shown), lockRows, Boolean.FALSE));
			assertAll(() -> assertNull(field(opened, lockRows), "hidden by its condition"),
						() -> assertRefused(before, "invisible"),
						() -> assertEquals(List.of(entry(lockRows, null, Boolean.FALSE)), shown.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertEquals(Boolean.TRUE, value(shown, lockRows), "shown, with its value"),
						() -> assertEquals(Boolean.TRUE, got.get(AgentToolNames.VALUE_KEY)),
						() -> assertEquals(Boolean.FALSE, value(set, lockRows), "set"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A {@code setInvisible} that shows a field its own condition hides lets the agent see it, but not run its
	 * {@code <server>} change handler, which SmartClient's server refuses ({@code ActionAvailability} counts a handler
	 * only on a widget its own conditions show): the set is refused {@code actionNotOffered}, and neither the value nor
	 * the action's change is kept.
	 */
	@Test
	void aServerHandlerOfAFieldAnActionShowsDoesNotRun() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, SHOWN_HANDLER_VIEW);
			String runHuman = AgentGridFixture.runHumanPropertyName;
			String conversation = client.conversation(GRID_FIXTURE);
			AgentAnswer before = client.set(conversation, runHuman, Boolean.TRUE);
			Map<String, Object> shown = ok(client.set(conversation, AgentGridFixture.namePropertyName, "Shown"));
			AgentAnswer after = client.set(c(shown), runHuman, Boolean.TRUE);
			Map<String, Object> last = ok(client.observe(c(shown)));
			assertAll(() -> assertRefused(before, "invisible"),
						() -> assertEquals(List.of(entry(runHuman, null, Boolean.FALSE)), shown.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertRefused(after, AgentRefusal.ACTION_NOT_OFFERED),
						() -> assertEquals(List.of(entry(runHuman, null, Boolean.FALSE)), last.get(AgentToolNames.CLIENT_OVERRIDES_KEY),
											"no server answer"),
						() -> assertNull(value(last, runHuman), "the value is not kept"),
						() -> assertEquals(Integer.valueOf(0), value(last, AgentGridFixture.selectedCountPropertyName), "Note Selection did not run"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A {@code human} server handler on a widget only an override shows is refused before the person is asked, as
	 * SmartClient's server refuses the action before it applies anything: the person is never asked about a call the
	 * engine would then refuse, and Human Action does not run.
	 */
	@Test
	void aHumanHandlerOfAFieldAnActionShowsIsRefusedBeforeThePersonIsAsked() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, SHOWN_HUMAN_VIEW);
			String conversation = c(ok(client.set(client.conversation(GRID_FIXTURE), AgentGridFixture.namePropertyName, "Shown")));
			AgentAnswer set = client.set(conversation, AgentGridFixture.runHumanPropertyName, Boolean.TRUE);
			Map<String, Object> last = ok(client.observe(conversation));
			assertAll(() -> assertRefused(set, AgentRefusal.ACTION_NOT_OFFERED),
						() -> assertNull(set.confirmation(), "the person is not asked"),
						() -> assertEquals(Integer.valueOf(0), value(last, AgentGridFixture.humanCountPropertyName), "Human Action did not run"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A widget only an override shows, whose change handler runs an action the view also offers on a button and whose
	 * blur handler runs one it offers nowhere: the set is refused before either runs, so the offered action's
	 * application code does not run for a call that is then refused.
	 */
	@Test
	void anOfferedHandlerDoesNotRunBeforeAnUnofferedOneIsRefused() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, SHOWN_TWO_LISTS_VIEW);
			int[] noted = new int[1];
			AgentFixtures.substituteAction(GRID_FIXTURE, "NoteSelection", (ServerSideAction<Bean>) (bean, webContext) -> {
				noted[0]++;
				return new ServerSideActionResult<>(bean);
			});
			String conversation = c(ok(client.set(client.conversation(GRID_FIXTURE), AgentGridFixture.namePropertyName, "Shown")));
			AgentAnswer set = client.set(conversation, AgentGridFixture.runHumanPropertyName, Boolean.TRUE);
			assertAll(() -> assertRefused(set, AgentRefusal.ACTION_NOT_OFFERED),
						() -> assertEquals(0, noted[0], "Note Selection did not run"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * One {@code set} of Lock Rows and then Run Human, which Lock Rows shows by Run Human's own condition, runs Run
	 * Human's server handler, with or without an unrelated override in the record: the up-front check looks only at
	 * widgets an override shows, and the check as the action runs sees Run Human shown by the value set before it.
	 */
	@Test
	void aWidgetAnEarlierValueShowsRunsItsHandlerWhateverTheRecordHolds() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, LIVE_VIEW);
			List<Map<String, Object>> values = List.of(Map.of(AgentToolNames.BINDING_KEY, AgentGridFixture.lockRowsPropertyName, AgentToolNames.VALUE_KEY, Boolean.TRUE),
														Map.of(AgentToolNames.BINDING_KEY, AgentGridFixture.runHumanPropertyName, AgentToolNames.VALUE_KEY, Boolean.TRUE));
			AgentAnswer plain = client.call(AgentToolNames.SET, args(client.conversation(GRID_FIXTURE), AgentToolNames.VALUES_KEY, values));
			Map<String, Object> unrelated = ok(client.set(client.conversation(GRID_FIXTURE), AgentGridFixture.namePropertyName, "Unrelated"));
			AgentAnswer overridden = client.call(AgentToolNames.SET, args(c(unrelated), AgentToolNames.VALUES_KEY, values));
			assertAll(() -> assertEquals(Integer.valueOf(1), value(ok(plain), AgentGridFixture.selectedCountPropertyName), "no override"),
						() -> assertEquals(List.of(entry(AgentGridFixture.runNeverPropertyName, Boolean.FALSE, null)), unrelated.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertEquals(Integer.valueOf(1), value(ok(overridden), AgentGridFixture.selectedCountPropertyName), "an unrelated override"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A {@code setDisabled} that enables a field its own condition disables, on a widget the server shows, lets the
	 * agent set it and run its {@code <server>} change handler, as SmartClient's server takes the value and offers the
	 * handler of a visible widget, enabled or not ({@code ActionAvailability}).
	 */
	@Test
	void aServerHandlerOfAFieldAnActionEnablesRuns() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, ENABLED_HANDLER_VIEW);
			String runHuman = AgentGridFixture.runHumanPropertyName;
			String conversation = client.conversation(GRID_FIXTURE);
			AgentAnswer before = client.set(conversation, runHuman, Boolean.TRUE);
			Map<String, Object> enabled = ok(client.set(conversation, AgentGridFixture.namePropertyName, "Enabled"));
			Map<String, Object> ran = ok(client.set(c(enabled), runHuman, Boolean.TRUE));
			assertAll(() -> assertRefused(before, "disabled"),
						() -> assertEquals(List.of(entry(runHuman, Boolean.FALSE, null)), enabled.get(AgentToolNames.CLIENT_OVERRIDES_KEY)),
						() -> assertEquals(Boolean.TRUE, value(ran, runHuman)),
						() -> assertEquals(Integer.valueOf(1), value(ran, AgentGridFixture.selectedCountPropertyName), "Note Selection ran"),
						() -> assertNull(ran.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "its answer forgot the record"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A zoomed row's frame and a list grid's record opened in the conversation each take their view's conditions at the
	 * zoom in, which a {@code setDisabled} then reads: a new row is not saved, and the listed category is.
	 */
	@Test
	void aNewFramesActionsReadItsFirstAnswer() {
		ProvidedRepository original = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, KITCHEN_SINK, ConditionsFixtureRow.DOCUMENT_NAME, ROW_SNAPSHOT_VIEW);
			AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, GRID_VIEW);
			AgentFixtures.substituteView(c, KITCHEN_SINK, AgentFixtureCategory.DOCUMENT_NAME, CATEGORY_SNAPSHOT_VIEW);
			Map<String, Object> zoomed = ok(add(client.conversation(CONDITIONS), "dataGrid1"));
			AgentAnswer row = client.set(c(zoomed), ConditionsFixtureRow.textPropertyName, "t");
			String categoryName = "Snapshot " + System.nanoTime();
			String listed = category(categoryName, AgentFixtureCategory.Kind.travel, true, true).getBizId();
			String below = c(ok(client.call(AgentToolNames.SAVE, args(client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.namePropertyName, "Snapshot")))));
			Map<String, Object> opened = ok(zoomIn(below, CATEGORIES, listed));
			AgentAnswer category = client.set(c(opened), AgentFixtureCategory.namePropertyName, categoryName);
			assertAll(() -> assertEquals(List.of(entry(ConditionsFixtureRow.flagPropertyName, Boolean.TRUE, null)),
											ok(row).get(AgentToolNames.CLIENT_OVERRIDES_KEY), "a new row"),
						() -> assertEquals(List.of(entry(AgentFixtureCategory.taxablePropertyName, Boolean.FALSE, null)),
											ok(category).get(AgentToolNames.CLIENT_OVERRIDES_KEY), "a saved category"));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * Run Human's and Run Never's handlers each hold a {@code setDisabled} before their server action: Run Human is
	 * still held for the person, and once confirmed its server action's answer leaves Lock Rows as its own (enabled,
	 * though Lock Rows is set, which the {@code setDisabled} reads); Run Never is still refused, and runs nothing.
	 */
	@Test
	void aServerActionInAMixedListIsStillHeldOrRefused() {
		String conversation = client.setOk(client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.namePropertyName, "Mixed"),
											AgentGridFixture.lockRowsPropertyName, Boolean.TRUE);
		Map<String, Object> setArgs = args(conversation, AgentToolNames.BINDING_KEY, AgentGridFixture.runHumanPropertyName,
											AgentToolNames.VALUE_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.SET, setArgs);
		AgentConfirmation asked = held.confirmation();
		assertNotNull(asked, () -> held.code() + ": " + held.message());
		Map<String, Object> confirmed = ok(client.confirm(asked.id(), AgentToolNames.SET, setArgs));
		AgentAnswer never = client.set(c(confirmed), AgentGridFixture.runNeverPropertyName, Boolean.TRUE);
		Map<String, Object> last = ok(client.observe(c(confirmed)));
		assertAll(() -> assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED),
					() -> assertEquals(Integer.valueOf(1), value(confirmed, AgentGridFixture.humanCountPropertyName)),
					() -> assertNull(confirmed.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "the answer forgot the setDisabled"),
					() -> assertEquals(Boolean.FALSE, field(confirmed, AgentGridFixture.lockRowsPropertyName).get(AgentToolNames.DISABLED_KEY)),
					() -> assertRefused(never, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals(Integer.valueOf(0), value(last, AgentGridFixture.neverCountPropertyName)),
					() -> assertNull(last.get(AgentToolNames.CLIENT_OVERRIDES_KEY), "nothing ran"));
	}

	// harness

	/**
	 * Adds the checks that a view's client-only action enabling Lock Rows, which its own condition disables, enables it
	 * for the agent: refused before the action, then listed as enabled, set, and stored by the save.
	 *
	 * @param checks the checks to add to
	 * @param view the agent grid fixture's view
	 * @param action the action's name, for the messages
	 */
	private void enabledByTheBrowser(List<Executable> checks, String view, String action) {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, view);
		String lockRows = AgentGridFixture.lockRowsPropertyName;
		String conversation = client.conversation(GRID_FIXTURE);
		AgentAnswer before = client.set(conversation, lockRows, Boolean.TRUE);
		Map<String, Object> enabled = ok(client.set(conversation, AgentGridFixture.namePropertyName, "Enabled " + System.nanoTime()));
		Map<String, Object> set = ok(client.set(c(enabled), lockRows, Boolean.TRUE));
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(c(set))));
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		AgentGridFixture stored = persistence.retrieve(KITCHEN_SINK, GRID_FIXTURE, (String) saved.get(Bean.DOCUMENT_ID));
		checks.add(() -> assertRefused(before, "disabled"));
		checks.add(() -> assertEquals(List.of(entry(lockRows, Boolean.FALSE, null)), enabled.get(AgentToolNames.CLIENT_OVERRIDES_KEY), action));
		checks.add(() -> assertEquals(Boolean.FALSE, field(enabled, lockRows).get(AgentToolNames.DISABLED_KEY), action + ": enabled"));
		checks.add(() -> assertEquals(Boolean.TRUE, value(set, lockRows), action + ": set"));
		checks.add(() -> assertEquals(Boolean.TRUE, Objects.requireNonNull(stored, action).getLockRows(), action + ": stored"));
	}

	/**
	 * Flips Event Target with Choice's toggles, from enabled and shown (as every handler below leaves it, and as a server
	 * answer does) to disabled and hidden, and adds a check that it did.
	 *
	 * @return the conversation
	 */
	private String flip(List<Executable> checks, String conversation) {
		choiceOne = ! choiceOne;
		String choice = choiceOne ? "one" : "two";
		Map<String, Object> flipped = ok(client.set(conversation, CHOICE, choice));
		checks.add(() -> assertEquals(List.of(entry(TARGET, Boolean.TRUE, Boolean.TRUE)), flipped.get(AgentToolNames.CLIENT_OVERRIDES_KEY),
										"flipped by " + choice));
		return c(flipped);
	}

	/**
	 * Adds a check that a handler's call left Event Target enabled and shown, as the oracle's row says.
	 *
	 * @return the conversation
	 */
	private static String forced(List<Executable> checks, String handler, AgentAnswer answer) {
		Map<String, Object> result = ok(answer);
		checks.add(() -> assertEquals(List.of(entry(TARGET, Boolean.FALSE, Boolean.FALSE)), result.get(AgentToolNames.CLIENT_OVERRIDES_KEY), handler));
		return c(result);
	}

	/**
	 * Adds a check that a call's answer to the view forgot the record.
	 *
	 * @return the conversation
	 */
	private static String wiped(List<Executable> checks, String answer, AgentAnswer call) {
		return wiped(checks, answer, ok(call));
	}

	/**
	 * Adds a check that an observation, after an answer to the view, has no record.
	 *
	 * @return the conversation
	 */
	private static String wiped(List<Executable> checks, String answer, Map<String, Object> observation) {
		checks.add(() -> assertNull(observation.get(AgentToolNames.CLIENT_OVERRIDES_KEY), answer + " forgets the record"));
		return c(observation);
	}

	/** Builds a record entry as the observation lists it, leaving out a state the record does not hold. */
	private static Map<String, Object> entry(String binding, Boolean disabled, Boolean invisible) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.BINDING_KEY, binding);
		if (disabled != null) {
			result.put(AgentToolNames.DISABLED_KEY, disabled);
		}
		if (invisible != null) {
			result.put(AgentToolNames.INVISIBLE_KEY, invisible);
		}
		return result;
	}

	/** Adds a row through a grid or a lookup. */
	private AgentAnswer add(String conversation, String binding) {
		return client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, binding));
	}

	/** Zooms into a grid's row, or a lookup's record with no row. */
	private AgentAnswer zoomIn(String conversation, String binding, String row) {
		Map<String, Object> arguments = args(conversation, AgentToolNames.BINDING_KEY, binding);
		if (row != null) {
			arguments.put(AgentToolNames.ROW_KEY, row);
		}
		return client.call(AgentToolNames.ZOOM_IN, arguments);
	}

	/** Zooms out. */
	private AgentAnswer zoomOut(String conversation) {
		return client.call(AgentToolNames.ZOOM_OUT, args(conversation));
	}

	/** Selects a grid's row. */
	private AgentAnswer select(String conversation, String binding, String row) {
		return client.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, binding, AgentToolNames.ROW_KEY, row));
	}

	/** Returns the names of an observation's grids of a kind, in the view's order. */
	private static List<String> gridNames(Map<String, Object> observation, String kind) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> grid : list(observation, AgentToolNames.GRIDS_KEY)) {
			if (kind.equals(grid.get(AgentToolNames.KIND_KEY))) {
				result.add((String) grid.get(AgentToolNames.NAME_KEY));
			}
		}
		return result;
	}

	/** Returns the bizId of the first row of an observation's grid, which it must show. */
	private static String rowId(Map<String, Object> observation, String gridName) {
		for (Map<String, Object> grid : list(observation, AgentToolNames.GRIDS_KEY)) {
			if (gridName.equals(grid.get(AgentToolNames.NAME_KEY))) {
				return (String) Objects.requireNonNull(list(grid, AgentToolNames.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID));
			}
		}
		throw new AssertionError(gridName + " is not in " + observation);
	}
}
