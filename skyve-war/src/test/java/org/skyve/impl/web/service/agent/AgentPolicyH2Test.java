package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.function.Supplier;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.web.WebContext;

import modules.kitchensink.AgentGridFixture.actions.HumanAction;
import modules.kitchensink.AgentGridFixture.actions.NeverAction;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureItem;
import modules.kitchensink.domain.AgentFrameFixtureRow;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureLine;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent grid and frame fixtures through the policies of the actions an agent's call reaches: the question
 * a held action asks, titled from the record the action runs on and counting each run, including runs the call made
 * already; nothing of a held call run before the person consents, wherever it is held; an action tagged never refused
 * wherever a call reaches it, before any held one is asked about, and up front where it would strand the agent in a
 * zoom; a handler's action the user may not run refused before any question; a policy that cannot be read; a policy
 * checked again on the bean an earlier action left in place; a row view that does not offer Remove; and the policies
 * of metadata actions, read from their behaviour XML. The policies of a few actions are changed for a test by putting a Mockito spy of the
 * repository in place, which answers other instances for them, or views built in code.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentPolicyH2Test extends AbstractSkyveTest {
	private static final String GRID_FIXTURE = AgentGridFixture.DOCUMENT_NAME;
	private static final String FRAME_FIXTURE = AgentFrameFixture.DOCUMENT_NAME;
	private static final String NAME = AgentGridFixture.namePropertyName;
	private static final String ROWS = AgentGridFixture.rowsPropertyName;
	private static final String FRAME_ROWS = AgentFrameFixture.rowsPropertyName;
	private static final String CATEGORY = AgentGridFixture.categoryPropertyName;
	private static final String RUN_HUMAN = AgentGridFixture.runHumanPropertyName;
	private static final String RUN_NEVER = AgentGridFixture.runNeverPropertyName;
	private static final String HUMAN_COUNT = AgentGridFixture.humanCountPropertyName;
	private static final String HUMAN_ACTION = "HumanAction";
	private static final String NOTE_SELECTION = "NoteSelection";
	private static final String LOOKUP_EDITED = "LookupEdited";
	private static final String LOOKUP_ADDED = "LookupAdded";
	private static final String HUMAN_HANDLER = "HumanHandler";
	private static final String META_HUMAN = "MetaHuman";
	private static final String META_NEVER = "MetaNever";
	private static final String META_ALLOW = "MetaAllow";

	/**
	 * A view of the agent grid fixture built in code: Name, whose focus handler runs Human Action and whose change
	 * handler runs Never Action; Run Human, whose change handlers run Human Action and Lookup Added; Run Never, whose
	 * change handlers run Note Selection and Lookup Edited; and Human Count.
	 */
	private static final String HANDLERS_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onFocusHandlers>
								<server action="HumanAction" />
							</onFocusHandlers>
							<onChangedHandlers>
								<server action="NeverAction" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runHuman" triState="false">
							<onChangedHandlers>
								<server action="HumanAction" />
								<server action="LookupAdded" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runNever" triState="false">
							<onChangedHandlers>
								<server action="NoteSelection" />
								<server action="LookupEdited" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<textField binding="humanCount" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="HumanAction" displayName="Human Action" inActionPanel="false" />
				<action className="NeverAction" displayName="Never Action" inActionPanel="false" />
				<action className="NoteSelection" displayName="Note Selection" inActionPanel="false" />
				<action className="LookupEdited" displayName="Lookup Edited" inActionPanel="false" />
				<action className="LookupAdded" displayName="Lookup Added" inActionPanel="false" />
			</actions>
			""";

	/**
	 * A view of the agent grid fixture built in code where every handler list runs Lookup Added, then Human Action (or,
	 * for Run Never, Never Action): Name's change handlers, Category's edited and added handlers, and Rows' selected,
	 * edited (which a zoom out of a new row runs too) and removed handlers; with Human Action's button and Human Count.
	 */
	private static final String CONSENT_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<server action="LookupAdded" />
								<server action="HumanAction" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<checkBox binding="runNever" triState="false">
							<onChangedHandlers>
								<server action="LookupAdded" />
								<server action="NeverAction" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<lookupDescription binding="category" descriptionBinding="name" query="qAgentFixtureCategories">
							<onEditedHandlers>
								<server action="LookupAdded" />
								<server action="HumanAction" />
							</onEditedHandlers>
							<onAddedHandlers>
								<server action="LookupAdded" />
								<server action="HumanAction" />
							</onAddedHandlers>
						</lookupDescription>
					</item>
				</row>
				<row>
					<item>
						<button action="HumanAction" />
					</item>
				</row>
				<row>
					<item>
						<textField binding="humanCount" enabled="false" />
					</item>
				</row>
			</form>
			<dataGrid binding="rows" title="Rows" selectedIdBinding="selectedRowId">
				<boundColumn binding="name" />
				<onEditedHandlers>
					<server action="LookupAdded" />
					<server action="HumanAction" />
				</onEditedHandlers>
				<onRemovedHandlers>
					<server action="LookupAdded" />
					<server action="HumanAction" />
				</onRemovedHandlers>
				<onSelectedHandlers>
					<server action="LookupAdded" />
					<server action="HumanAction" />
				</onSelectedHandlers>
			</dataGrid>
			<actions>
				<defaults />
				<action className="HumanAction" displayName="Human Action" inActionPanel="false" />
				<action className="NeverAction" displayName="Never Action" inActionPanel="false" />
				<action className="LookupAdded" displayName="Lookup Added" inActionPanel="false" />
			</actions>
			""";

	/**
	 * The edit view of the agent grid fixture built in code: Lock Rows' change handlers run Human Action, then Lookup
	 * Edited, which here puts in place a fixture that is not yet created, whose create view ({@link #RECREATED_VIEW})
	 * follows; and Name, with no handlers.
	 */
	private static final String CREATED_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<checkBox binding="lockRows" triState="false">
							<onChangedHandlers>
								<server action="HumanAction" />
								<server action="LookupEdited" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<textField binding="name" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="HumanAction" displayName="Human Action" inActionPanel="false" />
				<action className="LookupEdited" displayName="Lookup Edited" inActionPanel="false" />
			</actions>
			""";

	/**
	 * The create view of the agent grid fixture built in code: Name's change handlers run Lookup Added, then Human
	 * Action; with Human Count.
	 */
	private static final String RECREATED_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<checkBox binding="lockRows" triState="false" />
					</item>
				</row>
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<server action="LookupAdded" />
								<server action="HumanAction" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<textField binding="humanCount" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="HumanAction" displayName="Human Action" inActionPanel="false" />
				<action className="LookupAdded" displayName="Lookup Added" inActionPanel="false" />
			</actions>
			""";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;
	private ProvidedRepository repository;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixtures' views, makes a client for an agent of a user with the kitchen sink's role, and puts a spy of
	 * the repository in place.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		repository = AgentFixtures.spyRepository();
	}

	/**
	 * Puts the repository back, and restores access control, the customer's agent roles and the test user on the
	 * persistence.
	 */
	@AfterEach
	void endAgentSession() {
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A held action's question is titled from the record the action runs on, as the conversation has it: a saved
	 * fixture renamed in the conversation is asked about by its new name, which is the name the confirmed action runs
	 * on.
	 */
	@Test
	void aHeldActionIsAskedAboutTheRecordItRunsOn() {
		AgentGridFixture stored = AgentGridFixture.newInstance();
		stored.setName("Stored");
		String saved = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, AgentFixtures.commit(stored).getBizId()))));
		String renamed = client.setOk(saved, NAME, "Renamed");
		Map<String, Object> actionArgs = args(renamed, AgentToolNames.NAME_KEY, HUMAN_ACTION);
		AgentAnswer held = client.call(AgentToolNames.ACTION, actionArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentToolNames.ACTION, actionArgs));

		assertAll(() -> assertEquals("Agent Grid Fixture: Renamed", confirmation(held).title()),
					() -> assertEquals("Renamed", value(ran, NAME)),
					() -> assertEquals(Integer.valueOf(1), value(ran, HUMAN_COUNT)));
	}

	/**
	 * A held set is asked about the record as the call leaves it: a saved fixture renamed by the call that also sets
	 * Run Human is asked about by the new name, the name the confirmed action runs on. A set whose later value is
	 * refused is refused, and the person is not asked about the Human Action an earlier value reaches.
	 */
	@Test
	void aHeldSetIsAskedAboutTheRecordAsTheCallLeavesIt() {
		AgentGridFixture stored = AgentGridFixture.newInstance();
		stored.setName("Stored title");
		String conversation = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, AgentFixtures.commit(stored).getBizId()))));
		Map<String, Object> setArgs = args(conversation, AgentToolNames.VALUES_KEY,
											List.of(Map.of(AgentToolNames.BINDING_KEY, NAME, AgentToolNames.VALUE_KEY, "Renamed in the call"),
													Map.of(AgentToolNames.BINDING_KEY, RUN_HUMAN, AgentToolNames.VALUE_KEY, Boolean.TRUE)));
		AgentAnswer held = client.call(AgentToolNames.SET, setArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentToolNames.SET, setArgs));
		AgentAnswer refused = client.call(AgentToolNames.SET, args(c(ran), AgentToolNames.VALUES_KEY,
															List.of(Map.of(AgentToolNames.BINDING_KEY, RUN_HUMAN, AgentToolNames.VALUE_KEY, Boolean.FALSE),
																	Map.of(AgentToolNames.BINDING_KEY, HUMAN_COUNT, AgentToolNames.VALUE_KEY, Integer.valueOf(9)))));

		assertAll(() -> assertEquals("Agent Grid Fixture: Renamed in the call", confirmation(held).title()),
					() -> assertEquals("Renamed in the call", value(ran, NAME)),
					() -> assertEquals(Integer.valueOf(1), value(ran, HUMAN_COUNT)),
					() -> assertNotEquals(AgentRefusal.HUMAN_CONFIRMATION_REQUIRED, refused.code(), refused.message()));
	}

	/**
	 * No application code of a held call runs before the person consents: Run Human's change handlers are Human Action,
	 * then Lookup Added, here an action that counts its runs and fails without Human Action's effect. The set is held
	 * before Lookup Added runs, whether it then fails validation or fails outright; once confirmed, it runs once, after
	 * Human Action.
	 */
	@Test
	void aHeldCallRunsNoHandlerBeforeThePersonConsents() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, HANDLERS_VIEW);
		int[] runs = new int[1];
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, follower(runs, () -> new ValidationException(new Message("Lookup Added runs after Human Action"))));
		String conversation = client.conversation(GRID_FIXTURE);
		Map<String, Object> setArgs = args(conversation, AgentToolNames.BINDING_KEY, RUN_HUMAN, AgentToolNames.VALUE_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.SET, setArgs);
		int beforeConsent = runs[0];
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentToolNames.SET, setArgs));
		int afterConsent = runs[0];
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, follower(runs, () -> new IllegalStateException("Lookup Added runs after Human Action")));
		AgentAnswer failing = client.call(AgentToolNames.SET, args(client.conversation(GRID_FIXTURE), AgentToolNames.BINDING_KEY, RUN_HUMAN, AgentToolNames.VALUE_KEY, Boolean.TRUE));

		assertAll(() -> assertEquals(0, beforeConsent, "nothing ran before the person consented"),
					() -> assertEquals(1, afterConsent),
					() -> assertEquals(Integer.valueOf(1), value(ran, HUMAN_COUNT)),
					() -> assertEquals("Run Human Action?", confirmation(failing).message()),
					() -> assertEquals(1, runs[0], "nor for the failing follower"));
	}

	/**
	 * A call that reaches Human Action three times asks the person once, saying so, and their confirmation runs it
	 * those three times.
	 */
	@Test
	void aHeldQuestionCountsTheRunsItsConfirmationCovers() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Thrice");
		Map<String, Object> item = Map.of(AgentToolNames.BINDING_KEY, RUN_HUMAN, AgentToolNames.VALUE_KEY, Boolean.TRUE);
		Map<String, Object> setArgs = args(conversation, AgentToolNames.VALUES_KEY, List.of(item, item, item));
		AgentAnswer held = client.call(AgentToolNames.SET, setArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentToolNames.SET, setArgs));

		assertAll(() -> assertEquals("Run Human Action (3 times)?", confirmation(held).message()),
					() -> assertEquals(Integer.valueOf(3), value(ran, HUMAN_COUNT)));
	}

	/**
	 * A call that reaches Never Action anywhere is refused as not for agents, and the person is never asked about the
	 * Human Action it reaches before: a set of Run Human then Run Never, and a set of Name, whose focus handler runs
	 * Human Action and whose change handler runs Never Action. Neither action runs.
	 */
	@Test
	void aNeverActionAnywhereInACallIsRefusedBeforeAnyQuestion() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Both");
		AgentAnswer both = client.call(AgentToolNames.SET, args(conversation, AgentToolNames.VALUES_KEY,
															List.of(Map.of(AgentToolNames.BINDING_KEY, RUN_HUMAN, AgentToolNames.VALUE_KEY, Boolean.TRUE),
																	Map.of(AgentToolNames.BINDING_KEY, RUN_NEVER, AgentToolNames.VALUE_KEY, Boolean.TRUE))));
		Map<String, Object> after = ok(client.observe(conversation));
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, HANDLERS_VIEW);
		AgentAnswer focused = client.set(client.conversation(GRID_FIXTURE), NAME, "Focused");

		assertAll(() -> assertRefused(both, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(focused, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals(Integer.valueOf(0), value(after, HUMAN_COUNT)),
					() -> assertEquals(Integer.valueOf(0), value(after, AgentGridFixture.neverCountPropertyName)));
	}

	/**
	 * A zoom whose zoom out would run an action tagged never is refused up front, as the agent could not leave it:
	 * with the frame fixture's Human Handler tagged never, a Rows row cannot be zoomed into or added (the observation
	 * says so) and Item cannot be edited or made new. With the grid fixture's Lookup Edited tagged never, zoomIn on
	 * Category zooms through the zoomIn widget instead of the lookup's Edit, so its zoom out runs nothing; with Lookup
	 * Added tagged never, the lookup's New is refused.
	 */
	@Test
	void aZoomThatCouldNotBeLeftIsRefusedUpFront() {
		String conversation = client.setOk(client.conversation(FRAME_FIXTURE), AgentFrameFixture.namePropertyName, "Stranded");
		String row = client.setOk(c(ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, FRAME_ROWS)))),
									AgentFrameFixtureRow.namePropertyName, "Row");
		String rowOut = c(confirmed(AgentToolNames.ZOOM_OUT, args(row)));
		String item = client.setOk(c(ok(client.call(AgentToolNames.ADD, args(rowOut, AgentToolNames.BINDING_KEY, AgentFrameFixture.itemPropertyName)))),
									AgentFrameFixtureItem.namePropertyName, "Item");
		String itemOut = c(confirmed(AgentToolNames.ZOOM_OUT, args(item)));
		AgentFixtures.substituteAction(FRAME_FIXTURE, HUMAN_HANDLER, new NeverAction());
		Map<String, Object> observed = ok(client.observe(itemOut));
		Map<String, Object> rows = grid(observed, FRAME_ROWS);
		String rowId = (String) list(rows, AgentToolNames.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID);
		AgentAnswer rowZoom = client.call(AgentToolNames.ZOOM_IN, args(itemOut, AgentToolNames.BINDING_KEY, FRAME_ROWS, AgentToolNames.ROW_KEY, rowId));
		AgentAnswer rowAdd = client.call(AgentToolNames.ADD, args(itemOut, AgentToolNames.BINDING_KEY, FRAME_ROWS));
		AgentAnswer itemZoom = client.call(AgentToolNames.ZOOM_IN, args(itemOut, AgentToolNames.BINDING_KEY, AgentFrameFixture.itemPropertyName));
		AgentAnswer itemAdd = client.call(AgentToolNames.ADD, args(itemOut, AgentToolNames.BINDING_KEY, AgentFrameFixture.itemPropertyName));

		String categoryId = category("Unstranded " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_EDITED, new NeverAction());
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, new NeverAction());
		String kind = client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.kindPropertyName, "Travel");
		String categorised = client.setOk(kind, CATEGORY, categoryId);
		Map<String, Object> categoryZoom = ok(client.call(AgentToolNames.ZOOM_IN, args(categorised, AgentToolNames.BINDING_KEY, CATEGORY)));
		Map<String, Object> categoryOut = ok(client.call(AgentToolNames.ZOOM_OUT, args(c(categoryZoom))));
		AgentAnswer categoryAdd = client.call(AgentToolNames.ADD, args(categorised, AgentToolNames.BINDING_KEY, CATEGORY));

		assertAll(() -> assertEquals(Boolean.FALSE, rows.get(AgentToolNames.CAN_ADD_KEY)),
					() -> assertEquals(Boolean.FALSE, list(rows, AgentToolNames.ROWS_KEY).get(0).get(AgentToolNames.CAN_ZOOM_KEY)),
					() -> assertRefused(rowZoom, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertTrue(Objects.requireNonNull(rowZoom.message()).contains(HUMAN_HANDLER), rowZoom.message()),
					() -> assertRefused(rowAdd, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(itemZoom, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(itemAdd, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals(categoryId, bizId(categoryZoom)),
					() -> assertEquals(Integer.valueOf(0), value(categoryOut, AgentGridFixture.lookupEditedCountPropertyName)),
					() -> assertRefused(categoryAdd, AgentRefusal.NOT_FOR_AGENTS));
	}

	/**
	 * A handler whose action class cannot be loaded is refused as unsupported, not run as an action with no policy:
	 * Rows' selected handler, Note Selection, whose class does not load here; and, on a view built in code, Run Human,
	 * whose change handlers are Human Action and Lookup Added, whose class does not load: the call is refused before
	 * the person is asked about Human Action.
	 */
	@Test
	void aHandlerWhosePolicyCannotBeReadIsRefused() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Unreadable");
		String row = client.setOk(c(ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, ROWS)))),
									AgentGridFixtureRow.namePropertyName, "Row");
		Map<String, Object> out = ok(client.call(AgentToolNames.ZOOM_OUT, args(row)));
		String rowId = (String) list(grid(out, ROWS), AgentToolNames.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID);
		AgentFixtures.unreadableAction(GRID_FIXTURE, NOTE_SELECTION);
		AgentAnswer selected = client.call(AgentToolNames.SELECT, args(c(out), AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, rowId));
		Map<String, Object> after = ok(client.observe(c(out)));
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, HANDLERS_VIEW);
		AgentFixtures.unreadableAction(GRID_FIXTURE, LOOKUP_ADDED);
		AgentAnswer human = client.set(client.conversation(GRID_FIXTURE), RUN_HUMAN, Boolean.TRUE);

		assertAll(() -> assertRefused(selected, AgentRefusal.UNSUPPORTED),
					() -> assertTrue(Objects.requireNonNull(selected.message()).contains(NOTE_SELECTION), selected.message()),
					() -> assertEquals(Integer.valueOf(0), value(after, AgentGridFixture.selectedCountPropertyName)),
					() -> assertRefused(human, AgentRefusal.UNSUPPORTED),
					() -> assertTrue(Objects.requireNonNull(human.message()).contains(LOOKUP_ADDED), human.message()));
	}

	/**
	 * A handler's policy is checked again as it runs, on the bean an earlier handler left in place: Run Never's change
	 * handlers are Note Selection, which here puts a frame fixture in place of the grid fixture, then Lookup Edited,
	 * untagged on the grid fixture. On the frame fixture, Lookup Edited tagged never is refused, and tagged human is
	 * held, asked about the frame fixture.
	 */
	@Test
	void aHandlerIsCheckedAgainOnTheBeanAnEarlierOneLeftInPlace() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, HANDLERS_VIEW);
		ServerSideAction<Bean> swap = (bean, webContext) -> {
			AgentFrameFixture swapped = AgentFrameFixture.newInstance();
			swapped.setName("Swapped");
			return new ServerSideActionResult<>(swapped);
		};
		AgentFixtures.substituteAction(GRID_FIXTURE, NOTE_SELECTION, swap);
		String conversation = client.conversation(GRID_FIXTURE);
		AgentFixtures.substituteAction(FRAME_FIXTURE, LOOKUP_EDITED, new NeverAction());
		AgentAnswer never = client.set(conversation, RUN_NEVER, Boolean.TRUE);
		AgentFixtures.substituteAction(FRAME_FIXTURE, LOOKUP_EDITED, new HumanAction());
		AgentAnswer human = client.set(conversation, RUN_NEVER, Boolean.TRUE);
		Map<String, Object> after = ok(client.observe(conversation));

		AgentConfirmation asked = confirmation(human);
		assertAll(() -> assertRefused(never, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals("Run Lookup Edited?", asked.message()),
					() -> assertEquals("Agent Frame Fixture: Swapped", asked.title()),
					() -> assertEquals(GRID_FIXTURE, after.get(AgentToolNames.DOCUMENT_KEY), "nothing was kept"));
	}

	/**
	 * A question names each action tagged human that the call runs: Run Human's change handlers run Human Action and
	 * Lookup Added, here tagged human too; the person's confirmation runs both.
	 */
	@Test
	void aHeldQuestionNamesEachActionTheCallRuns() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, HANDLERS_VIEW);
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, new HumanAction());
		String conversation = client.conversation(GRID_FIXTURE);
		Map<String, Object> setArgs = args(conversation, AgentToolNames.BINDING_KEY, RUN_HUMAN, AgentToolNames.VALUE_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.SET, setArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentToolNames.SET, setArgs));

		assertAll(() -> assertEquals("Run Human Action, Lookup Added?", confirmation(held).message()),
					() -> assertEquals(Integer.valueOf(2), value(ran, HUMAN_COUNT)));
	}

	/**
	 * A row zoomed into through Rows cannot be removed there when its view offers no Remove: the observation does not
	 * list it, and remove is refused as not offered.
	 */
	@Test
	void aZoomedRemoveTheRowsViewDoesNotOfferIsRefused() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "No remove");
		AgentFixtures.substituteView(c, KITCHEN_SINK, AgentGridFixtureRow.DOCUMENT_NAME, """
				<form>
					<column />
					<row>
						<item>
							<textField binding="name" />
						</item>
					</row>
				</form>
				<actions>
					<zoomOut />
				</actions>
				""");
		Map<String, Object> zoomed = ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, ROWS)));
		AgentAnswer removed = client.call(AgentToolNames.REMOVE, args(c(zoomed)));

		assertAll(() -> assertFalse(AgentConversationClient.actions(zoomed).contains("Remove"), AgentConversationClient.actions(zoomed).toString()),
					() -> assertRefused(removed, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertEquals("Remove is not offered by the view", removed.message()));
	}

	/**
	 * Nothing of a held call runs before the person consents, wherever it is held: every handler list of a view built in
	 * code runs Lookup Added, here an action that counts its runs, before Human Action, here counting its runs too. A
	 * set, a row's and a lookup's zoom out (added and edited), a select, a zoomed-in and a row's remove, and the button
	 * are each held with no run, and each runs once confirmed. Run Never's Lookup Added does not run either before Never
	 * Action is refused.
	 */
	@Test
	void aHeldCallRunsNoHandlerOrActionBeforeConsentWhereverItIsHeld() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, CONSENT_VIEW);
		int[] runs = new int[1];
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, counter(runs));
		AgentFixtures.substituteAction(GRID_FIXTURE, HUMAN_ACTION, countingHuman(runs));
		List<String> counts = new ArrayList<>();
		String set = consented("set", AgentToolNames.SET, args(client.conversation(GRID_FIXTURE), AgentToolNames.BINDING_KEY, NAME, AgentToolNames.VALUE_KEY, "Named"), runs, counts);
		String rowAdded = consented("row added", AgentToolNames.ZOOM_OUT, args(addRow(set, "First")), runs, counts);
		String rowId = rowId(rowAdded, 0);
		String rowEdited = consented("row edited", AgentToolNames.ZOOM_OUT, args(zoomInRow(rowAdded, rowId)), runs, counts);
		String selected = consented("select", AgentToolNames.SELECT, args(rowEdited, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, rowId), runs, counts);
		String zoomedRemove = consented("zoomed remove", AgentToolNames.REMOVE, args(zoomInRow(selected, rowId)), runs, counts);
		String secondAdded = consented("second row added", AgentToolNames.ZOOM_OUT, args(addRow(zoomedRemove, "Second")), runs, counts);
		String removed = consented("row remove", AgentToolNames.REMOVE, args(secondAdded, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, rowId(secondAdded, 0)), runs, counts);
		String newCategory = client.setOk(c(ok(client.call(AgentToolNames.ADD, args(removed, AgentToolNames.BINDING_KEY, CATEGORY)))),
											AgentFixtureCategory.namePropertyName, "New category");
		String lookupAdded = consented("lookup added", AgentToolNames.ZOOM_OUT, args(newCategory), runs, counts);
		String inCategory = c(ok(client.call(AgentToolNames.ZOOM_IN, args(lookupAdded, AgentToolNames.BINDING_KEY, CATEGORY))));
		String lookupEdited = consented("lookup edited", AgentToolNames.ZOOM_OUT, args(inCategory), runs, counts);
		String button = consented("button", AgentToolNames.ACTION, args(lookupEdited, AgentToolNames.NAME_KEY, HUMAN_ACTION), runs, counts);
		int beforeNever = runs[0];
		AgentAnswer never = client.set(button, RUN_NEVER, Boolean.TRUE);
		int afterNever = runs[0];

		assertAll(() -> assertEquals(List.of("set: 0 before consent, 2 after",
												"row added: 0 before consent, 2 after",
												"row edited: 0 before consent, 2 after",
												"select: 0 before consent, 2 after",
												"zoomed remove: 0 before consent, 2 after",
												"second row added: 0 before consent, 2 after",
												"row remove: 0 before consent, 2 after",
												"lookup added: 0 before consent, 2 after",
												"lookup edited: 0 before consent, 2 after",
												"button: 0 before consent, 1 after"),
											counts),
					() -> assertRefused(never, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals(beforeNever, afterNever, "nothing ran before Never Action was refused"));
	}

	/**
	 * A run of Human Action the call has made already is counted when a later handler list lists it again: Lock Rows
	 * runs Human Action, then puts in place a fixture not yet created, whose create view gives Name handlers the edit
	 * view does not, so the set of both is asked about one run. Its confirmed replay runs Lock Rows' handlers, then is held
	 * again before Name's handlers, for two runs, before Lookup Added runs; and that confirmation runs both.
	 */
	@Test
	void aRunTheCallMadeAlreadyIsCountedWhenItsActionIsListedAgain() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, ViewType.edit.toString(), CREATED_VIEW);
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, ViewType.create.toString(), RECREATED_VIEW);
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_EDITED, AgentPolicyH2Test::notCreated);
		int[] followed = new int[1];
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, counter(followed));
		Map<String, Object> setArgs = args(client.conversation(GRID_FIXTURE), AgentToolNames.VALUES_KEY,
											List.of(Map.of(AgentToolNames.BINDING_KEY, AgentGridFixture.lockRowsPropertyName, AgentToolNames.VALUE_KEY, Boolean.TRUE),
													Map.of(AgentToolNames.BINDING_KEY, NAME, AgentToolNames.VALUE_KEY, "Recreated")));
		AgentAnswer once = client.call(AgentToolNames.SET, setArgs);
		AgentAnswer twice = client.confirm(confirmation(once).id(), AgentToolNames.SET, setArgs);
		int followedWhenAsked = followed[0];
		Map<String, Object> ran = ok(client.confirm(confirmation(twice).id(), AgentToolNames.SET, setArgs));

		assertAll(() -> assertEquals("Run Human Action?", confirmation(once).message()),
					() -> assertEquals("Run Human Action (2 times)?", confirmation(twice).message()),
					() -> assertEquals(0, followedWhenAsked, "Lookup Added waits for the second question"),
					() -> assertEquals(1, followed[0]),
					() -> assertEquals(Integer.valueOf(2), value(ran, HUMAN_COUNT)),
					() -> assertEquals("Recreated", value(ran, NAME)));
	}

	/**
	 * A handler's action the user may not run refuses the call for security before the person is asked about it: a
	 * user who may change the fixture but run none of its actions sets Run Human, whose change handler runs Human
	 * Action.
	 */
	@Test
	void aHandlersActionTheUserMayNotRunIsRefusedBeforeAnyQuestion() {
		AgentConversationClient limited = new AgentConversationClient(u, agentUser(AGENT_USER));
		User user = limited.principal().user();
		AgentFixtures.permit(user, GRID_FIXTURE, DocumentPermission.CRUDD);
		AgentFixtures.permit(user, AgentGridFixtureRow.DOCUMENT_NAME, DocumentPermission.CRUDD);
		AgentFixtures.permit(user, AgentGridFixtureLine.DOCUMENT_NAME, DocumentPermission.CRUDD);
		AgentFixtures.permit(user, AgentFixtureCategory.DOCUMENT_NAME, DocumentPermission.CRUDD);
		AgentAnswer refused = limited.set(limited.conversation(GRID_FIXTURE), RUN_HUMAN, Boolean.TRUE);

		assertAll(() -> assertRefused(refused, AgentRefusal.SECURITY),
					() -> assertNull(refused.confirmation(), "the person is not asked"));
	}

	/**
	 * A human action the user may not run is refused for security before the person is asked about it: a user who may
	 * change the fixture but run none of its actions presses Human Action's button, which the observation does not list
	 * for them (as the browsers show no button), and nothing is held or run.
	 */
	@Test
	void aHumanActionTheUserMayNotRunIsRefusedBeforeAnyQuestion() {
		AgentConversationClient limited = new AgentConversationClient(u, agentUser(AGENT_USER));
		User user = limited.principal().user();
		AgentFixtures.permit(user, GRID_FIXTURE, DocumentPermission.CRUDD);
		AgentFixtures.permit(user, AgentGridFixtureRow.DOCUMENT_NAME, DocumentPermission.CRUDD);
		AgentFixtures.permit(user, AgentGridFixtureLine.DOCUMENT_NAME, DocumentPermission.CRUDD);
		AgentFixtures.permit(user, AgentFixtureCategory.DOCUMENT_NAME, DocumentPermission.CRUDD);
		String conversation = limited.conversation(GRID_FIXTURE);
		Map<String, Object> observed = ok(limited.observe(conversation));
		AgentAnswer refused = limited.action(conversation, HUMAN_ACTION);
		Map<String, Object> after = ok(limited.observe(conversation));

		assertAll(() -> assertFalse(AgentConversationClient.actions(observed).contains(HUMAN_ACTION), AgentConversationClient.actions(observed).toString()),
					() -> assertRefused(refused, AgentRefusal.SECURITY),
					() -> assertNull(refused.confirmation(), "the person is not asked"),
					() -> assertEquals(Integer.valueOf(0), value(after, HUMAN_COUNT)));
	}

	/**
	 * A metadata action's policy is read from its behaviour XML, as a Java action's is from its class: Meta Never,
	 * which declares never, is refused as not for agents from its button and from Run Meta Never's change handler, and
	 * does not run; the observation lists it as never.
	 */
	@Test
	void aMetaDataNeverActionIsRefusedOnAButtonAndInAHandler() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Meta never");
		AgentAnswer button = client.action(conversation, META_NEVER);
		AgentAnswer handler = client.set(conversation, AgentGridFixture.runMetaNeverPropertyName, Boolean.TRUE);
		Map<String, Object> after = ok(client.observe(conversation));

		assertAll(() -> assertRefused(button, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertRefused(handler, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals(Integer.valueOf(0), value(after, AgentGridFixture.neverCountPropertyName)),
					() -> assertNull(value(after, AgentGridFixture.runMetaNeverPropertyName), "the refused set is not kept"),
					() -> assertEquals("never", AgentConversationClient.action(after, META_NEVER).get(AgentToolNames.POLICY_KEY)));
	}

	/**
	 * Meta Human, a metadata action that declares human, is held: the person is asked, nothing runs before they
	 * consent, and it runs once confirmed. Meta Allow, which declares no policy, runs as allow. The observation lists
	 * Meta Human as human and Meta Allow with no policy.
	 */
	@Test
	void aMetaDataHumanActionIsHeldAndAnUntaggedOneRunsAsAllow() {
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Meta human");
		Map<String, Object> actionArgs = args(conversation, AgentToolNames.NAME_KEY, META_HUMAN);
		AgentAnswer held = client.call(AgentToolNames.ACTION, actionArgs);
		Map<String, Object> whileAsked = ok(client.observe(conversation));
		AgentConfirmation asked = confirmation(held);
		Map<String, Object> ran = ok(client.confirm(asked.id(), AgentToolNames.ACTION, actionArgs));
		Map<String, Object> allowed = ok(client.action(c(ran), META_ALLOW));

		assertAll(() -> assertEquals("Run Meta Human?", asked.message()),
					() -> assertEquals(Integer.valueOf(0), value(whileAsked, HUMAN_COUNT), "nothing ran before the person consented"),
					() -> assertEquals(Integer.valueOf(1), value(ran, HUMAN_COUNT)),
					() -> assertEquals(Integer.valueOf(1), value(allowed, AgentGridFixture.allowCountPropertyName)),
					() -> assertEquals("human", AgentConversationClient.action(allowed, META_HUMAN).get(AgentToolNames.POLICY_KEY)),
					() -> assertFalse(AgentConversationClient.action(allowed, META_ALLOW).containsKey(AgentToolNames.POLICY_KEY), "allow"));
	}

	// harness

	/**
	 * An action that counts its runs, and fails with the given exception when Human Action has not run before it.
	 */
	private static ServerSideAction<Bean> follower(int[] runs, Supplier<RuntimeException> failure) {
		return (bean, webContext) -> {
			runs[0]++;
			if (((AgentGridFixture) bean).getHumanCount().intValue() == 0) {
				throw failure.get();
			}
			return new ServerSideActionResult<>(bean);
		};
	}

	/** An action that counts its runs. */
	private static ServerSideAction<Bean> counter(int[] runs) {
		return (bean, webContext) -> {
			runs[0]++;
			return new ServerSideActionResult<>(bean);
		};
	}

	/**
	 * An action that puts in place a fixture with the bean's Lock Rows and Human Count that is not yet created, so that
	 * its create view is shown.
	 */
	private static ServerSideActionResult<Bean> notCreated(Bean bean, @SuppressWarnings("unused") WebContext webContext) {
		AgentGridFixture fixture = (AgentGridFixture) bean;
		AgentGridFixture result = new AgentGridFixture() {
			private static final long serialVersionUID = 1L;

			@Override
			public boolean isCreated() {
				return false;
			}
		};
		result.setLockRows(fixture.getLockRows());
		result.setHumanCount(fixture.getHumanCount());
		return new ServerSideActionResult<>(result);
	}

	/** Human Action, tagged human as its class is, that counts its runs too. */
	private static HumanAction countingHuman(int[] runs) {
		return new HumanAction() {
			@Override
			public ServerSideActionResult<AgentGridFixture> execute(AgentGridFixture bean, WebContext webContext) {
				runs[0]++;
				return super.execute(bean, webContext);
			}
		};
	}

	/**
	 * Calls a tool that the person is asked about, then confirms it, noting how many counted runs there were before the
	 * person consented and after; returns the replay's conversation.
	 */
	private String consented(String label, String tool, Map<String, Object> arguments, int[] runs, List<String> counts) {
		int start = runs[0];
		AgentAnswer held = client.call(tool, arguments);
		int before = runs[0] - start;
		String result = c(ok(client.confirm(confirmation(held).id(), tool, arguments)));
		counts.add(label + ": " + before + " before consent, " + (runs[0] - start) + " after");
		return result;
	}

	/** Adds a row to Rows and names it, returning the conversation, zoomed into the row. */
	private String addRow(String conversation, String name) {
		return client.setOk(c(ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, ROWS)))), AgentGridFixtureRow.namePropertyName, name);
	}

	/** Zooms into a row of Rows, returning the conversation. */
	private String zoomInRow(String conversation, String rowId) {
		return c(ok(client.call(AgentToolNames.ZOOM_IN, args(conversation, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, rowId))));
	}

	/** Returns the bizId of a row of Rows as the conversation is observed. */
	private String rowId(String conversation, int index) {
		return (String) list(grid(ok(client.observe(conversation)), ROWS), AgentToolNames.ROWS_KEY).get(index).get(Bean.DOCUMENT_ID);
	}

	/** Calls a tool that a human handler holds, and confirms it as the person, returning the replay's observation. */
	private Map<String, Object> confirmed(String tool, Map<String, Object> arguments) {
		return ok(client.confirm(confirmation(client.call(tool, arguments)).id(), tool, arguments));
	}

	/** Returns the person's confirmation a held call asks for. */
	private static AgentConfirmation confirmation(AgentAnswer held) {
		assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED);
		return Objects.requireNonNull(held.confirmation(), "the person is asked");
	}

	/** Returns an observation's grid by name, which it must show. */
	private static Map<String, Object> grid(Map<String, Object> observation, String name) {
		for (Map<String, Object> grid : list(observation, AgentToolNames.GRIDS_KEY)) {
			if (name.equals(grid.get(AgentToolNames.NAME_KEY))) {
				return grid;
			}
		}
		throw new AssertionError(name + " is not in " + observation);
	}
}
