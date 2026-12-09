package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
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

import modules.kitchensink.AgentGridFixture.actions.HumanAction;
import modules.kitchensink.AgentGridFixture.actions.NeverAction;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureItem;
import modules.kitchensink.domain.AgentFrameFixtureRow;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent grid and frame fixtures through the policies of the actions an agent's call reaches: the question
 * a held action asks, titled from the record the action runs on and counting each run; an action tagged never refused
 * wherever a call reaches it, before any held one is asked about, and up front where it would strand the agent in a
 * zoom; a policy that cannot be read; a policy checked again on the bean an earlier action left in place; and a row
 * view that does not offer Remove. The policies of a few actions are changed for a test by putting a Mockito spy of the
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
		Map<String, Object> actionArgs = args(renamed, AgentTools.NAME_KEY, HUMAN_ACTION);
		AgentAnswer held = client.call(AgentTools.ACTION, actionArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentTools.ACTION, actionArgs));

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
		Map<String, Object> setArgs = args(conversation, AgentTools.VALUES_KEY,
											List.of(Map.of(AgentTools.BINDING_KEY, NAME, AgentTools.VALUE_KEY, "Renamed in the call"),
													Map.of(AgentTools.BINDING_KEY, RUN_HUMAN, AgentTools.VALUE_KEY, Boolean.TRUE)));
		AgentAnswer held = client.call(AgentTools.SET, setArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentTools.SET, setArgs));
		AgentAnswer refused = client.call(AgentTools.SET, args(c(ran), AgentTools.VALUES_KEY,
															List.of(Map.of(AgentTools.BINDING_KEY, RUN_HUMAN, AgentTools.VALUE_KEY, Boolean.FALSE),
																	Map.of(AgentTools.BINDING_KEY, HUMAN_COUNT, AgentTools.VALUE_KEY, Integer.valueOf(9)))));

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
		Map<String, Object> setArgs = args(conversation, AgentTools.BINDING_KEY, RUN_HUMAN, AgentTools.VALUE_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentTools.SET, setArgs);
		int beforeConsent = runs[0];
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentTools.SET, setArgs));
		int afterConsent = runs[0];
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, follower(runs, () -> new IllegalStateException("Lookup Added runs after Human Action")));
		AgentAnswer failing = client.call(AgentTools.SET, args(client.conversation(GRID_FIXTURE), AgentTools.BINDING_KEY, RUN_HUMAN, AgentTools.VALUE_KEY, Boolean.TRUE));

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
		Map<String, Object> item = Map.of(AgentTools.BINDING_KEY, RUN_HUMAN, AgentTools.VALUE_KEY, Boolean.TRUE);
		Map<String, Object> setArgs = args(conversation, AgentTools.VALUES_KEY, List.of(item, item, item));
		AgentAnswer held = client.call(AgentTools.SET, setArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentTools.SET, setArgs));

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
		AgentAnswer both = client.call(AgentTools.SET, args(conversation, AgentTools.VALUES_KEY,
															List.of(Map.of(AgentTools.BINDING_KEY, RUN_HUMAN, AgentTools.VALUE_KEY, Boolean.TRUE),
																	Map.of(AgentTools.BINDING_KEY, RUN_NEVER, AgentTools.VALUE_KEY, Boolean.TRUE))));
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
		String row = client.setOk(c(ok(client.call(AgentTools.ADD, args(conversation, AgentTools.BINDING_KEY, FRAME_ROWS)))),
									AgentFrameFixtureRow.namePropertyName, "Row");
		String rowOut = c(confirmed(AgentTools.ZOOM_OUT, args(row)));
		String item = client.setOk(c(ok(client.call(AgentTools.ADD, args(rowOut, AgentTools.BINDING_KEY, AgentFrameFixture.itemPropertyName)))),
									AgentFrameFixtureItem.namePropertyName, "Item");
		String itemOut = c(confirmed(AgentTools.ZOOM_OUT, args(item)));
		AgentFixtures.substituteAction(FRAME_FIXTURE, HUMAN_HANDLER, new NeverAction());
		Map<String, Object> observed = ok(client.observe(itemOut));
		Map<String, Object> rows = grid(observed, FRAME_ROWS);
		String rowId = (String) list(rows, AgentTools.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID);
		AgentAnswer rowZoom = client.call(AgentTools.ZOOM_IN, args(itemOut, AgentTools.BINDING_KEY, FRAME_ROWS, AgentTools.ROW_KEY, rowId));
		AgentAnswer rowAdd = client.call(AgentTools.ADD, args(itemOut, AgentTools.BINDING_KEY, FRAME_ROWS));
		AgentAnswer itemZoom = client.call(AgentTools.ZOOM_IN, args(itemOut, AgentTools.BINDING_KEY, AgentFrameFixture.itemPropertyName));
		AgentAnswer itemAdd = client.call(AgentTools.ADD, args(itemOut, AgentTools.BINDING_KEY, AgentFrameFixture.itemPropertyName));

		String categoryId = category("Unstranded " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_EDITED, new NeverAction());
		AgentFixtures.substituteAction(GRID_FIXTURE, LOOKUP_ADDED, new NeverAction());
		String kind = client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.kindPropertyName, "Travel");
		String categorised = client.setOk(kind, CATEGORY, categoryId);
		Map<String, Object> categoryZoom = ok(client.call(AgentTools.ZOOM_IN, args(categorised, AgentTools.BINDING_KEY, CATEGORY)));
		Map<String, Object> categoryOut = ok(client.call(AgentTools.ZOOM_OUT, args(c(categoryZoom))));
		AgentAnswer categoryAdd = client.call(AgentTools.ADD, args(categorised, AgentTools.BINDING_KEY, CATEGORY));

		assertAll(() -> assertEquals(Boolean.FALSE, rows.get(AgentTools.CAN_ADD_KEY)),
					() -> assertEquals(Boolean.FALSE, list(rows, AgentTools.ROWS_KEY).get(0).get(AgentTools.CAN_ZOOM_KEY)),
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
		String row = client.setOk(c(ok(client.call(AgentTools.ADD, args(conversation, AgentTools.BINDING_KEY, ROWS)))),
									AgentGridFixtureRow.namePropertyName, "Row");
		Map<String, Object> out = ok(client.call(AgentTools.ZOOM_OUT, args(row)));
		String rowId = (String) list(grid(out, ROWS), AgentTools.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID);
		AgentFixtures.unreadableAction(GRID_FIXTURE, NOTE_SELECTION);
		AgentAnswer selected = client.call(AgentTools.SELECT, args(c(out), AgentTools.BINDING_KEY, ROWS, AgentTools.ROW_KEY, rowId));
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
					() -> assertEquals(GRID_FIXTURE, after.get(AgentTools.DOCUMENT_KEY), "nothing was kept"));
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
		Map<String, Object> setArgs = args(conversation, AgentTools.BINDING_KEY, RUN_HUMAN, AgentTools.VALUE_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentTools.SET, setArgs);
		Map<String, Object> ran = ok(client.confirm(confirmation(held).id(), AgentTools.SET, setArgs));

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
		Map<String, Object> zoomed = ok(client.call(AgentTools.ADD, args(conversation, AgentTools.BINDING_KEY, ROWS)));
		AgentAnswer removed = client.call(AgentTools.REMOVE, args(c(zoomed)));

		assertAll(() -> assertFalse(AgentConversationClient.actions(zoomed).contains("Remove"), AgentConversationClient.actions(zoomed).toString()),
					() -> assertRefused(removed, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertEquals("Remove is not offered by the view", removed.message()));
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
		for (Map<String, Object> grid : list(observation, AgentTools.GRIDS_KEY)) {
			if (name.equals(grid.get(AgentTools.NAME_KEY))) {
				return grid;
			}
		}
		throw new AssertionError(name + " is not in " + observation);
	}
}
