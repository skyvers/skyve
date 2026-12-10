package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.domain.Bean;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;

import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureItem;
import modules.kitchensink.domain.AgentFrameFixtureNote;
import modules.kitchensink.domain.AgentFrameFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent frame fixture's edit view as an agent with a {@code write} token: the human handlers that run as a
 * frame closes (a data grid row's edited and removed handlers, a lookup's added and edited handlers) asked of the
 * person about the record below the frame, as the conversation has it; bizlets that replace the bean in a frame,
 * followed by every frame; and a list grid's new record taking the grid's new parameters.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentFrameH2Test extends AbstractSkyveTest {
	private static final String FRAME_FIXTURE = AgentFrameFixture.DOCUMENT_NAME;
	private static final String ROWS = AgentFrameFixture.rowsPropertyName;
	private static final String ITEM = AgentFrameFixture.itemPropertyName;
	private static final String NAME = AgentFrameFixture.namePropertyName;
	private static final String NOTES = "qAgentFrameFixtureNotes";
	private static final String COPY_COUNT = AgentFrameFixture.copyCountPropertyName;
	private static final String HUMAN_COUNT = AgentFrameFixture.humanCountPropertyName;
	private static final String TITLE = "Agent Frame Fixture: Renamed";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixture's view, and makes a client for an agent of a user with the kitchen sink's role.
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
	 * Human Handler runs from Rows' edited and removed handlers and Item's added and edited handlers, so each is held
	 * as the frame closes: zooming out of a new row, removing a row from inside its zoom, and zooming out of a new and
	 * an edited item. Each question is about the fixture the handlers run on, titled as the conversation has it
	 * (Renamed, though it is stored as Stored), never about the row or item zoomed into; each runs once the person
	 * confirms.
	 */
	@Test
	@SuppressWarnings("java:S5961") // four holds, each checked
	void aHandlerHeldAsAFrameClosesIsAskedAboutTheRecordBelow() {
		String saved = c(ok(client.call(AgentToolNames.SAVE, args(client.setOk(client.conversation(FRAME_FIXTURE), NAME, "Stored")))));
		String renamed = client.setOk(saved, NAME, "Renamed");
		String zoomed = client.setOk(c(ok(add(renamed, ROWS))), AgentFrameFixtureRow.namePropertyName, "Row");
		AgentAnswer heldOut = client.call(AgentToolNames.ZOOM_OUT, args(zoomed));
		Map<String, Object> out = ok(client.confirm(confirmation(heldOut).id(), AgentToolNames.ZOOM_OUT, args(zoomed)));
		String row = (String) list(grid(out, ROWS), AgentToolNames.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID);
		String inRow = c(ok(zoomIn(c(out), ROWS, row)));
		AgentAnswer heldRemove = client.call(AgentToolNames.REMOVE, args(inRow));
		Map<String, Object> removed = ok(client.confirm(confirmation(heldRemove).id(), AgentToolNames.REMOVE, args(inRow)));
		String newItem = client.setOk(c(ok(add(c(removed), ITEM))), AgentFrameFixtureItem.namePropertyName, "Item");
		AgentAnswer heldAdded = client.call(AgentToolNames.ZOOM_OUT, args(newItem));
		Map<String, Object> added = ok(client.confirm(confirmation(heldAdded).id(), AgentToolNames.ZOOM_OUT, args(newItem)));
		String editedItem = c(ok(zoomIn(c(added), ITEM, null)));
		AgentAnswer heldEdited = client.call(AgentToolNames.ZOOM_OUT, args(editedItem));
		Map<String, Object> edited = ok(client.confirm(confirmation(heldEdited).id(), AgentToolNames.ZOOM_OUT, args(editedItem)));

		AgentConfirmation askedOut = confirmation(heldOut);
		assertAll(() -> assertEquals(TITLE, askedOut.title()),
					() -> assertEquals("Run Human Handler?", askedOut.message()),
					() -> assertEquals(TITLE, confirmation(heldRemove).title()),
					() -> assertEquals(TITLE, confirmation(heldAdded).title()),
					() -> assertEquals(TITLE, confirmation(heldEdited).title()),
					() -> assertEquals(Integer.valueOf(1), value(out, HUMAN_COUNT)),
					() -> assertEquals(Integer.valueOf(2), value(removed, HUMAN_COUNT)),
					() -> assertEquals(List.of(), list(grid(removed, ROWS), AgentToolNames.ROWS_KEY)),
					() -> assertEquals(Integer.valueOf(3), value(added, HUMAN_COUNT)),
					() -> assertEquals(Integer.valueOf(4), value(edited, HUMAN_COUNT)),
					() -> assertEquals("Renamed", value(edited, NAME)));
	}

	/**
	 * With Replace Beans set, the row bizlet returns a copy of the row for Add, Edit and ZoomOut, the item bizlet a
	 * copy of a new item for Add and (with the item's own flag) of the item for Edit and ZoomOut, and the fixture
	 * bizlet a copy of the fixture for Save: each copy takes the place of the bean in its frame, the collection or the
	 * association below, so every later operation works on it, and the copies are what is saved.
	 */
	@Test
	@SuppressWarnings("java:S5961") // each bizlet's copy, followed
	void aBeanABizletReplacesTakesItsPlaceInTheFrame() {
		String conversation = client.setOk(client.setOk(client.conversation(FRAME_FIXTURE), NAME, "Copied"),
											AgentFrameFixture.replaceBeansPropertyName, Boolean.TRUE);
		Map<String, Object> added = ok(add(conversation, ROWS));
		String named = client.setOk(c(added), AgentFrameFixtureRow.namePropertyName, "Copied row");
		Map<String, Object> out = confirmed(AgentToolNames.ZOOM_OUT, args(named));
		String row = (String) list(grid(out, ROWS), AgentToolNames.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID);
		Map<String, Object> in = ok(zoomIn(c(out), ROWS, row));
		Map<String, Object> outAgain = confirmed(AgentToolNames.ZOOM_OUT, args(c(in)));
		Map<String, Object> newItem = ok(add(c(outAgain), ITEM));
		String flagged = client.setOk(client.setOk(c(newItem), AgentFrameFixtureItem.namePropertyName, "Copied item"),
										AgentFrameFixtureItem.replaceBeansPropertyName, Boolean.TRUE);
		Map<String, Object> itemOut = confirmed(AgentToolNames.ZOOM_OUT, args(flagged));
		Map<String, Object> itemIn = ok(zoomIn(c(itemOut), ITEM, null));
		Map<String, Object> itemOutAgain = confirmed(AgentToolNames.ZOOM_OUT, args(c(itemIn)));
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(c(itemOutAgain))));

		Map<String, Object> savedRow = list(grid(saved, ROWS), AgentToolNames.ROWS_KEY).get(0);
		@SuppressWarnings("unchecked")
		Map<String, Object> savedRowValues = (Map<String, Object>) savedRow.get(AgentToolNames.VALUES_KEY);
		assertAll(() -> assertEquals(Integer.valueOf(1), value(added, AgentFrameFixtureRow.copyCountPropertyName), "Add's copy zoomed into"),
					() -> assertEquals(Integer.valueOf(3), value(in, AgentFrameFixtureRow.copyCountPropertyName), "Edit's copy zoomed into"),
					() -> assertEquals(row, bizId(in)),
					() -> assertEquals(Integer.valueOf(1), value(newItem, AgentFrameFixtureItem.copyCountPropertyName), "New's copy"),
					() -> assertEquals(Integer.valueOf(3), value(itemIn, AgentFrameFixtureItem.copyCountPropertyName), "Edit's copy"),
					() -> assertEquals(row, savedRow.get(Bean.DOCUMENT_ID)),
					() -> assertEquals(Integer.valueOf(4), savedRowValues.get(AgentFrameFixtureRow.copyCountPropertyName), "ZoomOut's copy kept"),
					() -> assertEquals(Integer.valueOf(1), value(saved, COPY_COUNT), "Save's copy"),
					() -> assertEquals(Boolean.TRUE, saved.get(AgentToolNames.PERSISTED_KEY)));
	}

	/**
	 * A note added from the Notes list grid, which continues the conversation, is made with the grid's new
	 * parameters, as SmartClient makes it: the saved fixture, its Kind and its Category.
	 */
	@Test
	void aListGridsNewRecordTakesItsNewParameters() {
		String category = category("Noted " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = client.setOk(client.conversation(FRAME_FIXTURE), NAME, "Noted");
		conversation = client.setOk(conversation, AgentFrameFixture.kindPropertyName, "Travel");
		conversation = client.setOk(conversation, AgentFrameFixture.categoryPropertyName, category);
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(conversation)));
		Map<String, Object> note = ok(add(c(saved), NOTES));

		assertAll(() -> assertEquals(AgentFrameFixtureNote.DOCUMENT_NAME, note.get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(bizId(saved), value(note, AgentFrameFixtureNote.fixturePropertyName)),
					() -> assertEquals("Travel", value(note, AgentFrameFixtureNote.kindPropertyName)),
					() -> assertEquals(category, value(note, AgentFrameFixtureNote.categoryPropertyName)));
	}

	// harness

	/** Adds a row through a grid or a lookup. */
	private AgentAnswer add(String conversation, String binding) {
		return client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, binding));
	}

	/** Zooms into a grid's row, or an association with no row. */
	private AgentAnswer zoomIn(String conversation, String binding, String row) {
		Map<String, Object> arguments = args(conversation, AgentToolNames.BINDING_KEY, binding);
		if (row != null) {
			arguments.put(AgentToolNames.ROW_KEY, row);
		}
		return client.call(AgentToolNames.ZOOM_IN, arguments);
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
				assertNotNull(grid);
				return grid;
			}
		}
		throw new AssertionError(name + " is not in " + observation);
	}
}
