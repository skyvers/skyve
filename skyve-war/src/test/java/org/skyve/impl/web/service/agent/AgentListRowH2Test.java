package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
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
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;

import java.math.BigDecimal;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;

import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureLine;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent grid fixture's list grid that continues the conversation, whose records open in the conversation's
 * own persistence, below the fixture: a record with unsaved changes opens none of them, as SmartClient refuses; a
 * record opened there and cancelled is not saved with the fixture; and a record deleted there leaves the fixture in
 * the conversation's persistence, still usable.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentListRowH2Test extends AbstractSkyveTest {
	private static final String GRID_FIXTURE = AgentGridFixture.DOCUMENT_NAME;
	private static final String NAME = AgentGridFixture.namePropertyName;
	private static final String LISTED = "qAgentFixtureCategories#3";
	private static final String TAX_RATE = AgentFixtureCategory.taxRatePropertyName;
	/** The tax rate {@link AgentFixtures#category} commits. */
	private static final Decimal5 STORED_RATE = new Decimal5("0.10000");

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
	void endAgentSession() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * With unsaved changes to the fixture, the list grid that continues the conversation opens neither a record nor a
	 * new one, as SmartClient refuses (its save would also save the fixture's changes); once saved, it opens them. A
	 * user who may only read the fixture is refused too, so the fixture's changes are never saved with a category.
	 */
	@Test
	void aRecordWithUnsavedChangesOpensNoListGridRecordInTheConversation() {
		String listed = category("Unsaved " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String unsaved = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Unsaved");
		AgentAnswer zoomed = zoomIn(client, unsaved, listed);
		AgentAnswer added = client.call(AgentTools.ADD, args(unsaved, AgentTools.BINDING_KEY, LISTED));
		String saved = c(ok(client.call(AgentTools.SAVE, args(unsaved))));
		Map<String, Object> opened = ok(zoomIn(client, saved, listed));

		AgentConversationClient reader = rightsClient(DocumentPermission._R__C, DocumentPermission.CRUDD);
		String rootId = storedRoot("Stored root");
		String written = reader.setOk(c(ok(reader.open(open(KITCHEN_SINK, GRID_FIXTURE, rootId)))), NAME, "Written by a reader");
		AgentAnswer readerZoomed = zoomIn(reader, written, listed);

		assertAll(() -> assertRefused(zoomed, "disabled"),
					() -> assertTrue(Objects.requireNonNull(zoomed.message()).contains("Save your changes"), zoomed.message()),
					() -> assertRefused(added, "disabled"),
					() -> assertEquals(listed, bizId(opened)),
					() -> assertRefused(readerZoomed, "disabled"),
					() -> assertEquals("Stored root", stored(rootId).getName()));
	}

	/**
	 * A category opened from the list grid and changed, then cancelled, is not saved when the fixture below it is:
	 * for a user who may change categories, for one who may only read them, and when the fixture holds the category as
	 * its Category too.
	 */
	@Test
	void aCancelledListGridRecordIsNotSavedWithTheRecordBelow() {
		String writable = category("Writable " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		saveAfterCancel(client, storedRoot("Writable root"), writable);
		String readOnly = category("Read only " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		AgentConversationClient reader = rightsClient(DocumentPermission.CRUDD, DocumentPermission._R__C);
		saveAfterCancel(reader, storedRoot("Read only root"), readOnly);
		AgentFixtureCategory held = category("Held " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true);
		AgentGridFixture holder = AgentGridFixture.newInstance();
		holder.setName("Holder");
		holder.setCategory(held);
		String holderId = AgentFixtures.commit(holder).getBizId();
		String heldId = held.getBizId();
		saveAfterCancel(reader, holderId, heldId);

		assertAll(() -> assertEquals(STORED_RATE, storedCategory(writable).getTaxRate(), "the cancelled change is not saved"),
					() -> assertEquals(STORED_RATE, storedCategory(readOnly).getTaxRate(), "nor for a user who may only read it"),
					() -> assertEquals(STORED_RATE, storedCategory(heldId).getTaxRate(), "nor when the fixture holds it too"));
	}

	/**
	 * A category opened from the list grid and deleted takes only itself out of the conversation's persistence: the
	 * fixture below stays in it, and its change is saved with its row.
	 */
	@Test
	void aDeletedListGridRecordLeavesTheRecordBelowInTheConversation() {
		String deletable = category("Deletable " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Below");
		String row = client.setOk(c(ok(client.call(AgentTools.ADD, args(conversation, AgentTools.BINDING_KEY, AgentGridFixture.rowsPropertyName)))),
									AgentGridFixtureRow.namePropertyName, "Row");
		String saved = c(ok(client.call(AgentTools.SAVE, args(c(ok(client.call(AgentTools.ZOOM_OUT, args(row))))))));
		String opened = c(ok(zoomIn(client, saved, deletable)));
		Map<String, Object> deleteArgs = args(opened, AgentTools.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentTools.DELETE, deleteArgs);
		Map<String, Object> deleted = ok(client.confirm(Objects.requireNonNull(held.confirmation(), "asked").id(), deleteArgs));
		String below = c(deleted);
		boolean inSession = isInConversationsSession(below);
		String fixtureId = bizId(ok(client.call(AgentTools.SAVE, args(client.setOk(below, NAME, "Kept")))));

		AgentGridFixture stored = stored(fixtureId);
		assertAll(() -> assertTrue(inSession, "the fixture is still in the conversation's persistence"),
					() -> assertNull(storedCategory(deletable)),
					() -> assertEquals("Kept", stored.getName()),
					() -> assertEquals(1, stored.getRows().size()));
	}

	// harness

	/**
	 * Opens a saved fixture, zooms into a category through the list grid, sets its tax rate, cancels it, opens it again
	 * (the cancel left no unsaved change) and cancels that, and saves the fixture below, as a client's agent.
	 */
	private static void saveAfterCancel(AgentConversationClient caller, String rootId, String categoryId) {
		String opened = c(ok(caller.open(open(KITCHEN_SINK, GRID_FIXTURE, rootId))));
		String rated = caller.setOk(c(ok(zoomIn(caller, opened, categoryId))), TAX_RATE, new BigDecimal("0.77"));
		ok(caller.call(AgentTools.CANCEL, args(rated)));
		// the cancelled record left no unsaved change below, so the list grid opens it again
		ok(caller.call(AgentTools.CANCEL, args(c(ok(zoomIn(caller, rated, categoryId))))));
		ok(caller.call(AgentTools.SAVE, args(rated)));
	}

	/** Zooms into a category of the list grid that continues the conversation, as a client's agent. */
	private static AgentAnswer zoomIn(AgentConversationClient caller, String conversation, String row) {
		return caller.call(AgentTools.ZOOM_IN, args(conversation, AgentTools.BINDING_KEY, LISTED, AgentTools.ROW_KEY, row));
	}

	/**
	 * Returns whether the conversation's persistence, as it is kept between calls, holds the conversation's record.
	 */
	@SuppressWarnings("resource") // the session is the entity manager's, closed with it below
	private boolean isInConversationsSession(String conversation) {
		AgentWebContext kept = AgentConversations.get(client.principal().key(), conversation);
		AbstractHibernatePersistence persistence = (AbstractHibernatePersistence) Objects.requireNonNull(kept.getConversation());
		try {
			return persistence.getSession().contains(kept.getCurrentBean());
		}
		finally {
			persistence.getEntityManager().close();
		}
	}

	/**
	 * A client for an agent of a user who may use agents, with permissions on the fixture and its row documents, and
	 * on the categories.
	 */
	private AgentConversationClient rightsClient(DocumentPermission fixture, DocumentPermission categories) {
		AgentConversationClient result = new AgentConversationClient(u, agentUser(AGENT_USER));
		User user = result.principal().user();
		AgentFixtures.permit(user, GRID_FIXTURE, fixture);
		AgentFixtures.permit(user, AgentGridFixtureRow.DOCUMENT_NAME, fixture);
		AgentFixtures.permit(user, AgentGridFixtureLine.DOCUMENT_NAME, fixture);
		AgentFixtures.permit(user, AgentFixtureCategory.DOCUMENT_NAME, categories);
		return result;
	}

	/** Commits a fixture with a name, returning its bizId. */
	private static String storedRoot(String name) {
		AgentGridFixture root = AgentGridFixture.newInstance();
		root.setName(name);
		return AgentFixtures.commit(root).getBizId();
	}

	/** Retrieves a fixture as it is committed, reading its rows. */
	private static AgentGridFixture stored(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		AgentGridFixture result = persistence.retrieve(AgentGridFixture.MODULE_NAME, GRID_FIXTURE, bizId);
		assertNotNull(result, bizId);
		result.getRows().size();
		return result;
	}

	/** Retrieves a category as it is committed, or null if it is not. */
	private static AgentFixtureCategory storedCategory(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		return persistence.retrieve(AgentFixtureCategory.MODULE_NAME, AgentFixtureCategory.DOCUMENT_NAME, bizId);
	}
}
