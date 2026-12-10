package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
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
import java.util.function.Supplier;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import modules.kitchensink.ModelLookupFixture.models.LookupValuesModel;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureNote;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureLine;
import modules.kitchensink.domain.AgentGridFixtureRow;
import modules.kitchensink.domain.ModelLookupFixture;
import modules.test.AbstractSkyveTest;

/**
 * Drives the agent grid fixture's list grid that continues the conversation, whose records open in the conversation's
 * own persistence, below the fixture: a record with unsaved changes opens none of them, as SmartClient refuses; a
 * record opened there and cancelled is not saved with the fixture, nor is anything it reached, and the fixture is read
 * again; a record deleted there leaves the fixture in the conversation's persistence, still usable; and a record
 * deleted writes no other record's unsaved change. A record opened from a record opened so, or from the fixture's
 * Category, leaves the records below it as they were stored, or ends the conversation once they are gone; and a record
 * opened in a new conversation that fails is not opened, nor is a list grid whose list cannot be read. A bizlet, view
 * or list model put in place by a Mockito spy of the repository changes the fixture from a category's frame, fails a
 * category's opening, gives a category its own list grid that continues the conversation, or fails a list.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentListRowH2Test extends AbstractSkyveTest {
	private static final String GRID_FIXTURE = AgentGridFixture.DOCUMENT_NAME;
	private static final String NAME = AgentGridFixture.namePropertyName;
	private static final String LISTED = "qAgentFixtureCategories#3";
	/**
	 * The fixture's first categories list grid, which opens its records in a new conversation, and the only one of
	 * {@link #CATEGORY_VIEW}, which continues the conversation.
	 */
	private static final String CATEGORIES = "qAgentFixtureCategories";
	/** A category's view with its fields and a list grid of the categories that continues the conversation. */
	private static final String CATEGORY_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name" />
					</item>
				</row>
				<row>
					<item>
						<textField binding="taxRate" />
					</item>
				</row>
			</form>
			<listGrid query="qAgentFixtureCategories" title="Other categories" continueConversation="true" />
			""";
	private static final String NOTES = "qAgentFrameFixtureNotes";
	/** The model lookup fixture's list model, which its list grid lists. */
	private static final String LOOKUP_VALUES_MODEL = "LookupValuesModel";
	private static final String TAX_RATE = AgentFixtureCategory.taxRatePropertyName;
	/** The tax rate {@link AgentFixtures#category} commits. */
	private static final Decimal5 STORED_RATE = new Decimal5("0.10000");

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;
	private ProvidedRepository repository;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixture's view, makes a client for an agent of a user with the kitchen sink's role, and puts a spy of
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
	 * With unsaved changes to the fixture, the list grid that continues the conversation opens neither a record nor a
	 * new one, as SmartClient refuses (its save would also save the fixture's changes); once saved, it opens them. A
	 * user who may only read the fixture is refused too, so the fixture's changes are never saved with a category.
	 */
	@Test
	void aRecordWithUnsavedChangesOpensNoListGridRecordInTheConversation() {
		String listed = category("Unsaved " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String unsaved = client.setOk(client.conversation(GRID_FIXTURE), NAME, "Unsaved");
		AgentAnswer zoomed = zoomIn(client, unsaved, listed);
		AgentAnswer added = client.call(AgentToolNames.ADD, args(unsaved, AgentToolNames.BINDING_KEY, LISTED));
		String saved = c(ok(client.call(AgentToolNames.SAVE, args(unsaved))));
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
		String row = client.setOk(c(ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName)))),
									AgentGridFixtureRow.namePropertyName, "Row");
		String saved = c(ok(client.call(AgentToolNames.SAVE, args(c(ok(client.call(AgentToolNames.ZOOM_OUT, args(row))))))));
		String opened = c(ok(zoomIn(client, saved, deletable)));
		Map<String, Object> deleteArgs = args(opened, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.DELETE, deleteArgs);
		Map<String, Object> deleted = ok(client.confirm(Objects.requireNonNull(held.confirmation(), "asked").id(), deleteArgs));
		String below = c(deleted);
		boolean inSession = isInConversationsSession(below);
		String fixtureId = bizId(ok(client.call(AgentToolNames.SAVE, args(client.setOk(below, NAME, "Kept")))));

		AgentGridFixture stored = stored(fixtureId);
		assertAll(() -> assertTrue(inSession, "the fixture is still in the conversation's persistence"),
					() -> assertNull(storedCategory(deletable)),
					() -> assertEquals("Kept", stored.getName()),
					() -> assertEquals(1, stored.getRows().size()));
	}

	/**
	 * A note opened from the Notes list grid, given a new category through its lookup's New, then cancelled, is
	 * discarded with the new category: the cancel answers, the fixture below goes on and saves, and neither the new
	 * category nor the note's change is stored.
	 */
	@Test
	void aCancelledListGridRecordWithANewRecordInItIsDiscarded() {
		AgentFrameFixtureNote note = storedNote("Noted");
		AgentFrameFixture fixture = note.getFixture();
		AgentFixtureCategory category = note.getCategory();
		String noteId = note.getBizId();
		String newName = "New category " + System.nanoTime();
		String noted = zoomInNote(note);
		String added = c(ok(client.call(AgentToolNames.ADD, args(noted, AgentToolNames.BINDING_KEY, AgentFrameFixtureNote.categoryPropertyName))));
		ok(client.call(AgentToolNames.ZOOM_OUT, args(client.setOk(added, AgentFixtureCategory.namePropertyName, newName))));
		Map<String, Object> cancelled = ok(client.call(AgentToolNames.CANCEL, args(noted)));
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(c(cancelled))));

		assertAll(() -> assertEquals(fixture.getBizId(), bizId(saved)),
					() -> assertEquals(0, countCategories(newName), "the new category is not stored"),
					() -> assertEquals(category.getBizId(), committedNote(noteId).getCategory().getBizId()));
	}

	/**
	 * A category opened from the list grid, changed, then deleted by someone else, cancels, and the fixture below goes
	 * on and saves. When the fixture itself is deleted by someone else, the cancel answers not found and ends the
	 * conversation.
	 */
	@Test
	void aCancelledListGridRecordDeletedElsewhereLeavesTheRecordBelow() {
		String goneCategory = category("Gone " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String rootId = storedRoot("Kept root");
		String opened = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, rootId))));
		client.setOk(c(ok(zoomIn(client, opened, goneCategory))), TAX_RATE, new BigDecimal("0.55"));
		deleteElsewhere(AgentFixtureCategory.DOCUMENT_NAME, goneCategory);
		Map<String, Object> cancelled = ok(client.call(AgentToolNames.CANCEL, args(opened)));
		Map<String, Object> saved = ok(client.call(AgentToolNames.SAVE, args(client.setOk(c(cancelled), NAME, "Saved after"))));

		String listed = category("Listed " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String goneRoot = storedRoot("Gone root");
		String below = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, goneRoot))));
		client.setOk(c(ok(zoomIn(client, below, listed))), TAX_RATE, new BigDecimal("0.66"));
		deleteElsewhere(GRID_FIXTURE, goneRoot);
		AgentAnswer orphaned = client.call(AgentToolNames.CANCEL, args(below));
		AgentAnswer after = client.observe(below);

		assertAll(() -> assertEquals(rootId, bizId(saved)),
					() -> assertEquals("Saved after", stored(rootId).getName()),
					() -> assertRefused(orphaned, AgentRefusal.NOT_FOUND),
					() -> assertRefused(after, AgentRefusal.CONVERSATION_ENDED),
					() -> assertEquals(STORED_RATE, storedCategory(listed).getTaxRate()));
	}

	/**
	 * A category opened from the list grid whose bizlet changes the fixture below as it is opened is not cancelled or
	 * deleted, as reading the fixture again would lose that change: both are refused, and its OK saves both. So too a
	 * note opened from the frame fixture's Notes grid, which references the fixture below, as its grid is filtered by
	 * it.
	 */
	@Test
	void aListGridRecordThatChangedTheRecordBelowIsNotDiscarded() {
		AgentFixtures.substituteBizlet(AgentFixtureCategory.DOCUMENT_NAME, new Bizlet<AgentFixtureCategory>() {
			@Override
			public AgentFixtureCategory preExecute(ImplicitActionName actionName,
													AgentFixtureCategory bean,
													org.skyve.domain.Bean parentBean,
													WebContext webContext)
			throws Exception {
				if (actionName == ImplicitActionName.Edit) {
					((AgentGridFixture) webContext.getCurrentBean()).setName("Touched");
				}
				return bean;
			}
		});
		String listed = category("Touching " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String rootId = storedRoot("Untouched");
		String opened = c(ok(zoomIn(client, c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, rootId)))), listed)));
		AgentAnswer cancelled = client.call(AgentToolNames.CANCEL, args(opened));
		AgentAnswer deleted = client.call(AgentToolNames.DELETE, args(opened, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		Map<String, Object> below = ok(client.observe(c(ok(client.call(AgentToolNames.OK, args(opened))))));
		AgentFixtures.substituteBizlet(AgentFrameFixtureNote.DOCUMENT_NAME, new Bizlet<AgentFrameFixtureNote>() {
			@Override
			public AgentFrameFixtureNote preExecute(ImplicitActionName actionName,
													AgentFrameFixtureNote bean,
													org.skyve.domain.Bean parentBean,
													WebContext webContext)
			throws Exception {
				if (actionName == ImplicitActionName.Edit) {
					((AgentFrameFixture) webContext.getCurrentBean()).setName("Touched by a note");
				}
				return bean;
			}
		});
		AgentAnswer noteCancelled = client.call(AgentToolNames.CANCEL, args(zoomInNote(storedNote("Untouched"))));

		assertAll(() -> assertRefused(cancelled, AgentRefusal.UNSUPPORTED),
					() -> assertRefused(noteCancelled, AgentRefusal.UNSUPPORTED),
					() -> assertRefused(deleted, AgentRefusal.UNSUPPORTED),
					() -> assertEquals("Touched", value(below, NAME)),
					() -> assertEquals("Touched", stored(rootId).getName()));
	}

	/**
	 * A category opened from the list grid and cancelled once the user may no longer read the fixture below ends the
	 * conversation, refused for security, as one whose fixture is gone does.
	 */
	@Test
	void aRecordBelowNoLongerReadableEndsTheConversation() {
		String listed = category("Unreadable " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String opened = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, storedRoot("Unreadable root")))));
		ok(zoomIn(client, opened, listed));
		// the kitchen sink's role reads the fixture in the user's data group only
		client.principal().user().setDataGroupId("another data group");
		AgentAnswer cancelled = client.call(AgentToolNames.CANCEL, args(opened));
		AgentAnswer after = client.observe(opened);

		assertAll(() -> assertRefused(cancelled, AgentRefusal.SECURITY),
					() -> assertRefused(after, AgentRefusal.CONVERSATION_ENDED));
	}

	/**
	 * A category opened from a category's own list grid, itself opened from the fixture's: the second opens while
	 * nothing below has changed, and is refused once the first has a change; cancelling the second reads both records
	 * below again, and leaves the first as it was stored. Opened from the fixture's Category instead, whose category
	 * someone else then takes away, the cancel answers not found and ends the conversation.
	 */
	@Test
	void aListGridRecordOpenedFromAnotherLeavesBothBelow() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, AgentFixtureCategory.DOCUMENT_NAME, CATEGORY_VIEW);
		String first = category("First " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String second = category("Second " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String opened = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, storedRoot("Nested root")))));
		ok(zoomIn(client, opened, first));
		client.setOk(c(ok(zoomInCategories(opened, second))), TAX_RATE, new BigDecimal("0.22"));
		Map<String, Object> cancelled = ok(client.observe(c(ok(client.call(AgentToolNames.CANCEL, args(opened))))));
		AgentAnswer refused = zoomInCategories(client.setOk(opened, TAX_RATE, new BigDecimal("0.33")), second);
		ok(client.call(AgentToolNames.CANCEL, args(opened)));

		AgentFixtureCategory held = category("Taken " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true);
		AgentGridFixture holder = AgentGridFixture.newInstance();
		holder.setName("Taken from");
		holder.setCategory(held);
		String holderId = AgentFixtures.commit(holder).getBizId();
		String below = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, holderId))));
		String zoomed = c(ok(client.call(AgentToolNames.ZOOM_IN, args(below, AgentToolNames.BINDING_KEY, AgentGridFixture.categoryPropertyName))));
		ok(zoomInCategories(zoomed, second));
		uncategoriseElsewhere(holderId);
		AgentAnswer orphaned = client.call(AgentToolNames.CANCEL, args(below));
		AgentAnswer after = client.observe(below);

		assertAll(() -> assertEquals(first, bizId(cancelled), "back in the first"),
					() -> assertRefused(refused, "disabled"),
					() -> assertEquals(STORED_RATE, storedCategory(first).getTaxRate()),
					() -> assertEquals(STORED_RATE, storedCategory(second).getTaxRate()),
					() -> assertRefused(orphaned, AgentRefusal.NOT_FOUND),
					() -> assertRefused(after, AgentRefusal.CONVERSATION_ENDED));
	}

	/**
	 * A fixture deleted once the user may no longer read it, after the person agreed, is refused for security and not
	 * deleted.
	 */
	@Test
	void aRecordNoLongerReadableIsNotDeleted() {
		String rootId = storedRoot("Not deleted");
		String opened = c(ok(client.open(open(KITCHEN_SINK, GRID_FIXTURE, rootId))));
		Map<String, Object> deleteArgs = args(opened, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer asked = client.call(AgentToolNames.DELETE, deleteArgs);
		// the kitchen sink's role reads the fixture in the user's data group only
		client.principal().user().setDataGroupId("another data group");
		AgentAnswer deleted = client.confirm(Objects.requireNonNull(asked.confirmation(), "asked").id(), deleteArgs);

		assertAll(() -> assertRefused(deleted, AgentRefusal.SECURITY),
					() -> assertEquals("Not deleted", stored(rootId).getName()));
	}

	/**
	 * A category opened in a new conversation from a list grid that does not continue the conversation, whose bizlet
	 * fails as it is opened: a validation failure is refused as invalid, and a checked exception fails the call.
	 */
	@Test
	void aRecordOpenedInANewConversationThatFailsIsNotOpened() {
		String listed = category("Failing " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = client.setOk(client.conversation(GRID_FIXTURE), AgentGridFixture.kindPropertyName, "Travel");
		AgentFixtures.substituteBizlet(AgentFixtureCategory.DOCUMENT_NAME, failingOnEdit(() -> new ValidationException(new Message("Not now"))));
		AgentAnswer invalid = zoomInCategories(conversation, listed);
		AgentFixtures.substituteBizlet(AgentFixtureCategory.DOCUMENT_NAME, failingOnEdit(() -> new Exception("Checked")));
		IllegalStateException failed = assertThrows(IllegalStateException.class, () -> zoomInCategories(conversation, listed));

		assertAll(() -> assertRefused(invalid, AgentRefusal.INVALID),
					() -> assertTrue(Objects.requireNonNull(failed.getMessage()).startsWith("Opening "), failed.getMessage()),
					() -> assertEquals("Checked", Objects.requireNonNull(failed.getCause(), "the cause").getMessage()));
	}

	/**
	 * A list grid whose list model has no driving document is refused as unsupported as the view is observed, and one
	 * whose list fails with a checked exception fails the call: here the model lookup fixture's Lookup Values Model,
	 * put in place by the repository's spy as a Mockito mock that answers no document, then as a spy whose fetch fails.
	 */
	@Test
	void aListGridWhoseListCannotBeReadIsNotShown() throws Exception {
		AgentFixtures.substituteListModel(ModelLookupFixture.DOCUMENT_NAME, LOOKUP_VALUES_MODEL, mock(ListModel.class));
		Map<String, Object> opening = open(ModelLookupFixture.DOCUMENT_NAME);
		AgentAnswer undriven = client.open(opening);
		LookupValuesModel failing = spy(new LookupValuesModel());
		failing.postConstruct(c, true);
		doThrow(new Exception("Checked")).when(failing).fetch();
		AgentFixtures.substituteListModel(ModelLookupFixture.DOCUMENT_NAME, LOOKUP_VALUES_MODEL, failing);
		IllegalStateException failed = assertThrows(IllegalStateException.class, () -> client.open(opening));

		assertAll(() -> assertRefused(undriven, AgentRefusal.UNSUPPORTED),
					() -> assertTrue(Objects.requireNonNull(undriven.message()).contains("has no document"), undriven.message()),
					() -> assertTrue(Objects.requireNonNull(failed.getMessage()).startsWith("The list of "), failed.getMessage()),
					() -> assertEquals("Checked", Objects.requireNonNull(failed.getCause(), "the cause").getMessage()));
	}

	/**
	 * A fixture deleted after a change to its category, which the user may only read, does not write that change: the
	 * person is asked only about the delete.
	 */
	@Test
	void aDeletedRecordWritesNoOtherRecordsUnsavedChange() {
		AgentFixtureCategory held = category("Deleted with " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true);
		AgentGridFixture root = AgentGridFixture.newInstance();
		root.setName("To delete");
		root.setCategory(held);
		String rootId = AgentFixtures.commit(root).getBizId();
		AgentConversationClient reader = rightsClient(DocumentPermission.CRUDD, DocumentPermission._R__C);
		String opened = c(ok(reader.open(open(KITCHEN_SINK, GRID_FIXTURE, rootId))));
		String zoomed = c(ok(reader.call(AgentToolNames.ZOOM_IN, args(opened, AgentToolNames.BINDING_KEY, AgentGridFixture.categoryPropertyName))));
		String out = c(ok(reader.call(AgentToolNames.ZOOM_OUT, args(reader.setOk(zoomed, TAX_RATE, new BigDecimal("0.99"))))));
		Map<String, Object> deleteArgs = args(out, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer asked = reader.call(AgentToolNames.DELETE, deleteArgs);
		Map<String, Object> deleted = ok(reader.confirm(Objects.requireNonNull(asked.confirmation(), "asked").id(), deleteArgs));

		assertAll(() -> assertEquals(Boolean.TRUE, deleted.get(AgentToolNames.DELETED_KEY)),
					() -> assertNull(storedOrNull(rootId)),
					() -> assertEquals(STORED_RATE, storedCategory(held.getBizId()).getTaxRate()));
	}

	// harness

	/**
	 * Opens a saved fixture, zooms into a category through the list grid, sets its tax rate, cancels it, opens it again
	 * (the cancel left no unsaved change) and cancels that, and saves the fixture below, as a client's agent.
	 */
	private static void saveAfterCancel(AgentConversationClient caller, String rootId, String categoryId) {
		String opened = c(ok(caller.open(open(KITCHEN_SINK, GRID_FIXTURE, rootId))));
		String rated = caller.setOk(c(ok(zoomIn(caller, opened, categoryId))), TAX_RATE, new BigDecimal("0.77"));
		ok(caller.call(AgentToolNames.CANCEL, args(rated)));
		// the cancelled record left no unsaved change below, so the list grid opens it again
		ok(caller.call(AgentToolNames.CANCEL, args(c(ok(zoomIn(caller, rated, categoryId))))));
		ok(caller.call(AgentToolNames.SAVE, args(rated)));
	}

	/** Zooms into a category of the list grid that continues the conversation, as a client's agent. */
	private static AgentAnswer zoomIn(AgentConversationClient caller, String conversation, String row) {
		return caller.call(AgentToolNames.ZOOM_IN, args(conversation, AgentToolNames.BINDING_KEY, LISTED, AgentToolNames.ROW_KEY, row));
	}

	/**
	 * Zooms into a category of the categories list grid of the conversation's view ({@link #CATEGORIES}), as the
	 * client's agent.
	 */
	private AgentAnswer zoomInCategories(String conversation, String row) {
		return client.call(AgentToolNames.ZOOM_IN, args(conversation, AgentToolNames.BINDING_KEY, CATEGORIES, AgentToolNames.ROW_KEY, row));
	}

	/** A category bizlet whose preExecute fails for an edit, with an exception it makes. */
	private static Bizlet<AgentFixtureCategory> failingOnEdit(Supplier<Exception> failure) {
		return new Bizlet<>() {
			@Override
			public AgentFixtureCategory preExecute(ImplicitActionName actionName,
													AgentFixtureCategory bean,
													org.skyve.domain.Bean parentBean,
													WebContext webContext)
			throws Exception {
				if (actionName == ImplicitActionName.Edit) {
					throw failure.get();
				}
				return bean;
			}
		};
	}

	/** Takes a fixture's category away in a transaction of its own, as another user's request would. */
	private static void uncategoriseElsewhere(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		AgentGridFixture fixture = persistence.retrieve(AgentGridFixture.MODULE_NAME, GRID_FIXTURE, bizId);
		Objects.requireNonNull(fixture, bizId).setCategory(null);
		persistence.save(fixture);
		AgentFixtures.commit();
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

	/** Retrieves a fixture as it is committed, or null if it is not. */
	private static AgentGridFixture storedOrNull(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		return persistence.retrieve(AgentGridFixture.MODULE_NAME, GRID_FIXTURE, bizId);
	}

	/** Retrieves a note as it is committed. */
	private static AgentFrameFixtureNote committedNote(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		AgentFrameFixtureNote result = persistence.retrieve(AgentFrameFixtureNote.MODULE_NAME, AgentFrameFixtureNote.DOCUMENT_NAME, bizId);
		assertNotNull(result, bizId);
		return result;
	}

	/** Counts the committed categories with a name. */
	private static int countCategories(String name) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(AgentFixtureCategory.MODULE_NAME, AgentFixtureCategory.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentFixtureCategory.namePropertyName, name);
		return query.beanResults().size();
	}

	/** Deletes a kitchen sink record in a transaction of its own, as another user's request would. */
	private static void deleteElsewhere(String documentName, String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		PersistentBean bean = persistence.retrieve(KITCHEN_SINK, documentName, bizId);
		persistence.delete(Objects.requireNonNull(bean, bizId));
		AgentFixtures.commit();
	}

	/**
	 * Commits a frame fixture with a name and a note in its Notes grid, of its kind and category, returning the note.
	 */
	private static AgentFrameFixtureNote storedNote(String fixtureName) {
		AgentFixtureCategory category = category("Noted " + System.nanoTime(), AgentFixtureCategory.Kind.travel, true, true);
		AgentFrameFixture fixture = AgentFrameFixture.newInstance();
		fixture.setName(fixtureName);
		fixture.setKind(AgentFrameFixture.Kind.travel);
		fixture.setCategory(category);
		AgentFrameFixtureNote result = AgentFrameFixtureNote.newInstance();
		result.setText("Note");
		result.setFixture(AgentFixtures.commit(fixture));
		result.setKind(AgentFrameFixtureNote.Kind.travel);
		result.setCategory(category);
		return AgentFixtures.commit(result);
	}

	/** Opens a note's frame fixture, and zooms into the note through the Notes list grid, returning the conversation. */
	private String zoomInNote(AgentFrameFixtureNote note) {
		String opened = c(ok(client.open(open(KITCHEN_SINK, AgentFrameFixture.DOCUMENT_NAME, note.getFixture().getBizId()))));
		return c(ok(client.call(AgentToolNames.ZOOM_IN, args(opened, AgentToolNames.BINDING_KEY, NOTES, AgentToolNames.ROW_KEY, note.getBizId()))));
	}
}
