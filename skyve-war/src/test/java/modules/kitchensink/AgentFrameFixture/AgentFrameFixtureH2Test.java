package modules.kitchensink.AgentFrameFixture;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.TreeMap;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.metadata.view.ViewGuard;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.metadata.view.ViewGuard.Grid;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.service.smartclient.SmartClientEditServlet;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import modules.kitchensink.AgentFrameFixture.actions.HumanHandler;
import modules.kitchensink.AgentFrameFixtureItem.AgentFrameFixtureItemBizlet;
import modules.kitchensink.AgentFrameFixtureRow.AgentFrameFixtureRowBizlet;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureItem;
import modules.kitchensink.domain.AgentFrameFixtureNote;
import modules.kitchensink.domain.AgentFrameFixtureRow;
import util.AbstractH2Test;

/**
 * Tests the agent frame fixture: its human handlers on the Rows grid and the Item lookup, the bizlets that replace
 * the bean while Replace Beans is set, and the Notes grid's new parameters arriving on a new note.
 */
@SuppressWarnings("static-method")
class AgentFrameFixtureH2Test extends AbstractH2Test {
	/** A web context for the bizlets and the handler, which do not use it. */
	private static final WebContext WEB_CONTEXT = mock(WebContext.class);
	/** The UX/UI the edit views are chosen for: the generic views, as there are no others. */
	private static final String UX_UI = "desktop";
	/** The Notes list grid's name in the guard: its query. */
	private static final String NOTES = "qAgentFrameFixtureNotes";
	/** The handler every edited, added and removed handler runs. */
	private static final String HUMAN_HANDLER = "HumanHandler";

	/**
	 * Rows' edited and removed handlers and Item's edited and added handlers each run Human Handler, which is tagged
	 * human; Rows zooms and removes, Item offers Edit and New, and Notes continues the conversation and adds.
	 */
	@Test
	void theRowsGridAndTheItemLookupRunAHumanHandler() {
		ViewGuard guard = guard(AgentFrameFixture.newInstance());
		Grid rows = Objects.requireNonNull(guard.getGrid(AgentFrameFixture.rowsPropertyName));
		Field item = Objects.requireNonNull(guard.getField(AgentFrameFixture.itemPropertyName));
		Grid notes = Objects.requireNonNull(guard.getGrid(NOTES));
		assertAll(() -> assertEquals(List.of(HUMAN_HANDLER), serverActions(rows.getEditedActions())),
					() -> assertEquals(List.of(HUMAN_HANDLER), serverActions(rows.getRemovedActions())),
					() -> assertNull(rows.refuse(Grid.Operation.ZOOM)),
					() -> assertNull(rows.refuse(Grid.Operation.REMOVE)),
					() -> assertEquals(List.of(HUMAN_HANDLER), serverActions(item.getEditedActions())),
					() -> assertEquals(List.of(HUMAN_HANDLER), serverActions(item.getAddedActions())),
					() -> assertNull(item.refuseEdit()),
					() -> assertNull(item.refuseAdd()),
					() -> assertTrue(notes.isContinueConversation()),
					() -> assertNull(notes.refuse(Grid.Operation.ADD)),
					() -> assertEquals(AgentPolicy.Kind.human, AgentPolicy.Kind.of(HumanHandler.class)));
	}

	/**
	 * Human Handler counts each run on the fixture.
	 */
	@Test
	void theHumanHandlerCountsARun() {
		AgentFrameFixture fixture = AgentFrameFixture.newInstance();
		AgentFrameFixture result = new HumanHandler().execute(fixture, WEB_CONTEXT).getBean();
		assertAll(() -> assertSame(fixture, result),
					() -> assertEquals(Integer.valueOf(1), fixture.getHumanCount()));
	}

	/**
	 * With Replace Beans off, every bizlet hook returns the bean it was given.
	 */
	@Test
	void theBizletsKeepTheBeanWhileReplaceBeansIsOff() throws Exception {
		AgentFrameFixture fixture = AgentFrameFixture.newInstance();
		AgentFrameFixtureRow row = row(fixture);
		AgentFrameFixtureItem item = AgentFrameFixtureItem.newInstance();
		AgentFrameFixtureRowBizlet rowBizlet = new AgentFrameFixtureRowBizlet();
		AgentFrameFixtureItemBizlet itemBizlet = new AgentFrameFixtureItemBizlet();
		AgentFrameFixtureBizlet fixtureBizlet = new AgentFrameFixtureBizlet();
		assertAll(() -> assertSame(row, rowBizlet.preExecute(ImplicitActionName.Add, row, fixture, WEB_CONTEXT)),
					() -> assertSame(row, rowBizlet.preExecute(ImplicitActionName.Edit, row, fixture, WEB_CONTEXT)),
					() -> assertSame(row, rowBizlet.preExecute(ImplicitActionName.ZoomOut, row, null, WEB_CONTEXT)),
					() -> assertSame(item, itemBizlet.preExecute(ImplicitActionName.Add, item, fixture, WEB_CONTEXT)),
					() -> assertSame(item, itemBizlet.preExecute(ImplicitActionName.Edit, item, fixture, WEB_CONTEXT)),
					() -> assertSame(item, itemBizlet.preExecute(ImplicitActionName.ZoomOut, item, null, WEB_CONTEXT)),
					() -> assertSame(fixture, fixtureBizlet.preExecute(ImplicitActionName.OK, fixture, null, WEB_CONTEXT)),
					() -> assertSame(fixture, fixtureBizlet.preExecute(ImplicitActionName.Save, fixture, null, WEB_CONTEXT)));
	}

	/**
	 * With the fixture's Replace Beans set, the row bizlet returns a copy for Add, Edit and ZoomOut (same bizId and
	 * parent, Copy Count one more) but not for Remove, and the fixture bizlet a copy for OK and Save whose rows are
	 * its own.
	 */
	@Test
	void theRowAndFixtureBizletsReturnCopiesWhileTheFixturesReplaceBeansIsSet() throws Exception {
		AgentFrameFixture fixture = AgentFrameFixture.newInstance();
		fixture.setReplaceBeans(Boolean.TRUE);
		AgentFrameFixtureRow row = row(fixture);
		AgentFrameFixtureRowBizlet rowBizlet = new AgentFrameFixtureRowBizlet();
		AgentFrameFixtureRow edited = rowBizlet.preExecute(ImplicitActionName.Edit, row, fixture, WEB_CONTEXT);
		AgentFrameFixtureRow zoomedOut = rowBizlet.preExecute(ImplicitActionName.ZoomOut, row, null, WEB_CONTEXT);
		AgentFrameFixtureRow added = rowBizlet.preExecute(ImplicitActionName.Add, AgentFrameFixtureRow.newInstance(), fixture, WEB_CONTEXT);
		AgentFrameFixture saved = new AgentFrameFixtureBizlet().preExecute(ImplicitActionName.Save, fixture, null, WEB_CONTEXT);
		AgentFrameFixture okd = new AgentFrameFixtureBizlet().preExecute(ImplicitActionName.OK, fixture, null, WEB_CONTEXT);
		AgentFrameFixtureRow savedRow = saved.getRows().get(0);
		assertAll(() -> assertNotSame(row, edited),
					() -> assertEquals(row.getBizId(), edited.getBizId()),
					() -> assertSame(fixture, edited.getParent()),
					() -> assertEquals(Integer.valueOf(1), edited.getCopyCount()),
					() -> assertEquals(Integer.valueOf(0), row.getCopyCount(), "the row itself is not changed"),
					() -> assertNotSame(row, zoomedOut),
					() -> assertSame(fixture, zoomedOut.getParent(), "ZoomOut finds the fixture through the row"),
					() -> assertEquals(Integer.valueOf(1), added.getCopyCount()),
					() -> assertSame(row, rowBizlet.preExecute(ImplicitActionName.Remove, row, null, WEB_CONTEXT)),
					() -> assertNotSame(fixture, saved),
					() -> assertEquals(fixture.getBizId(), saved.getBizId()),
					() -> assertEquals(Integer.valueOf(1), saved.getCopyCount()),
					() -> assertSame(saved, savedRow.getParent(), "the copy's rows are its own"),
					() -> assertNotSame(fixture, okd));
	}

	/**
	 * The item bizlet returns a copy for Edit and ZoomOut while the item's own Replace Beans is set, and for Add while
	 * the fixture's is.
	 */
	@Test
	void theItemBizletReturnsCopiesWhileReplaceBeansIsSet() throws Exception {
		AgentFrameFixture fixture = AgentFrameFixture.newInstance();
		AgentFrameFixtureItem item = AgentFrameFixtureItem.newInstance();
		item.setReplaceBeans(Boolean.TRUE);
		AgentFrameFixtureItemBizlet bizlet = new AgentFrameFixtureItemBizlet();
		AgentFrameFixtureItem edited = bizlet.preExecute(ImplicitActionName.Edit, item, fixture, WEB_CONTEXT);
		AgentFrameFixtureItem zoomedOut = bizlet.preExecute(ImplicitActionName.ZoomOut, item, null, WEB_CONTEXT);
		AgentFrameFixtureItem fresh = AgentFrameFixtureItem.newInstance();
		AgentFrameFixtureItem keptNew = bizlet.preExecute(ImplicitActionName.Add, fresh, fixture, WEB_CONTEXT);
		fixture.setReplaceBeans(Boolean.TRUE);
		AgentFrameFixtureItem added = bizlet.preExecute(ImplicitActionName.Add, fresh, fixture, WEB_CONTEXT);
		assertAll(() -> assertNotSame(item, edited),
					() -> assertEquals(item.getBizId(), edited.getBizId()),
					() -> assertEquals(Integer.valueOf(1), edited.getCopyCount()),
					() -> assertNotSame(item, zoomedOut),
					() -> assertSame(fresh, keptNew, "Add follows the fixture's flag, not the new item's"),
					() -> assertNotSame(fresh, added),
					() -> assertEquals(Integer.valueOf(1), added.getCopyCount()));
	}

	/**
	 * A new note takes the fixture (by bizId), the Kind (by code) and the Category (by bizId) that the Notes grid's
	 * filter parameters give it, as its edit view declares them as new parameters; the grid's query lists the
	 * fixture's notes by its fixtureId parameter.
	 */
	@Test
	void aNewNoteTakesTheNotesGridsNewParameters() throws Exception {
		Persistence persistence = CORE.getPersistence();
		AgentFixtureCategory category = AgentFixtureCategory.newInstance();
		category.setName("Taxi");
		AgentFixtureCategory savedCategory = persistence.save(category);
		AgentFrameFixture fixture = AgentFrameFixture.newInstance();
		fixture.setName("Frames");
		AgentFrameFixture savedFixture = persistence.save(fixture);
		User user = CORE.getUser();
		Customer customer = user.getCustomer();
		Module module = customer.getModule(AgentFrameFixtureNote.MODULE_NAME);
		Document document = module.getDocument(customer, AgentFrameFixtureNote.DOCUMENT_NAME);
		AgentFrameFixtureNote note = AgentFrameFixtureNote.newInstance();
		TreeMap<String, Object> parameters = new TreeMap<>();
		parameters.put(AgentFrameFixtureNote.fixturePropertyName, savedFixture.getBizId());
		parameters.put(AgentFrameFixtureNote.kindPropertyName, "Travel");
		parameters.put(AgentFrameFixtureNote.categoryPropertyName, savedCategory.getBizId());
		SmartClientEditServlet.applyNewParameters(customer, user, (AbstractPersistence) persistence, module, document, note, parameters, UX_UI);
		AgentFrameFixture noteFixture = Objects.requireNonNull(note.getFixture());
		AgentFixtureCategory noteCategory = Objects.requireNonNull(note.getCategory());
		assertAll(() -> assertEquals(savedFixture.getBizId(), noteFixture.getBizId()),
					() -> assertEquals(AgentFrameFixtureNote.Kind.travel, note.getKind()),
					() -> assertEquals(savedCategory.getBizId(), noteCategory.getBizId()));
	}

	/** Makes a row of the fixture's Rows. */
	private static AgentFrameFixtureRow row(AgentFrameFixture fixture) {
		AgentFrameFixtureRow result = AgentFrameFixtureRow.newInstance();
		result.setName("Row");
		fixture.addRowsElement(result);
		return result;
	}

	/** Guards the fixture's edit view for a bean, as the current user sees it. */
	private static ViewGuard guard(AgentFrameFixture fixture) {
		User user = CORE.getUser();
		Customer customer = user.getCustomer();
		Document document = customer.getModule(AgentFrameFixture.MODULE_NAME).getDocument(customer, AgentFrameFixture.DOCUMENT_NAME);
		View view = document.getView(UX_UI, customer, ViewType.edit.toString());
		return ViewGuard.guard(user, document, view, UX_UI, fixture);
	}

	/** Returns the action names of the server event actions among a handler's actions, in order. */
	private static List<String> serverActions(List<EventAction> actions) {
		List<String> result = new ArrayList<>();
		for (EventAction action : actions) {
			if (action instanceof ServerSideActionEventAction server) {
				result.add(server.getActionName());
			}
		}
		return result;
	}
}
