package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeast;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.sail.execution.sc.Locator;
import org.skyve.impl.sail.execution.sc.Locator.InputType;
import org.skyve.impl.sail.execution.sc.Locator.Kind;
import org.skyve.impl.sail.execution.sc.SmartClientAutomationContext;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.step.TestValue;
import org.skyve.metadata.sail.language.step.interaction.TestDataEnter;
import org.skyve.metadata.sail.language.step.interaction.actions.Action;
import org.skyve.metadata.sail.language.step.interaction.actions.Cancel;
import org.skyve.metadata.sail.language.step.interaction.actions.Delete;
import org.skyve.metadata.sail.language.step.interaction.actions.Ok;
import org.skyve.metadata.sail.language.step.interaction.actions.Remove;
import org.skyve.metadata.sail.language.step.interaction.actions.Save;
import org.skyve.metadata.sail.language.step.interaction.actions.ZoomIn;
import org.skyve.metadata.sail.language.step.interaction.actions.ZoomOut;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridNew;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridZoom;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridNew;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridZoom;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionEdit;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionNew;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateCalendar;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateEdit;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateList;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMap;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMenu;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateTree;
import org.skyve.metadata.sail.language.step.interaction.navigation.TestMenu;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.sail.commands.impl.SmartClientButtonCommand;
import org.skyve.sail.commands.impl.SmartClientListGridButtonCommand;
import org.skyve.sail.commands.impl.SmartClientListGridSelectCommand;
import org.skyve.web.UserAgentType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import util.AbstractH2Test;

/**
 * Unit tests of the SmartClient executor's steps that read metadata: the kitchen sink module's views give the locators
 * (generated as a real run generates them), the actions, the relations that lookups, zooms and data grids open, the list
 * grids' queries and models, the generated data and the menus. The browser is a mock {@link SmartClientSelenide}, so the
 * steps are checked for what they ask it to do, for the view they leave the executor on, and for how they fail. The steps
 * that need no metadata are tested in skyve-sail, by {@code SmartClientInterpretedWebDriverExecutorTest}.
 */
class SmartClientInterpretedWebDriverExecutorH2Test extends AbstractH2Test {
	/** The module whose views the tests drive. */
	private static final String MODULE = "kitchensink";

	/** The browser, a mock. */
	private SmartClientSelenide selenide;
	/** The executor under test. */
	private TestExecutor executor;

	/**
	 * Exposes the context stack, so that a test can give the executor a view and read the view it is on.
	 */
	private static final class TestExecutor extends SmartClientInterpretedWebDriverExecutor {
		/**
		 * Creates an executor that drives the mock browser.
		 *
		 * @param selenide	the browser
		 */
		TestExecutor(@Nonnull SmartClientSelenide selenide) {
			super(selenide);
		}

		/**
		 * Starts a desktop automation, as executing a script does before its first step.
		 */
		void start() {
			Automation automation = new Automation();
			automation.setUxui(UxUi.DESKTOP_NAME);
			automation.setUserAgentType(UserAgentType.desktop);
			initialiseAutomation(automation);
		}

		/**
		 * Pushes a view onto the context stack, as navigating to it would.
		 *
		 * @param context	the view
		 */
		void show(@Nonnull SmartClientAutomationContext context) {
			push(context);
		}

		/**
		 * Returns the view on top of the context stack.
		 *
		 * @return the view, or {@code null} if there is none
		 */
		@Nullable SmartClientAutomationContext top() {
			return peek();
		}
	}

	/**
	 * A desktop edit view of a kitchen sink document whose locators are the ones a test names.
	 */
	private static final class Page extends SmartClientAutomationContext {
		/** The locators, by identifier. */
		private final Map<String, List<Locator>> locators = new TreeMap<>();

		/**
		 * Creates a desktop edit view of a kitchen sink document.
		 *
		 * @param documentName	the document
		 */
		Page(@Nonnull String documentName) {
			setModuleName(MODULE);
			setDocumentName(documentName);
			setViewType(ViewType.edit);
			setUxui(UxUi.DESKTOP_NAME);
		}

		/**
		 * Adds the locators of an identifier.
		 *
		 * @param identifier	the identifier, such as {@code RunFromToolbar}
		 * @param found	its locators
		 * @return this
		 */
		@Nonnull Page with(@Nonnull String identifier, @Nonnull Locator... found) {
			locators.put(identifier, List.of(found));
			return this;
		}

		@Override
		public @Nullable List<Locator> getLocators(@Nonnull String identifier) {
			return locators.get(identifier);
		}
	}

	/** Creates the executor, on a desktop automation, with a mock browser whose gestures succeed and that shows no error. */
	@BeforeEach
	void setUpExecutor() {
		selenide = mock(SmartClientSelenide.class);
		executor = new TestExecutor(selenide);
		executor.start();
		// settings from no sources: never this JVM's system properties, environment or properties file
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of()));
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.button(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.dataGridSelect(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.listGridSelect(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.listGridButton(any()))).thenReturn(Boolean.TRUE);
		when(selenide.describeMessages()).thenReturn("no message, question or field error");
	}

	/**
	 * Opens a kitchen sink document's edit view, as a script's {@code navigateEdit} does.
	 *
	 * @param documentName	the document
	 * @return the view's context, with the locators generated from its view
	 */
	private @Nonnull SmartClientAutomationContext edit(@Nonnull String documentName) {
		NavigateEdit edit = new NavigateEdit();
		edit.setModuleName(MODULE);
		edit.setDocumentName(documentName);
		executor.executeNavigateEdit(edit);
		return context();
	}

	/**
	 * Returns the view the executor is on.
	 *
	 * @return the context
	 */
	private @Nonnull SmartClientAutomationContext context() {
		SmartClientAutomationContext result = executor.top();
		assertNotNull(result, "the executor is on no view");
		return result;
	}

	/**
	 * Returns the first locator the view has for an identifier.
	 *
	 * @param identifier	the identifier
	 * @return the locator text
	 */
	private @Nonnull String locator(@Nonnull String identifier) {
		List<Locator> locators = context().getLocators(identifier);
		assertNotNull(locators, identifier + " is not on the view");
		return locators.get(0).getLocator();
	}

	// ------------------------------------------------------------------ navigation

	/** Opening an edit view generates its locators and waits for the browser to show it. */
	@Test
	void navigateEditWaitsForTheView() {
		SmartClientAutomationContext context = edit("KitchenSink");

		assertAll(() -> verify(selenide).get("?a=e&m=kitchensink&d=KitchenSink"),
					() -> verify(selenide).waitForView(MODULE, "KitchenSink"),
					() -> assertNotNull(context.getLocators("lookupDescription")),
					() -> assertNotNull(context.getLocators("Save")),
					() -> assertNotNull(context.getLocators("containerGrid.zoom")));
	}

	/** Each list-like navigation opens its page and waits for the list view, whose list grid locators it generates. */
	@Test
	void listNavigationsWaitForTheList() {
		NavigateList list = new NavigateList();
		list.setModuleName(MODULE);
		list.setQueryName("qModelLookupValues");
		executor.executeNavigateList(list);
		SmartClientAutomationContext listed = context();

		NavigateTree tree = new NavigateTree();
		tree.setModuleName(MODULE);
		tree.setDocumentName("ListAttributes");
		executor.executeNavigateTree(tree);

		NavigateMap map = new NavigateMap();
		map.setModuleName(MODULE);
		map.setDocumentName("ListAttributes");
		map.setGeometryBinding("geometry");
		executor.executeNavigateMap(map);

		NavigateCalendar calendar = new NavigateCalendar();
		calendar.setModuleName(MODULE);
		calendar.setDocumentName("ModelLookupFixture");
		calendar.setModelName("LookupValuesModel");
		executor.executeNavigateCalendar(calendar);

		assertAll(() -> verify(selenide).get("?a=l&m=kitchensink&q=qModelLookupValues"),
					() -> verify(selenide).get("?a=t&m=kitchensink&q=ListAttributes"),
					() -> verify(selenide).get("?a=m&m=kitchensink&q=ListAttributes&b=geometry"),
					() -> verify(selenide).get("?a=c&m=kitchensink&d=ModelLookupFixture&q=LookupValuesModel"),
					() -> verify(selenide, times(4)).waitForList(),
					() -> assertEquals("LookupDescription", listed.getDocumentName()),
					() -> assertNotNull(listed.getLocators("kitchensink.qModelLookupValues.new")),
					() -> assertNotNull(listed.getLocators("kitchensink.qModelLookupValues.select")),
					() -> assertEquals("LookupDescription", context().getDocumentName()));
	}

	// ------------------------------------------------------------------ actions

	/** OK presses the view's OK button, checks for errors, then closes the view and waits for the one under it. */
	@Test
	void okClosesTheViewAndWaitsForTheOneUnder() {
		SmartClientAutomationContext under = edit("KitchenSink");
		edit("LookupDescription");
		String ok = locator("OK");

		executor.executeOk(new Ok());

		assertAll(() -> verify(selenide).button(new SmartClientButtonCommand(ok, null)),
					() -> verify(selenide).verifySuccess(),
					() -> assertSame(under, context()),
					() -> verify(selenide, times(2)).waitForView(MODULE, "KitchenSink"));
	}

	/** Closing a view over a list waits for the list. */
	@Test
	void closingWaitsForTheListUnder() {
		NavigateList list = new NavigateList();
		list.setModuleName(MODULE);
		list.setDocumentName("LookupDescription");
		executor.executeNavigateList(list);
		edit("LookupDescription");

		executor.executeCancel(new Cancel());

		assertAll(() -> assertEquals(ViewType.list, context().getViewType()),
					() -> verify(selenide, times(2)).waitForList());
	}

	/** Closing the only view leaves no view to wait for. */
	@Test
	void closingTheOnlyViewWaitsForNothing() {
		edit("LookupDescription");

		executor.executeZoomOut(new ZoomOut());

		assertAll(() -> assertNull(executor.top()),
					() -> verify(selenide, times(1)).waitForView(anyString(), anyString()),
					() -> verify(selenide, never()).waitForList());
	}

	/** Save with a createView replaces the context with one for the view the browser now shows. */
	@Test
	void saveWithACreateViewReplacesTheContext() {
		SmartClientAutomationContext before = edit("KitchenSink");
		Save save = new Save();
		save.setCreateView(Boolean.FALSE);
		Save plain = new Save();

		executor.executeSave(save);
		SmartClientAutomationContext after = context();
		executor.executeSave(plain);

		assertAll(() -> assertNotSame(before, after),
					() -> assertEquals("KitchenSink", after.getDocumentName()),
					() -> assertNotNull(after.getLocators("Save")),
					() -> assertSame(after, context()),
					() -> verify(selenide, times(2)).verifySuccess());
	}

	/** A confirmation answered no runs nothing: no outcome is checked, and the view stays. */
	@Test
	void aDeclinedActionLeavesTheView() {
		SmartClientAutomationContext view = edit("KitchenSink");
		Delete delete = new Delete();
		delete.setConfirm(Boolean.FALSE);

		executor.executeDelete(delete);

		assertAll(() -> verify(selenide).button(new SmartClientButtonCommand(locator("Delete"), Boolean.FALSE)),
					() -> verify(selenide).trace("    Declined: the action did not run"),
					() -> verify(selenide, never()).verifySuccess(),
					() -> assertSame(view, context()));
	}

	/**
	 * An action allowed to fail leaves its messages for a following check; a view that refused to close stays, and one
	 * that closed is popped.
	 */
	@Test
	void anActionAllowedToFailIsNotChecked() {
		edit("KitchenSink");
		SmartClientAutomationContext view = edit("ContainerGrid");
		when(Boolean.valueOf(selenide.showsView(MODULE, "ContainerGrid"))).thenReturn(Boolean.TRUE, Boolean.FALSE);
		Remove refused = new Remove();
		refused.setTestSuccess(Boolean.FALSE);
		Remove removed = new Remove();
		removed.setTestSuccess(Boolean.FALSE);

		executor.executeRemove(refused);
		boolean stayed = (context() == view);
		executor.executeRemove(removed);

		assertAll(() -> assertTrue(stayed),
					() -> verify(selenide).trace("    The view did not close"),
					() -> verify(selenide, never()).verifySuccess(),
					() -> assertEquals("KitchenSink", context().getDocumentName()));
	}

	/** A view action is pressed by its name, and fails when it is disabled or not on the view. */
	@Test
	void actionPressesTheButtonOrFails() {
		edit("ActionsFixture");
		Action run = new Action();
		run.setActionName("RunFromToolbar");
		Action missing = new Action();
		missing.setActionName("NoSuchAction");
		String button = locator("RunFromToolbar");

		executor.executeAction(run);
		when(Boolean.valueOf(selenide.button(any()))).thenReturn(Boolean.FALSE);
		DomainException disabled = assertThrows(DomainException.class, () -> executor.executeAction(run));
		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeAction(missing));

		assertAll(() -> verify(selenide, times(2)).button(new SmartClientButtonCommand(button, null)),
					() -> verify(selenide, times(1)).verifySuccess(),
					() -> assertEquals("Could not click button [RunFromToolbar]: it is disabled", disabled.getMessage()),
					() -> assertEquals("<NoSuchAction /> is not on the view", notOnView.getMessage()));
	}

	/** An action step that names one of the view's implicit actions presses it. */
	@Test
	void anActionStepNamingAnImplicitActionPressesIt() {
		edit("ActionsFixture");
		Action save = new Action();
		save.setActionName("Save");
		String button = locator("Save");

		executor.executeAction(save);

		assertAll(() -> verify(selenide).button(new SmartClientButtonCommand(button, null)),
					() -> verify(selenide).verifySuccess());
	}

	/** A closing action on a list view fails as a script error: a list view has no actions. */
	@Test
	void aClosingActionOnAListFails() {
		NavigateList list = new NavigateList();
		list.setModuleName(MODULE);
		list.setDocumentName("LookupDescription");
		executor.executeNavigateList(list);
		Cancel cancel = new Cancel();
		cancel.setTestSuccess(Boolean.FALSE);

		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeCancel(cancel));

		assertAll(() -> assertEquals("Document LookupDescription has no view defined for list", e.getMessage()),
					() -> verify(selenide, never()).button(any()),
					() -> assertEquals(ViewType.list, context().getViewType()));
	}

	/** An upload action is not pressed as a button: the step says to use upload. */
	@Test
	void anUploadActionIsRefusedAsAButton() {
		edit("ActionsFixture");
		Action upload = new Action();
		upload.setActionName("ActionsUpload");

		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeAction(upload));

		assertAll(() -> assertEquals("<ActionsUpload /> is an upload action: use <upload action=\"ActionsUpload\" file=\"...\" />", e.getMessage()),
					() -> verify(selenide, never()).button(any()));
	}

	// ------------------------------------------------------------------ views that open

	/** A zoom in opens the related document's view; one refused with testSuccess false opens none. */
	@Test
	void zoomInOpensTheRelatedView() {
		edit("EscapingFixture");
		ZoomIn zoom = new ZoomIn();
		zoom.setBinding("zoomTarget");
		ZoomIn refused = new ZoomIn();
		refused.setBinding("zoomTarget");
		refused.setTestSuccess(Boolean.FALSE);
		String button = locator("zoomTarget.zoomIn");

		executor.executeZoomIn(zoom);
		String opened = context().getDocumentName();
		executor.executeZoomOut(new ZoomOut());
		// the zoom in's first look for a dialog in the way finds none; the one after the click finds its refusal
		when(selenide.dialogKind()).thenReturn(null, "warn");
		when(selenide.dialogMessage()).thenReturn("warn 'Nothing to zoom into'");
		executor.executeZoomIn(refused);

		assertAll(() -> assertEquals("LookupDescription", opened),
					() -> verify(selenide, times(2)).button(new SmartClientButtonCommand(button, null)),
					() -> verify(selenide).waitForView(MODULE, "LookupDescription"),
					() -> verify(selenide).trace("    The zoom in was refused: warn 'Nothing to zoom into'"),
					() -> assertEquals("EscapingFixture", context().getDocumentName()));
	}

	/** A zoom in that is allowed to fail but did not opens the related view as usual. */
	@Test
	void zoomInAllowedToFailThatDidNotOpensTheView() {
		edit("EscapingFixture");
		ZoomIn zoom = new ZoomIn();
		zoom.setBinding("zoomTarget");
		zoom.setTestSuccess(Boolean.FALSE);

		executor.executeZoomIn(zoom);

		assertEquals("LookupDescription", context().getDocumentName());
	}

	/** New and Edit on a lookup description open the related document's view. */
	@Test
	void lookupDescriptionNewAndEditOpenTheRelatedView() {
		edit("KitchenSink");
		String lookup = locator("lookupDescription");
		when(Boolean.valueOf(selenide.lookupDescriptionNew(lookup))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.lookupDescriptionEdit(lookup))).thenReturn(Boolean.TRUE);
		LookupDescriptionNew nu = new LookupDescriptionNew();
		nu.setBinding("lookupDescription");
		LookupDescriptionEdit edit = new LookupDescriptionEdit();
		edit.setBinding("lookupDescription");

		executor.executeLookupDescriptionNew(nu);
		String created = context().getDocumentName();
		executor.executeCancel(new Cancel());
		executor.executeLookupDescriptionEdit(edit);

		assertAll(() -> assertEquals("LookupDescription", created),
					() -> assertEquals("LookupDescription", context().getDocumentName()),
					() -> verify(selenide, times(2)).waitForView(MODULE, "LookupDescription"));
	}

	/** A binding that is not a relation opens no view. */
	@Test
	void aBindingThatIsNotARelationOpensNoView() {
		edit("KitchenSink");
		String text = locator("text");
		when(Boolean.valueOf(selenide.lookupDescriptionEdit(text))).thenReturn(Boolean.TRUE);
		LookupDescriptionEdit edit = new LookupDescriptionEdit();
		edit.setBinding("text");

		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeLookupDescriptionEdit(edit));

		assertEquals("Binding [text] is not a relation, so it does not open a view", e.getMessage());
	}

	/** New and Zoom on a data grid that is not inline open the row's view. */
	@Test
	void dataGridNewAndZoomOpenTheRowsView() {
		edit("KitchenSink");
		DataGridNew nu = new DataGridNew();
		nu.setBinding("containerGrid");
		DataGridZoom zoom = new DataGridZoom();
		zoom.setBinding("containerGrid");
		zoom.setRow(Integer.valueOf(0));

		executor.executeDataGridNew(nu);
		String created = context().getDocumentName();
		executor.executeOk(new Ok());
		executor.executeDataGridZoom(zoom);

		assertAll(() -> assertEquals("ContainerGrid", created),
					() -> assertEquals("ContainerGrid", context().getDocumentName()),
					() -> assertNull(context().getInlineGridBinding()),
					() -> verify(selenide, times(2)).waitForView(MODULE, "ContainerGrid"));
	}

	/** New and Zoom on a list view's grid open the list's document, Zoom after selecting the row. */
	@Test
	void listGridNewAndZoomOnAListView() {
		NavigateList list = new NavigateList();
		list.setModuleName(MODULE);
		list.setDocumentName("LookupDescription");
		executor.executeNavigateList(list);
		String rows = locator("kitchensink.LookupDescription.select");
		String zoomButton = locator("kitchensink.LookupDescription.zoom");
		ListGridNew nu = new ListGridNew();
		ListGridZoom zoom = new ListGridZoom();
		zoom.setRow(Integer.valueOf(2));

		executor.executeListGridNew(nu);
		String created = context().getDocumentName();
		executor.executeCancel(new Cancel());
		executor.executeListGridZoom(zoom);

		assertAll(() -> assertEquals("LookupDescription", created),
					() -> verify(selenide).listGridSelect(new SmartClientListGridSelectCommand(rows, 2)),
					() -> verify(selenide).listGridButton(new SmartClientListGridButtonCommand(zoomButton, null)),
					() -> assertEquals("LookupDescription", context().getDocumentName()),
					() -> verify(selenide, times(2)).waitForView(MODULE, "LookupDescription"));
	}

	/** New on an edit view's list grid opens the document of the grid's query, or of its model. */
	@Test
	void listGridNewOnAnEditViewOpensTheQueryOrModelDocument() {
		edit("EscapingFixture");
		ListGridNew byQuery = new ListGridNew();
		byQuery.setModuleName(MODULE);
		byQuery.setQueryName("qEscapingFixture");
		executor.executeListGridNew(byQuery);
		String queried = context().getDocumentName();
		executor.executeCancel(new Cancel());

		edit("ModelLookupFixture");
		ListGridNew byModel = new ListGridNew();
		byModel.setModelName("LookupValuesModel");
		executor.executeListGridNew(byModel);

		assertAll(() -> assertEquals("ListAttributes", queried),
					() -> assertEquals("LookupDescription", context().getDocumentName()));
	}

	/** New on an edit view's list grid that names a document of the view's own module opens that document. */
	@Test
	void listGridNewOnAnEditViewOpensTheDocumentItNames() {
		executor.show(new Page("KitchenSink").with("kitchensink.LookupDescription.new", Locator.widget(null, Kind.listGrid, null, Integer.valueOf(0), "new", null)));
		ListGridNew nu = new ListGridNew();
		nu.setDocumentName("LookupDescription");

		executor.executeListGridNew(nu);

		assertAll(() -> assertEquals(MODULE, context().getModuleName()),
					() -> assertEquals("LookupDescription", context().getDocumentName()),
					() -> verify(selenide).waitForView(MODULE, "LookupDescription"));
	}

	/**
	 * New on an edit view's list grid that names no list means a list of the view's document, as the step's identifier
	 * does: it opens that document, and fails, saying so, when the view has no such list grid.
	 */
	@Test
	void listGridNewOnAnEditViewNamingNoListMeansTheViewsDocument() {
		executor.show(new Page("KitchenSink"));
		ListGridNew unlocated = new ListGridNew();
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeListGridNew(unlocated));
		executor.show(new Page("KitchenSink").with("kitchensink.KitchenSink.new", Locator.widget(null, Kind.listGrid, null, Integer.valueOf(0), "new", null)));

		executor.executeListGridNew(new ListGridNew());

		assertAll(() -> assertEquals("<ListGridNew /> with identifier [kitchensink.KitchenSink] is not defined", e.getMessage()),
					() -> assertEquals(MODULE, context().getModuleName()),
					() -> assertEquals("KitchenSink", context().getDocumentName()),
					() -> verify(selenide).waitForView(MODULE, "KitchenSink"));
	}

	/** Of an action's or a lookup's renderings, the first that takes the step ends it: the rest are not tried. */
	@Test
	void theFirstRenderingThatTakesAStepEndsIt() {
		executor.show(new Page("ActionsFixture").with("RunFromToolbar", new Locator("first"), new Locator("second")));
		Action run = new Action();
		run.setActionName("RunFromToolbar");
		executor.executeAction(run);
		executor.show(new Page("KitchenSink").with("lookupDescription", new Locator("first"), new Locator("second")));
		when(Boolean.valueOf(selenide.lookupDescriptionNew("first"))).thenReturn(Boolean.TRUE);
		LookupDescriptionNew nu = new LookupDescriptionNew();
		nu.setBinding("lookupDescription");

		executor.executeLookupDescriptionNew(nu);

		assertAll(() -> verify(selenide, never()).button(new SmartClientButtonCommand("second", null)),
					() -> verify(selenide, never()).lookupDescriptionNew("second"),
					() -> assertEquals("LookupDescription", context().getDocumentName()));
	}

	/** A list grid New that the server refused fails before waiting for a view that never shows. */
	@Test
	void aRefusedListGridNewFailsBeforeWaiting() {
		NavigateList list = new NavigateList();
		list.setModuleName(MODULE);
		list.setDocumentName("LookupDescription");
		executor.executeNavigateList(list);
		when(Boolean.valueOf(selenide.listGridButton(any()))).thenReturn(Boolean.FALSE);

		DomainException e = assertThrows(DomainException.class, () -> executor.executeListGridNew(new ListGridNew()));

		assertAll(() -> assertEquals("<ListGridNew /> on list grid [kitchensink.LookupDescription] failed: the grid's button is disabled", e.getMessage()),
					() -> verify(selenide, never()).waitForView(anyString(), anyString()));
	}

	// ------------------------------------------------------------------ generated data

	/** Generated test data is entered into the view's scalar widgets. */
	@Test
	void testDataEnterEntersGeneratedData() {
		edit("LookupDescription");
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);
		TestDataEnter generated = new TestDataEnter();
		TestDataEnter crud = new TestDataEnter();
		crud.setFixture("crud");

		executor.executeTestDataEnter(generated);
		executor.executeTestDataEnter(crud);

		String description = locator("description");
		verify(selenide, atLeast(2)).text(argThat(command -> description.equals(command.locator())));
	}

	// ------------------------------------------------------------------ menus

	/**
	 * Makes a menu step.
	 *
	 * @param item	the item's path
	 * @return the step
	 */
	private static @Nonnull NavigateMenu menu(@Nonnull String item) {
		NavigateMenu result = new NavigateMenu();
		result.setModuleName(MODULE);
		result.setItemName(item);
		return result;
	}

	/** A menu's edit item opens its document's view, and a list item the list, each waited for. */
	@Test
	void navigateMenuOpensTheItemsView() {
		when(Boolean.valueOf(selenide.menu(anyString(), any(), eq(true)))).thenReturn(Boolean.TRUE);

		executor.executeNavigateMenu(menu("Kitchen Sink"));
		String edited = context().getDocumentName();
		executor.executeNavigateMenu(menu("List"));

		assertAll(() -> assertEquals("KitchenSink", edited),
					() -> verify(selenide).menu(anyString(), eq(List.of("Kitchen Sink")), eq(true)),
					() -> verify(selenide).waitForView(MODULE, "KitchenSink"),
					() -> assertEquals(ViewType.list, context().getViewType()),
					() -> assertEquals("ListAttributes", context().getDocumentName()),
					() -> verify(selenide).waitForList());
	}

	/** A menu item that is neither a list nor an edit (a link) leaves the view unknown, so nothing is waited for. */
	@Test
	void navigateMenuToALinkLeavesTheViewUnknown() {
		when(Boolean.valueOf(selenide.menu(anyString(), any(), eq(true)))).thenReturn(Boolean.TRUE);
		executor.executeNavigateMenu(menu("Calendar"));
		edit("KitchenSink");

		executor.executeNavigateMenu(menu("Calendar"));

		assertAll(() -> assertNull(context().getDocumentName()),
					() -> assertNull(context().getViewType()),
					() -> verify(selenide, times(1)).waitForView(anyString(), anyString()),
					() -> verify(selenide, never()).waitForList());
	}

	/** A menu step fails for an item not in the module's menu, windows open over the menu, an item not shown, or a signed out browser. */
	@Test
	void navigateMenuFailures() {
		MetaDataException noItem = assertThrows(MetaDataException.class, () -> executor.executeNavigateMenu(menu("No Such Item")));
		when(Integer.valueOf(selenide.openWindows())).thenReturn(Integer.valueOf(1), Integer.valueOf(0));
		when(selenide.state()).thenReturn("{windows: 1}");
		IllegalStateException windows = assertThrows(IllegalStateException.class, () -> executor.executeNavigateMenu(menu("Kitchen Sink")));
		String windowsMessage = windows.getMessage();
		DomainException notShown = assertThrows(DomainException.class, () -> executor.executeNavigateMenu(menu("Kitchen Sink")));
		String notShownMessage = notShown.getMessage();
		when(Boolean.valueOf(selenide.isLoginPage())).thenReturn(Boolean.TRUE);
		IllegalStateException signedOut = assertThrows(IllegalStateException.class, () -> executor.executeNavigateMenu(menu("Kitchen Sink")));
		String signedOutMessage = signedOut.getMessage();

		assertAll(() -> assertEquals("<navigateMenu /> module kitchensink has no menu item No Such Item", noItem.getMessage()),
					() -> assertTrue(windowsMessage.contains("1 window(s) are open over the menu ({windows: 1}): close them first"), windowsMessage),
					() -> assertTrue(notShownMessage.endsWith("/ Kitchen Sink is not in the menu"), notShownMessage),
					() -> assertTrue(signedOutMessage.startsWith("<navigateMenu /> landed on the login page"), signedOutMessage));
	}

	/** A menu test checks whether the module or an item is shown, as expected; under None nothing is read. */
	@Test
	void testMenuChecksWhatTheMenuShows() {
		when(Boolean.valueOf(selenide.menu(anyString(), eq(List.of()), eq(false)))).thenReturn(Boolean.TRUE);
		TestMenu module = new TestMenu();
		module.setModuleName(MODULE);
		TestMenu absent = new TestMenu();
		absent.setModuleName(MODULE);
		absent.setItemName("List");
		absent.setPresent(Boolean.FALSE);
		TestMenu present = new TestMenu();
		present.setModuleName(MODULE);
		present.setItemName("List");
		TestMenu noItem = new TestMenu();
		noItem.setModuleName(MODULE);
		noItem.setItemName("No Such Item");

		executor.executeTestMenu(module);
		executor.executeTestMenu(absent);
		AssertionError missing = assertThrows(AssertionError.class, () -> executor.executeTestMenu(present));
		String missingMessage = missing.getMessage();
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeTestMenu(noItem));
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(),
													List.of(SailSettings.code().testStrategy(TestStrategy.None).layer())));
		executor.executeTestMenu(present);

		assertAll(() -> assertTrue(missingMessage.contains("/ List to show but it does not"), missingMessage),
					() -> assertEquals("<testMenu /> module kitchensink has no menu item No Such Item", e.getMessage()),
					() -> verify(selenide, times(3)).menu(anyString(), any(), anyBoolean()));
	}

	// ------------------------------------------------------------------ ordered membership

	/** An ordered membership's members are compared in order. */
	@Test
	void testValueOfAnOrderedMembershipComparesTheOrder() {
		executor.show(new Page("OrderedGridFixture").with("members", new Locator("members", InputType.MEMBERSHIP)));
		when(selenide.values("members")).thenReturn(List.of("B|A"));
		TestValue inOrder = new TestValue();
		inOrder.setBinding("members");
		inOrder.setValue("B|A");
		TestValue reordered = new TestValue();
		reordered.setBinding("members");
		reordered.setValue("A|B");

		executor.executeTestValue(inOrder);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeTestValue(reordered));
		String eMessage = e.getMessage();

		assertTrue(eMessage.contains("expected the members [A, B] in that order but they are [B, A]"), eMessage);
	}

	/**
	 * New on an edit view's list grid looks up the list in the step's module, as the step's identifier does: a query of
	 * another module opens its document, and a step that names no list means the view's document in that module, so it
	 * fails when that module has no such document.
	 */
	@Test
	void listGridNewOnAnEditViewLooksUpTheListInTheStepsModule() {
		Locator newButton = Locator.widget(null, Kind.listGrid, null, Integer.valueOf(0), "new", null);
		executor.show(new Page("KitchenSink").with("admin.KitchenSink.new", newButton));
		ListGridNew unlisted = new ListGridNew();
		unlisted.setModuleName("admin");
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeListGridNew(unlisted));
		executor.show(new Page("KitchenSink").with("admin.qContacts.new", newButton));
		ListGridNew queried = new ListGridNew();
		queried.setModuleName("admin");
		queried.setQueryName("qContacts");

		executor.executeListGridNew(queried);

		assertAll(() -> assertEquals("Document KitchenSink does not exist in module admin", e.getMessage()),
					() -> assertEquals("admin", context().getModuleName()),
					() -> assertEquals("Contact", context().getDocumentName()),
					() -> verify(selenide).waitForView("admin", "Contact"));
	}
}
