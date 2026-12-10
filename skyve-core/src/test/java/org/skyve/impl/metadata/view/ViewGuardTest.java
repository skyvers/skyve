package org.skyve.impl.metadata.view;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.view.ViewGuard.Cell;
import org.skyve.impl.metadata.view.ViewGuard.ClientOverrides;
import org.skyve.impl.metadata.view.ViewGuard.Column;
import org.skyve.impl.metadata.view.ViewGuard.Display;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.metadata.view.ViewGuard.Grid;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.metadata.view.ViewGuard.TabState;
import org.skyve.impl.metadata.view.ViewGuard.Zoomable;
import org.skyve.impl.metadata.view.container.Collapsible;
import org.skyve.impl.metadata.view.container.Tab;
import org.skyve.impl.metadata.view.container.TabPane;
import org.skyve.impl.metadata.view.container.VBox;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.event.SetDisabledEventAction;
import org.skyve.impl.metadata.view.event.SetInvisibleEventAction;
import org.skyve.impl.metadata.view.event.ToggleDisabledEventAction;
import org.skyve.impl.metadata.view.event.ToggleVisibilityEventAction;
import org.skyve.impl.metadata.view.reference.ActionReference;
import org.skyve.impl.metadata.view.reference.ExternalReference;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Button;
import org.skyve.impl.metadata.view.widget.Link;
import org.skyve.impl.metadata.view.widget.bound.Label;
import org.skyve.impl.metadata.view.widget.bound.ProgressBar;
import org.skyve.impl.metadata.view.widget.bound.ZoomIn;
import org.skyve.impl.metadata.view.widget.bound.input.CheckBox;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.ColourPicker;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.Comparison;
import org.skyve.impl.metadata.view.widget.bound.input.ContentSignature;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.metadata.view.widget.bound.input.Geometry;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.HTML;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Password;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.RichText;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.metadata.view.widget.bound.input.TextArea;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.TreeGrid;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.SerializableMetaData;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;

/**
 * Tests {@link ViewGuard} against views built in code: which bindings it finds, whether each is visible and enabled
 * through its containers for the bean's conditions, which widget wins when a binding is shown twice, and which event
 * actions a set runs; which operations each grid offers, which cells can be set, and when a zoomIn and a lookup's Edit
 * and New are offered.
 */
class ViewGuardTest {
	private static final String UXUI = "desktop";
	private static final String MODULE_NAME = "m";
	private static final String DOCUMENT_NAME = "D";

	private CustomerImpl customer;
	private DocumentImpl document;
	private User user;

	@BeforeEach
	void setUp() {
		customer = mock(CustomerImpl.class);
		ModuleImpl module = mock(ModuleImpl.class);
		document = mock(DocumentImpl.class);
		user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule(MODULE_NAME)).thenReturn(module);
		when(module.getName()).thenReturn(MODULE_NAME);
		when(module.getDocument(customer, DOCUMENT_NAME)).thenReturn(document);
		when(document.getOwningModuleName()).thenReturn(MODULE_NAME);
		when(document.getName()).thenReturn(DOCUMENT_NAME);
	}

	@Test
	void aWidgetIsVisibleAndEnabledOnlyWhenItAndItsContainersAre() {
		ViewImpl view = editView();
		TextField text = textField("text");
		text.setXmlInvisibleCondition("textHidden");
		text.setXmlDisabledCondition("textDisabled");
		Form form = form(text);
		form.setXmlInvisibleCondition("formHidden");
		form.setXmlDisabledCondition("formDisabled");
		view.getContained().add(form);

		assertAll(() -> assertState(view, Set.of(), "text", true, true),
					() -> assertState(view, Set.of("textHidden"), "text", false, true),
					() -> assertState(view, Set.of("textDisabled"), "text", true, false),
					() -> assertState(view, Set.of("formHidden"), "text", false, true),
					() -> assertState(view, Set.of("formDisabled"), "text", true, false));
	}

	@Test
	void aBoxHidesButDoesNotDisableAndATabDoesBoth() {
		ViewImpl view = editView();
		VBox box = new VBox();
		box.setXmlInvisibleCondition("boxHidden");
		box.getContained().add(form(new CheckBox(), "boxed"));
		List<SerializableMetaData> contained = view.getContained();
		contained.add(box);
		Tab tab = new Tab();
		tab.setTitle("Tab");
		tab.setXmlInvisibleCondition("tabHidden");
		tab.setXmlDisabledCondition("tabDisabled");
		tab.getContained().add(form(new Combo(), "tabbed"));
		TabPane tabs = new TabPane();
		tabs.getTabs().add(tab);
		contained.add(tabs);

		assertAll(() -> assertState(view, Set.of("boxHidden"), "boxed", false, true),
					() -> assertState(view, Set.of("tabHidden"), "tabbed", false, true),
					() -> assertState(view, Set.of("tabDisabled"), "tabbed", true, false),
					() -> assertState(view, Set.of(), "tabbed", true, true));
	}

	/**
	 * A field records its item's own label and help, and the titles the renderers show around it, outermost first: a
	 * tab's always, a form's or box's only when it has a border or can collapse.
	 */
	@Test
	void aFieldRecordsItsItemsLabelAndHelpAndTheTitlesShownAroundIt() {
		ViewImpl view = editView();
		Form labelled = form(textField("labelled"));
		FormItem item = labelled.getRows().get(0).getItems().get(0);
		item.setLabel("Own label");
		item.setHelp("Own help");
		labelled.setBorder(Boolean.TRUE);
		labelled.setBorderTitle("Bordered");
		Form untitled = form(textField("untitled"));
		untitled.setBorderTitle("Not shown");
		VBox box = new VBox();
		box.setBorderTitle("Collapsible");
		box.setCollapsible(Collapsible.closed);
		Form inner = form(textField("boxed"));
		inner.setBorder(Boolean.FALSE);
		inner.setBorderTitle("Not shown either");
		box.getContained().add(inner);
		Tab tab = new Tab();
		tab.setTitle("Tab");
		tab.getContained().add(box);
		TabPane tabs = new TabPane();
		tabs.getTabs().add(tab);
		List<SerializableMetaData> contained = view.getContained();
		contained.add(labelled);
		contained.add(untitled);
		contained.add(tabs);
		ViewGuard guard = guard(view, Set.of());
		Field labelledField = Objects.requireNonNull(guard.getField("labelled"));
		Field untitledField = Objects.requireNonNull(guard.getField("untitled"));
		Field boxedField = Objects.requireNonNull(guard.getField("boxed"));

		assertAll(() -> assertEquals("Own label", labelledField.getLabel()),
					() -> assertEquals("Own help", labelledField.getHelp()),
					() -> assertEquals(List.of("Bordered"), labelledField.getGroup()),
					() -> assertNull(untitledField.getLabel(), "the caller falls back to the attribute's"),
					() -> assertNull(untitledField.getHelp(), "the caller falls back to the attribute's"),
					() -> assertEquals(List.of(), untitledField.getGroup(), "a form with no border shows no title"),
					() -> assertEquals(List.of("Tab", "Collapsible"), boxedField.getGroup()));
	}

	@Test
	void onlyTextWidgetsAndContentUploadsAreDisabledWhenNotEditable() {
		TextField text = textField("text");
		text.setEditable(Boolean.FALSE);
		TextArea area = new TextArea();
		area.setEditable(Boolean.FALSE);
		Spinner spinner = new Spinner();
		spinner.setEditable(Boolean.FALSE);
		TextField editable = textField("editable");
		editable.setEditable(Boolean.TRUE);
		ContentUpload content = new ContentUpload();
		content.setEditable(Boolean.FALSE);
		ContentUpload editableContent = new ContentUpload();
		editableContent.setEditable(Boolean.TRUE);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(text));
		contained.add(form(area, "area"));
		contained.add(form(spinner, "spinner"));
		contained.add(form(editable));
		contained.add(form(content, "content"));
		contained.add(form(editableContent, "editableContent"));

		assertAll(() -> assertState(view, Set.of(), "text", true, false),
					() -> assertState(view, Set.of(), "area", true, false),
					() -> assertState(view, Set.of(), "spinner", true, true),
					() -> assertState(view, Set.of(), "editable", true, true),
					() -> assertState(view, Set.of(), "content", true, false),
					() -> assertState(view, Set.of(), "editableContent", true, true));
	}

	@Test
	void theRowsOfDataGridsAndRepeatersAreNotOnTheView() {
		DataGridBoundColumn gridColumn = new DataGridBoundColumn();
		gridColumn.setBinding("cell");
		WidgetReference gridInput = new WidgetReference();
		gridInput.setWidget(textField(null));
		gridColumn.setInputWidget(gridInput);
		DataGrid grid = new DataGrid();
		grid.setBinding("rows");
		grid.getColumns().add(gridColumn);
		DataGridBoundColumn repeaterColumn = new DataGridBoundColumn();
		repeaterColumn.setBinding("repeated");
		WidgetReference repeaterInput = new WidgetReference();
		repeaterInput.setWidget(textField(null));
		repeaterColumn.setInputWidget(repeaterInput);
		DataRepeater repeater = new DataRepeater();
		repeater.setBinding("others");
		repeater.getColumns().add(repeaterColumn);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(grid);
		contained.add(repeater);
		contained.add(form(textField("after")));

		ViewGuard guard = guard(view, Set.of());
		assertAll(() -> assertNull(guard.getField("cell"), "not on the view"),
					() -> assertNull(guard.getField("repeated")),
					() -> assertNull(guard.getField("rows")),
					() -> assertEquals(Refusal.NOT_ON_VIEW, guard.refuseGet("repeated")),
					() -> assertNotNull(guard.getField("after"), "widgets after a data widget are guarded"));
	}

	@Test
	void aBindingShownTwiceTakesTheWidgetTheUserCanDoMostWith() {
		TextField hidden = textField("twice");
		hidden.setXmlInvisibleCondition("hidden");
		TextField disabled = textField("twice");
		disabled.setXmlDisabledCondition("disabled");
		TextField usable = textField("twice");
		TextField later = textField("twice");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(hidden));
		contained.add(form(disabled));
		contained.add(form(usable));
		contained.add(form(later));
		contained.add(form(textField("first")));

		ViewGuard guard = guard(view, Set.of("hidden", "disabled"));
		Field field = Objects.requireNonNull(guard.getField("twice"));
		assertAll(() -> assertSame(usable, field.getWidget(), "the first of the most capable widgets is kept"),
					() -> assertEquals("twice", field.getBinding()),
					() -> assertTrue(field.isVisible()),
					() -> assertTrue(field.isEnabled()));
	}

	@Test
	void aVisibleWidgetOutranksAnInvisibleOne() {
		TextField hidden = textField("twice");
		hidden.setXmlInvisibleCondition("hidden");
		TextField disabled = textField("twice");
		disabled.setXmlDisabledCondition("disabled");
		TextField alsoHidden = textField("twice");
		alsoHidden.setXmlInvisibleCondition("hidden");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(hidden));
		contained.add(form(disabled));
		contained.add(form(alsoHidden));

		ViewGuard guard = guard(view, Set.of("hidden", "disabled"));
		Field field = Objects.requireNonNull(guard.getField("twice"));
		assertAll(() -> assertSame(disabled, field.getWidget()),
					() -> assertEquals(Refusal.DISABLED, refuseSet(guard, "twice", false)),
					() -> assertNull(guard.refuseGet("twice"), "a disabled field can be read"));
	}

	@Test
	void refusalsSayWhyAndOnlyVisibleFieldsAreListed() {
		TextField hidden = textField("hidden");
		hidden.setXmlInvisibleCondition("isHidden");
		TextField disabled = textField("disabled");
		disabled.setXmlDisabledCondition("isDisabled");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(textField("usable")));
		contained.add(form(hidden));
		contained.add(form(disabled));

		ViewGuard guard = guard(view, Set.of("isHidden", "isDisabled"));
		List<String> visible = new ArrayList<>();
		for (Field field : guard.getVisibleFields()) {
			visible.add(field.getBinding());
		}
		assertAll(() -> assertNull(refuseSet(guard, "usable", false)),
					() -> assertNull(guard.refuseGet("usable")),
					() -> assertEquals(Refusal.INVISIBLE, refuseSet(guard, "hidden", false)),
					() -> assertEquals(Refusal.INVISIBLE, guard.refuseGet("hidden")),
					() -> assertEquals(Refusal.DISABLED, refuseSet(guard, "disabled", false)),
					() -> assertNull(guard.refuseGet("disabled")),
					() -> assertNull(guard.getField("missing"), "not on the view"),
					() -> assertEquals(Refusal.NOT_ON_VIEW, guard.refuseGet("missing")),
					() -> assertEquals(List.of("usable", "disabled"), visible));
	}

	@Test
	void theFocusActionsComeBeforeTheValueChangesThenTheChangeAndBlurActionsAndALookupsPickedOrClearedActions() {
		EventAction focus = new SetDisabledEventAction();
		EventAction change = new RerenderEventAction();
		EventAction blur = new ServerSideActionEventAction();
		TextField text = textField("text");
		text.getBlurActions().add(blur);
		text.getChangedActions().add(change);
		text.getFocusActions().add(focus);
		EventAction picked = new RerenderEventAction();
		EventAction cleared = new SetDisabledEventAction();
		LookupDescription lookup = new LookupDescription();
		lookup.setBinding("lookup");
		lookup.getPickedActions().add(picked);
		lookup.getClearedActions().add(cleared);
		lookup.getEditedActions().add(new RerenderEventAction());
		EventAction mapChange = new RerenderEventAction();
		GeometryMap map = new GeometryMap();
		map.setBinding("map");
		map.getChangedActions().add(mapChange);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(text));
		contained.add(form(lookup));
		contained.add(form(map));
		contained.add(form(new HTML(), "html"));

		ViewGuard guard = guard(view, Set.of());
		Field textField = Objects.requireNonNull(guard.getField("text"));
		Field lookupField = Objects.requireNonNull(guard.getField("lookup"));
		Field mapField = Objects.requireNonNull(guard.getField("map"));
		Field htmlField = Objects.requireNonNull(guard.getField("html"));
		assertAll(() -> assertEquals(List.of(focus), textField.getFocusActions()),
					() -> assertEquals(List.of(change, blur), textField.getSetActions(false)),
					() -> assertEquals(List.of(change, blur), textField.getSetActions(true)),
					() -> assertEquals(List.of(), lookupField.getFocusActions(), "a lookup cannot take the focus"),
					() -> assertEquals(List.of(picked), lookupField.getSetActions(false)),
					() -> assertEquals(List.of(cleared), lookupField.getSetActions(true)),
					() -> assertEquals(List.of(), mapField.getFocusActions(), "changeable but not focusable"),
					() -> assertEquals(List.of(mapChange), mapField.getSetActions(false), "changeable but not focusable"),
					() -> assertEquals(List.of(), htmlField.getFocusActions(), "neither changeable nor focusable"),
					() -> assertEquals(List.of(), htmlField.getSetActions(false), "neither changeable nor focusable"));
	}

	@Test
	void aLookupCannotBePickedOrClearedWhenItsPickOrClearIsDisabled() {
		LookupDescription lookup = new LookupDescription();
		lookup.setBinding("lookup");
		lookup.setXmlDisablePickCondition("pickDisabled");
		lookup.setXmlDisableClearCondition("clearDisabled");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(lookup));
		contained.add(form(textField("text")));

		ViewGuard neither = guard(view, Set.of());
		ViewGuard pickDisabled = guard(view, Set.of("pickDisabled"));
		ViewGuard clearDisabled = guard(view, Set.of("clearDisabled"));
		assertAll(() -> assertNull(refuseSet(neither, "lookup", false)),
					() -> assertNull(refuseSet(neither, "lookup", true)),
					() -> assertEquals(Refusal.DISABLED, refuseSet(pickDisabled, "lookup", false), "a pick"),
					() -> assertNull(refuseSet(pickDisabled, "lookup", true), "a clear while only the pick is disabled"),
					() -> assertEquals(Refusal.DISABLED, refuseSet(clearDisabled, "lookup", true), "a clear"),
					() -> assertNull(refuseSet(clearDisabled, "lookup", false), "a pick while only the clear is disabled"),
					() -> assertNull(clearDisabled.refuseGet("lookup"), "a lookup whose clear is disabled can be read"),
					() -> assertNull(refuseSet(clearDisabled, "text", true), "other widgets have no clear to disable"));
	}

	@Test
	void everyInputWidgetIsGuarded() {
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(new CheckBox(), "checkBox"));
		contained.add(form(new CheckMembership(), "checkMembership"));
		contained.add(form(new ColourPicker(), "colourPicker"));
		contained.add(form(new Combo(), "combo"));
		contained.add(form(new ContentUpload(), "content"));
		contained.add(form(new ContentSignature(), "signature"));
		contained.add(form(new HTML(), "html"));
		contained.add(form(new ListMembership(), "listMembership"));
		contained.add(form(new Comparison(), "comparison"));
		contained.add(form(new LookupDescription(), "lookup"));
		contained.add(form(new Password(), "password"));
		contained.add(form(new Radio(), "radio"));
		contained.add(form(new RichText(), "richText"));
		contained.add(form(new Slider(), "slider"));
		contained.add(form(new Spinner(), "spinner"));
		contained.add(form(new TextArea(), "textArea"));
		contained.add(form(new TextField(), "textField"));
		contained.add(form(new Geometry(), "geometry"));
		contained.add(form(new GeometryMap(), "geometryMap"));
		contained.add(form(new TextField(), null));

		ViewGuard guard = guard(view, Set.of());
		List<String> bindings = new ArrayList<>();
		for (Field field : guard.getVisibleFields()) {
			bindings.add(field.getBinding());
		}
		assertEquals(List.of("checkBox", "checkMembership", "colourPicker", "combo", "content", "signature", "html",
								"listMembership", "comparison", "lookup", "password", "radio", "richText", "slider",
								"spinner", "textArea", "textField", "geometry", "geometryMap"),
						bindings,
						"an unbound widget is left out");
	}

	/**
	 * A data grid offers add, zoom, edit, remove and select only while it is visible and enabled, and each of add, zoom,
	 * edit and remove only while its own disable condition is false; every condition is the bean's.
	 */
	@Test
	void aDataGridOffersAnOperationOnlyWhileVisibleEnabledAndNotDisabled() {
		DataGrid grid = dataGrid("rows", column("name", textField(null)));
		grid.setInline(Boolean.TRUE);
		grid.setXmlInvisibleCondition("gridHidden");
		grid.setXmlDisabledCondition("gridDisabled");
		grid.setXmlDisableAddCondition("addDisabled");
		grid.setXmlDisableZoomCondition("zoomDisabled");
		grid.setXmlDisableEditCondition("editDisabled");
		grid.setXmlDisableRemoveCondition("removeDisabled");
		grid.setTitle("Rows");
		ViewImpl view = editView();
		view.getContained().add(grid);

		Grid usable = grid(view, Set.of(), "rows");
		Grid.Kind kind = usable.getKind();
		assertAll(() -> assertEquals(Grid.Kind.DATA_GRID, kind),
					() -> assertEquals("dataGrid", kind.getCode()),
					() -> assertSame(grid, usable.getWidget()),
					() -> assertEquals("rows", usable.getBinding()),
					() -> assertEquals("Rows", usable.getTitle()),
					() -> assertNull(usable.getQueryName()),
					() -> assertNull(usable.getModelName()),
					() -> assertTrue(usable.isVisible()),
					() -> assertTrue(usable.isEnabled()),
					() -> assertTrue(usable.isInline()),
					() -> assertFalse(usable.isContinueConversation()),
					() -> assertRefusals(view, Set.of(), "rows", null, null, null, null, null),
					() -> assertRefusals(view, Set.of("gridHidden"), "rows", Refusal.INVISIBLE, Refusal.INVISIBLE, Refusal.INVISIBLE, Refusal.INVISIBLE, Refusal.INVISIBLE),
					() -> assertRefusals(view, Set.of("gridDisabled"), "rows", Refusal.DISABLED, Refusal.DISABLED, Refusal.DISABLED, Refusal.DISABLED, Refusal.DISABLED),
					() -> assertRefusals(view, Set.of("addDisabled"), "rows", Refusal.DISABLED, null, null, null, null),
					() -> assertRefusals(view, Set.of("zoomDisabled"), "rows", null, Refusal.DISABLED, null, null, null),
					() -> assertRefusals(view, Set.of("editDisabled"), "rows", null, null, Refusal.DISABLED, null, null),
					() -> assertRefusals(view, Set.of("removeDisabled"), "rows", null, null, null, Refusal.DISABLED, null));
	}

	/**
	 * A data grid that does not show an operation refuses it as not on the view: add, zoom, edit and remove by their
	 * show attributes, all four when the grid is not editable, and edit unless the grid is inline.
	 */
	@Test
	void aDataGridRefusesAnOperationItDoesNotShowAsNotOnTheView() {
		DataGrid noAdd = dataGrid("noAdd", column("name", textField(null)));
		noAdd.setShowAdd(Boolean.FALSE);
		DataGrid noZoom = dataGrid("noZoom", column("name", textField(null)));
		noZoom.setShowZoom(Boolean.FALSE);
		DataGrid noRemove = dataGrid("noRemove", column("name", textField(null)));
		noRemove.setShowRemove(Boolean.FALSE);
		DataGrid noShowEdit = dataGrid("noShowEdit", column("name", textField(null)));
		noShowEdit.setInline(Boolean.TRUE);
		noShowEdit.setShowEdit(Boolean.FALSE);
		DataGrid readOnly = dataGrid("readOnly", column("name", textField(null)));
		readOnly.setInline(Boolean.TRUE);
		readOnly.setEditable(Boolean.FALSE);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(noAdd);
		contained.add(noZoom);
		contained.add(noRemove);
		contained.add(noShowEdit);
		contained.add(readOnly);

		Set<String> none = Set.of();
		Refusal absent = Refusal.NOT_ON_VIEW;
		assertAll(() -> assertRefusals(view, none, "noAdd", absent, null, absent, null, null),
					() -> assertRefusals(view, none, "noZoom", null, absent, absent, null, null),
					() -> assertRefusals(view, none, "noRemove", null, null, absent, absent, null),
					() -> assertRefusals(view, none, "noShowEdit", null, null, absent, null, null),
					() -> assertRefusals(view, none, "readOnly", absent, absent, absent, absent, null));
	}

	@Test
	void aGridInAHiddenOrDisabledContainerOffersNothing() {
		VBox box = new VBox();
		box.setXmlInvisibleCondition("boxHidden");
		box.getContained().add(dataGrid("boxed", column("name", textField(null))));
		Tab tab = new Tab();
		tab.setTitle("Tab");
		tab.setXmlDisabledCondition("tabDisabled");
		tab.getContained().add(listGrid("qTabbed", null));
		TabPane tabs = new TabPane();
		tabs.getTabs().add(tab);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(box);
		contained.add(tabs);

		Refusal hidden = Refusal.INVISIBLE;
		Refusal disabled = Refusal.DISABLED;
		assertAll(() -> assertRefusals(view, Set.of("boxHidden"), "boxed", hidden, hidden, hidden, hidden, hidden),
					() -> assertFalse(grid(view, Set.of("boxHidden"), "boxed").isVisible()),
					() -> assertRefusals(view, Set.of("tabDisabled"), "qTabbed", disabled, disabled, disabled, disabled, disabled),
					() -> assertFalse(grid(view, Set.of("tabDisabled"), "qTabbed").isEnabled()));
	}

	/** A data widget without a binding, or a list widget without a query or model, fails the walk loudly. */
	@Test
	void aGridWithoutTheMetadataThatNamesItFailsLoudly() {
		ViewImpl unbound = editView();
		unbound.getContained().add(new DataGrid());
		ViewImpl unqueried = editView();
		unqueried.getContained().add(new ListGrid());

		assertAll(() -> assertThrows(IllegalStateException.class, () -> guard(unbound, Set.of())),
					() -> assertThrows(IllegalStateException.class, () -> guard(unqueried, Set.of())));
	}

	/**
	 * A data or list repeater is read-only: it offers no operation, not even select, and a data repeater's cells can be
	 * read while it is visible but never set.
	 */
	@Test
	void aRepeaterOffersNothingAndItsCellsCannotBeSet() {
		DataRepeater repeater = new DataRepeater();
		repeater.setBinding("others");
		repeater.getColumns().add(column("repeated", textField(null)));
		repeater.setXmlInvisibleCondition("repeaterHidden");
		ListRepeater listRepeater = new ListRepeater();
		listRepeater.setQueryName("qRepeated");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(repeater);
		contained.add(listRepeater);

		ViewGuard guard = guard(view, Set.of());
		Field cell = Objects.requireNonNull(guard.getCell("othersElementById(1).repeated")).field();
		Field hiddenCell = Objects.requireNonNull(guard(view, Set.of("repeaterHidden")).getCell("othersElementById(1).repeated")).field();
		Refusal absent = Refusal.NOT_ON_VIEW;
		Refusal hidden = Refusal.INVISIBLE;
		assertAll(() -> assertEquals("dataRepeater", grid(view, Set.of(), "others").getKind().getCode()),
					() -> assertEquals("listRepeater", grid(view, Set.of(), "qRepeated").getKind().getCode()),
					() -> assertRefusals(view, Set.of(), "others", absent, absent, absent, absent, absent),
					() -> assertRefusals(view, Set.of(), "qRepeated", absent, absent, absent, absent, absent),
					() -> assertRefusals(view, Set.of("repeaterHidden"), "others", hidden, hidden, hidden, hidden, hidden),
					() -> assertTrue(cell.isVisible()),
					() -> assertEquals(Refusal.DISABLED, cell.refuseSet(false), "a repeater's cell"),
					() -> assertEquals(Refusal.INVISIBLE, hiddenCell.refuseSet(false), "a hidden repeater's cell"),
					() -> assertEquals(List.of(), grid(view, Set.of(), "others").getSelectedActions()),
					() -> assertEquals(List.of(), grid(view, Set.of(), "qRepeated").getColumns(), "a list widget's columns are its query's"));
	}

	/**
	 * A list or tree grid is named by its query, or else its model, with {@code #2} and so on when the name repeats, and
	 * shows each operation unless its show attribute is false.
	 */
	@Test
	void listAndTreeGridsAreNamedByQueryOrModelAndShowWhatTheirAttributesSay() {
		ListGrid first = listGrid("q", null);
		first.setShowAdd(Boolean.FALSE);
		first.setShowZoom(Boolean.FALSE);
		first.setShowEdit(Boolean.FALSE);
		first.setXmlDisableRemoveCondition("removeDisabled");
		first.setSelectedIdBinding("selected");
		first.setContinueConversation(true);
		ListGrid second = listGrid("q", null);
		second.setShowRemove(Boolean.FALSE);
		ListGrid model = listGrid(null, "Model");
		model.setXmlDisableAddCondition("addDisabled");
		model.setXmlDisableZoomCondition("zoomDisabled");
		model.setXmlDisableEditCondition("editDisabled");
		TreeGrid tree = new TreeGrid();
		tree.setQueryName("qTree");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(first);
		contained.add(second);
		contained.add(model);
		contained.add(tree);

		ViewGuard guard = guard(view, Set.of());
		List<String> names = new ArrayList<>();
		for (Grid grid : guard.getGrids()) {
			names.add(grid.getName());
		}
		Grid firstGrid = grid(view, Set.of(), "q");
		Grid treeGrid = grid(view, Set.of(), "qTree");
		Refusal absent = Refusal.NOT_ON_VIEW;
		Refusal disabled = Refusal.DISABLED;
		assertAll(() -> assertEquals(List.of("q", "q#2", "Model", "qTree"), names),
					() -> assertNull(guard.getGrid("missing")),
					() -> assertEquals(Grid.Kind.LIST_GRID, firstGrid.getKind()),
					() -> assertEquals("q", firstGrid.getQueryName()),
					() -> assertNull(firstGrid.getBinding()),
					() -> assertEquals("selected", firstGrid.getSelectedIdBinding()),
					() -> assertTrue(firstGrid.isContinueConversation()),
					() -> assertFalse(firstGrid.isInline()),
					() -> assertEquals("Model", grid(view, Set.of(), "Model").getModelName()),
					() -> assertEquals("treeGrid", treeGrid.getKind().getCode()),
					() -> assertRefusals(view, Set.of(), "q", absent, absent, absent, null, null),
					() -> assertRefusals(view, Set.of("removeDisabled"), "q", absent, absent, absent, disabled, null),
					() -> assertRefusals(view, Set.of(), "q#2", null, null, null, absent, null),
					() -> assertRefusals(view, Set.of("addDisabled", "zoomDisabled", "editDisabled"), "Model", disabled, disabled, disabled, null, null),
					() -> assertRefusals(view, Set.of(), "qTree", null, null, null, null, null));
	}

	@Test
	void aGridGivesItsHandlersActions() {
		EventAction added = new RerenderEventAction();
		EventAction edited = new ServerSideActionEventAction();
		EventAction removed = new SetDisabledEventAction();
		EventAction selected = new ServerSideActionEventAction();
		DataGrid dataGrid = dataGrid("rows", column("name", textField(null)));
		dataGrid.getAddedActions().add(added);
		dataGrid.getEditedActions().add(edited);
		dataGrid.getRemovedActions().add(removed);
		dataGrid.getSelectedActions().add(selected);
		ListGrid listGrid = listGrid("q", null);
		listGrid.getEditedActions().add(edited);
		listGrid.getRemovedActions().add(removed);
		listGrid.getSelectedActions().add(selected);
		DataRepeater repeater = new DataRepeater();
		repeater.setBinding("others");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(dataGrid);
		contained.add(listGrid);
		contained.add(repeater);

		Grid data = grid(view, Set.of(), "rows");
		Grid list = grid(view, Set.of(), "q");
		Grid repeated = grid(view, Set.of(), "others");
		assertAll(() -> assertEquals(List.of(added), data.getAddedActions()),
					() -> assertEquals(List.of(edited), data.getEditedActions()),
					() -> assertEquals(List.of(removed), data.getRemovedActions()),
					() -> assertEquals(List.of(selected), data.getSelectedActions()),
					() -> assertEquals(List.of(), list.getAddedActions(), "a list grid has no added handler"),
					() -> assertEquals(List.of(edited), list.getEditedActions()),
					() -> assertEquals(List.of(removed), list.getRemovedActions()),
					() -> assertEquals(List.of(selected), list.getSelectedActions()),
					() -> assertEquals(List.of(), repeated.getEditedActions()),
					() -> assertEquals(List.of(), repeated.getRemovedActions()),
					() -> assertNull(repeated.getSelectedIdBinding()));
	}

	/**
	 * A cell can be set only in an inline, editable grid that offers edit, through a column that is not
	 * {@code editable="false"}, whose widget is not disabled nor a read-only text widget, and whose binding is not an
	 * implicit attribute. It is visible while its grid is, whatever its widget's own invisible condition says.
	 */
	@Test
	void aCellCanBeSetOnlyInAnInlineGridThroughAnEditableColumnAndWidget() {
		ViewImpl view = cellFixture();
		Set<String> none = Set.of();
		ViewGuard usable = guard(view, none);
		Grid lines = Objects.requireNonNull(usable.getGrid("lines"));
		Column nameColumn = Objects.requireNonNull(lines.getColumn("name"));
		Cell cell = Objects.requireNonNull(usable.getCell("linesElementById(row1).name"));
		assertAll(() -> assertNull(cellRefusal(view, none, "lines", "name")),
					() -> assertEquals("row1", cell.rowId()),
					() -> assertEquals("lines", cell.grid().getName()),
					() -> assertEquals("name", cell.column().getBinding()),
					() -> assertEquals("Line name", cell.field().getLabel(), "a cell's label is its column's title"),
					() -> assertEquals("name", cell.field().getBinding()),
					() -> assertNull(usable.getField("name"), "a cell is not a field of the view"),
					() -> assertTrue(nameColumn.isEditable()),
					() -> assertSame(nameColumn.getField(), cell.field()),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, none, "lines", "code"), "a column that is not editable"),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, Set.of("lockedDisabled"), "lines", "locked"), "a disabled widget"),
					() -> assertNull(cellRefusal(view, none, "lines", "locked")),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, none, "lines", "fixed"), "a read-only text widget"),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, none, "lines", Bean.BIZ_KEY), "a read-only binding"),
					() -> assertNull(cellRefusal(view, Set.of("widgetHidden"), "lines", "hiddenWidget"), "the widget's invisible condition is ignored"),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, Set.of("editDisabled"), "lines", "name"), "a grid whose edit is disabled"),
					() -> assertEquals(Refusal.INVISIBLE, cellRefusal(view, Set.of("linesHidden"), "lines", "name"), "a hidden grid"),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, none, "rows", "name"), "a grid that is not inline"),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, none, "ticks", "name"), "showEdit false"));
	}

	/**
	 * A check box cell can be ticked in a grid whose {@code showEdit} is false (as SmartClient), a lookup cell can be
	 * picked but offers no Edit or New, and a container column of buttons and links has no binding and no cell rule.
	 */
	@Test
	void aCellsCheckBoxLookupAndContainerColumnFollowTheirGrid() {
		ViewImpl view = cellFixture();
		Set<String> none = Set.of();
		ViewGuard usable = guard(view, none);
		List<Column> lineColumns = Objects.requireNonNull(usable.getGrid("lines")).getColumns();
		Column containerColumn = lineColumns.get(lineColumns.size() - 1);
		Field lookupCell = Objects.requireNonNull(usable.getCell("linesElementById(row1).category")).field();
		assertAll(() -> assertNull(lookupCell.refuseSet(false), "a lookup cell can be picked"),
					() -> assertEquals(Refusal.NOT_ON_VIEW, lookupCell.refuseEdit(), "no Edit in a grid cell"),
					() -> assertEquals(Refusal.NOT_ON_VIEW, lookupCell.refuseAdd(), "no New in a grid cell"),
					() -> assertNull(cellRefusal(view, none, "ticks", "include"), "a check box can be ticked with showEdit false"),
					() -> assertEquals(Refusal.DISABLED, cellRefusal(view, Set.of("ticksEditDisabled"), "ticks", "include"), "but not when edit is disabled"),
					() -> assertNull(containerColumn.getBinding()),
					() -> assertNull(containerColumn.getField()),
					() -> assertFalse(containerColumn.isEditable()));
	}

	/**
	 * Builds the view the cell tests guard: an edit view with an inline grid {@code lines} (whose container column holds a
	 * button, an action link and an external link), a grid {@code rows} that is not inline, and an inline grid
	 * {@code ticks} whose {@code showEdit} is false.
	 *
	 * @return the view
	 */
	private static ViewImpl cellFixture() {
		DataGridBoundColumn code = column("code", textField(null));
		code.setEditable(Boolean.FALSE);
		TextField locked = textField(null);
		locked.setXmlDisabledCondition("lockedDisabled");
		TextField fixed = textField(null);
		fixed.setEditable(Boolean.FALSE);
		TextField hiddenWidget = textField(null);
		hiddenWidget.setXmlInvisibleCondition("widgetHidden");
		DataGridBoundColumn name = column("name", textField(null));
		name.setTitle("Line name");
		Button button = new Button();
		button.setActionName("Act");
		Link actionLink = new Link();
		actionLink.setReference(new ActionReference());
		Link externalLink = new Link();
		externalLink.setReference(new ExternalReference());
		DataGridContainerColumn container = new DataGridContainerColumn();
		List<MetaData> widgets = container.getWidgets();
		widgets.add(button);
		widgets.add(actionLink);
		widgets.add(externalLink);
		DataGrid inline = dataGrid("lines",
									name,
									code,
									column("locked", locked),
									column("fixed", fixed),
									column(Bean.BIZ_KEY, textField(null)),
									column("hiddenWidget", hiddenWidget),
									column("category", new LookupDescription()),
									container);
		inline.setInline(Boolean.TRUE);
		inline.setXmlInvisibleCondition("linesHidden");
		inline.setXmlDisabledCondition("linesDisabled");
		inline.setXmlDisableEditCondition("editDisabled");
		DataGrid notInline = dataGrid("rows", column("name", textField(null)));
		DataGrid noShowEdit = dataGrid("ticks", column("name", textField(null)), column("include", new CheckBox()));
		noShowEdit.setInline(Boolean.TRUE);
		noShowEdit.setShowEdit(Boolean.FALSE);
		noShowEdit.setXmlDisableEditCondition("ticksEditDisabled");
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(inline);
		contained.add(notInline);
		contained.add(noShowEdit);
		return view;
	}

	/**
	 * The walk evaluates the conditions the view's client-only event actions read: each {@code setDisabled} and
	 * {@code setInvisible} action's (not the literals {@code true} and {@code false}), and the own conditions of each
	 * toggle's target; a view with none evaluates nothing.
	 */
	@Test
	void theWalkSnapshotsTheConditionsClientOnlyActionsRead() {
		ClientFixture fixture = clientFixture();
		Map<String, Boolean> conditions = guard(fixture.view(), Set.of("allowed", "targetHidden")).getClientConditions();
		ViewImpl plain = editView();
		plain.getContained().add(form(textField("text")));
		assertAll(() -> assertEquals(Map.of("notAllowed", Boolean.FALSE,
												"notShown", Boolean.FALSE,
												"targetDisabled", Boolean.FALSE,
												"targetHidden", Boolean.TRUE),
										conditions),
					() -> assertEquals(Map.of(), guard(plain, Set.of("allowed")).getClientConditions()));
	}

	/**
	 * A forced state stands in for the field's own condition in both directions, as SmartClient's server takes and sends
	 * every client-only action's target, and an enclosing container still hides or disables it; a binding with no forced
	 * state, or a guard with no record, follows its conditions.
	 */
	@Test
	void aForcedStateStandsInForTheFieldsOwnCondition() {
		ClientFixture fixture = clientFixture();
		ViewImpl view = fixture.view();
		ClientOverrides overrides = new ClientOverrides();
		overrides.answered(Map.of("notAllowed", Boolean.TRUE, "notShown", Boolean.TRUE));
		overrides.apply(fixture.setDisabled(), guard(view, Set.of()));
		overrides.apply(fixture.setInvisible(), guard(view, Set.of()));
		ClientOverrides revealing = new ClientOverrides();
		revealing.answered(Map.of("targetDisabled", Boolean.TRUE, "targetHidden", Boolean.TRUE));
		revealing.apply(fixture.toggleDisabled(), guard(view, Set.of()));
		revealing.apply(fixture.toggleVisibility(), guard(view, Set.of()));
		Field forced = Objects.requireNonNull(guard(view, Set.of(), overrides).getField("target"));
		Field revealed = Objects.requireNonNull(guard(view, Set.of("targetDisabled", "targetHidden"), revealing).getField("target"));
		Field inHiddenForm = Objects.requireNonNull(guard(view, Set.of("targetDisabled", "targetHidden", "formHidden", "formDisabled"), revealing).getField("target"));
		Field unforced = Objects.requireNonNull(guard(view, Set.of("targetDisabled"), overrides).getField("trigger"));
		Field noRecord = Objects.requireNonNull(guard(view, Set.of("targetDisabled", "targetHidden"), null).getField("target"));
		assertAll(() -> assertFalse(forced.isVisible(), "forced hidden"),
					() -> assertFalse(forced.isEnabled(), "forced disabled"),
					() -> assertEquals(Refusal.INVISIBLE, forced.refuseSet(false)),
					() -> assertTrue(revealed.isVisible(), "forced shown over its condition"),
					() -> assertTrue(revealed.isEnabled(), "forced enabled over its condition"),
					() -> assertNull(revealed.refuseSet(false), "set over its condition"),
					() -> assertFalse(inHiddenForm.isVisible(), "its form still hides it"),
					() -> assertFalse(inHiddenForm.isEnabled(), "its form still disables it"),
					() -> assertTrue(unforced.isVisible()),
					() -> assertTrue(unforced.isEnabled()),
					() -> assertFalse(noRecord.isVisible()),
					() -> assertFalse(noRecord.isEnabled()),
					() -> assertEquals(List.of("target"), List.copyOf(overrides.getBindings())));
	}

	/**
	 * A {@code setDisabled} or {@code setInvisible} forces its condition's value as of the last answer, not as the bean
	 * has it now; a toggle flips the forced state, or the target's own condition as of the last answer; an answer forgets
	 * every forced state; a target with no field on the view is left alone; the literals read as themselves.
	 */
	@Test
	void anActionForcesItsTargetFromTheLastAnswer() {
		ClientFixture fixture = clientFixture();
		ViewImpl view = fixture.view();
		ClientOverrides overrides = new ClientOverrides();
		overrides.answered(guard(view, Set.of("notAllowed", "notShown")).getClientConditions());
		// the bean changed since the answer: live, the target would be enabled and shown
		ViewGuard now = guard(view, Set.of());
		overrides.apply(fixture.setDisabled(), now);
		overrides.apply(fixture.setInvisible(), now);
		Boolean setDisabled = overrides.getDisabled("target");
		Boolean setInvisible = overrides.getInvisible("target");
		overrides.apply(fixture.toggleDisabled(), now);
		overrides.apply(fixture.toggleVisibility(), now);
		Boolean toggledDisabled = overrides.getDisabled("target");
		Boolean toggledInvisible = overrides.getInvisible("target");
		ClientOverrides own = new ClientOverrides();
		own.answered(Map.of("targetDisabled", Boolean.TRUE, "targetHidden", Boolean.FALSE));
		own.apply(fixture.toggleDisabled(), now);
		own.apply(fixture.toggleVisibility(), now);
		ClientOverrides literal = new ClientOverrides();
		literal.answered(Map.of());
		literal.apply(setDisabled("target", "true"), now);
		literal.apply(setInvisible("target", "false"), now);
		literal.apply(setDisabled("nowhere", "true"), now);
		overrides.answered(Map.of());
		assertAll(() -> assertEquals(Boolean.TRUE, setDisabled, "disabled as answered"),
					() -> assertEquals(Boolean.TRUE, setInvisible, "hidden as answered"),
					() -> assertEquals(Boolean.FALSE, toggledDisabled, "the forced state flipped"),
					() -> assertEquals(Boolean.FALSE, toggledInvisible, "the forced state flipped"),
					() -> assertEquals(Boolean.FALSE, own.getDisabled("target"), "its own condition flipped"),
					() -> assertEquals(Boolean.TRUE, own.getInvisible("target"), "its own condition flipped"),
					() -> assertEquals(Boolean.TRUE, literal.getDisabled("target")),
					() -> assertEquals(Boolean.FALSE, literal.getInvisible("target")),
					() -> assertNull(literal.getDisabled("nowhere"), "no field, nothing done"),
					() -> assertTrue(overrides.isEmpty(), "an answer forgets them"),
					() -> assertFalse(own.isEmpty()));
	}

	/**
	 * A condition that was not snapshotted at the last answer, or an action that is not client-only, is a fault, not a
	 * silent guess.
	 */
	@Test
	void aMissingSnapshotOrAServerActionIsRefused() {
		ClientFixture fixture = clientFixture();
		ViewGuard now = guard(fixture.view(), Set.of());
		ClientOverrides overrides = new ClientOverrides();
		RerenderEventAction rerender = new RerenderEventAction();
		SetDisabledEventAction setDisabled = fixture.setDisabled();
		assertAll(() -> assertThrows(IllegalStateException.class, () -> overrides.apply(setDisabled, now)),
					() -> assertThrows(IllegalArgumentException.class, () -> overrides.apply(rerender, now)),
					() -> assertTrue(overrides.isEmpty()));
	}

	/**
	 * The view the client-only action tests guard: a check box {@code target} (with its own disabled and invisible
	 * conditions) in a form that can be hidden and disabled, and a text field {@code trigger} whose change handler holds
	 * the four client-only actions on it.
	 *
	 * @param view the view
	 * @param setDisabled {@code setDisabled target enabled="allowed"}
	 * @param setInvisible {@code setInvisible target visible="shown"}
	 * @param toggleDisabled {@code toggleDisabled target}
	 * @param toggleVisibility {@code toggleVisibility target}
	 */
	private record ClientFixture(ViewImpl view,
									SetDisabledEventAction setDisabled,
									SetInvisibleEventAction setInvisible,
									ToggleDisabledEventAction toggleDisabled,
									ToggleVisibilityEventAction toggleVisibility) {
		// data only
	}

	/**
	 * Builds the view the client-only action tests guard.
	 *
	 * @return the view and its actions
	 */
	private static ClientFixture clientFixture() {
		CheckBox target = new CheckBox();
		target.setBinding("target");
		target.setXmlDisabledCondition("targetDisabled");
		target.setXmlInvisibleCondition("targetHidden");
		Form targetForm = form(target);
		targetForm.setXmlInvisibleCondition("formHidden");
		targetForm.setXmlDisabledCondition("formDisabled");
		SetDisabledEventAction setDisabled = new SetDisabledEventAction();
		setDisabled.setBinding("target");
		setDisabled.setXmlEnabledCondition("allowed");
		SetInvisibleEventAction setInvisible = new SetInvisibleEventAction();
		setInvisible.setBinding("target");
		setInvisible.setXmlVisibleCondition("shown");
		ToggleDisabledEventAction toggleDisabled = new ToggleDisabledEventAction();
		toggleDisabled.setBinding("target");
		ToggleVisibilityEventAction toggleVisibility = new ToggleVisibilityEventAction();
		toggleVisibility.setBinding("target");
		TextField trigger = textField("trigger");
		List<EventAction> changed = trigger.getChangedActions();
		changed.add(setDisabled);
		changed.add(setInvisible);
		changed.add(toggleDisabled);
		changed.add(toggleVisibility);
		changed.add(setDisabled("target", "true"));
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(trigger));
		contained.add(targetForm);
		return new ClientFixture(view, setDisabled, setInvisible, toggleDisabled, toggleVisibility);
	}

	/** Builds a {@code setDisabled} action. */
	private static SetDisabledEventAction setDisabled(String binding, String disabledCondition) {
		SetDisabledEventAction result = new SetDisabledEventAction();
		result.setBinding(binding);
		result.setXmlDisabledCondition(disabledCondition);
		return result;
	}

	/** Builds a {@code setInvisible} action. */
	private static SetInvisibleEventAction setInvisible(String binding, String invisibleCondition) {
		SetInvisibleEventAction result = new SetInvisibleEventAction();
		result.setBinding(binding);
		result.setXmlInvisibleCondition(invisibleCondition);
		return result;
	}

	/**
	 * Blurbs, labels with their own text or a binding's value, links and progress bars are recorded as display
	 * widgets, in view order, visible or not, with the titles shown around them; a label for a field, and a display
	 * widget in a data grid's column, are not. A bound one answers for its binding: the first visible one, which makes
	 * the binding readable, hidden ones refused as invisible.
	 */
	@Test
	void displayWidgetsAreRecordedOutsideDataGridsInViewOrder() {
		ViewImpl view = editView();
		Blurb blurb = new Blurb();
		blurb.setMarkup("Some <b>markup</b>");
		Form bordered = form(blurb);
		bordered.setBorder(Boolean.TRUE);
		bordered.setBorderTitle("Notes");
		Label hiddenLabel = new Label();
		hiddenLabel.setValue("Hidden");
		hiddenLabel.setXmlInvisibleCondition("hidden");
		Label forLabel = new Label();
		forLabel.setValue("For a field");
		forLabel.setFor("text");
		Link link = new Link();
		link.setValue("A link");
		link.setReference(new ActionReference());
		ProgressBar hiddenBar = new ProgressBar();
		hiddenBar.setBinding("progress");
		hiddenBar.setXmlInvisibleCondition("hidden");
		ProgressBar shownBar = new ProgressBar();
		shownBar.setBinding("progress");
		Label onlyHidden = new Label();
		onlyHidden.setBinding("secretive");
		onlyHidden.setXmlInvisibleCondition("hidden");
		Blurb inGrid = new Blurb();
		inGrid.setMarkup("In a cell");
		DataGridContainerColumn container = new DataGridContainerColumn();
		container.getWidgets().add(inGrid);
		List<SerializableMetaData> contained = view.getContained();
		contained.add(bordered);
		contained.add(form(hiddenLabel));
		contained.add(form(forLabel));
		contained.add(form(link));
		contained.add(form(hiddenBar));
		contained.add(form(shownBar));
		contained.add(form(onlyHidden));
		contained.add(dataGrid("rows", container));
		ViewGuard guard = guard(view, Set.of("hidden"));

		List<Display> displays = guard.getDisplays();
		List<Display.Kind> kinds = new ArrayList<>();
		for (Display display : displays) {
			kinds.add(display.getKind());
		}
		Display progress = Objects.requireNonNull(guard.getDisplay("progress"));
		assertAll(() -> assertEquals(List.of(Display.Kind.BLURB, Display.Kind.LABEL, Display.Kind.LINK, Display.Kind.PROGRESS_BAR,
												Display.Kind.PROGRESS_BAR, Display.Kind.LABEL), kinds),
					() -> assertSame(blurb, displays.get(0).getWidget()),
					() -> assertEquals(List.of("Notes"), displays.get(0).getGroup()),
					() -> assertTrue(displays.get(0).isVisible()),
					() -> assertFalse(displays.get(1).isVisible(), "hidden"),
					() -> assertNull(displays.get(2).getBinding()),
					() -> assertEquals("progressBar", Display.Kind.PROGRESS_BAR.getName()),
					() -> assertSame(shownBar, progress.getWidget(), "the visible one"),
					() -> assertEquals("progress", progress.getBinding()),
					() -> assertNull(guard.refuseGet("progress"), "a progress bar shows it"),
					() -> assertEquals(Refusal.INVISIBLE, guard.refuseGet("secretive")),
					() -> assertEquals(Refusal.NOT_ON_VIEW, guard.refuseGet("nothing")),
					() -> assertNull(guard.getDisplay("nothing")));
	}

	/**
	 * Each tab is recorded in view order, an outer tab before the tabs inside it, with its title and the groups it is
	 * in; it is hidden when it, its tab pane or an enclosing tab, tab pane or box is invisible, and disabled when it, its
	 * tab pane or an enclosing tab or tab pane is disabled (a box has no disabled condition). A view with no tab has none.
	 */
	@Test
	void aTabIsHiddenOrDisabledByItselfItsTabPaneAndItsContainers() {
		Tab inner = tab("Inner", "innerHidden", "innerDisabled");
		TabPane innerPane = tabPane("innerPane", inner);
		VBox box = new VBox();
		box.setBorder(Boolean.TRUE);
		box.setBorderTitle("Box");
		box.setXmlInvisibleCondition("boxHidden");
		box.getContained().add(innerPane);
		Tab outer = tab("Outer", "outerHidden", "outerDisabled");
		outer.getContained().add(box);
		Tab plain = tab("Plain", null, null);
		ViewImpl view = editView();
		view.getContained().add(tabPane("outerPane", outer, plain));
		ViewImpl noTabs = editView();
		noTabs.getContained().add(form(textField("text")));
		List<TabState> tabs = guard(view, Set.of()).getTabs();
		List<String> titles = new ArrayList<>();
		for (TabState tab : tabs) {
			titles.add(tab.getTitle());
		}

		assertAll(() -> assertEquals(List.of("Outer", "Inner", "Plain"), titles),
					() -> assertSame(inner, tabs.get(1).getTab()),
					() -> assertEquals(List.of(), tabs.get(0).getGroup()),
					() -> assertEquals(List.of("Outer", "Box"), tabs.get(1).getGroup()),
					() -> assertEquals(List.of(), guard(noTabs, Set.of()).getTabs()),
					// visible Outer, Inner and Plain; then enabled Outer, Inner and Plain
					() -> assertTabs(view, Set.of(), "TTT", "TTT"),
					() -> assertTabs(view, Set.of("innerHidden"), "TFT", "TTT"),
					() -> assertTabs(view, Set.of("innerDisabled"), "TTT", "TFT"),
					() -> assertTabs(view, Set.of("innerPaneHidden"), "TFT", "TTT"),
					() -> assertTabs(view, Set.of("innerPaneDisabled"), "TTT", "TFT"),
					() -> assertTabs(view, Set.of("boxHidden"), "TFT", "TTT"),
					() -> assertTabs(view, Set.of("outerHidden"), "FFT", "TTT"),
					() -> assertTabs(view, Set.of("outerDisabled"), "TTT", "FFT"),
					() -> assertTabs(view, Set.of("outerPaneHidden"), "FFF", "TTT"),
					() -> assertTabs(view, Set.of("outerPaneDisabled"), "TTT", "FFF"));
	}

	@Test
	void getCellNeedsTheElementBindingOfABoundColumnOfAGrid() {
		DataGrid hidden = dataGrid("lines", column("name", textField(null)));
		hidden.setXmlInvisibleCondition("firstHidden");
		DataGrid shown = dataGrid("lines", column("name", textField(null)));
		shown.setInline(Boolean.TRUE);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(hidden);
		contained.add(shown);
		contained.add(listGrid("q", null));

		ViewGuard guard = guard(view, Set.of("firstHidden"));
		Cell cell = Objects.requireNonNull(guard.getCell("linesElementById(1).name"));
		assertAll(() -> assertEquals("lines#2", cell.grid().getName(), "the cell the user can do most with"),
					() -> assertNull(cell.field().refuseSet(false)),
					() -> assertNull(guard.getCell("lines")),
					() -> assertNull(guard.getCell("ElementById(1).name"), "no grid binding"),
					() -> assertNull(guard.getCell("linesElementById().name"), "no row id"),
					() -> assertNull(guard.getCell("linesElementById(1"), "not closed"),
					() -> assertNull(guard.getCell("linesElementById(1)"), "no column"),
					() -> assertNull(guard.getCell("linesElementById(1)."), "an empty column"),
					() -> assertNull(guard.getCell("linesElementById(1)name"), "no dot after the row id"),
					() -> assertNull(guard.getCell("linesElementById(1).missing"), "no such column"),
					() -> assertNull(guard.getCell("othersElementById(1).name"), "no such grid"),
					() -> assertNull(guard.getCell("qElementById(1).name"), "a list grid has no cells"),
					() -> assertNull(guard.getCell("linesElementById(a.b).name"), "a row id with a dot"),
					() -> assertNull(guard.getCell("linesElementById((1).name"), "a row id with a parenthesis"),
					() -> assertNull(guard.getCell("linesElementById(x[0]).name"), "a row id with an index"),
					() -> assertNull(guard.getCell("linesElementById(1]).name"), "a row id with a bracket"),
					() -> assertNull(guard.getCell("linesElementById(linesElementById(1).name).name"), "a nested element binding"));
	}

	/**
	 * A zoomIn widget outside data widgets is offered while it is visible and enabled and its association has a value;
	 * of several for one binding, the one the user can do most with is kept.
	 */
	@Test
	void aZoomInIsRefusedWhenHiddenDisabledOrItsAssociationIsEmpty() {
		ZoomIn full = zoomIn("full");
		full.setXmlInvisibleCondition("fullHidden");
		full.setXmlDisabledCondition("fullDisabled");
		ZoomIn hiddenTwice = zoomIn("twice");
		hiddenTwice.setXmlInvisibleCondition("fullHidden");
		ZoomIn usableTwice = zoomIn("twice");
		DataGridContainerColumn container = new DataGridContainerColumn();
		container.getWidgets().add(zoomIn("inGrid"));
		DataGrid grid = dataGrid("rows", container);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(full));
		contained.add(form(zoomIn("empty")));
		contained.add(form(hiddenTwice));
		contained.add(form(usableTwice));
		contained.add(grid);

		Map<String, Object> values = Map.of("full", "value", "twice", "value");
		ViewGuard usable = zoomGuard(view, Set.of(), values);
		Zoomable fullZoom = Objects.requireNonNull(usable.getZoomable("full"));
		Zoomable emptyZoom = Objects.requireNonNull(usable.getZoomable("empty"));
		Zoomable twiceZoom = Objects.requireNonNull(zoomGuard(view, Set.of("fullHidden"), values).getZoomable("twice"));
		assertAll(() -> assertNull(fullZoom.refuseZoomIn()),
					() -> assertSame(full, fullZoom.getWidget()),
					() -> assertTrue(fullZoom.isVisible()),
					() -> assertTrue(fullZoom.isEnabled()),
					() -> assertFalse(fullZoom.isEmpty()),
					() -> assertTrue(emptyZoom.isEmpty()),
					() -> assertEquals(Refusal.DISABLED, emptyZoom.refuseZoomIn(), "an empty association"),
					() -> assertEquals(Refusal.INVISIBLE, refuseZoomIn(view, Set.of("fullHidden"), values, "full")),
					() -> assertEquals(Refusal.DISABLED, refuseZoomIn(view, Set.of("fullDisabled"), values, "full")),
					() -> assertSame(usableTwice, twiceZoom.getWidget(), "the visible one of the two"),
					() -> assertNull(usable.getZoomable("inGrid"), "a zoomIn in a grid row is the row's"));
	}

	/**
	 * A lookup's Edit and New are offered while the lookup is visible, enabled and editable and the button's own
	 * disable condition is false; any other widget has neither.
	 */
	@Test
	void aLookupsEditAndNewAreRefusedWhenNotEditableHiddenOrDisabled() {
		EventAction edited = new ServerSideActionEventAction();
		EventAction added = new RerenderEventAction();
		LookupDescription lookup = new LookupDescription();
		lookup.setXmlInvisibleCondition("lookupHidden");
		lookup.setXmlDisabledCondition("lookupDisabled");
		lookup.setXmlDisableEditCondition("editDisabled");
		lookup.setXmlDisableAddCondition("addDisabled");
		lookup.getEditedActions().add(edited);
		lookup.getAddedActions().add(added);
		LookupDescription fixed = new LookupDescription();
		fixed.setEditable(Boolean.FALSE);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(lookup, "lookup"));
		contained.add(form(fixed, "fixed"));
		contained.add(form(textField("text")));

		Field lookupField = Objects.requireNonNull(guard(view, Set.of()).getField("lookup"));
		Field textField = Objects.requireNonNull(guard(view, Set.of()).getField("text"));
		assertAll(() -> assertLookupButtons(view, Set.of(), "lookup", null, null),
					() -> assertLookupButtons(view, Set.of("editDisabled"), "lookup", Refusal.DISABLED, null),
					() -> assertLookupButtons(view, Set.of("addDisabled"), "lookup", null, Refusal.DISABLED),
					() -> assertLookupButtons(view, Set.of("lookupHidden"), "lookup", Refusal.INVISIBLE, Refusal.INVISIBLE),
					() -> assertLookupButtons(view, Set.of("lookupDisabled"), "lookup", Refusal.DISABLED, Refusal.DISABLED),
					() -> assertLookupButtons(view, Set.of(), "fixed", Refusal.NOT_ON_VIEW, Refusal.NOT_ON_VIEW),
					() -> assertLookupButtons(view, Set.of(), "text", Refusal.NOT_ON_VIEW, Refusal.NOT_ON_VIEW),
					() -> assertNull(refuseSet(guard(view, Set.of("editDisabled", "addDisabled")), "lookup", false), "Edit and New do not govern a pick"),
					() -> assertEquals(List.of(edited), lookupField.getEditedActions()),
					() -> assertEquals(List.of(added), lookupField.getAddedActions()),
					() -> assertEquals(List.of(), textField.getEditedActions()),
					() -> assertEquals(List.of(), textField.getAddedActions()));
	}

	private ViewGuard guard(ViewImpl view, Set<String> trueConditions) {
		return ViewGuard.guard(user, document, view, UXUI, bean(trueConditions));
	}

	/** Guards a view for a bean whose named conditions are true, with a client-only actions' record. */
	private ViewGuard guard(ViewImpl view, Set<String> trueConditions, ClientOverrides overrides) {
		return ViewGuard.guard(user, document, view, UXUI, bean(trueConditions), overrides);
	}

	private void assertState(ViewImpl view, Set<String> trueConditions, String binding, boolean visible, boolean enabled) {
		Field field = Objects.requireNonNull(guard(view, trueConditions).getField(binding), binding);
		String message = binding + " with " + trueConditions;
		assertEquals(Boolean.valueOf(visible), Boolean.valueOf(field.isVisible()), message);
		assertEquals(Boolean.valueOf(enabled), Boolean.valueOf(field.isEnabled()), message);
	}

	/**
	 * Asserts the state of each tab of a view, in view order, as {@code T} (true) or {@code F} (false) for each.
	 *
	 * @param view the view
	 * @param trueConditions the conditions that are true
	 * @param visible each tab's visibility
	 * @param enabled each tab's enablement
	 */
	private void assertTabs(ViewImpl view, Set<String> trueConditions, String visible, String enabled) {
		StringBuilder visibleStates = new StringBuilder();
		StringBuilder enabledStates = new StringBuilder();
		for (TabState tab : guard(view, trueConditions).getTabs()) {
			visibleStates.append(tab.isVisible() ? 'T' : 'F');
			enabledStates.append(tab.isEnabled() ? 'T' : 'F');
		}
		assertEquals(visible, visibleStates.toString(), "visible with " + trueConditions);
		assertEquals(enabled, enabledStates.toString(), "enabled with " + trueConditions);
	}

	/** Returns a tab with its conditions, named for what they do. */
	private static Tab tab(String title, String invisibleCondition, String disabledCondition) {
		Tab result = new Tab();
		result.setTitle(title);
		result.setXmlInvisibleCondition(invisibleCondition);
		result.setXmlDisabledCondition(disabledCondition);
		return result;
	}

	/** Returns a tab pane of tabs, hidden by {@code <name>Hidden} and disabled by {@code <name>Disabled}. */
	private static TabPane tabPane(String name, Tab... tabs) {
		TabPane result = new TabPane();
		result.setXmlInvisibleCondition(name + "Hidden");
		result.setXmlDisabledCondition(name + "Disabled");
		result.getTabs().addAll(List.of(tabs));
		return result;
	}

	/** Decides a set as the engine does: through the binding's field, which must be on the view. */
	private static Refusal refuseSet(ViewGuard guard, String binding, boolean clearing) {
		return Objects.requireNonNull(guard.getField(binding), binding).refuseSet(clearing);
	}

	/** Returns a grid of the view by its name, which must be there. */
	private Grid grid(ViewImpl view, Set<String> trueConditions, String name) {
		return Objects.requireNonNull(guard(view, trueConditions).getGrid(name), name);
	}

	/** Asserts why a grid refuses add, zoom, edit, remove and select, in that order ({@code null} for offered). */
	@SuppressWarnings("java:S107") // one expected refusal for each operation
	private void assertRefusals(ViewImpl view,
								Set<String> trueConditions,
								String name,
								Refusal add,
								Refusal zoom,
								Refusal edit,
								Refusal remove,
								Refusal select) {
		Grid grid = grid(view, trueConditions, name);
		String message = name + " with " + trueConditions + " ";
		assertEquals(add, grid.refuse(Grid.Operation.ADD), message + "add");
		assertEquals(zoom, grid.refuse(Grid.Operation.ZOOM), message + "zoom");
		assertEquals(edit, grid.refuse(Grid.Operation.EDIT), message + "edit");
		assertEquals(remove, grid.refuse(Grid.Operation.REMOVE), message + "remove");
		assertEquals(select, grid.refuse(Grid.Operation.SELECT), message + "select");
	}

	/** Decides a set of a cell as the engine does: through the cell's field, which must be on the view. */
	private Refusal cellRefusal(ViewImpl view, Set<String> trueConditions, String gridBinding, String columnBinding) {
		String binding = gridBinding + "ElementById(1)." + columnBinding;
		return Objects.requireNonNull(guard(view, trueConditions).getCell(binding), binding).field().refuseSet(false);
	}

	/** Asserts why a field's lookup Edit and New are refused ({@code null} for offered). */
	private void assertLookupButtons(ViewImpl view, Set<String> trueConditions, String binding, Refusal edit, Refusal add) {
		Field field = Objects.requireNonNull(guard(view, trueConditions).getField(binding), binding);
		String message = binding + " with " + trueConditions;
		assertEquals(edit, field.refuseEdit(), message + " edit");
		assertEquals(add, field.refuseAdd(), message + " new");
	}

	/** Guards a view for a bean whose named conditions are true and whose properties have the values given. */
	private ViewGuard zoomGuard(ViewImpl view, Set<String> trueConditions, Map<String, Object> values) {
		DynamicBean bean = mock(DynamicBean.class);
		doAnswer(i -> Boolean.valueOf(trueConditions.contains(i.getArgument(0)))).when(bean).evaluateCondition(anyString());
		doReturn(Boolean.TRUE).when(bean).isProperty(anyString());
		doAnswer(i -> values.get(i.getArgument(0))).when(bean).get(anyString());
		return ViewGuard.guard(user, document, view, UXUI, bean);
	}

	/** Returns why a zoomIn widget, which must be on the view, is refused. */
	private Refusal refuseZoomIn(ViewImpl view, Set<String> trueConditions, Map<String, Object> values, String binding) {
		return Objects.requireNonNull(zoomGuard(view, trueConditions, values).getZoomable(binding), binding).refuseZoomIn();
	}

	/** Returns a bean whose named conditions are true and every other condition false. */
	private static Bean bean(Set<String> trueConditions) {
		Bean result = mock(Bean.class);
		doAnswer(i -> Boolean.valueOf(trueConditions.contains(i.getArgument(0)))).when(result).evaluateCondition(anyString());
		return result;
	}

	private static ViewImpl editView() {
		ViewImpl result = new ViewImpl();
		result.setName(ViewType.edit.toString());
		return result;
	}

	private static DataGrid dataGrid(String binding, DataGridColumn... columns) {
		DataGrid result = new DataGrid();
		result.setBinding(binding);
		result.getColumns().addAll(List.of(columns));
		return result;
	}

	private static DataGridBoundColumn column(String binding, InputWidget widget) {
		DataGridBoundColumn result = new DataGridBoundColumn();
		result.setBinding(binding);
		WidgetReference input = new WidgetReference();
		input.setWidget(widget);
		result.setInputWidget(input);
		return result;
	}

	private static ListGrid listGrid(String queryName, String modelName) {
		ListGrid result = new ListGrid();
		result.setQueryName(queryName);
		result.setModelName(modelName);
		return result;
	}

	private static ZoomIn zoomIn(String binding) {
		ZoomIn result = new ZoomIn();
		result.setBinding(binding);
		return result;
	}

	private static TextField textField(String binding) {
		TextField result = new TextField();
		result.setBinding(binding);
		return result;
	}

	private static Form form(InputWidget widget, String binding) {
		widget.setBinding(binding);
		return form(widget);
	}

	private static Form form(MetaData widget) {
		FormItem item = new FormItem();
		item.setWidget(widget);
		FormRow row = new FormRow();
		row.getItems().add(item);
		Form result = new Form();
		result.getRows().add(row);
		return result;
	}
}
