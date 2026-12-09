package org.skyve.impl.metadata.view;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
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
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.SerializableMetaData;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;

/**
 * Tests {@link ViewGuard} against views built in code: which bindings it finds, whether each is visible and enabled
 * through its containers for the bean's conditions, which widget wins when a binding is shown twice, and which event
 * actions a set runs.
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
	void onlyTextWidgetsAreDisabledWhenNotEditable() {
		TextField text = textField("text");
		text.setEditable(Boolean.FALSE);
		TextArea area = new TextArea();
		area.setEditable(Boolean.FALSE);
		Spinner spinner = new Spinner();
		spinner.setEditable(Boolean.FALSE);
		TextField editable = textField("editable");
		editable.setEditable(Boolean.TRUE);
		ViewImpl view = editView();
		List<SerializableMetaData> contained = view.getContained();
		contained.add(form(text));
		contained.add(form(area, "area"));
		contained.add(form(spinner, "spinner"));
		contained.add(form(editable));

		assertAll(() -> assertState(view, Set.of(), "text", true, false),
					() -> assertState(view, Set.of(), "area", true, false),
					() -> assertState(view, Set.of(), "spinner", true, true),
					() -> assertState(view, Set.of(), "editable", true, true));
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
		assertAll(() -> assertNull(guard.getField("cell")),
					() -> assertNull(guard.getField("repeated")),
					() -> assertNull(guard.getField("rows")),
					() -> assertNull(guard.getField("cell"), "not on the view"),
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

	private ViewGuard guard(ViewImpl view, Set<String> trueConditions) {
		return ViewGuard.guard(user, document, view, UXUI, bean(trueConditions));
	}

	private void assertState(ViewImpl view, Set<String> trueConditions, String binding, boolean visible, boolean enabled) {
		Field field = Objects.requireNonNull(guard(view, trueConditions).getField(binding), binding);
		String message = binding + " with " + trueConditions;
		assertEquals(Boolean.valueOf(visible), Boolean.valueOf(field.isVisible()), message);
		assertEquals(Boolean.valueOf(enabled), Boolean.valueOf(field.isEnabled()), message);
	}

	/** Decides a set as the engine does: through the binding's field, which must be on the view. */
	private static Refusal refuseSet(ViewGuard guard, String binding, boolean clearing) {
		return Objects.requireNonNull(guard.getField(binding), binding).refuseSet(clearing);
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
