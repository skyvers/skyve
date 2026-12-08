package org.skyve.sail;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;

import org.primefaces.component.autocomplete.AutoComplete;
import org.primefaces.component.colorpicker.ColorPicker;
import org.primefaces.component.datatable.DataTable;
import org.primefaces.component.datepicker.DatePicker;
import org.primefaces.component.inputmask.InputMask;
import org.primefaces.component.inputtext.InputText;
import org.primefaces.component.inputtextarea.InputTextarea;
import org.primefaces.component.password.Password;
import org.primefaces.component.picklist.PickList;
import org.primefaces.component.selectbooleancheckbox.SelectBooleanCheckbox;
import org.primefaces.component.selectonemenu.SelectOneMenu;
import org.primefaces.component.selectoneradio.SelectOneRadio;
import org.primefaces.component.slider.Slider;
import org.primefaces.component.spinner.Spinner;
import org.primefaces.component.texteditor.TextEditor;
import org.primefaces.component.tristatecheckbox.TriStateCheckbox;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.ConversionException;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.module.menu.AbstractDocumentOrQueryOrModelMenuItem;
import org.skyve.impl.metadata.module.menu.CalendarItem;
import org.skyve.impl.metadata.module.menu.EditItem;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MapItem;
import org.skyve.impl.metadata.module.menu.TreeItem;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.sail.language.step.Call;
import org.skyve.metadata.sail.language.step.ExecuteAsync;
import org.skyve.metadata.sail.language.step.TestGridRows;
import org.skyve.metadata.sail.language.step.TestScript;
import org.skyve.metadata.sail.language.step.WaitFor;
import org.skyve.metadata.sail.language.step.Comment;
import org.skyve.metadata.sail.language.step.Pause;
import org.skyve.metadata.sail.language.step.TestFailure;
import org.skyve.metadata.sail.language.step.TestMessage;
import org.skyve.metadata.sail.language.step.TestSuccess;
import org.skyve.metadata.sail.language.step.TestWidget;
import org.skyve.metadata.sail.language.step.interaction.Upload;
import org.skyve.metadata.sail.language.step.interaction.session.SwitchMode;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMenu;
import org.skyve.metadata.sail.language.step.interaction.navigation.TestMenu;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.sail.execution.TestDataEnterViewVisitor;
import org.skyve.impl.sail.execution.pf.PrimeFacesAutomationContext;
import org.skyve.impl.sail.execution.pf.PrimeFacesGenerateEditContext;
import org.skyve.impl.sail.execution.pf.PrimeFacesGenerateListContext;
import org.skyve.impl.web.faces.pipeline.component.ComponentBuilder;
import org.skyve.impl.web.faces.pipeline.component.SkyveComponentBuilderChain;
import org.skyve.impl.web.faces.pipeline.layout.LayoutBuilder;
import org.skyve.impl.web.faces.pipeline.layout.ResponsiveLayoutBuilder;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.sail.language.Step;
import org.skyve.metadata.sail.language.step.CaptureCell;
import org.skyve.metadata.sail.language.step.CaptureTitle;
import org.skyve.metadata.sail.language.step.CaptureValue;
import org.skyve.metadata.sail.language.step.TestValue;
import org.skyve.metadata.sail.language.step.context.PushEditContext;
import org.skyve.metadata.sail.language.step.context.PushListContext;
import org.skyve.metadata.sail.language.step.interaction.DataEnter;
import org.skyve.metadata.sail.language.step.interaction.DataEnter.Match;
import org.skyve.metadata.sail.language.step.interaction.TabSelect;
import org.skyve.metadata.sail.language.step.interaction.TestDataEnter;
import org.skyve.metadata.sail.language.step.interaction.actions.Action;
import org.skyve.metadata.sail.language.step.interaction.actions.Cancel;
import org.skyve.metadata.sail.language.step.interaction.actions.Delete;
import org.skyve.metadata.sail.language.step.interaction.actions.Ok;
import org.skyve.metadata.sail.language.step.interaction.actions.Remove;
import org.skyve.metadata.sail.language.step.interaction.actions.Save;
import org.skyve.metadata.sail.language.step.interaction.actions.ZoomIn;
import org.skyve.metadata.sail.language.step.interaction.actions.ZoomOut;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridEdit;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridLink;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridMove;
import org.skyve.metadata.sail.language.step.interaction.grids.GridRowStep;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridNew;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridRemove;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridSelect;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridZoom;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridNew;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridClearFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter.FilterOperator;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridSort;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridSelect;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridTool;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridTool.Tool;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridZoom;
import org.skyve.metadata.sail.language.step.interaction.grids.ListMembershipMove;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionAutoComplete;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionEdit;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionNew;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionPick;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateCalendar;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateEdit;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateLink;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateList;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMap;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateTree;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.faces.component.UICommand;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.html.HtmlInputHidden;
import org.skyve.sail.PrimeFacesSelenide.VueFilterInput;
import org.skyve.sail.commands.impl.PrimeFacesCheckboxCommand;
import org.skyve.sail.commands.impl.PrimeFacesDataGridButtonCommand;
import org.skyve.sail.commands.impl.PrimeFacesDataGridSelectCommand;
import org.skyve.sail.commands.impl.PrimeFacesListGridButtonCommand;
import org.skyve.sail.commands.impl.PrimeFacesListGridSelectCommand;
import org.skyve.sail.commands.impl.PrimeFacesLookupDescriptionByRowCommand;
import org.skyve.sail.commands.impl.PrimeFacesLookupDescriptionBySearchCommand;
import org.skyve.sail.commands.impl.PrimeFacesRadioCommand;
import org.skyve.sail.commands.impl.PrimeFacesSelectOneCommand;
import org.skyve.sail.commands.impl.PrimeFacesTabCommand;
import org.skyve.sail.commands.impl.PrimeFacesTextCommand;

/**
 * Executor for PrimeFaces-based UI automation, interpreting web steps
 * using a {@link PrimeFacesSelenide} instance and {@link PrimeFacesAutomationContext}.
 * 
 * @author mike
 */
public class PrimeFacesInterpretedWebDriverExecutor extends InterpretedWebDriverExecutor<PrimeFacesAutomationContext, PrimeFacesSelenide> {
	/** Trace format for selecting a row: row index, the grid's binding or identifier and its client id. */
	private static final String SELECT_ON_ROW = "Select on row %d on list grid [%s] (%s)";
	/** The name of the {@code <listGridFilter/>} step, for messages. */
	private static final String LIST_GRID_FILTER = "listGridFilter";
	/** The name of the {@code <listGridSort/>} step, for messages. */
	private static final String LIST_GRID_SORT = "listGridSort";
	/** The label of the Equals match mode of a Vue list grid filter. */
	private static final String EQUALS = "Equals";
	/** The label of the Not Equals match mode of a Vue list grid filter. */
	private static final String NOT_EQUALS = "Not Equals";
	/** The list grid column type of numeric columns. */
	private static final String NUMERIC = "numeric";
	/** The list grid column type of boolean columns. */
	private static final String BOOLEAN = "boolean";
	/** Suffix of the client id of the input element inside a PrimeFaces composite widget. */
	private static final String INPUT = "_input";
	
	/** Builds the view's PrimeFaces components for the contexts this executor generates. */
	private ComponentBuilder componentBuilder;
	/** Builds the view's layout for the contexts this executor generates. */
	private LayoutBuilder layoutBuilder;

	/**
	 * A row of an inline data grid whose cells (inputs) the following {@code <dataEnter />} and {@code <testValue />}
	 * steps address, as SmartClient's inline edit does: set by {@code <dataGridNew />} (the new row) and
	 * {@code <dataGridEdit />} on an inline grid, in the context they ran in.
	 *
	 * @param context	the context the grid is in
	 * @param binding	the grid's binding
	 * @param gridClientId	the grid's data table client id
	 * @param row	the zero-based row
	 */
	private record InlineRow(@Nonnull PrimeFacesAutomationContext context,
								@Nonnull String binding,
								@Nonnull String gridClientId,
								int row) {
		/**
		 * Returns the client id of a component in this row, if the component is one of the grid's cells.
		 *
		 * @param component	the component, from the collected component tree
		 * @return the id with the row's index after the grid's id, or null if the component is not in the grid
		 */
		@Nullable String cellClientId(@Nonnull UIComponent component) {
			return inlineCellClientId(PrimeFacesAutomationContext.clientId(component), gridClientId, row);
		}
	}

	/**
	 * Returns the client id a data table gives a component of one of its cells in a row: the row's index after the
	 * table's own id, as UIData names its rows' components.
	 *
	 * @param componentClientId	the component's client id, without a row (as the collected component tree has it)
	 * @param gridClientId	the data table's client id
	 * @param row	the zero-based row
	 * @return the id in the row, or null if the component is not in the data table
	 */
	static @Nullable String inlineCellClientId(@Nonnull String componentClientId, @Nonnull String gridClientId, int row) {
		String prefix = gridClientId + ':';
		return componentClientId.startsWith(prefix) ? prefix + row + componentClientId.substring(gridClientId.length()) : null;
	}

	/** The inline grid row that cell steps address; see {@link #inlineRow()}. */
	private InlineRow inlineRow;

	/**
	 * The steps that keep an inline row (see {@link #startingStep(Step)}): those that address its cells, and those that
	 * do not touch the page. They are exactly the steps that keep SmartClient's inline edit: there, {@code captureCell}
	 * and {@code testGridRows} end the edit to read the grid's saved rows, {@code captureTitle} to read the view, and
	 * {@code testDataEnter} to fill the view's fields, so they end the row here too. {@code waitFor} and
	 * {@code testScript} only read the page, so they keep it in both; {@code execute}, {@code executeAsync} and
	 * {@code call} end it.
	 */
	private static final Set<Class<? extends Step>> KEEPS_INLINE_ROW = Set.of(DataEnter.class,
																				TestValue.class,
																				TestWidget.class,
																				LookupDescriptionPick.class,
																				LookupDescriptionAutoComplete.class,
																				CaptureValue.class,
																				Comment.class,
																				Pause.class,
																				TestMessage.class,
																				TestSuccess.class,
																				TestFailure.class,
																				TestMenu.class,
																				WaitFor.class,
																				TestScript.class);

	/**
	 * A widget to try for a binding, with its client id on the page.
	 *
	 * @param component	the collected component
	 * @param clientId	its client id: in the inline row for one of the row's grid cells
	 */
	private record Target(@Nonnull UIComponent component, @Nonnull String clientId) {
	}

	/**
	 * Creates an executor that drives the given browser, building the view with the standard Skyve component builder
	 * chain and the responsive layout builder.
	 *
	 * @param selenide	the browser to drive
	 */
	public PrimeFacesInterpretedWebDriverExecutor(PrimeFacesSelenide selenide) {
		this(selenide, new SkyveComponentBuilderChain(), new ResponsiveLayoutBuilder());
	}
	
	/**
	 * Creates an executor that drives the given browser, building the view with the given builders.
	 *
	 * @param selenide	the browser to drive
	 * @param componentBuilder	builds the view's PrimeFaces components
	 * @param layoutBuilder	builds the view's layout
	 */
	public PrimeFacesInterpretedWebDriverExecutor(
			PrimeFacesSelenide selenide,
			ComponentBuilder componentBuilder,
			LayoutBuilder layoutBuilder) {
		this.selenide = selenide;
		this.componentBuilder = componentBuilder;
		this.layoutBuilder = layoutBuilder;
	}

	@Override
	public void executePushListContext(PushListContext push) {
		PrimeFacesAutomationContext newContext = new PrimeFacesAutomationContext();
		newContext(push, newContext);

		push(newContext);
		newContext.generate(new PrimeFacesGenerateListContext(push, componentBuilder));
	}

	@Override
	public void executePushEditContext(PushEditContext push) {
		PrimeFacesAutomationContext newContext = new PrimeFacesAutomationContext();
		newContext(push, newContext);

		push(newContext);
		newContext.generate(new PrimeFacesGenerateEditContext(push, componentBuilder, layoutBuilder));
	}
	
	/**
	 * Opens the list and waits for it to load.
	 *
	 * @param list	the step
	 */
	@Override
	public void executeNavigateList(NavigateList list) {
		super.executeNavigateList(list);
		selenide.waitForAjaxResponse();
	}

	/**
	 * Opens the edit view and waits for it to load.
	 *
	 * @param edit	the step
	 */
	@Override
	public void executeNavigateEdit(NavigateEdit edit) {
		super.executeNavigateEdit(edit);
		selenide.waitForAjaxResponse();
	}

	/**
	 * Opens the map ({@code external/map.xhtml}) and waits for it to load.
	 *
	 * @param map	the step
	 */
	@Override
	public void executeNavigateMap(NavigateMap map) {
		super.executeNavigateMap(map);
		selenide.waitForAjaxResponse();
	}

	/**
	 * Opens the link and waits for it to load.
	 *
	 * @param link	the step
	 */
	@Override
	public void executeNavigateLink(NavigateLink link) {
		super.executeNavigateLink(link);
		selenide.waitForAjaxResponse();
	}

	/**
	 * Fails: the PrimeFaces UX/UIs have no tree page (the router has no route for {@code a=t}, so it shows the home page).
	 *
	 * @param tree	the step
	 */
	@Override
	public void executeNavigateTree(NavigateTree tree) {
		throw new UnsupportedOperationException("<navigateTree /> is not available in PrimeFaces: " +
													"the router has no tree page (a=t) for the PrimeFaces UX/UIs");
	}

	/**
	 * Fails: the PrimeFaces UX/UIs have no calendar page (the router has no route for {@code a=c}, so it shows the home page).
	 *
	 * @param calendar	the step
	 */
	@Override
	public void executeNavigateCalendar(NavigateCalendar calendar) {
		throw new UnsupportedOperationException("<navigateCalendar /> is not available in PrimeFaces: " +
													"the router has no calendar page (a=c) for the PrimeFaces UX/UIs");
	}

	@Override
	public void executeTabSelect(TabSelect tabSelect) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		String identifier = tabSelect.getIdentifier(context);

		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(
					String.format("<tabSelect /> with path [%s] is not valid or is not on the view", tabSelect.getTabPath()));
		}

		boolean success = false;
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);

			selenide.trace(String.format("click tab [%s] (%s)", tabSelect.getTabPath(), clientId));
			success = success || selenide.tab(new PrimeFacesTabCommand(clientId));
		}

		if (!success) {
			throw new DomainException("Tab not selected");
		}
	}

	@Override
	public void executeTestDataEnter(TestDataEnter testDataEnter) {
		PrimeFacesAutomationContext context = peek();
		
		User u = CORE.getUser();
		Customer c = u.getCustomer();
		@SuppressWarnings("null") // a null here fails the test; uses a nullable result where the API expects non-null
		Module m = c.getModule(context.getModuleName());
		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		Document d = m.getDocument(c, context.getDocumentName());
		
		Bean bean = null;

		String fixture = testDataEnter.getFixture();
		if (fixture == null) {
			bean = new DataBuilder().fixture(FixtureType.sail).build(d);
		} else {
			bean = new DataBuilder().fixture(fixture).build(d);
		}

		final String uxui = context.getUxui();
		@SuppressWarnings("null") // a null here fails the test
		ViewImpl view = (ViewImpl) d.getView(uxui, c, context.getViewType().toString());

		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		TestDataEnterViewVisitor visitor = new TestDataEnterViewVisitor(
				(CustomerImpl) c,
				(ModuleImpl) m,
				(DocumentImpl) d,
				view,
				uxui,
				bean);

		visitor.visit();

		for (Step steps : visitor.getScalarSteps()) {
			steps.execute(this);
		}
	}

	/**
	 * Enters a value into the first enabled, displayed widget for the binding. Combos and radios take a zero-based index,
	 * check boxes take true or false, sliders take a number, rich text and HTML editors take plain text,
	 * and other widgets take the text a user would type.
	 *
	 * @param dataEnter	the step
	 */
	@SuppressWarnings({
		"null", // checks values the annotations say are non-null: SAIL XML turns a blank value into null
		"java:S3776" // one branch per widget kind, each a call or two, inside the loop over the binding's targets
	})
	@Override
	public void executeDataEnter(DataEnter dataEnter) {
		Match match = dataEnter.getEffectiveMatch();
		String matchValue = dataEnter.getValue();
		if ((match != Match.index) && (matchValue != null)) { // SAIL XML turns a blank value into null
			enterOption(dataEnter, substituteTokens(matchValue), match);
			return;
		}
		PrimeFacesAutomationContext context = peek();
		String identifier = dataEnter.getIdentifier(context);

		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(
					String.format("<dataEnter /> with binding [%s] is not supported or is not on the view", identifier));
		}

		// A text area or a rich text editor takes the value's new lines (typed as Enter). Other widgets get spaces
		// instead: a new line typed into a single line input would press the form's default button.
		String multiLineValue = dataEnter.getValue();
		if (multiLineValue != null) {
			multiLineValue = substituteTokens(multiLineValue).replace("\r\n", "\n");
		}
		String singleLineValue = (multiLineValue == null) ? null : multiLineValue.replace('\n', ' ');

		boolean success = false;
		for (Target target : targets(components)) {
			UIComponent component = target.component();
			String clientId = target.clientId();
			String value = multiLine(component) ? multiLineValue : singleLineValue;
			selenide.trace(String.format("set %s (%s) to %s", identifier, clientId, value));

			if (component instanceof SelectBooleanCheckbox || component instanceof TriStateCheckbox) {
				success = selenide.checkbox(new PrimeFacesCheckboxCommand(clientId, Boolean.valueOf(value)));
			} else if (component instanceof ColorPicker) {
				success = selenide.colourPicker(clientId, value);
			} else if (component instanceof InputText
					|| component instanceof InputTextarea
					|| component instanceof Password
					|| component instanceof InputMask) {
				success = selenide.text(new PrimeFacesTextCommand(clientId, value, false));
			} else if (component instanceof DatePicker) {
				success = selenide.typeOver(clientId + INPUT, value);
			} else if (component instanceof Spinner) {
				// the old text deleted with Backspace, then the new typed (see PrimeFacesSelenide.spinner)
				success = selenide.spinner(clientId, value);
			} else if (component instanceof SelectOneMenu) {
				success = selenide.selectOne(new PrimeFacesSelectOneCommand(clientId, index(identifier, value)));
			} else if (component instanceof SelectOneRadio) {
				success = selenide.radio(new PrimeFacesRadioCommand(clientId, index(identifier, value)));
			} else if (component instanceof TextEditor) {
				success = selenide.textEditor(clientId, value);
			} else if (component instanceof PickList) {
				List<String> members = membershipItems(value);
				List<String> missing = selenide.pickList(clientId, members);
				if ((missing != null) && (! missing.isEmpty())) {
					throw new DomainException(String.format("<dataEnter /> list membership [%s] has no items %s", identifier, missing));
				}
				success = (missing != null);
			} else if ((component instanceof AutoComplete) && (widgetAt(context, identifier, components.indexOf(component)) instanceof TextField)) {
				// a text field with suggestions (complete="suggest") takes typed text
				success = selenide._input(clientId, value, false);
			} else if (component instanceof AutoComplete) {
				throw new MetaDataException(String.format("<dataEnter /> with binding [%s] is a lookup description: " +
															"use <lookupDescriptionAutoComplete /> or <lookupDescriptionPick />",
															identifier));
			} else {
				Slider slider = findChild(component, Slider.class);
				if (slider == null) {
					throw new MetaDataException(String.format("<dataEnter /> with binding [%s] is a %s, which PrimeFaces SAIL cannot enter data into",
																identifier,
																component.getClass().getSimpleName()));
				}
				success = selenide.slider(PrimeFacesAutomationContext.clientId(slider), value);
			}

			if (success) {
				break;
			}
		}

		if (!success) {
			throw new DomainException(String.format("Data entry failed: binding [%s] has no displayed, enabled widget to enter '%s' into",
														identifier,
														singleLineValue));
		}
	}

	/**
	 * Returns the inline grid row that cell steps address: the one the last {@code <dataGridNew />} or
	 * {@code <dataGridEdit />} on an inline grid set, in the current context, until a step that ends it (see
	 * {@link #startingStep(Step)}).
	 *
	 * @return the row, or null if the steps address the view's widgets
	 */
	private @Nullable InlineRow inlineRow() {
		if ((inlineRow != null) && (inlineRow.context() != peek())) {
			inlineRow = null;
		}
		return inlineRow;
	}

	/**
	 * Ends the inline row before a step that touches the page and does not address the row's cells, as SmartClient ends
	 * its inline edit; the steps in {@link #KEEPS_INLINE_ROW} keep it.
	 *
	 * @param step	the step about to run
	 */
	@Override
	protected void startingStep(@Nonnull Step step) {
		if ((inlineRow != null) && (! KEEPS_INLINE_ROW.contains(step.getClass()))) {
			selenide.trace("    the steps no longer address the cells of row " + inlineRow.row() + " of inline data grid [" + inlineRow.binding() + ']');
			inlineRow = null;
		}
	}

	/**
	 * Lists the widgets to try for a binding, with their client ids. In an inline row, they are only the row's cells when
	 * the binding is one of the grid's columns: a cell that is not on the page then fails the step, rather than the view's
	 * widget of the same binding being used instead. Otherwise they are the binding's widgets, in page order.
	 *
	 * @param components	the binding's components, in page order
	 * @return the widgets to try
	 */
	private @Nonnull List<Target> targets(@Nonnull List<UIComponent> components) {
		InlineRow row = inlineRow();
		List<Target> result = new ArrayList<>(components.size());
		if (row != null) {
			for (UIComponent component : components) {
				String cell = row.cellClientId(component);
				if (cell != null) {
					result.add(new Target(component, cell));
				}
			}
			if (! result.isEmpty()) {
				return result;
			}
		}
		for (UIComponent component : components) {
			result.add(new Target(component, PrimeFacesAutomationContext.clientId(component)));
		}
		return result;
	}

	/**
	 * Indicates if a widget holds new lines: a text area or a rich text (or HTML) editor.
	 *
	 * @param component	the widget
	 * @return true for a text area or a text editor
	 */
	private static boolean multiLine(@Nonnull UIComponent component) {
		return (component instanceof InputTextarea) || (component instanceof TextEditor);
	}

	/**
	 * Returns the widget metadata collected with the component at the index, or null.
	 *
	 * @param context	the context holding the collected widgets
	 * @param identifier	the identifier the widgets were collected under
	 * @param index	the position among them
	 * @return the widget metadata, or null if there is none at the index
	 */
	private static @Nullable Object widgetAt(@Nonnull PrimeFacesAutomationContext context, @Nonnull String identifier, int index) {
		List<Object> widgets = context.getSkyveWidgets(identifier);
		return ((widgets == null) || (index < 0) || (index >= widgets.size())) ? null : widgets.get(index);
	}

	/**
	 * Parses a combo or radio index.
	 *
	 * @param binding	the binding, for the message
	 * @param value	the text to parse
	 * @return the index
	 * @throws MetaDataException	if the value is not an integer
	 */
	private static int index(@Nonnull String binding, @Nullable String value) {
		try {
			return Integer.parseInt(Objects.requireNonNull(value));
		}
		catch (@SuppressWarnings("unused") NumberFormatException | NullPointerException e) {
			throw new MetaDataException(String.format("<dataEnter /> with binding [%s] needs a zero-based index for a combo or radio, not '%s'",
														binding,
														value));
		}
	}

	/**
	 * Finds the first descendant (or the component itself) of the given type.
	 *
	 * @param <T>	the component type
	 * @param component	the component to search from, depth first
	 * @param type	the type to find
	 * @return the first match, or null if none is of the type
	 */
	private static @Nullable <T extends UIComponent> T findChild(@Nonnull UIComponent component, @Nonnull Class<T> type) {
		if (type.isInstance(component)) {
			return type.cast(component);
		}
		for (UIComponent child : component.getChildren()) {
			T result = findChild(child, type);
			if (result != null) {
				return result;
			}
		}
		return null;
	}

	/**
	 * Compares the value shown by each widget for the binding that is on the page with the expected value,
	 * honouring the test strategy. Text widgets compare their text; combos and radios match the selected
	 * option's zero-based index (as {@code <dataEnter />} takes), its value or its label; check boxes compare
	 * true, false or an empty value (unset); rich text and HTML editors match their plain text or their HTML;
	 * colours compare ignoring case.
	 *
	 * @param test	the step
	 */
	@SuppressWarnings({
		"null", // a null here fails the test
		"java:S135", // the loop's skip and exit conditions read in order; merging them would hide which one applies
		"java:S3776" // a loop over the binding's targets with a pick list branch and a value branch sharing the found flag
	})
	@Override
	public void executeTestValue(TestValue test) {
		if (isNoneStrategy()) {
			return;
		}
		PrimeFacesAutomationContext context = peek();
		String identifier = test.getIdentifier(context);

		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<testValue /> with binding [%s] is not supported or is not on the view", identifier));
		}

		String expectedValue = test.getValue();
		// A text area or rich text editor shows new lines; other widgets were given spaces for them (see executeDataEnter)
		String multiLineExpected = (expectedValue == null) ? "" : substituteTokens(expectedValue).replace("\r\n", "\n").trim();
		String singleLineExpected = multiLineExpected.replace('\n', ' ');

		boolean found = false;
		for (Target target : targets(components)) {
			UIComponent component = target.component();
			String clientId = target.clientId();
			if (component instanceof PickList) {
				List<String> members = selenide.pickListMembers(clientId);
				if (members == null) {
					continue;
				}
				found = true;
				List<String> expectedMembers = membershipItems(singleLineExpected);
				// an ordered membership's members are compared in order; an unordered one's in any order
				boolean ordered = isOrderedCollection(identifier);
				selenide.trace(String.format("test %s (%s) members are %s%s", identifier, clientId, expectedMembers, ordered ? ", in order" : ""));
				check(membersMatch(members, expectedMembers, ordered),
						() -> String.format("expected [%s] members to be %s%s but they are %s",
											identifier, expectedMembers, ordered ? " in that order" : "", members));
				continue;
			}
			boolean ignoreCase = (component instanceof ColorPicker);
			String expected = multiLine(component) ? multiLineExpected : singleLineExpected;
			List<String> actuals = actualValues(component, clientId);
			if (actuals == null) { // not on the page
				continue;
			}
			found = true;
			selenide.trace(String.format("test %s (%s) is %s", identifier, clientId, expected));

			boolean matched = false;
			for (String actual : actuals) {
				String trimmed = (actual == null) ? "" : actual.replace("\r\n", "\n").trim();
				if (ignoreCase ? trimmed.equalsIgnoreCase(expected) : trimmed.equals(expected)) {
					matched = true;
					break;
				}
			}
			check(matched, () -> String.format("expected [%s] to be '%s' but it was %s", identifier, expected, describeActuals(actuals)));
		}

		if (! found) {
			throw new DomainException(String.format("<testValue /> with binding [%s] has no widget on the page", identifier));
		}
	}

	/**
	 * Describes the values a widget showed, quoted and separated by slashes, for a failure.
	 *
	 * @param actuals	the values
	 * @return the description
	 */
	private static @Nonnull String describeActuals(@Nonnull List<String> actuals) {
		if (actuals.size() == 1) {
			return "'" + actuals.get(0) + "'";
		}
		StringBuilder result = new StringBuilder(64);
		for (String actual : actuals) {
			result.append(result.isEmpty() ? "'" : " / '").append(actual).append('\'');
		}
		return result.toString();
	}

	/**
	 * Reads the representations of a widget's value that a {@code <testValue />} can match.
	 *
	 * @param component	the widget
	 * @param clientId	the widget's client id
	 * @return the values, or null if the widget is not on the page
	 */
	@SuppressWarnings("java:S3776") // one branch per widget kind, each reading its value and returning null if off the page
	private @Nullable List<String> actualValues(@Nonnull UIComponent component, @Nonnull String clientId) {
		List<String> result = new ArrayList<>(3);
		if (component instanceof SelectBooleanCheckbox || component instanceof TriStateCheckbox) {
			if (selenide.inputValue(clientId + INPUT) == null) {
				return null;
			}
			Boolean value = selenide.checkboxValue(clientId);
			result.add((value == null) ? "" : value.toString());
		} else if (component instanceof SelectOneMenu) {
			List<String> values = selenide.selectOneValues(clientId);
			if (values == null) {
				return null;
			}
			result.addAll(values);
		} else if (component instanceof SelectOneRadio) {
			List<String> values = selenide.radioValues(clientId);
			if (values == null) {
				return null;
			}
			result.addAll(values);
		} else if (component instanceof TextEditor) {
			List<String> values = selenide.textEditorValues(clientId);
			if (values == null) {
				return null;
			}
			result.addAll(values);
		} else if (component instanceof Spinner || component instanceof DatePicker || component instanceof AutoComplete) {
			String value = selenide.inputValue(clientId + INPUT);
			if (value == null) {
				return null;
			}
			result.add(value);
		} else {
			Slider slider = findChild(component, Slider.class);
			HtmlInputHidden hidden = (slider == null) ? null : findChild(component, HtmlInputHidden.class);
			String value = selenide.inputValue((hidden == null) ? clientId : PrimeFacesAutomationContext.clientId(hidden));
			if (value == null) {
				return null;
			}
			result.add(value);
		}
		return result;
	}

	/**
	 * Checks that the element with the client id shows the label of the component that this JVM built, so a click cannot
	 * land on another button. The ids are generated in order, so they shift when the page and this JVM's view differ
	 * (for example when the browser's user cannot see an action).
	 *
	 * @param component	the component this JVM built for the button
	 * @param clientId	the client id of the element on the page
	 * @param tagName	the step's element name, for the message
	 * @throws IllegalStateException	if the labels differ
	 */
	private void verifyLabel(@Nonnull UIComponent component, @Nonnull String clientId, @Nonnull String tagName) {
		if ((! (component instanceof UICommand)) || (component.getValueExpression("value") != null)) {
			return;
		}
		Object value = ((UICommand) component).getValue();
		if (! (value instanceof String expected)) {
			return;
		}
		expected = expected.replaceAll("<[^>]*>", "").replaceAll("\\s+", " ").trim();
		String actual = selenide.label(clientId);
		if (expected.isEmpty() || (actual == null) || actual.isEmpty()) {
			return;
		}
		if (! expected.equalsIgnoreCase(actual)) {
			throw new IllegalStateException(String.format("<%s /> expected the button %s to be '%s' but the page shows '%s': " +
															"the page's view differs from the view SAIL built (user permissions, customer or UX/UI)",
															tagName,
															clientId,
															expected,
															actual));
		}
	}

	/**
	 * Clicks the first clickable component for the step, waits, then checks for success unless the step's
	 * {@code testSuccess} is false.
	 *
	 * @param button	the step
	 * @param tagName	the step's element name, for messages
	 * @param ajax	true if the click sends an ajax request rather than loading a page
	 * @param answer	true or null to answer positively if asked, false to answer negatively (which must be asked)
	 * @param testSuccess	false to skip the check for error messages afterwards
	 * @return true if a confirmation was declined, so the step did nothing
	 * @throws DomainException	if no matching button on the page can be clicked
	 */
	private boolean button(Step button, String tagName, boolean ajax, Boolean answer, Boolean testSuccess) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		String identifier = button.getIdentifier(context);

		@SuppressWarnings("null") // a null here fails the test; uses a nullable result where the API expects non-null
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<%s /> is not on the view", tagName));
		}

		boolean success = false;
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);

			selenide.trace(String.format("click [%s] (%s)", tagName, clientId));
			verifyLabel(component, clientId, tagName);
			success = selenide.button(clientId, ajax, answer);
			if (success) {
				break;
			}
		}

		if (!success) {
			throw new DomainException(String.format("Could not click button [%s]: it is not on the page or is disabled", tagName));
		}
		if (selenide.wasDeclined()) {
			selenide.trace(String.format("[%s] was declined", tagName));
			return true;
		}
		if (!Boolean.FALSE.equals(testSuccess)) { // true or null (defaults on)
			checkSuccess(String.format("expected no error messages after [%s]", tagName));
		}
		return false;
	}

	/**
	 * Clicks the first clickable component for the step, waits for the next page, then checks for success unless
	 * the step's {@code testSuccess} is false.
	 *
	 * @param button	the step
	 * @param tagName	the step's element name, for messages
	 * @param answer	true or null to answer positively if asked, false to answer negatively (which must be asked)
	 * @param testSuccess	false to skip the check for error messages afterwards
	 * @return true if a confirmation was declined, so the step did nothing
	 * @throws DomainException	if no matching button on the page can be clicked
	 */
	private boolean redirectButton(Step button, String tagName, Boolean answer, Boolean testSuccess) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		String identifier = button.getIdentifier(context);

		@SuppressWarnings("null") // a null here fails the test; uses a nullable result where the API expects non-null
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<%s /> is not on the view", tagName));
		}

		boolean success = false;
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);

			selenide.trace(String.format("click [%s] (%s)", tagName, clientId));
			verifyLabel(component, clientId, tagName);
			success = selenide.redirectButton(clientId, answer);
			if (success) {
				break;
			}
		}

		if (!success) {
			throw new DomainException(String.format("Could not click button [%s]: it is not on the page or is disabled", tagName));
		}
		if (selenide.wasDeclined()) {
			selenide.trace(String.format("[%s] was declined", tagName));
			return true;
		}
		if (!Boolean.FALSE.equals(testSuccess)) { // true or null (defaults on)
			checkSuccess(String.format("expected no error messages after [%s]", tagName));
		}
		return false;
	}

	@Override
	public void executeOk(Ok ok) {
		popIfClosed("ok", redirectButton(ok, "ok", ok.getConfirm(), ok.getTestSuccess()));
	}

	@SuppressWarnings("null") // a null here fails the test
	@Override
	public void executeSave(Save save) {
		if (button(save, "save", true, save.getConfirm(), save.getTestSuccess()) || (! selenide.verifySuccess())) {
			// declined or refused: nothing was saved, so the view is still the one it was
			return;
		}

		Boolean createView = save.getCreateView();
		if (createView != null) {
			peek().setViewType(createView.booleanValue() ? ViewType.create : ViewType.edit);
		}
	}

	@Override
	public void executeCancel(Cancel cancel) {
		popIfClosed("cancel", button(cancel, "cancel", false, null, cancel.getTestSuccess()));
	}

	@Override
	public void executeDelete(Delete delete) {
		popIfClosed("delete", redirectButton(delete, "delete", delete.getConfirm(), delete.getTestSuccess()));
	}

	@Override
	public void executeZoomOut(ZoomOut zoomOut) {
		popIfClosed("zoom out", button(zoomOut, "zoom out", false, zoomOut.getConfirm(), zoomOut.getTestSuccess()));
	}

	@Override
	public void executeRemove(Remove remove) {
		popIfClosed("remove", button(remove, "remove", false, remove.getConfirm(), remove.getTestSuccess()));
	}

	/**
	 * Pops the context after a gesture that closes the view (ok, cancel, delete, zoom out, remove), unless it was
	 * declined or refused (error messages, e.g. expected with {@code testSuccess="false"}): then the view stays.
	 *
	 * @param tagName	the gesture, for the trace
	 * @param declined	true if the gesture was declined
	 */
	private void popIfClosed(@Nonnull String tagName, boolean declined) {
		if (declined) {
			return;
		}
		if (! selenide.verifySuccess()) {
			selenide.trace(String.format("[%s] was refused; staying in this view", tagName));
			return;
		}
		pop();
	}

	@Override
	public void executeAction(Action action) {
		button(action, action.getActionName(), true, action.getConfirm(), action.getTestSuccess());
	}

	@SuppressWarnings({
		"java:S2583", // SAIL XML turns a blank value into null, though the getter says it is non-null
		"java:S2589" // SAIL XML turns a blank value into null, though the getter says it is non-null
	})
	@Override
	public void executeLookupDescriptionAutoComplete(LookupDescriptionAutoComplete complete) {
		String search = complete.getSearch();
		String pick = complete.getPick();
		@SuppressWarnings("null") // SAIL XML turns a blank value into null
		boolean searchPresent = (search != null);
		if ((pick != null) && searchPresent) {
			autoCompleteLookupDescriptionAndPick(complete, substituteTokens(search), substituteTokens(pick));
			return;
		}
		lookupDescription(complete, complete.getBinding(), null, searchPresent ? substituteTokens(search) : null);
	}

	@Override
	public void executeLookupDescriptionPick(LookupDescriptionPick pick) {
		String rowContaining = pick.getRowContaining();
		if (rowContaining != null) {
			pickLookupDescriptionRowContaining(pick, substituteTokens(rowContaining));
			return;
		}
		lookupDescription(pick, pick.getBinding(), pick.getRow(), null);
	}

	/**
	 * Fails: a PrimeFaces lookup description is an auto complete with a drop down, and has no New gesture.
	 *
	 * @param nu	the step
	 */
	@Override
	public void executeLookupDescriptionNew(LookupDescriptionNew nu) {
		throw new UnsupportedOperationException(String.format("<lookupDescriptionNew /> on [%s] is not available in PrimeFaces: " +
																"its lookup description is an auto complete with no New button",
																nu.getBinding()));
	}

	/**
	 * Fails: a PrimeFaces lookup description is an auto complete with a drop down, and has no Edit gesture.
	 *
	 * @param edit	the step
	 */
	@Override
	public void executeLookupDescriptionEdit(LookupDescriptionEdit edit) {
		throw new UnsupportedOperationException(String.format("<lookupDescriptionEdit /> on [%s] is not available in PrimeFaces: " +
																"its lookup description is an auto complete with no Edit button",
																edit.getBinding()));
	}

	/**
	 * Picks a lookup description's option, by row of its drop down when a row is given, else by auto completing a search.
	 *
	 * @param step	the step, for messages
	 * @param binding	the lookup description's binding
	 * @param row	the zero-based row of the drop down to pick, or null to search
	 * @param search	the text to auto complete when there is no row
	 * @throws DomainException	if no lookup for the binding is on the page
	 */
	private void lookupDescription(Step step, String binding, Integer row, String search) {
		PrimeFacesAutomationContext context = peek();
		
		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> lookupComponents = context.getFacesComponents(binding);
		if (lookupComponents == null) {
			throw new MetaDataException(String.format("<%s /> with binding [%s] is not on the view.",
					step.getClass().getSimpleName(),
					binding));
		}
		
		boolean success = false;
		for (Target target : targets(lookupComponents)) {
			String clientId = target.clientId();
			if (row != null) {
				selenide.trace(String.format("Pick on row %d on lookup description [%s] (%s)", row, binding, clientId));
				success = success || selenide.lookupDescriptionByRow(new PrimeFacesLookupDescriptionByRowCommand(clientId, row.intValue()));
			} else {
				selenide.trace(String.format("Auto complete with search '%s' on lookup description [%s] (%s)", search, binding, clientId));
				success = success || selenide.lookupDescriptionBySearch(new PrimeFacesLookupDescriptionBySearchCommand(clientId, search));
			}
		}

		if (! success) {
			throw new DomainException(String.format("<%s /> with binding [%s] has no lookup on the page",
														step.getClass().getSimpleName(),
														binding));
		}
	}

	@Override
	public void executeZoomIn(ZoomIn zoom) {
		if (button(zoom, "zoomIn", false, null, zoom.getTestSuccess())) {
			return;
		}
		// A refused zoom (e.g. validation errors, expected with testSuccess="false") stays in this view
		if (! selenide.verifySuccess()) {
			selenide.trace("zoom in was refused; staying in this view");
			return;
		}
		
		// Determine the document of the edit view to push
		PrimeFacesAutomationContext context = peek();

		String binding = zoom.getBinding();
		Customer c = CORE.getUser().getCustomer();
		@SuppressWarnings("null") // a null here fails the test; uses a nullable result where the API expects non-null
		Module m = c.getModule(context.getModuleName());
		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		Document d = m.getDocument(c, context.getDocumentName());
		TargetMetaData target = BindUtil.getMetaDataForBinding(c, m, d, binding);
		Relation relation = (Relation) target.getAttribute();

		if (relation != null) {
			String newDocumentName = relation.getDocumentName();
			d = m.getDocument(c, newDocumentName);
			String newModuleName = d.getOwningModuleName();
			
			// Push it
			PushEditContext push = new PushEditContext();
			push.setModuleName(newModuleName);
			push.setDocumentName(newDocumentName);
			push.execute(this);
		}
	}
	
	@Override
	public void executeDataGridNew(DataGridNew nu) {
		dataGridGesture(nu, nu.getBinding(), null);
	}
	
	@Override
	public void executeDataGridZoom(DataGridZoom zoom) {
		dataGridGesture(zoom, zoom.getBinding(), zoom);
	}
	
	@Override
	public void executeDataGridRemove(DataGridRemove remove) {
		dataGridGesture(remove, remove.getBinding(), remove);
	}

	/**
	 * Drags a row of an ordered data grid by its drag handle to the position, then checks that no error shows: see
	 * {@link PrimeFacesSelenide#dataGridMove(String, int, int)}. The view's context is unchanged.
	 */
	@Override
	public void executeDataGridMove(DataGridMove move) {
		String binding = move.getBinding();
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> components = context.getFacesComponents(binding);
		if (components == null) {
			throw new MetaDataException(String.format("<dataGridMove /> with binding [%s] is not on the view", binding));
		}
		for (UIComponent component : components) {
			String gridId = PrimeFacesAutomationContext.clientId(component);
			Integer row = resolveRow(move, gridId);
			if (row != null) {
				int to = move.getTo().intValue();
				selenide.trace(String.format("Move row %d of data grid [%s] to position %d (%s)", row, binding, Integer.valueOf(to), gridId));
				selenide.dataGridMove(gridId, row.intValue(), to);
				checkSuccess("expected no error messages after <dataGridMove />");
				return;
			}
		}
		throw new DomainException(String.format("<dataGridMove /> with binding [%s] could not be done: the grid is not on the page", binding));
	}

	/**
	 * PrimeFaces closes an open drop-down or autocomplete panel when its field loses the focus.
	 */
	@Override
	protected @Nonnull String focusLossHint() {
		return "PrimeFaces closes an open drop-down or autocomplete panel when its field loses the focus, and typing can be " +
				"interrupted (did another window, such as another headed browser, take it?)";
	}

	/**
	 * Moves a member of an ordered list membership with its pick list's move up or down buttons, which Skyve shows for an
	 * ordered membership: see {@link PrimeFacesSelenide#pickListMove(String, int, String, int)}. The view's context is
	 * unchanged.
	 *
	 * @param move	the step
	 */
	@Override
	public void executeListMembershipMove(ListMembershipMove move) {
		String binding = move.getBinding();
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> components = context.getFacesComponents(binding);
		if (components == null) {
			throw new MetaDataException(String.format("<listMembershipMove /> with binding [%s] is not on the view", binding));
		}
		String rowContaining = move.getRowContaining();
		String text = (rowContaining == null) ? null : substituteTokens(rowContaining);
		Integer row = move.getRow();
		int to = move.getTo().intValue();
		for (UIComponent component : components) {
			if (component instanceof PickList) {
				String clientId = PrimeFacesAutomationContext.clientId(component);
				selenide.trace(String.format("Move the member %s of list membership [%s] to position %d (%s)",
												(text == null) ? String.valueOf(row) : "containing '" + text + "'", binding, Integer.valueOf(to), clientId));
				selenide.pickListMove(clientId, (row == null) ? -1 : row.intValue(), text, to);
				return;
			}
		}
		throw new MetaDataException(String.format("<listMembershipMove /> binding [%s] is not a list membership", binding));
	}

	/**
	 * Selects a row of a data grid that has a {@code selectedIdBinding}.
	 * Fails for other grids: in PrimeFaces, selecting a row of them zooms into it, so use {@code <dataGridZoom />}.
	 *
	 * @param select	the step
	 */
	@Override
	public void executeDataGridSelect(DataGridSelect select) {
		String binding = select.getBinding();
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // a null here fails the test
		List<Object> widgets = context.getSkyveWidgets(binding);
		if ((widgets != null) && (! widgets.isEmpty()) &&
				(widgets.get(0) instanceof DataGrid grid) && (grid.getSelectedIdBinding() == null)) {
			throw new UnsupportedOperationException(String.format("<dataGridSelect /> on [%s] is not available in PrimeFaces: " +
																	"the grid has no selectedIdBinding, so selecting a row zooms into it; use <dataGridZoom />",
																	binding));
		}
		dataGridGesture(select, binding, select);
	}

	/**
	 * Addresses a row of an inline data grid: the following {@code <dataEnter />} and {@code <testValue />} steps
	 * address its cells, which are inputs, so there is no gesture to make (see {@link #inlineRow()}). Fails for other
	 * grids: PrimeFaces data grids have no row edit gesture, so zoom into a row ({@code <dataGridZoom />}).
	 *
	 * @param edit	the step
	 */
	@SuppressWarnings("java:S3776") // checks that the grid is inline, then finds the row among the binding's grids, in that order
	@Override
	public void executeDataGridEdit(DataGridEdit edit) {
		String binding = edit.getBinding();
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // a null here fails the test
		List<Object> widgets = context.getSkyveWidgets(binding);
		if ((widgets == null) || widgets.isEmpty() ||
				(! (widgets.get(0) instanceof DataGrid grid)) || (! Boolean.TRUE.equals(grid.getInline()))) {
			throw new UnsupportedOperationException(String.format("<dataGridEdit /> on [%s] is not available in PrimeFaces: " +
																	"its data grids have no row edit gesture, except an inline grid's cells, which are inputs; use <dataGridZoom />",
																	binding));
		}
		List<UIComponent> components = context.getFacesComponents(binding);
		if (components != null) {
			for (UIComponent component : components) {
				String gridClientId = PrimeFacesAutomationContext.clientId(component);
				Integer row = resolveRow(edit, gridClientId);
				if (row != null) {
					// every row of a data grid is on the page (a data grid's data table does not page)
					int rows = selenide.countRows(gridClientId, null);
					if (rows < 0) { // this grid is not on the page: try the next of the binding's grids
						continue;
					}
					if ((row.intValue() < 0) || (row.intValue() >= rows)) {
						throw new DomainException(String.format("<dataGridEdit /> with binding [%s] has no row %d: the grid has %d row(s)",
																	binding, row, Integer.valueOf(rows)));
					}
					selenide.trace(String.format("Address the cells of row %d of inline data grid [%s] (%s)", row, binding, gridClientId));
					inlineRow = new InlineRow(context, binding, gridClientId, row.intValue());
					return;
				}
			}
		}
		throw new DomainException(String.format("<dataGridEdit /> with binding [%s] could not be done: the grid is not on the page", binding));
	}

	/**
	 * Clicks a data grid's New button, or the button of a row (zoom, select or remove) when a row step is given. A
	 * new row of an inline grid becomes the row that the following cell steps address.
	 *
	 * @param step	the data grid step
	 * @param binding	the data grid's binding
	 * @param rowStep	the step naming the row, or null for the New button
	 * @throws DomainException	if the grid or its button is not on the page or is disabled
	 */
	@SuppressWarnings({
		"java:S135", // the loop's skip and exit conditions read in order; merging them would hide which one applies
		"java:S3776" // one sequence: find the grid and button, act on them, check, then push the edit view
	})
	private void dataGridGesture(Step step, String binding, GridRowStep rowStep) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		String buttonIdentifier = step.getIdentifier(context);
		
		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> dataGridComponents = context.getFacesComponents(binding);
		if (dataGridComponents == null) {
			throw new MetaDataException(String.format("<%s /> with binding [%s] is not on the view", step.getClass()
					.getSimpleName(), binding));
		}

		// An inline grid adds its row in place with ajax; other grids zoom into a new view
		List<Object> gridWidgets = context.getSkyveWidgets(binding);
		boolean inline = (gridWidgets != null) && (! gridWidgets.isEmpty()) &&
							(gridWidgets.get(0) instanceof DataGrid grid) && Boolean.TRUE.equals(grid.getInline());

		boolean success = false;
		for (UIComponent dataGridComponent : dataGridComponents) {
			if (success) {
				break;
			}
			String dataGridClientId = PrimeFacesAutomationContext.clientId(dataGridComponent);
			boolean ajax = inline;
			Integer row = null;
			if (rowStep != null) {
				row = resolveRow(rowStep, dataGridClientId);
				if (row == null) { // not on the page
					continue;
				}
			}

			if (row != null) {
				if (step instanceof DataGridZoom) {
					selenide.trace(String.format("Zoom on row %d on data grid [%s] (%s)", row, binding, dataGridClientId));
				} else if (step instanceof DataGridSelect) {
					selenide.trace(String.format(SELECT_ON_ROW, row, binding, dataGridClientId));
				} else {
					ajax = true;
					selenide.trace(String.format("Remove on row %d on data grid [%s] (%s)", row, binding, dataGridClientId));
				}
			} else {
				selenide.trace(String.format("New row on data grid [%s] (%s)", binding, dataGridClientId));
			}

			@SuppressWarnings("null") // uses a nullable result where the API expects non-null
			List<UIComponent> buttonComponents = context.getFacesComponents(buttonIdentifier);
			if (buttonComponents != null) {
				for (UIComponent buttonComponent : buttonComponents) {
					String buttonClientId = row != null
							? PrimeFacesAutomationContext.clientId(buttonComponent, row)
							: PrimeFacesAutomationContext.clientId(buttonComponent);
					if ((! success) && buttonClientId.startsWith(dataGridClientId)) {
						if (step instanceof DataGridSelect) {
							if (row == null) {
								throw new MetaDataException("No row defined in DataGridSelect");
							}
							success = selenide.dataGridSelect(new PrimeFacesDataGridSelectCommand(dataGridClientId, row.intValue()));
						} else {
							success = selenide.dataGridButton(new PrimeFacesDataGridButtonCommand(dataGridClientId, buttonClientId, ajax));
							if (success && inline && (step instanceof DataGridNew)) {
								// the new row is added last: the following cell steps address it
								int newRow = selenide.countRows(dataGridClientId, null) - 1;
								selenide.trace(String.format("    the new row is row %d", Integer.valueOf(newRow)));
								inlineRow = new InlineRow(context, binding, dataGridClientId, newRow);
							}
						}
					}
				}
			}
		}

		if (! success) {
			throw new DomainException(String.format("<%s /> with binding [%s] could not be done: the grid, %s or its button is not on the page or is disabled",
														step.getClass().getSimpleName(),
														binding,
														describeRow(rowStep)));
		}
		checkSuccess(String.format("expected no error messages after <%s />", step.getClass().getSimpleName()));

		// Determine the document of the edit view to push
		if ((! inline) && (step instanceof DataGridNew || step instanceof DataGridZoom)) {
			Customer c = CORE.getUser().getCustomer();
			@SuppressWarnings("null") // uses a nullable result where the API expects non-null
			Module m = c.getModule(context.getModuleName());
			@SuppressWarnings("null") // uses a nullable result where the API expects non-null
			Document d = m.getDocument(c, context.getDocumentName());
			TargetMetaData target = BindUtil.getMetaDataForBinding(c, m, d, binding);
			Relation relation = (Relation) target.getAttribute();

			if (relation != null) {
				String newDocumentName = relation.getDocumentName();
				d = m.getDocument(c, newDocumentName);
				String newModuleName = d.getOwningModuleName();
				
				// Push it
				PushEditContext push = new PushEditContext();
				push.setModuleName(newModuleName);
				push.setDocumentName(newDocumentName);
				push.execute(this);
			}
		}
	}

	/**
	 * Resolves a grid step's row: its {@code row}, or the first row on the page with a cell containing its
	 * {@code rowContaining} text (after {@code {run}} substitution).
	 *
	 * @param step	the step naming the row
	 * @param gridClientId	the grid's client id
	 * @return the zero-based row, or null if the grid is not on the page
	 * @throws DomainException	if no row contains the text
	 */
	private @Nullable Integer resolveRow(@Nonnull GridRowStep step, @Nonnull String gridClientId) {
		Integer row = step.getRow();
		if (row != null) {
			return row;
		}
		String text = substituteTokens(Objects.requireNonNull(step.getRowContaining(), "rowContaining"));
		int result = selenide.rowContaining(gridClientId, text);
		if (result == -2) {
			return null;
		}
		if (result < 0) {
			throw new DomainException(String.format("Grid %s has no row containing '%s'", gridClientId, text));
		}
		selenide.trace(String.format("    row %d contains '%s'", Integer.valueOf(result), text));
		return Integer.valueOf(result);
	}

	/**
	 * Describes the row a step names, for a failure.
	 *
	 * @param step	the step naming the row, or null for none
	 * @return "it" for no step, else the row number or the text the row contains
	 */
	private String describeRow(@Nullable GridRowStep step) {
		if (step == null) {
			return "it";
		}
		Integer row = step.getRow();
		return (row != null) ? "row " + row : "the row containing '" + substituteTokens(String.valueOf(step.getRowContaining())) + "'";
	}

	@Override
	public void executeListGridNew(ListGridNew nu) {
		listGridGesture(nu, null);
		
		PushEditContext push = listGridContext(nu.getModuleName(), nu.getQueryName(), nu.getDocumentName(), nu.getModelName(), nu);
		push.setCreateView(nu.getCreateView());
		push.execute(this);
	}

	@Override
	public void executeListGridZoom(ListGridZoom zoom) {
		listGridGesture(zoom, zoom);
		
		PushEditContext push = listGridContext(zoom.getModuleName(), zoom.getQueryName(), zoom.getDocumentName(), zoom.getModelName(), zoom);
		push.execute(this);
	}

	/**
	 * Selects a row of a list grid that has a {@code selectedIdBinding}.
	 * Fails for other lists: in PrimeFaces, selecting a row of them zooms into it, so use {@code <listGridZoom />}.
	 *
	 * @param select	the step
	 */
	@Override
	public void executeListGridSelect(ListGridSelect select) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // a null here fails the test
		String identifier = select.getIdentifier(context);
		@SuppressWarnings("null") // a null here fails the test
		List<Object> widgets = context.getSkyveWidgets(identifier);
		if ((widgets != null) && (! widgets.isEmpty()) &&
				(widgets.get(0) instanceof org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid grid) &&
				(grid.getSelectedIdBinding() == null)) {
			throw new UnsupportedOperationException(String.format("<listGridSelect /> on [%s] is not available in PrimeFaces: " +
																	"the list has no selectedIdBinding, so selecting a row zooms into it; use <listGridZoom />",
																	identifier.substring(0, identifier.lastIndexOf('.'))));
		}
		listGridGesture(select, select);
	}

	/**
	 * Clicks a list grid's New button, or the zoom or select button of a row when a row step is given, on a Vue or a
	 * PrimeFaces list grid, then checks for error messages.
	 *
	 * @param step	the list grid step
	 * @param rowStep	the step naming the row, or null for the New button
	 * @throws DomainException	if the list, the row or its button is not on the page or is disabled
	 */
	@SuppressWarnings({
		"java:S135", // the loop's skip and exit conditions read in order; merging them would hide which one applies
		"java:S3776" // a search over grids and their buttons that shares the success flag and the resolved row
	})
	private void listGridGesture(Step step, GridRowStep rowStep) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // uses a nullable result where the API expects non-null
		String buttonIdentifier = step.getIdentifier(context);
		@SuppressWarnings("null") // a null here fails the test
		String listGridIdentifier = buttonIdentifier.substring(0, buttonIdentifier.lastIndexOf('.'));
		
		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> listGridComponents = context.getFacesComponents(listGridIdentifier);
		if (listGridComponents == null) {
			throw new MetaDataException(String.format("<%s /> with identifier [%s] is not defined", step.getClass()
					.getSimpleName(), listGridIdentifier));
		}

		boolean success = false;
		for (UIComponent listGridComponent : listGridComponents) {
			if (success) {
				break;
			}
			String gridClientId = PrimeFacesAutomationContext.clientId(listGridComponent);
			if (selenide.isVueListGrid(gridClientId)) {
				// A Vue list grid (skyve-vue's ListGrid): its controls are in the browser, not in the component tree
				success = vueListGridGesture(step, rowStep, listGridIdentifier, gridClientId);
				continue;
			}
			List<UIComponent> buttonComponents = context.getFacesComponents(buttonIdentifier);
			if ((buttonComponents == null) && (step instanceof ListGridZoom) && (rowStep != null)) {
				// No zoom button: the list zooms when a row is selected
				String listGridClientId = PrimeFacesAutomationContext.clientId(listGridComponent);
				Integer row = resolveRow(rowStep, listGridClientId);
				if (row != null) {
					selenide.trace(String.format("Zoom by selecting row %d on list grid [%s] (%s)", row, listGridIdentifier, listGridClientId));
					success = selenide.zoomRowBySelection(listGridClientId, row.intValue());
				}
				continue;
			}
			if (buttonComponents != null) {
				String listGridClientId = PrimeFacesAutomationContext.clientId(listGridComponent);
				Integer row = null;
				if (rowStep != null) {
					row = resolveRow(rowStep, listGridClientId);
					if (row == null) { // not on the page
						continue;
					}
				}

				if (row != null) {
					if (step instanceof ListGridZoom) {
						selenide.trace(
								String.format("Zoom on row %d on list grid [%s] (%s)", row, listGridIdentifier, listGridClientId));
					} else if (step instanceof ListGridSelect) {
						selenide.trace(String.format(SELECT_ON_ROW, row, listGridIdentifier, listGridClientId));
					} else {
						selenide.trace(String.format("Delete on row %d on list grid [%s] (%s)", row, listGridIdentifier, listGridClientId));
					}
				} else {
					selenide.trace(String.format("New row on list grid [%s] (%s)", listGridIdentifier, listGridClientId));
				}

				for (UIComponent buttonComponent : buttonComponents) {
					String buttonClientId = row != null
							? PrimeFacesAutomationContext.clientId(buttonComponent, row)
							: PrimeFacesAutomationContext.clientId(buttonComponent);
					if ((! success) && buttonClientId.startsWith(listGridClientId)) {
						if (step instanceof ListGridSelect) {
							if (row == null) {
								throw new MetaDataException("No row defined in ListGridSelect");
							}

							success = selenide.listGridSelect(new PrimeFacesListGridSelectCommand(listGridClientId, row.intValue()));
						} else {
							success = selenide.listGridButton(new PrimeFacesListGridButtonCommand(listGridClientId, buttonClientId, false));
						}
					}
				}
			}
		}

		if (! success) {
			throw new DomainException(String.format("<%s /> on [%s] could not be done: the list, %s or its button is not on the page or is disabled",
														step.getClass().getSimpleName(),
														listGridIdentifier,
														describeRow(rowStep)));
		}
		checkSuccess(String.format("expected no error messages after <%s />", step.getClass().getSimpleName()));
	}
	
	/**
	 * Does a list grid gesture on a Vue list grid: New with its New button, zoom with a row's View Detail button (or a
	 * row click, when the grid zooms on a row click), select with a row click.
	 *
	 * @param step	the list grid step
	 * @param rowStep	the step naming the row, or null for New
	 * @param listGridIdentifier	the list grid's identifier, for the trace
	 * @param gridClientId	the grid's client id
	 * @return true if the gesture was done
	 */
	private boolean vueListGridGesture(@Nonnull Step step, @Nullable GridRowStep rowStep, @Nonnull String listGridIdentifier, @Nonnull String gridClientId) {
		if (rowStep == null) {
			selenide.trace(String.format("New row on list grid [%s] (%s)", listGridIdentifier, gridClientId));
			return selenide.vueListGridNew(gridClientId);
		}
		Integer row = resolveRow(rowStep, gridClientId);
		if (row == null) { // not on the page
			return false;
		}
		if (step instanceof ListGridSelect) {
			selenide.trace(String.format(SELECT_ON_ROW, row, listGridIdentifier, gridClientId));
			return selenide.vueListGridSelect(gridClientId, row.intValue());
		}
		selenide.trace(String.format("Zoom on row %d on list grid [%s] (%s)", row, listGridIdentifier, gridClientId));
		return selenide.vueListGridZoom(gridClientId, row.intValue());
	}

	/**
	 * Works out the module and document of the edit view that a list grid's New or zoom opens: the view's own document
	 * on a list view, else the driving document of the step's query, document or model, or of the view's document
	 * when the step names none of them. These are looked up in the step's module, else the view's, as the step's
	 * identifier is.
	 *
	 * @param moduleName	the step's module, or null
	 * @param queryName	the step's query, or null
	 * @param documentName	the step's document, or null
	 * @param modelName	the step's list model, or null
	 * @param step	the step, for messages
	 * @return the context to push, with its module and document set
	 * @throws MetaDataException	if a model has no driving document
	 */
	@SuppressWarnings({
		"null", // a null here fails the test; uses a nullable result where the API expects non-null
		"java:S2637", // the argument comes from metadata lookups that this analysis cannot show are non-null here
		"java:S3776" // one branch per way of naming the list's document, each a few lines
	})
	private PushEditContext listGridContext(String moduleName, String queryName, String documentName, String modelName, Step step) {
		PushEditContext result = new PushEditContext();

		PrimeFacesAutomationContext context = peek();
		String viewModuleName = context.getModuleName();
		String keyModuleName = (moduleName == null) ? viewModuleName : moduleName;

		if (ViewType.list.equals(context.getViewType())) {
			result.setModuleName(viewModuleName);
			result.setDocumentName(context.getDocumentName());
		} else if ((queryName == null) && (modelName != null)) {
			// A model of its document (the step's, or else the view's) lists its driving document
			Customer c = CORE.getUser().getCustomer();
			Module m = c.getModule(keyModuleName);
			Document owner = m.getDocument(c, (documentName != null) ? documentName : context.getDocumentName());
			ListModel<Bean> lm = owner.getListModel(c, modelName, true);
			// getListModel() throws when the document has no such model
			Document d = lm.getDrivingDocument();
			if (d == null) {
				throw new MetaDataException(String.format("<%s /> with identifier [%s]: model %s of document %s has no driving document",
															step.getClass().getSimpleName(),
															step.getIdentifier(context),
															modelName,
															owner.getName()));
			}
			result.setModuleName(d.getOwningModuleName());
			result.setDocumentName(d.getName());
		} else {
			String key = queryName;
			if (key == null) {
				key = documentName;
			}

			if (key == null) {
				key = modelName;
			}
			if (key == null) {
				// a step that names no list means a list of the view's document, as its identifier does
				key = context.getDocumentName();
			}

			Customer c = CORE.getUser().getCustomer();
			Module m = c.getModule(keyModuleName);
			MetaDataQueryDefinition q = m.getMetaDataQuery(key);
			if (q != null) {
				result.setModuleName(q.getDocumentModule(c).getName());
				result.setDocumentName(q.getDocumentName());
			} else {
				DocumentRef r = m.getDocumentRefs().get(key);
				if (r != null) {
					// a document of this module has no referenced module
					String referencedModuleName = r.getReferencedModuleName();
					result.setModuleName((referencedModuleName == null) ? m.getName() : referencedModuleName);
					result.setDocumentName(key);
				} else {
					Document d = m.getDocument(c, context.getDocumentName());
					// getListModel() throws when the document has no such model
					ListModel<Bean> lm = d.getListModel(c, key, true);
					d = lm.getDrivingDocument();
					result.setModuleName(d.getOwningModuleName());
					result.setDocumentName(d.getName());
				}
			}
		}

		return result;
	}

	/**
	 * A list grid of the view that is on the page.
	 *
	 * @param component	the grid's component, built in this JVM
	 * @param clientId	the grid's client id: a Vue list grid's container, or a PrimeFaces data table
	 * @param vue	true for a Vue list grid, false for a PrimeFaces data table
	 */
	private record ListGridOnPage(@Nonnull UIComponent component, @Nonnull String clientId, boolean vue) {
	}

	/**
	 * A column of a Vue list grid.
	 *
	 * @param field	the column's field in the grid (its sanitised binding)
	 * @param type	the grid's type for the column, such as text, numeric or enum
	 * @param title	the column's title, as its header shows it
	 * @param options	an enum column's [code, label] pairs; empty for other columns
	 * @param containsOnly	whether the column filters only with Contains and Not Contains (a variant domain column,
	 * 						matched against its values' descriptions)
	 */
	private record VueColumn(@Nonnull String field, @Nonnull String type, @Nonnull String title, @Nonnull List<List<String>> options,
								boolean containsOnly) {
	}

	/**
	 * Filters a column of a Vue list grid in its filter menu, or of a PrimeFaces data table in its filter row.
	 * <p>
	 * A Vue list grid offers, by column type: text contains, startsWith, equals and notEquals (its menu's Contains,
	 * Starts With, Equals and Not Equals, which ignore case), except a contains-only column (a variant domain's, filtered
	 * by its values' descriptions), which offers contains and notEquals (its menu's Contains and Not Contains, as the
	 * server applies a Not Equals there); numeric equals, notEquals, lessThan and greaterThan;
	 * enum (and constant domain) and boolean equals and notEquals; date, date time and timestamp equals, notEquals,
	 * lessThan and greaterThan (Before and After); time equals.
	 * <p>
	 * A PrimeFaces data table has one comparison per column: equals for a combo (constant domain) or check box (boolean)
	 * filter, and for a typed filter the one the server chooses from the column's type (see {@code SkyveLazyDataModel}):
	 * contains for text (and for a variant domain's description and an association's business key), equals otherwise.
	 * <p>
	 * Values: an option is named by its shown label, or else by its code; a boolean is true or false; a date, date time,
	 * time or timestamp is written as the column's attribute shows it (its converter's format, as {@code <dataEnter />}
	 * takes it), and is typed into a Vue calendar as it is: the calendar takes the format of the column's converter.
	 * Other columns and comparisons fail the step with the reason.
	 *
	 * @param filter	the step
	 * @param column	the column's binding
	 * @param value	the value, or null to clear the column's filter
	 * @param operator	the comparison; ignored when the value is null
	 */
	@SuppressWarnings("java:S3776") // a Vue branch and a Faces branch, each a chain of validations before its one filter call
	@Override
	protected void filterListGrid(ListGridFilter filter, String column, @Nullable String value, FilterOperator operator) {
		ListGridOnPage grid = listGridOnPage(filter, LIST_GRID_FILTER);
		if (grid.vue()) {
			VueColumn vueColumn = vueColumn(grid, column, LIST_GRID_FILTER, true);
			String type = vueColumn.type();
			VueFilterInput input = vueFilterInput(type);
			if (input == null) {
				throw new UnsupportedOperationException(String.format("<listGridFilter /> column [%s] of the Vue list grid %s is a %s column, which PrimeFaces SAIL cannot filter",
																		column, grid.clientId(), type));
			}
			String matchMode = null;
			String entered = null;
			if (value != null) {
				boolean containsOnly = vueColumn.containsOnly();
				matchMode = vueMatchMode(type, containsOnly, operator);
				if (matchMode == null) {
					throw new UnsupportedOperationException(String.format("<listGridFilter /> column [%s] of the Vue list grid %s is a %s column, which cannot filter with %s: %s",
																			column,
																			grid.clientId(),
																			containsOnly ? "contains-only " + type : type,
																			operator,
																			vueOperators(type, containsOnly)));
				}
				entered = switch (input) {
					case TEXT -> value;
					case OPTION -> vueColumn.options().get(optionIndex(column, value, vueColumn.options())).get(1);
					case CHECK -> booleanValue(column, value);
					case CALENDAR -> vueCalendarText(filter, column, type, value);
				};
			}
			selenide.vueListGridFilter(grid.clientId(), vueColumn.field(), matchMode, entered, input);
		}
		else {
			UIComponent facesColumn = facesColumn(grid, column, LIST_GRID_FILTER);
			String toggleId = facesFilterToggleId(grid);
			UIComponent chooser = facesColumn.getFacet("filter");
			if ((chooser instanceof SelectOneMenu) || (chooser instanceof TriStateCheckbox)) {
				if ((value != null) && (operator != FilterOperator.equals)) {
					throw new UnsupportedOperationException(String.format("<listGridFilter /> column [%s] of the PrimeFaces data table %s is filtered with a %s, which compares with equals only, so it cannot filter with %s",
																			column,
																			grid.clientId(),
																			(chooser instanceof SelectOneMenu) ? "combo" : "check box",
																			operator));
				}
				String chooserId = PrimeFacesAutomationContext.clientId(chooser);
				if (chooser instanceof SelectOneMenu) {
					int index = 0; // the empty option clears the filter
					if (value != null) {
						List<List<String>> options = selenide.selectOneOptions(chooserId);
						if (options == null) {
							throw new DomainException(String.format("<listGridFilter /> column [%s] of the PrimeFaces data table %s has no combo filter on the page",
																		column, grid.clientId()));
						}
						index = optionIndex(column, value, options);
					}
					selenide.facesListGridChooseFilter(chooserId, toggleId, index);
				}
				else {
					selenide.facesListGridCheckFilter(chooserId, toggleId, (value == null) ? null : Boolean.valueOf(booleanValue(column, value)));
				}
				checkSuccess("expected no error messages after <listGridFilter />");
				return;
			}
			FilterOperator only = facesFilterOperator(filter, column);
			if (only == null) {
				throw new UnsupportedOperationException(String.format("<listGridFilter /> column [%s] of the PrimeFaces data table %s has no typed filter",
																		column,
																		grid.clientId()));
			}
			if ((value != null) && (operator != only)) {
				throw new UnsupportedOperationException(String.format("<listGridFilter /> column [%s] of the PrimeFaces data table %s filters with %s only, so it cannot filter with %s",
																		column,
																		grid.clientId(),
																		only,
																		operator));
			}
			selenide.facesListGridFilter(PrimeFacesAutomationContext.clientId(facesColumn), toggleId, value);
		}
		checkSuccess("expected no error messages after <listGridFilter />");
	}

	/**
	 * Clears every column filter of a Vue list grid (Clear in each filtered column's menu), or of a PrimeFaces data table
	 * (deleting the text of each typed filter, choosing the empty option of each combo filter and unsetting each check
	 * box filter).
	 *
	 * @param clear	the step
	 */
	@Override
	protected void clearListGridFilters(ListGridClearFilter clear) {
		ListGridOnPage grid = listGridOnPage(clear, "listGridClearFilter");
		int cleared = grid.vue() ?
						selenide.vueListGridClearFilters(grid.clientId()) :
						selenide.facesListGridClearFilters(grid.clientId(), facesFilterToggleId(grid));
		selenide.trace(String.format("    cleared %d filter(s)", Integer.valueOf(cleared)));
		checkSuccess("expected no error messages after <listGridClearFilter />");
	}

	/**
	 * Sorts a Vue list grid or a PrimeFaces data table by a column alone, by clicking the column's title.
	 *
	 * @param sort	the step
	 * @param column	the column's binding
	 * @param descending	true for descending
	 */
	@Override
	protected void sortListGrid(ListGridSort sort, String column, boolean descending) {
		ListGridOnPage grid = listGridOnPage(sort, LIST_GRID_SORT);
		if (grid.vue()) {
			selenide.vueListGridSort(grid.clientId(), vueColumn(grid, column, LIST_GRID_SORT, false).field(), descending);
		}
		else {
			UIComponent facesColumn = facesColumn(grid, column, LIST_GRID_SORT);
			selenide.facesListGridSort(grid.clientId(), PrimeFacesAutomationContext.clientId(facesColumn), descending);
		}
		checkSuccess("expected no error messages after <listGridSort />");
	}

	/**
	 * Finds the list grid that a list grid step names, on the page.
	 *
	 * @param step	the list grid step
	 * @param element	the step's element name, for messages
	 * @return the list grid, and whether it is a Vue list grid
	 * @throws MetaDataException	if the view has no such list grid
	 * @throws DomainException	if the list grid is not on the page
	 */
	private @Nonnull ListGridOnPage listGridOnPage(@Nonnull Step step, @Nonnull String element) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // a null here fails the test
		String identifier = step.getIdentifier(context);
		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<%s /> list grid [%s] is not on the view", element, identifier));
		}
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);
			if (selenide.isVueListGrid(clientId)) {
				return new ListGridOnPage(component, clientId, true);
			}
			org.openqa.selenium.WebElement table = selenide.elementById(clientId);
			if ((table != null) && table.isDisplayed()) {
				return new ListGridOnPage(component, clientId, false);
			}
		}
		throw new DomainException(String.format("<%s /> list grid [%s] is not on the page", element, identifier));
	}

	/**
	 * Finds a column of a Vue list grid by its binding, and checks that it is shown and can be filtered or sorted.
	 *
	 * @param grid	the list grid
	 * @param column	the column's binding
	 * @param element	the step's element name, for messages
	 * @param filter	true to check that the column can be filtered, false to check that it can be sorted
	 * @return the column
	 * @throws MetaDataException	if the grid has no such column, or it cannot be filtered or sorted
	 * @throws DomainException	if the column is not shown
	 */
	private @Nonnull VueColumn vueColumn(@Nonnull ListGridOnPage grid, @Nonnull String column, @Nonnull String element, boolean filter) {
		VueColumn result = vueColumn(grid, column, element);
		List<Object> info = selenide.vueListGridColumn(grid.clientId(), result.field());
		if ((info == null) || (! Boolean.TRUE.equals(info.get(filter ? 3 : 4)))) {
			throw new MetaDataException(String.format("<%s /> column [%s] of the Vue list grid %s cannot be %s",
														element, column, grid.clientId(), filter ? "filtered" : "sorted"));
		}
		return result;
	}

	/**
	 * Finds a column of a Vue list grid by its binding, and checks that it is shown.
	 *
	 * @param grid	the list grid
	 * @param column	the column's binding
	 * @param element	the step's element name, for messages
	 * @return the column, by the field the grid names it with
	 * @throws MetaDataException	if the grid has no such column
	 * @throws DomainException	if the column is not shown
	 */
	private @Nonnull VueColumn vueColumn(@Nonnull ListGridOnPage grid, @Nonnull String column, @Nonnull String element) {
		String field = column;
		List<Object> info = selenide.vueListGridColumn(grid.clientId(), field);
		String sanitised = BindUtil.sanitiseBinding(column);
		if ((info == null) && (sanitised != null) && (! sanitised.equals(column))) {
			field = sanitised;
			info = selenide.vueListGridColumn(grid.clientId(), field);
		}
		if (info == null) {
			throw new MetaDataException(String.format("<%s /> column [%s] is not a column of the Vue list grid %s", element, column, grid.clientId()));
		}
		if (! Boolean.TRUE.equals(info.get(2))) {
			throw new DomainException(String.format("<%s /> column [%s] (%s) is not shown in the Vue list grid %s: a user would show it with the grid's column chooser",
														element, column, info.get(1), grid.clientId()));
		}
		@SuppressWarnings("unchecked")
		List<List<String>> options = (List<List<String>>) info.get(5);
		return new VueColumn(field, String.valueOf(info.get(0)), String.valueOf(info.get(1)), options, Boolean.TRUE.equals(info.get(6)));
	}

	/**
	 * Returns the label of the match mode that a Vue list grid's column filter menu offers for an operator
	 * (see skyve-vue's MatchModes.js), or null if a column of the type cannot compare that way, or is not a text or
	 * numeric column (the only ones with a typed filter value that PF SAIL enters).
	 * A contains-only column (containsOnly, a variant domain's) offers Contains, and Not Contains for notEquals: the
	 * server matches its values' descriptions as contains, and applies a negative comparison as not contains.
	 *
	 * @param type	the column's type in the grid (text, numeric, enum, boolean, date, dateTime, timestamp or time)
	 * @param containsOnly	true for a contains-only column
	 * @param operator	the step's operator
	 * @return the menu label, or null if the column cannot compare that way
	 */
	static @Nullable String vueMatchMode(@Nonnull String type, boolean containsOnly, @Nonnull FilterOperator operator) {
		if (containsOnly) {
			return switch (operator) {
				case contains -> "Contains";
				case notEquals -> "Not Contains";
				default -> null;
			};
		}
		if ("text".equals(type)) {
			return switch (operator) {
				case contains -> "Contains";
				case startsWith -> "Starts With";
				case equals -> EQUALS;
				case notEquals -> NOT_EQUALS;
				default -> null;
			};
		}
		if (NUMERIC.equals(type)) {
			return switch (operator) {
				case equals -> EQUALS;
				case notEquals -> NOT_EQUALS;
				case lessThan -> "Less Than";
				case greaterThan -> "Greater Than";
				default -> null;
			};
		}
		if ("enum".equals(type) || BOOLEAN.equals(type)) {
			return switch (operator) {
				case equals -> EQUALS;
				case notEquals -> NOT_EQUALS;
				default -> null;
			};
		}
		if ("date".equals(type) || "dateTime".equals(type) || "timestamp".equals(type)) {
			return switch (operator) {
				case equals -> EQUALS;
				case notEquals -> NOT_EQUALS;
				case lessThan -> "Before";
				case greaterThan -> "After";
				default -> null;
			};
		}
		if ("time".equals(type)) {
			return (operator == FilterOperator.equals) ? EQUALS : null;
		}
		return null;
	}

	/**
	 * Returns how a Vue list grid's column filter of the type takes its value, or null if PF SAIL cannot enter one.
	 *
	 * @param type	the column's type in the grid
	 * @return the kind of input, or null if there is none PF SAIL can use
	 */
	private static @Nullable VueFilterInput vueFilterInput(@Nonnull String type) {
		return switch (type) {
			case "text", NUMERIC -> VueFilterInput.TEXT;
			case "enum" -> VueFilterInput.OPTION;
			case BOOLEAN -> VueFilterInput.CHECK;
			case "date", "dateTime", "timestamp", "time" -> VueFilterInput.CALENDAR;
			default -> null;
		};
	}

	/**
	 * Returns the text to type into a Vue list grid's filter calendar for a value written as the column's attribute
	 * shows it (its converter's format; see {@link #vueCalendarText(Converter, String, String, String)}).
	 *
	 * @param filter	the step
	 * @param column	the column's binding
	 * @param type	the column's type in the grid
	 * @param value	the value as the column shows it
	 * @return the text to type
	 * @throws MetaDataException	if the value is not in the attribute's format
	 */
	private @Nonnull String vueCalendarText(@Nonnull ListGridFilter filter, @Nonnull String column, @Nonnull String type, @Nonnull String value) {
		Attribute attribute = listGridAttribute(filter, column);
		Converter<?> converter = (attribute instanceof ConvertibleField field) ? field.getConverterForCustomer(CORE.getUser().getCustomer()) : null;
		return vueCalendarText(converter, column, type, value);
	}

	/**
	 * Returns the text to type into a Vue list grid's filter calendar for a value written in the format of the
	 * column's converter. The calendar takes and shows the format of the column's converter, as the column's cells do
	 * (skyve-vue's Converters.js), so the text is the value read and written again by the converter: the value itself,
	 * with what the converter writes in full written in full (5/6/2026 is typed 05/06/2026 for MM_DD_YYYY).
	 *
	 * @param converter	the column's converter, or null if its attribute has none (it is not a date or time)
	 * @param column	the column, for the message
	 * @param type	the column's type in the grid (date, dateTime, timestamp or time), for the message
	 * @param value	the value as the column shows it
	 * @return the text to type
	 * @throws MetaDataException	if the value is not in the converter's format
	 */
	static @Nonnull String vueCalendarText(@Nullable Converter<?> converter, @Nonnull String column, @Nonnull String type, @Nonnull String value) {
		String result = null;
		if (converter != null) {
			try {
				result = redisplay(converter, value);
			}
			catch (@SuppressWarnings("unused") Exception e) {
				result = null;
			}
		}
		if (result == null) {
			throw new MetaDataException(String.format("<listGridFilter /> value '%s' for column [%s] is not a %s in the format its attribute shows%s",
														value, column, type,
														(converter == null) ? "" : " (" + converter.getClass().getSimpleName() + ")"));
		}
		return result;
	}

	/**
	 * Returns the display value read by the converter, as the converter writes it.
	 *
	 * @param <T>	the converter's value type
	 * @param converter	the converter
	 * @param displayValue	the value in the converter's display format
	 * @return the display value written again by the converter
	 * @throws ConversionException	if the converter cannot read the value
	 */
	private static @Nonnull <T> String redisplay(@Nonnull Converter<T> converter, @Nonnull String displayValue) throws ConversionException {
		return converter.toDisplayValue(converter.fromDisplayValue(displayValue));
	}

	/**
	 * Returns the index of the option whose shown label equals the value, or else whose code does.
	 *
	 * @param column	the column, for the messages
	 * @param value	the label or code
	 * @param options	the options' [code, label] pairs
	 * @return the index into the options
	 * @throws DomainException	if no option, or more than one, has the value as its label, or else as its code
	 */
	private static int optionIndex(@Nonnull String column, @Nonnull String value, @Nonnull List<List<String>> options) {
		// the label first, then the code
		for (int part = 1; part >= 0; part--) {
			int index = matchingOptionIndex(column, value, options, part);
			if (index >= 0) {
				return index;
			}
		}
		throw new DomainException(String.format("<listGridFilter /> column [%s] has no option with the label or code '%s': its options are %s",
													column, value, describeOptions(options)));
	}

	/**
	 * Returns the index of the one option whose label, or code, equals the value.
	 *
	 * @param column	the column, for the message
	 * @param value	the label or code
	 * @param options	the options' [code, label] pairs
	 * @param part	1 to match the options' labels, 0 their codes
	 * @return the index into the options, or -1 if none matches
	 * @throws DomainException	if more than one option matches
	 */
	private static int matchingOptionIndex(@Nonnull String column, @Nonnull String value, @Nonnull List<List<String>> options, int part) {
		int result = -1;
		for (int i = 0, l = options.size(); i < l; i++) {
			if (value.equals(options.get(i).get(part))) {
				if (result >= 0) {
					throw new DomainException(String.format("<listGridFilter /> column [%s] has more than one option with the %s '%s': its options are %s",
																column, (part == 1) ? "label" : "code", value, describeOptions(options)));
				}
				result = i;
			}
		}
		return result;
	}

	/**
	 * Describes options as {@code code=label} pairs, leaving out an empty option, for a failure.
	 *
	 * @param options	the options' [code, label] pairs
	 * @return the description
	 */
	private static @Nonnull String describeOptions(@Nonnull List<List<String>> options) {
		StringBuilder result = new StringBuilder(64);
		for (List<String> option : options) {
			if (! option.get(0).isEmpty()) {
				result.append(result.isEmpty() ? "" : ", ").append(option.get(0)).append('=').append(option.get(1));
			}
		}
		return result.toString();
	}

	/**
	 * Checks a boolean filter value.
	 *
	 * @param column	the column, for the message
	 * @param value	the value to check
	 * @return true or false
	 * @throws MetaDataException	if the value is not true or false
	 */
	private static @Nonnull String booleanValue(@Nonnull String column, @Nonnull String value) {
		if ("true".equals(value) || "false".equals(value)) {
			return value;
		}
		throw new MetaDataException(String.format("<listGridFilter /> column [%s] is a boolean column, which filters with true or false, not '%s'", column, value));
	}

	/**
	 * Describes the operators a Vue list grid column of the type can filter with, for a failure.
	 *
	 * @param type	the column's type in the grid
	 * @param containsOnly	true for a contains-only column
	 * @return the description
	 */
	private static @Nonnull String vueOperators(@Nonnull String type, boolean containsOnly) {
		if (containsOnly) {
			return "a contains-only column (a variant domain's, filtered by its values' descriptions) filters with contains, or notEquals (its menu's Not Contains)";
		}
		if ("text".equals(type)) {
			return "a text column filters with contains, startsWith, equals or notEquals";
		}
		if (NUMERIC.equals(type)) {
			return "a numeric column filters with equals, notEquals, lessThan or greaterThan";
		}
		if ("enum".equals(type) || BOOLEAN.equals(type)) {
			return "an enum or boolean column filters with equals or notEquals";
		}
		if ("time".equals(type)) {
			return "a time column filters with equals";
		}
		return "a date, date time or timestamp column filters with equals, notEquals, lessThan or greaterThan";
	}

	/**
	 * Finds the column of a PrimeFaces data table with the binding as its field.
	 *
	 * @param grid	the list grid
	 * @param column	the column's binding
	 * @param element	the step's element name, for messages
	 * @return the column component
	 * @throws MetaDataException	if the table has no such column
	 */
	private static @Nonnull UIComponent facesColumn(@Nonnull ListGridOnPage grid, @Nonnull String column, @Nonnull String element) {
		DataTable table = findChild(grid.component(), DataTable.class);
		if (table != null) {
			for (UIComponent child : table.getChildren()) {
				if ((child instanceof org.primefaces.component.column.Column facesColumn) && column.equals(facesColumn.getField())) {
					return facesColumn;
				}
			}
		}
		throw new MetaDataException(String.format("<%s /> column [%s] is not a column of the PrimeFaces data table %s", element, column, grid.clientId()));
	}

	/**
	 * Returns the client id of a PrimeFaces data table's filter toggle (in its action column's header), or null if it
	 * has none.
	 *
	 * @param grid	the list grid
	 * @return the toggle's client id, or null if the table has none
	 */
	private static @Nullable String facesFilterToggleId(@Nonnull ListGridOnPage grid) {
		DataTable table = findChild(grid.component(), DataTable.class);
		if (table == null) {
			return null;
		}
		int count = table.getChildCount();
		if (count == 0) {
			return null;
		}
		UIComponent header = table.getChildren().get(count - 1).getFacet("header");
		if (header != null) {
			for (UIComponent child : header.getChildren()) {
				if ((child instanceof org.primefaces.component.button.Button button) &&
						(button.getOnclick() != null) && button.getOnclick().contains("toggleFilters")) {
					return PrimeFacesAutomationContext.clientId(button);
				}
			}
		}
		return null;
	}

	/**
	 * Returns the one comparison that a PrimeFaces data table's typed column filter makes, as {@code SkyveLazyDataModel}
	 * applies it: contains for text (without a constant domain), a variant domain's description and an association's
	 * business key (and the implicit bizKey); equals otherwise.
	 *
	 * @param filter	the step
	 * @param column	the column's binding
	 * @return the comparison, or null if the column is filtered by choosing a value (a constant domain's combo or a
	 * 			boolean's check box)
	 */
	private @Nullable FilterOperator facesFilterOperator(@Nonnull ListGridFilter filter, @Nonnull String column) {
		Attribute attribute = listGridAttribute(filter, column);
		if (attribute == null) {
			return column.endsWith(Bean.BIZ_KEY) ? FilterOperator.contains : FilterOperator.equals;
		}
		DomainType domain = attribute.getDomainType();
		AttributeType type = attribute.getAttributeType();
		if ((domain == DomainType.constant) || (type == AttributeType.bool)) {
			return null;
		}
		if ((domain == DomainType.variant) || (type == AttributeType.association)) {
			return FilterOperator.contains;
		}
		boolean textual = (type == AttributeType.text) || (type == AttributeType.memo) || (type == AttributeType.markup) || (type == AttributeType.colour);
		return (textual && (domain == null)) ? FilterOperator.contains : FilterOperator.equals;
	}

	/**
	 * Returns the attribute that a list grid filter step's column binds to, in the list's driving document.
	 *
	 * @param filter	the step
	 * @param column	the column's binding
	 * @return the attribute, or null for an implicit attribute (such as bizKey)
	 */
	@SuppressWarnings("null") // a null here fails the test
	private @Nullable Attribute listGridAttribute(@Nonnull ListGridFilter filter, @Nonnull String column) {
		PrimeFacesAutomationContext context = peek();
		Customer c = CORE.getUser().getCustomer();
		String moduleName = filter.getModuleName();
		Module m = c.getModule((moduleName != null) ? moduleName : context.getModuleName());
		String documentName = filter.getDocumentName();
		if (documentName == null) {
			documentName = context.getDocumentName();
		}
		String queryName = filter.getQueryName();
		String modelName = filter.getModelName();
		Document driving;
		if (modelName != null) {
			driving = m.getDocument(c, documentName).getListModel(c, modelName, true).getDrivingDocument();
		}
		else {
			MetaDataQueryDefinition query = (queryName == null) ? null : m.getMetaDataQuery(queryName);
			if (query == null) {
				query = m.getDocumentDefaultQuery(c, (queryName == null) ? documentName : queryName);
			}
			driving = query.getDocumentModule(c).getDocument(c, query.getDocumentName());
		}
		TargetMetaData target = BindUtil.getMetaDataForBinding(c, c.getModule(driving.getOwningModuleName()), driving, column);
		return target.getAttribute();
	}

	/**
	 * Returns the text that the first displayed widget for the binding shows, as {@code <testValue />} reads it: the
	 * text of an input, the label of a combo's or radio's option, true or false (or empty) for a check box, the plain
	 * text of a rich text or HTML editor, the {@code |}-separated members of a list membership.
	 *
	 * @param capture	the step
	 * @return the text
	 * @throws DomainException	if no widget for the binding is shown
	 */
	@SuppressWarnings({
		"null", // a null here fails the test
		"java:S135" // the loop's skip and exit conditions read in order; merging them would hide which one applies
	})
	@Override
	protected @Nullable String readWidgetValue(CaptureValue capture) {
		PrimeFacesAutomationContext context = peek();
		String identifier = capture.getIdentifier(context);
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<captureValue /> with binding [%s] is not supported or is not on the view", identifier));
		}
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);
			if (! Boolean.TRUE.equals(selenide.widgetState(clientId).get(0))) { // not shown
				continue;
			}
			if (component instanceof PickList) {
				List<String> members = selenide.pickListMembers(clientId);
				if (members != null) {
					return String.join("|", members);
				}
				continue;
			}
			List<String> actuals = actualValues(component, clientId);
			if (actuals == null) { // not on the page
				continue;
			}
			// a combo or radio shows its option's label (after its index and value)
			return actuals.get(((component instanceof SelectOneMenu) || (component instanceof SelectOneRadio)) ? 2 : 0);
		}
		throw new DomainException(String.format("<captureValue /> with binding [%s] has no widget shown on the page", identifier));
	}

	/**
	 * Chooses the option of a combo or radio whose code (its value in the page) or label (its text in the page) equals
	 * the value, as a user does: a combo's drop down item, or a radio's label, is clicked.
	 *
	 * @param dataEnter	the step
	 * @param value	the code or label
	 * @param match	{@link Match#code} or {@link Match#label}
	 * @throws MetaDataException	if the widget is not a combo or radio
	 * @throws DomainException	if no option, or more than one, has the code or label, or no widget is shown and enabled
	 */
	@SuppressWarnings({
		"null", // a null here fails the test
		"java:S3776" // the loop over targets and the search for the one matching option share the target's state
	})
	@Override
	protected void enterOption(DataEnter dataEnter, String value, Match match) {
		PrimeFacesAutomationContext context = peek();
		String identifier = dataEnter.getIdentifier(context);
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<dataEnter /> with binding [%s] is not supported or is not on the view", identifier));
		}
		for (Target target : targets(components)) {
			UIComponent component = target.component();
			boolean combo = (component instanceof SelectOneMenu);
			if ((! combo) && (! (component instanceof SelectOneRadio))) {
				throw new MetaDataException(String.format("<dataEnter match=\"%s\" /> with binding [%s] is a %s: match=\"%s\" chooses an option of a combo or radio",
															match, identifier, component.getClass().getSimpleName(), match));
			}
			String clientId = target.clientId();
			List<List<String>> options = combo ? selenide.selectOneOptions(clientId) : selenide.radioOptions(clientId);
			if (options == null) { // not on the page
				continue;
			}
			int part = (match == Match.code) ? 0 : 1;
			int index = -1;
			for (int i = 0, l = options.size(); i < l; i++) {
				if (value.equals(options.get(i).get(part))) {
					if (index >= 0) {
						throw new DomainException(String.format("<dataEnter /> with binding [%s] has more than one option with the %s '%s': its options are %s",
																	identifier, match, value, options));
					}
					index = i;
				}
			}
			if (index < 0) {
				throw new DomainException(String.format("<dataEnter /> with binding [%s] has no option with the %s '%s': its options (code and label) are %s",
															identifier, match, value, options));
			}
			selenide.trace(String.format("set %s (%s) to the option with the %s '%s' (option %d)", identifier, clientId, match, value, Integer.valueOf(index)));
			boolean success = combo ?
								selenide.selectOne(new PrimeFacesSelectOneCommand(clientId, index)) :
								selenide.radio(new PrimeFacesRadioCommand(clientId, index));
			if (success) {
				return;
			}
		}
		throw new DomainException(String.format("Data entry failed: binding [%s] has no displayed, enabled combo or radio to choose '%s' in",
													identifier, value));
	}

	@Override
	protected void pickLookupDescriptionRowContaining(LookupDescriptionPick pick, String rowContaining) {
		lookupDescriptionContaining(pick, pick.getBinding(), null, rowContaining);
	}

	@Override
	protected void autoCompleteLookupDescriptionAndPick(LookupDescriptionAutoComplete complete, String search, String pick) {
		lookupDescriptionContaining(complete, complete.getBinding(), search, pick);
	}

	/**
	 * Picks the first row of a lookup description's drop down that contains the text, opening the drop down with its
	 * button or with a search.
	 *
	 * @param step	the step, for messages
	 * @param binding	the lookup description's binding
	 * @param search	the text to auto complete to open the drop down, or null to open it with its button
	 * @param text	the text the row to pick contains
	 * @throws DomainException	if no lookup for the binding is on the page
	 */
	private void lookupDescriptionContaining(@Nonnull Step step, @Nonnull String binding, @Nullable String search, @Nonnull String text) {
		PrimeFacesAutomationContext context = peek();
		@SuppressWarnings("null") // a null here fails the test
		List<UIComponent> lookupComponents = context.getFacesComponents(binding);
		if (lookupComponents == null) {
			throw new MetaDataException(String.format("<%s /> with binding [%s] is not on the view.", step.getClass().getSimpleName(), binding));
		}
		for (Target target : targets(lookupComponents)) {
			String clientId = target.clientId();
			if (search == null) {
				selenide.trace(String.format("Pick the row containing '%s' on lookup description [%s] (%s)", text, binding, clientId));
			}
			else {
				selenide.trace(String.format("Auto complete with search '%s' and pick the row containing '%s' on lookup description [%s] (%s)",
												search, text, binding, clientId));
			}
			if (selenide.lookupDescriptionContaining(clientId, search, text)) {
				return;
			}
		}
		throw new DomainException(String.format("<%s /> with binding [%s] has no lookup on the page", step.getClass().getSimpleName(), binding));
	}

	/**
	 * Clicks the first displayed link on the page whose visible text contains the text, and waits for the page it loads
	 * (or the ajax request it sends).
	 *
	 * @param link	the step
	 * @param text	the text
	 * @throws DomainException	if no displayed link contains the text
	 */
	@Override
	protected void clickLinkContaining(NavigateLink link, String text) {
		boolean exact = Boolean.TRUE.equals(link.getExact());
		if (! selenide.followLinkContaining(text, exact)) {
			throw new DomainException(String.format("<navigateLink text=\"%s\"%s /> found no displayed link %s it: the page's links are %s",
														text, exact ? " exact=\"true\"" : "", exact ? "with exactly that text for" : "containing",
														selenide.linkTexts()));
		}
	}

	/**
	 * Reads the text of a cell of a data grid (by binding) or a list grid of the view. The column is found by its header:
	 * a PrimeFaces data table's column by the column component built for it (a data grid's column by its place in the
	 * grid's metadata, a list's by its field), a Vue list grid's by its title.
	 *
	 * @param capture	the step
	 * @return the cell's text
	 * @throws DomainException	if the grid is not on the page, or the row or cell cannot be read
	 */
	@SuppressWarnings({
		"null", // a null here fails the test
		"java:S135" // the loop's skip and exit conditions read in order; merging them would hide which one applies
	})
	@Override
	protected @Nullable String readGridCell(CaptureCell capture) {
		PrimeFacesAutomationContext context = peek();
		String identifier = capture.getIdentifier(context);
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<captureCell /> grid [%s] is not on the view", identifier));
		}
		String column = capture.getColumn();
		for (UIComponent component : components) {
			String gridId = PrimeFacesAutomationContext.clientId(component);
			if (selenide.countRows(gridId, null) < 0) { // not on the page
				continue;
			}
			Integer row = resolveRow(capture, gridId);
			if (row == null) {
				continue;
			}
			String headerId = null;
			String headerTitle = null;
			if (selenide.isVueListGrid(gridId)) {
				ListGridOnPage grid = new ListGridOnPage(component, gridId, true);
				VueColumn vue = vueColumn(grid, column, "captureCell");
				headerTitle = vue.title();
			}
			else {
				headerId = PrimeFacesAutomationContext.clientId(cellColumn(context, component, capture.getBinding(), column, gridId));
			}
			selenide.trace(String.format("read column [%s] of row %d of grid [%s] (%s)", column, row, identifier, gridId));
			List<String> text = selenide.cellText(gridId, row.intValue(), headerId, headerTitle);
			if (text.isEmpty() || (text.get(0) == null)) {
				throw new DomainException(String.format("<captureCell /> could not read column [%s] of row %d of grid [%s]: %s",
															column, row, identifier, text.isEmpty() ? "" : text.get(1)));
			}
			return text.get(0);
		}
		throw new DomainException(String.format("<captureCell /> grid [%s] is not on the page", identifier));
	}

	/**
	 * Finds the column component of a PrimeFaces data table for a column binding: a data grid's by the column's place
	 * among the grid's columns in the view's metadata, a list grid's by its field.
	 *
	 * @param context	the context holding the collected widgets
	 * @param component	the grid's component
	 * @param binding	the data grid's binding, or null for a list grid
	 * @param column	the column's binding
	 * @param gridId	the grid's client id
	 * @return the column component
	 * @throws MetaDataException	if the grid has no such column
	 */
	@SuppressWarnings("java:S3776") // a chain of lookups from the step to the grid's column, each failing with its own message
	private static @Nonnull UIComponent cellColumn(@Nonnull PrimeFacesAutomationContext context,
													@Nonnull UIComponent component,
													@Nullable String binding,
													@Nonnull String column,
													@Nonnull String gridId) {
		if (binding == null) {
			return facesColumn(new ListGridOnPage(component, gridId, false), column, "captureCell");
		}
		DataTable table = (component instanceof DataTable dataTable) ? dataTable : findChild(component, DataTable.class);
		List<Object> widgets = context.getSkyveWidgets(binding);
		if ((table != null) && (widgets != null) && (! widgets.isEmpty()) && (widgets.get(0) instanceof DataGrid grid)) {
			List<org.skyve.impl.metadata.view.widget.bound.tabular.DataGridColumn> columns = grid.getColumns();
			List<String> bindings = new ArrayList<>(columns.size());
			// an ordered grid's table has its drag handle column before the grid's columns
			int offset = table.isDraggableRows() ? 1 : 0;
			for (int i = 0, l = columns.size(); i < l; i++) {
				if (columns.get(i) instanceof org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn bound) {
					String candidate = bound.getBinding();
					if (column.equals(candidate)) {
						if (i + offset < table.getChildCount()) {
							return table.getChildren().get(i + offset);
						}
						break;
					}
					bindings.add(candidate);
				}
			}
			throw new MetaDataException(String.format("<captureCell /> column [%s] is not a column of data grid [%s]: its columns are %s",
														column, binding, bindings));
		}
		throw new MetaDataException(String.format("<captureCell /> [%s] is not a data grid", binding));
	}

	/**
	 * Reads the title the page shows for the view.
	 *
	 * @param capture	the step
	 * @return the title
	 */
	@Override
	protected @Nullable String readViewTitle(CaptureTitle capture) {
		return selenide.viewTitle();
	}

	/**
	 * Clicks a link in a data grid's row (see {@link PrimeFacesSelenide#clickRowLink}).
	 *
	 * @param link	the step
	 * @param text	the link's text
	 * @param action	true if the link runs an action
	 * @return true if the action was declined
	 * @throws DomainException	if the grid is not on the page
	 */
	@SuppressWarnings({
		"null", // a null here fails the test
		"java:S135" // the loop's skip and exit conditions read in order; merging them would hide which one applies
	})
	@Override
	protected boolean clickDataGridLink(DataGridLink link, String text, boolean action) {
		PrimeFacesAutomationContext context = peek();
		String binding = link.getBinding();
		List<UIComponent> components = context.getFacesComponents(binding);
		if (components == null) {
			throw new MetaDataException(String.format("<dataGridLink /> with binding [%s] is not on the view", binding));
		}
		for (UIComponent component : components) {
			String gridId = PrimeFacesAutomationContext.clientId(component);
			if (selenide.countRows(gridId, null) < 0) { // not on the page
				continue;
			}
			Integer row = resolveRow(link, gridId);
			if (row == null) {
				continue;
			}
			selenide.trace(String.format("    row %d of data grid [%s] (%s)", row, binding, gridId));
			return selenide.clickRowLink(gridId, row.intValue(), text, action, link.getConfirm());
		}
		throw new DomainException(String.format("<dataGridLink /> data grid [%s] is not on the page", binding));
	}

	/**
	 * Uploads a test classpath file: into a content widget (through its upload page), or through an upload action's
	 * upload page. For a content widget, the widget must then hold content. With {@code testSuccess="false"}, a refusal
	 * on the upload page is recorded for a following {@code <testFailure/>} (the upload page is closed, as a user does),
	 * and neither the content nor the messages are checked.
	 *
	 * @param upload	the step
	 */
	@SuppressWarnings({
		"null", // a null here fails the test
		"java:S3776" // one sequence: find the widget, upload by binding or action over the targets, then check
	})
	@Override
	public void executeUpload(Upload upload) {
		uploadRefused(null);
		if (Boolean.FALSE.equals(upload.getTestSuccess())) {
			uploadRefusable(upload);
			return;
		}
		PrimeFacesAutomationContext context = peek();
		String identifier = upload.getIdentifier(context);
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<upload /> with %s [%s] is not on the view",
														(upload.getBinding() != null) ? "binding" : "action", identifier));
		}
		java.io.File file = testResourceFile(upload.getFile());

		boolean success = false;
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);
			selenide.trace(String.format("upload %s to [%s] (%s)", upload.getFile(), identifier, clientId));
			if (upload.getBinding() != null) {
				org.openqa.selenium.WebElement trigger = selenide.contentUploadTrigger(clientId);
				if ((trigger != null) && selenide.upload(trigger, file)) {
					String value = selenide.contentValue(clientId);
					if ((value == null) || value.isEmpty()) {
						throw new DomainException(String.format("<upload /> to [%s] finished but the widget holds no content", identifier));
					}
					success = true;
				}
			}
			else {
				success = selenide.upload(clientId, file);
			}
			if (success) {
				break;
			}
		}
		if (! success) {
			throw new DomainException(String.format("<upload /> to [%s]: no displayed, enabled widget to upload with", identifier));
		}
		checkSuccess(String.format("expected no error messages after uploading to [%s]", identifier));
	}

	/**
	 * Uploads a file that the application may refuse ({@code testSuccess="false"}): a refusal on the upload page is
	 * recorded, and nothing else is checked.
	 *
	 * @param upload	the step
	 */
	@SuppressWarnings("null") // a null here fails the test
	private void uploadRefusable(@Nonnull Upload upload) {
		PrimeFacesAutomationContext context = peek();
		String identifier = upload.getIdentifier(context);
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<upload /> with %s [%s] is not on the view",
														(upload.getBinding() != null) ? "binding" : "action", identifier));
		}
		java.io.File file = testResourceFile(upload.getFile());
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);
			org.openqa.selenium.WebElement trigger = (upload.getBinding() != null) ?
														selenide.contentUploadTrigger(clientId) :
														selenide.uploadTrigger(clientId);
			if (trigger != null) {
				selenide.trace(String.format("upload %s to [%s] (%s), which may be refused", upload.getFile(), identifier, clientId));
				uploadRefused(selenide.uploadOrRefusal(trigger, file));
				return;
			}
		}
		throw new DomainException(String.format("<upload /> to [%s]: no displayed, enabled widget to upload with", identifier));
	}

	/**
	 * Asserts that a global message, growl or field message (of the type, if given) contains the text.
	 *
	 * @param test	the step
	 */
	@Override
	public void executeTestMessage(TestMessage test) {
		if (isNoneStrategy()) {
			return;
		}
		String contains = substituteTokens(test.getContains());
		TestMessage.MessageType type = test.getType();
		String severity = (type == null) ? null : type.name();
		selenide.trace(String.format("test %s message contains '%s'", (severity == null) ? "a" : "an " + severity, contains));
		// No wait beyond the response: the messages of the last response are on the page once it has been applied
		selenide.waitForAjaxResponse();
		boolean found = selenide.messagesOfType(severity).stream().anyMatch(m -> m.contains(contains));
		check(found, () -> String.format("expected %s message containing '%s' but found: %s",
											(severity == null) ? "a" : "an " + severity, contains, selenide.describeMessages()));
	}

	/**
	 * Counts the rows of a list or data grid (only those containing the text, if given) and checks the bounds.
	 * With a timeout, the grid is reloaded from the server and the rows recounted each second until the bounds hold or
	 * the time is up; this wait happens under the None strategy too (scripts use it to wait for jobs), with no check.
	 *
	 * @param test	the step
	 */
	@SuppressWarnings({
		"null", // a null here fails the test
		"java:S3776" // one sequence: find the grid, count its rows, poll when asked, then check the count
	})
	@Override
	public void executeTestGridRows(TestGridRows test) {
		Integer timeout = test.getTimeoutMillis();
		// Under None there is nothing to check, but a timeout still waits: scripts use it to wait for jobs
		if (isNoneStrategy() && (timeout == null)) {
			return;
		}
		PrimeFacesAutomationContext context = peek();
		String identifier = test.getIdentifier(context);
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			throw new MetaDataException(String.format("<testGridRows /> grid [%s] is not on the view", identifier));
		}
		String text = test.getRowContaining();
		final String contains = (text == null) ? null : substituteTokens(text);

		String gridId = null;
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);
			if (selenide.countRows(clientId, null) >= 0) {
				gridId = clientId;
				break;
			}
		}
		if (gridId == null) {
			throw new DomainException(String.format("<testGridRows /> grid [%s] is not on the page", identifier));
		}
		Integer max = test.getMaxRows();
		selenide.trace(String.format("test grid [%s] (%s) has %d..%s rows%s", identifier, gridId, Integer.valueOf(test.getEffectiveMinRows()),
										(max == null) ? "" : max.toString(), (contains == null) ? "" : " containing '" + contains + "'"));
		int count = selenide.countRows(gridId, contains);
		if ((timeout != null) && (! rowCountHolds(test, count))) {
			// Author-requested (timeoutMillis): poll a server-side job's effect by reloading the grid each second
			final String grid = gridId;
			try {
				selenide.waitFor(java.time.Duration.ofMillis(timeout.longValue()), java.time.Duration.ofSeconds(1), d -> {
					selenide.refreshGrid(grid);
					return rowCountHolds(test, selenide.countRows(grid, contains)) ? Boolean.TRUE : null;
				});
			}
			catch (@SuppressWarnings("unused") org.openqa.selenium.TimeoutException e) {
				// reported below
			}
			count = selenide.countRows(gridId, contains);
		}
		checkRowCount(test, identifier, contains, count);
	}

	/**
	 * Asserts that a widget, action or tab is (or is not) shown, and (if given) is (or is not) enabled.
	 * Not shown includes not rendered.
	 *
	 * @param test	the step
	 */
	@SuppressWarnings("null") // a null here fails the test
	@Override
	public void executeTestWidget(TestWidget test) {
		if (isNoneStrategy()) {
			return;
		}
		PrimeFacesAutomationContext context = peek();
		String identifier = test.getIdentifier(context);
		List<UIComponent> components = context.getFacesComponents(identifier);
		if (components == null) {
			String actionName = test.getActionName();
			if ((actionName != null) && Boolean.FALSE.equals(test.getVisible()) && viewHasAction(context, actionName)) {
				// An action of the view with no button (such as one that is not in the action panel and has no
				// button in the view) is not shown
				selenide.trace(String.format("test action [%s] is not shown: the view has it but renders no button for it", actionName));
				checkWidget(test, identifier, false, false);
				return;
			}
			throw new MetaDataException(String.format("<testWidget /> [%s] is not in the view", identifier));
		}
		boolean tab = (test.getTabPath() != null);
		boolean shown = false;
		boolean enabled = false;
		for (UIComponent component : components) {
			String clientId = PrimeFacesAutomationContext.clientId(component);
			List<Boolean> state = tab ? selenide.tabState(clientId) : selenide.widgetState(clientId);
			if (Boolean.TRUE.equals(state.get(0))) {
				shown = true;
				enabled = enabled || Boolean.TRUE.equals(state.get(1));
			}
		}
		checkWidget(test, identifier, shown, enabled);
	}

	/**
	 * Indicates if the context's view (in its UX/UI and view type) declares the action.
	 *
	 * @param context	the context whose view to look in
	 * @param actionName	the action's name
	 * @return true if the view declares the action; false if it does not, or the context has no view yet
	 */
	private static boolean viewHasAction(@Nonnull PrimeFacesAutomationContext context, @Nonnull String actionName) {
		Customer c = CORE.getUser().getCustomer();
		String moduleName = context.getModuleName();
		String documentName = context.getDocumentName();
		ViewType viewType = context.getViewType();
		if ((moduleName == null) || (documentName == null) || (viewType == null)) {
			return false;
		}
		Document d = c.getModule(moduleName).getDocument(c, documentName);
		// getView() throws rather than return null
		return d.getView(context.getUxui(), c, viewType.toString()).getAction(actionName) != null;
	}

	/**
	 * Clicks through the menu (module, groups, item) and sets the context as the equivalent navigate step would.
	 *
	 * @param menu	the step
	 */
	@Override
	public void executeNavigateMenu(NavigateMenu menu) {
		SailMenuPath path = resolveMenuPath(menu.getModuleName(), menu.getItemName());
		MenuItem item = path.item;
		if (item == null) {
			throw new MetaDataException(String.format("<navigateMenu /> module %s has no menu item %s", menu.getModuleName(), menu.getItemName()));
		}
		Customer c = CORE.getUser().getCustomer();
		Module m = c.getModule(menu.getModuleName());
		selenide.trace(String.format("Menu %s / %s", path.moduleTitle, String.join(" / ", path.labels())));
		if (item instanceof TreeItem || item instanceof CalendarItem) {
			throw new UnsupportedOperationException(String.format("<navigateMenu /> item %s is a %s, which PrimeFaces cannot show",
																	menu.getItemName(),
																	(item instanceof TreeItem) ? "tree" : "calendar"));
		}
		if (item instanceof ListItem || item instanceof MapItem) {
			AbstractDocumentOrQueryOrModelMenuItem listItem = (AbstractDocumentOrQueryOrModelMenuItem) item;
			PushListContext push = new PushListContext();
			push.setModuleName(m.getName());
			push.setDocumentName(listItem.getDocumentName());
			push.setQueryName(listItem.getQueryName());
			push.setModelName(listItem.getModelName());
			executePushListContext(push);
		}
		else if (item instanceof EditItem editItem) {
			Document d = m.getDocument(c, Objects.requireNonNull(editItem.getDocumentName()));
			PushEditContext push = new PushEditContext();
			push.setModuleName(d.getOwningModuleName());
			push.setDocumentName(d.getName());
			executePushEditContext(push);
		}
		else {
			PrimeFacesAutomationContext context = peek();
			if (context != null) {
				context.setDocumentName(null);
				context.setViewType(null);
			}
		}
		boolean found = selenide.menu(path.moduleTitle, path.groupLabels, path.itemLabel, true);
		failIfSignedOut("<navigateMenu />"); // a signed out browser has no menu
		if (! found) {
			throw new DomainException(String.format("<navigateMenu /> %s / %s is not in the menu", path.moduleTitle, String.join(" / ", path.labels())));
		}
	}

	/**
	 * Asserts that a module, or a menu item of it, is (or is not) in the menu.
	 *
	 * @param test	the step
	 */
	@Override
	public void executeTestMenu(TestMenu test) {
		if (isNoneStrategy()) {
			return;
		}
		String itemName = test.getItemName();
		SailMenuPath path = resolveMenuPath(test.getModuleName(), itemName);
		if ((itemName != null) && (path.item == null)) {
			throw new MetaDataException(String.format("<testMenu /> module %s has no menu item %s", test.getModuleName(), itemName));
		}
		checkMenu(test, path, selenide.menu(path.moduleTitle, path.groupLabels, path.itemLabel, false));
	}

	/**
	 * Switches the session to PrimeFaces, through SmartClient's header menu, if SmartClient is showing.
	 * Does nothing when PrimeFaces is already showing.
	 *
	 * @param switchMode	the step
	 */
	@Override
	public void executeSwitchMode(SwitchMode switchMode) {
		if ("desktop".equals(getCurrentUxUi())) {
			throw new UnsupportedOperationException("<switchMode /> to SmartClient (uxui desktop) is the SmartClient executor's job");
		}
		if (! selenide.smartClientShowing()) {
			selenide.trace("Switch mode: PrimeFaces is showing already");
			return;
		}
		selenide.trace("Switch mode: SmartClient to PrimeFaces");
		selenide.switchFromSmartClient();
		if (selenide.smartClientShowing()) {
			throw new DomainException("<switchMode /> chose Switch Mode but SmartClient is still showing");
		}
	}

	/**
	 * Runs the script, then waits for any request or page load it started.
	 *
	 * @param execute	the step
	 */
	@Override
	public void executeExecute(org.skyve.metadata.sail.language.step.Execute execute) {
		selenide.runScript(() -> super.executeExecute(execute));
	}

	/**
	 * Runs the script and waits for its promise, then waits for any request or page load it started.
	 *
	 * @param execute	the step
	 */
	@Override
	public void executeExecuteAsync(ExecuteAsync execute) {
		selenide.runScript(() -> super.executeExecuteAsync(execute));
	}

	/**
	 * Runs the call, then waits for any request or page load it started.
	 *
	 * @param call	the step
	 */
	@Override
	public void executeCall(Call call) {
		selenide.runScript(() -> super.executeCall(call));
	}

	/**
	 * Follows the link into the new window it opens (see {@link PrimeFacesSelenide#followLinkContainingIntoNewWindow}).
	 * Fails listing the page's links if none contains the text.
	 *
	 * @param link	the step
	 * @param text	the text
	 * @return the handle of the window the link was clicked in
	 * @throws DomainException	if no displayed link contains the text
	 */
	@Override
	protected String clickLinkIntoNewWindow(NavigateLink link, String text) {
		boolean exact = Boolean.TRUE.equals(link.getExact());
		String opener = selenide.followLinkContainingIntoNewWindow(text, exact);
		if (opener == null) {
			throw new DomainException(String.format("<navigateLink text=\"%s\"%s window=\"new\" /> found no displayed link %s it: the page's links are %s",
														text, exact ? " exact=\"true\"" : "", exact ? "with exactly that text for" : "containing",
														selenide.linkTexts()));
		}
		return opener;
	}

	/**
	 * Fails: neither of PrimeFaces' list grids, the Vue list grid and the data table, has a Refresh or Deselect tool.
	 * A {@code <refresh />} reloads the page, and with it the list grids' rows and selections.
	 *
	 * @param step	the step
	 * @param tool	the tool
	 * @throws UnsupportedOperationException	always
	 */
	@Override
	protected void pressListGridTool(ListGridTool step, Tool tool) {
		PrimeFacesAutomationContext context = peek();
		String grid = (context == null) ? "a list grid" : "[" + step.getIdentifier(context) + "]";
		throw new UnsupportedOperationException(String.format("<listGridTool tool=\"%s\" /> on %s is not available in PrimeFaces: " +
																"its Vue list grids and data tables have no %s tool; use <refresh /> to reload the page",
																tool, grid, (Tool.refresh == tool) ? "Refresh" : "Deselect"));
	}
}
