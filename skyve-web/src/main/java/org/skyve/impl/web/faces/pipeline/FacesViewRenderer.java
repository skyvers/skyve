package org.skyve.impl.web.faces.pipeline;

import java.util.ArrayList;
import java.util.Deque;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import org.primefaces.component.picklist.PickList;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.types.converters.Converter;
import org.skyve.domain.types.converters.Format;
import org.skyve.domain.types.converters.date.MMM_DD_YYYY;
import org.skyve.domain.types.converters.date.MM_DD_YYYY;
import org.skyve.domain.types.converters.date.YYYY_MM_DD;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.generate.ViewRenderer;
import org.skyve.impl.metadata.Container;
import org.skyve.impl.metadata.MetadataIconResolver.ResolvedIcon;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.metadata.model.document.field.LengthField;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.model.document.field.TextFormat;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.impl.metadata.view.Bordered;
import org.skyve.impl.metadata.view.HorizontalAlignment;
import org.skyve.impl.metadata.view.Inject;
import org.skyve.impl.metadata.view.RelativeSize;
import org.skyve.impl.metadata.view.container.Collapsible;
import org.skyve.impl.metadata.view.container.HBox;
import org.skyve.impl.metadata.view.container.Sidebar;
import org.skyve.impl.metadata.view.container.Tab;
import org.skyve.impl.metadata.view.container.TabPane;
import org.skyve.impl.metadata.view.container.VBox;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormColumn;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.event.Addable;
import org.skyve.impl.metadata.view.event.Changeable;
import org.skyve.impl.metadata.view.event.Editable;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.EventSource;
import org.skyve.impl.metadata.view.event.Focusable;
import org.skyve.impl.metadata.view.event.Removable;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.Selectable;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.event.SetDisabledEventAction;
import org.skyve.impl.metadata.view.event.SetInvisibleEventAction;
import org.skyve.impl.metadata.view.event.ToggleDisabledEventAction;
import org.skyve.impl.metadata.view.event.ToggleVisibilityEventAction;
import org.skyve.impl.metadata.view.reference.ActionReference;
import org.skyve.impl.metadata.view.reference.ContentReference;
import org.skyve.impl.metadata.view.reference.DefaultListViewReference;
import org.skyve.impl.metadata.view.reference.EditViewReference;
import org.skyve.impl.metadata.view.reference.ExternalReference;
import org.skyve.impl.metadata.view.reference.ImplicitActionReference;
import org.skyve.impl.metadata.view.reference.QueryListViewReference;
import org.skyve.impl.metadata.view.reference.ReferenceProcessor;
import org.skyve.impl.metadata.view.reference.ReferenceTarget;
import org.skyve.impl.metadata.view.reference.ReportReference;
import org.skyve.impl.metadata.view.reference.ResourceReference;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Button;
import org.skyve.impl.metadata.view.widget.Chart;
import org.skyve.impl.metadata.view.widget.DialogButton;
import org.skyve.impl.metadata.view.widget.DynamicImage;
import org.skyve.impl.metadata.view.widget.Link;
import org.skyve.impl.metadata.view.widget.MapDisplay;
import org.skyve.impl.metadata.view.widget.Spacer;
import org.skyve.impl.metadata.view.widget.StaticImage;
import org.skyve.impl.metadata.view.widget.bound.Label;
import org.skyve.impl.metadata.view.widget.bound.ProgressBar;
import org.skyve.impl.metadata.view.widget.bound.ZoomIn;
import org.skyve.impl.metadata.view.widget.bound.input.CheckBox;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.ColourPicker;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.Comparison;
import org.skyve.impl.metadata.view.widget.bound.input.ContentDisplay;
import org.skyve.impl.metadata.view.widget.bound.input.ContentSignature;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.metadata.view.widget.bound.input.Geometry;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.HTML;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Password;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.RichText;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.metadata.view.widget.bound.input.TextArea;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractDataWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractListWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.TreeGrid;
import org.skyve.impl.web.faces.converters.date.DD_MMM_YYYY;
import org.skyve.impl.web.faces.converters.date.DD_MM_YYYY;
import org.skyve.impl.web.faces.converters.datetime.DD_MMM_YYYY_HH24_MI;
import org.skyve.impl.web.faces.converters.datetime.DD_MMM_YYYY_HH_MI;
import org.skyve.impl.web.faces.converters.datetime.DD_MM_YYYY_HH24_MI;
import org.skyve.impl.web.faces.converters.datetime.DD_MM_YYYY_HH_MI;
import org.skyve.impl.web.faces.converters.datetime.MMM_DD_YYYY_HH24_MI;
import org.skyve.impl.web.faces.converters.datetime.MMM_DD_YYYY_HH_MI;
import org.skyve.impl.web.faces.converters.datetime.MM_DD_YYYY_HH24_MI;
import org.skyve.impl.web.faces.converters.datetime.MM_DD_YYYY_HH_MI;
import org.skyve.impl.web.faces.converters.datetime.YYYY_MM_DD_HH24_MI;
import org.skyve.impl.web.faces.converters.datetime.YYYY_MM_DD_HH_MI;
import org.skyve.impl.web.faces.converters.decimal.Decimal10Converter;
import org.skyve.impl.web.faces.converters.decimal.Decimal10Integer;
import org.skyve.impl.web.faces.converters.decimal.Decimal10IntegerPercentage;
import org.skyve.impl.web.faces.converters.decimal.Decimal10OneDecimalPlace;
import org.skyve.impl.web.faces.converters.decimal.Decimal10TwoDecimalPlaces;
import org.skyve.impl.web.faces.converters.decimal.Decimal10TwoDecimalPlacesPercentage;
import org.skyve.impl.web.faces.converters.decimal.Decimal2Converter;
import org.skyve.impl.web.faces.converters.decimal.Decimal2Integer;
import org.skyve.impl.web.faces.converters.decimal.Decimal2IntegerPercentage;
import org.skyve.impl.web.faces.converters.decimal.Decimal2OneDecimalPlace;
import org.skyve.impl.web.faces.converters.decimal.Decimal5Converter;
import org.skyve.impl.web.faces.converters.decimal.Decimal5Integer;
import org.skyve.impl.web.faces.converters.decimal.Decimal5IntegerPercentage;
import org.skyve.impl.web.faces.converters.decimal.Decimal5OneDecimalPlace;
import org.skyve.impl.web.faces.converters.decimal.Decimal5TimeDuration;
import org.skyve.impl.web.faces.converters.decimal.Decimal5TwoDecimalPlaces;
import org.skyve.impl.web.faces.converters.decimal.Decimal5TwoDecimalPlacesPercentage;
import org.skyve.impl.web.faces.converters.decimal.currency.Decimal10DollarsAndCents;
import org.skyve.impl.web.faces.converters.decimal.currency.Decimal2DollarsAndCents;
import org.skyve.impl.web.faces.converters.decimal.currency.Decimal2DollarsAndCentsAbsolute;
import org.skyve.impl.web.faces.converters.decimal.currency.Decimal5DollarsAndCents;
import org.skyve.impl.web.faces.converters.geometry.GeometryConverter;
import org.skyve.impl.web.faces.converters.integer.IntegerConverter;
import org.skyve.impl.web.faces.converters.integer.IntegerSeparator;
import org.skyve.impl.web.faces.converters.integer.LongIntegerConverter;
import org.skyve.impl.web.faces.converters.integer.LongIntegerSeparator;
import org.skyve.impl.web.faces.converters.integer.SimplePercentage;
import org.skyve.impl.web.faces.converters.time.HH24_MI;
import org.skyve.impl.web.faces.converters.time.HH24_MI_SS;
import org.skyve.impl.web.faces.converters.time.HH_MI;
import org.skyve.impl.web.faces.converters.time.HH_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.DD_MMM_YYYY_HH24_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.DD_MMM_YYYY_HH_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.DD_MM_YYYY_HH24_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.DD_MM_YYYY_HH_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.MMM_DD_YYYY_HH24_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.MMM_DD_YYYY_HH_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.MM_DD_YYYY_HH24_MI_SS;
import org.skyve.impl.web.faces.converters.timestamp.MM_DD_YYYY_HH_MI_SS;
import org.skyve.impl.web.faces.pipeline.component.ComponentBuilder;
import org.skyve.impl.web.faces.pipeline.component.ComponentBuilderChain;
import org.skyve.impl.web.faces.pipeline.component.ComponentBuilder.EventSourceComponent;
import org.skyve.impl.web.faces.pipeline.component.EscapableText;
import org.skyve.impl.web.faces.pipeline.component.SailComponentCollector;
import org.skyve.impl.web.faces.pipeline.layout.LayoutBuilder;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.Customisations;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryContentColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.Action.ActionShow;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.widget.FilterParameter;
import org.skyve.metadata.view.widget.bound.Bound;
import org.skyve.metadata.view.widget.bound.Parameter;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.web.WebAction;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.UIComponentBase;

public class FacesViewRenderer extends ViewRenderer {
	static final String DEFAULT_STICKY_HEADER_ANCHOR_SELECTOR = ".layout-topbar,#header";

	private ComponentBuilder cb;
	private LayoutBuilder lb;
	private boolean createView;
	private boolean listView;
	private String widgetId;
	private UIComponent fragment; // if we have a widgetId to render, this holds a reference to that component

	private UIComponent current; // current component being constructed
	private UIComponent facesSidebar; // the result of sidebar construction
	private UIComponent facesView; // the result of view construction
	private List<UIComponent> toolbarLayouts; // the toolbar layouts

	// A reference to the current widget that is the source of events
	private UIComponentBase eventSource = null;

	/**
	 * Constructs a faces view renderer for the supplied metadata context.
	 *
	 * @param user the current user
	 * @param module the active module
	 * @param document the active document
	 * @param view the view metadata to render
	 * @param uxui the UX/UI variant name
	 * @param widgetId optional widget identifier for fragment rendering
	 * @param cb component builder used to create UI components
	 * @param lb layout builder used to create container layouts
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	public FacesViewRenderer(@Nonnull User user,
								@Nonnull Module module,
								@Nonnull Document document,
								@Nonnull View view,
								@Nonnull String uxui,
								@Nullable String widgetId,
								@Nonnull ComponentBuilder cb,
								@Nonnull LayoutBuilder lb) {
		super(user, module, document, view, uxui);
		String viewName = view.getName();
		createView = ViewType.create.toString().equals(viewName);
		listView = ViewType.list.toString().equals(viewName);
		this.widgetId = widgetId;
		this.cb = cb;
		this.lb = lb;
	}

	/**
	 * Returns the rendered faces view root component.
	 *
	 * @return the rendered view component
	 */
	public @Nullable UIComponent getFacesView() {
		return facesView;
	}
	
	/**
	 * Returns the rendered sidebar component.
	 *
	 * @return the sidebar component, or {@code null} when no sidebar is rendered
	 */
	public @Nullable UIComponent getSidebar() {
		return facesSidebar;
	}

	/**
	 * Starts JSF view rendering by creating the root view container and toolbar/layout scaffolding.
	 *
	 * @param resolvedIcon resolved root-view icon metadata
	 */
	@Override
	public void renderView(@Nonnull ResolvedIcon resolvedIcon) {
		// Ensure visibility is set for both create and edit views
		current = cb.view(null, createView);
		facesView = current;

		// Create the toolbar(s)
		toolbarLayouts = lb.toolbarLayouts(null);

		// Add the view layout if defined
		UIComponent layout = lb.viewLayout(null);
		if (layout != null) {
			if (widgetId == null) {
				current.getChildren().add(layout);
			}
			current = layout;
		}
	}

	/**
	 * Finalizes JSF view rendering by attaching generated toolbars and deferred scripts.
	 *
	 * @param resolvedIcon resolved root-view icon metadata
	 */
	@Override
	public void renderedView(@Nonnull ResolvedIcon resolvedIcon) {
		// Add the toolbar(s) if this is a full view render or
		// a view with a widgetId = actions widgetId
		if ((widgetId == null) || widgetId.equals(view.getActionsWidgetId())) {
			// Add the toolbar(s) if it/they has/have contents
			if ((toolbarLayouts != null) && 
					(! toolbarLayouts.isEmpty()) && 
					(! toolbarLayouts.get(0).getChildren().isEmpty())) {
				// If we get any toolbars back, add the toolbar layouts to it
				List<UIComponent> toolbars = cb.toolbars(null, view.getActionsWidgetId());
				if (toolbars != null) {
					if (toolbars.size() != toolbarLayouts.size()) {
						throw new IllegalStateException(String.format("The component Builder %s yielded %d toolbars but Layout Builder %s yielded %d toolbar layouts",
																		cb.getClass().getName(),
																		Integer.valueOf(toolbars.size()),
																		lb.getClass().getName(),
																		Integer.valueOf(toolbarLayouts.size())));
					}
					lb.addToolbarLayouts(toolbars, toolbarLayouts);
					lb.addToolbarsOrLayouts(facesView, toolbars);
				}
				else {
					lb.addToolbarsOrLayouts(facesView, toolbarLayouts);
				}
			}
		}

		// Add any script UIComponents created at the end (in order)
		facesView.getChildren().addAll(scripts);
	}

	// NB this is a list of UI component so that script visibility can be controlled
	// - ie rendered="<condition>"
	private List<UIComponent> scripts = new ArrayList<>();

	/**
	 * Begins rendering a tab pane container.
	 *
	 * @param tabPane the tab pane metadata
	 */
	@Override
	public void renderTabPane(@Nonnull TabPane tabPane) {
		UIComponent component = cb.tabPane(null, tabPane, module.getName(), document.getName());
		boolean renderingThisFragment = (widgetId != null) && widgetId.equals(tabPane.getWidgetId());

		// Mark the fragment before container insertion so fragment-only layout builders keep an active container.
		if (renderingThisFragment) {
			fragment = component;
		}

		addToContainer(component,
						tabPane.getPixelWidth(),
						tabPane.getResponsiveWidth(),
						tabPane.getPercentageWidth(),
						tabPane.getSm(),
						tabPane.getMd(),
						tabPane.getLg(),
						tabPane.getXl(),
						tabPane.getInvisibleCondition());

		if (renderingThisFragment && (current == null)) {
			current = component;
		}

		// These are added in the order they are encountered to ensure rendering works for nested tab panes correctly
		// Add scripts if we are rendering the whole view or we are within the fragment being rendered
		if ((widgetId == null) || (fragment != null)) {
			scripts.add(cb.tabPaneScript(null, tabPane, module.getName(), document.getName(), current.getId()));
		}
	}

	/**
	 * Completes rendering of a tab pane container.
	 *
	 * @param tabPane the tab pane metadata
	 */
	@Override
	public void renderedTabPane(@Nonnull TabPane tabPane) {
		if (current != null) {
			addedToContainer();
		}

		// stop rendering if appropriate
		if ((widgetId != null) && (widgetId.equals(tabPane.getWidgetId()))) {
			moveFragmentToFacesView();
			fragment = null;
			// Add the scripts required for this fragment here (and not in renderedView()
			facesView.getChildren().addAll(scripts);
		}
	}

	/**
	 * Begins rendering an individual tab.
	 *
	 * @param title resolved tab title
	 * @param icon16x16Url optional small icon URL
	 * @param tab the tab metadata
	 */
	@Override
	public void renderTab(@Nullable String title, @Nullable String icon16x16Url, @Nonnull Tab tab) {
		UIComponent component = cb.tab(null, title, tab);
		if (component == null) {
			throw new IllegalStateException("The component builder produced no tab component");
		}
		lb.addTab(current, component);
		current = component;
		UIComponent layout = lb.tabLayout(null);
		if (layout != null) {
			current = lb.addTabLayout(null, component, layout);
		}
	}

	/**
	 * Completes rendering of an individual tab.
	 *
	 * @param title resolved tab title
	 * @param icon16x16Url optional small icon URL
	 * @param tab the tab metadata
	 */
	@Override
	public void renderedTab(@Nullable String title, @Nullable String icon16x16Url, @Nonnull Tab tab) {
		current = lb.addedTab(null, current);
	}

	/**
	 * Begins rendering of a vertical box container.
	 *
	 * @param borderTitle resolved border title
	 * @param vbox the container metadata
	 */
	@Override
	public void renderVBox(@Nullable String borderTitle, @Nonnull VBox vbox) {
		UIComponent layout = lb.vboxLayout(null, vbox);
		addToContainerWithPotentialBorder(layout, vbox.getBorder(), borderTitle, vbox, vbox.getInvisibleCondition(), vbox.getCollapsible(), vbox.getWidgetId());
	}

	/**
	 * Completes rendering of a vertical box container.
	 *
	 * @param borderTitle resolved border title
	 * @param vbox the container metadata
	 */
	@Override
	public void renderedVBox(@Nullable String borderTitle, @Nonnull VBox vbox) {
		addedToContainerWithPotentialBorder(vbox.getBorder(), vbox.getCollapsible(), vbox.getWidgetId());
	}

	/**
	 * Begins rendering of a horizontal box container.
	 *
	 * @param borderTitle resolved border title
	 * @param hbox the container metadata
	 */
	@Override
	public void renderHBox(@Nullable String borderTitle, @Nonnull HBox hbox) {
		UIComponent layout = lb.hboxLayout(null, hbox);
		addToContainerWithPotentialBorder(layout, hbox.getBorder(), borderTitle, hbox, hbox.getInvisibleCondition(), hbox.getCollapsible(), hbox.getWidgetId());
	}

	/**
	 * Completes rendering of a horizontal box container.
	 *
	 * @param borderTitle resolved border title
	 * @param hbox the container metadata
	 */
	@Override
	public void renderedHBox(@Nullable String borderTitle, @Nonnull HBox hbox) {
		addedToContainerWithPotentialBorder(hbox.getBorder(), hbox.getCollapsible(), hbox.getWidgetId());
	}

	/**
	 * Begins rendering of a form container.
	 *
	 * @param borderTitle resolved border title
	 * @param form the form metadata
	 */
	@Override
	public void renderForm(@Nullable String borderTitle, @Nonnull Form form) {
		UIComponent layout = lb.formLayout(null, form);
		addToContainerWithPotentialBorder(layout, form.getBorder(), borderTitle, form, form.getInvisibleCondition(), form.getCollapsible(), form.getWidgetId());
// TODO form.getDisabledCondition() form.getLabelDefaultHorizontalAlignment()
	}

	/**
	 * Completes rendering of a form container.
	 *
	 * @param borderTitle resolved border title
	 * @param form the form metadata
	 */
	@Override
	public void renderedForm(@Nullable String borderTitle, @Nonnull Form form) {
		addedToContainerWithPotentialBorder(form.getBorder(), form.getCollapsible(), form.getWidgetId());
	}

	/**
	 * Renders a form column definition.
	 *
	 * @param column the form-column metadata
	 */
	@Override
	public void renderFormColumn(@Nonnull FormColumn column) {
		// Nothing to do here - for columns are a spec for html tables in this renderer.
	}

	private UIComponent formRowLayout = null;

	/**
	 * Begins rendering of a form row.
	 *
	 * @param row the form-row metadata
	 */
	@Override
	public void renderFormRow(@Nonnull FormRow row) {
		formRowLayout = lb.formRowLayout(null, row);
		if (formRowLayout != null) {
			current = lb.addFormRowLayout(null, current, formRowLayout);
		}
	}

	/**
	 * Begins rendering of a form item.
	 *
	 * @param label resolved label
	 * @param requiredMessage optional required-message text
	 * @param help optional help text
	 * @param showLabel whether label rendering is enabled
	 * @param colspan widget colspan
	 * @param item the form-item metadata
	 */
	@Override
	public void renderFormItem(@Nullable String label,
								@Nullable String requiredMessage,
								@Nullable String help,
								boolean showLabel,
								int colspan,
								@Nonnull FormItem item) {
		cb.setCurrentInputTitleEscape(getCurrentWidgetEscapeLabel());
	}

	/**
	 * Completes rendering of a form item.
	 *
	 * @param label resolved label
	 * @param requiredMessage optional required-message text
	 * @param help optional help text
	 * @param showLabel whether label rendering is enabled
	 * @param colspan widget colspan
	 * @param item the form-item metadata
	 */
	@Override
	public void renderedFormItem(@Nullable String label,
									@Nullable String requiredMessage, 
									@Nullable String help,
									boolean showLabel,
									int colspan,
									@Nonnull FormItem item) {
		cb.setCurrentInputTitleEscape(true);
	}

	/**
	 * Completes rendering of a form row.
	 *
	 * @param row the form-row metadata
	 */
	@Override
	public void renderedFormRow(@Nonnull FormRow row) {
		if (formRowLayout != null) {
			current = lb.addedFormRowLayout(null, formRowLayout);
		}
		formRowLayout = null;
	}

	/**
	 * Adds a widget component into the current rendering context.
	 *
	 * @param widgetLabel resolved widget label
	 * @param formColspan form column span
	 * @param widgetRequiredMessage optional PrimeFaces message text normalised
	 *        for unescaped message rendering
	 * @param widgetInvisible invisible-condition expression
	 * @param helpText optional help text
	 * @param component component to add
	 * @param pixelWidth optional fixed width
	 * @param responsiveWidth optional responsive width
	 * @param percentageWidth optional percentage width
	 * @param sm optional small breakpoint width
	 * @param md optional medium breakpoint width
	 * @param lg optional large breakpoint width
	 * @param xl optional extra-large breakpoint width
	 */
	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
	private void addComponent(@Nullable String widgetLabel,
								int formColspan,
								@Nullable String widgetRequiredMessage,
								@Nullable String widgetInvisible,
								@Nullable String helpText,
								@Nullable UIComponent component,
								@Nullable Integer pixelWidth,
								@Nullable Integer responsiveWidth,
								@Nullable Integer percentageWidth,
								@Nullable Integer sm,
								@Nullable Integer md,
								@Nullable Integer lg,
								@Nullable Integer xl) {
		if (component == null) {
			return;
		}

		DataGridBoundColumn currentBoundColumn = getCurrentBoundColumn();
		if (currentBoundColumn != null) { // bound column in a data grid or data repeater
			// Add editing component if we have an inline data grid and the current column is editable
			boolean columnEditable = ! Boolean.FALSE.equals(currentBoundColumn.getEditable());
			if (columnEditable) { // NB short circuit test
				AbstractDataWidget currentDataWidget = getCurrentDataWidget();
				boolean inline = (currentDataWidget instanceof DataGrid dataGrid) &&
									Boolean.TRUE.equals(dataGrid.getInline());
				if (inline) {
					current.getChildren().add(component);
				}
			}
		}
		else { // not a bound column in a data grid or data repeater
			Form currentForm = getCurrentForm();
			if (currentForm == null) { // not a form item
				DataGridContainerColumn currentContainerColumn = getCurrentContainerColumn();
				if (currentContainerColumn != null) { // container column in a data grid or data repeater
					// add a spacer, if required
					List<UIComponent> children = current.getChildren();
					if (! children.isEmpty()) {
						children.add(cb.label(null, " "));
					}
					children.add(component);
				}
				else { // This must be a container (vbox, hbox etc)
					addToContainer(component, pixelWidth, responsiveWidth, percentageWidth, sm, md, lg, xl, widgetInvisible);
					addedToContainer();
				}
			}
			else { // a form item
				FormItem formItem = getCurrentFormItem();
				FormColumn formColumn = getCurrentFormColumn();
				if ((formItem == null) || (formColumn == null)) { // set while rendering a form item
					throw new IllegalStateException("There is no current form item or form column to add a component to");
				}
				if (isCurrentWidgetShowLabel() && (! isCurrentFormRenderTopLabels())) {
					lb.layoutFormItemLabel(current,
											component,
											currentForm,
											formItem,
											formColumn,
											widgetLabel,
											getCurrentWidgetEscapeLabel(),
											widgetRequiredMessage,
											getCurrentWidgetEscapeRequiredMessage(),
											widgetInvisible,
											helpText);
					incrementFormColumn();
				}

				lb.layoutFormItemWidget(current,
											component,
											currentForm,
											formItem,
											formColumn,
											widgetLabel,
											getCurrentWidgetEscapeLabel(),
											formColspan,
											widgetRequiredMessage,
											getCurrentWidgetEscapeRequiredMessage(),
											widgetInvisible,
											helpText,
											getCurrentWidgetEscapeHelp(),
											pixelWidth,
											isCurrentWidgetShowLabel(),
											isCurrentFormRenderTopLabels());
				for (int i = 0, l = formColspan; i < l; i++) {
					incrementFormColumn();
				}
			}
		}
	}

	/**
	 * Returns the disabled condition inherited by an input from its containing form or data grid.
	 *
	 * @return the inherited disabled condition, or {@code null} when there is none
	 */
	private @Nullable String containingDisabledCondition() {
		Form currentForm = getCurrentForm();
		if (currentForm != null) {
			return currentForm.getDisabledCondition();
		}

		AbstractDataWidget dataWidget = getCurrentDataWidget();
		if ((getCurrentBoundColumn() != null) &&
				(dataWidget instanceof DataGrid dataGrid) &&
				Boolean.TRUE.equals(dataGrid.getInline())) {
			return dataGrid.getDisabledCondition();
		}
		return null;
	}

	/**
	 * Returns the current required message prepared for PrimeFaces message channels.
	 *
	 * <p>Field, global, and growl message components all read the same JSF
	 * {@code FacesMessage}. The metadata escape decision is therefore applied before
	 * the text enters the input required-message property.
	 *
	 * @return required-message text safe for PF message surfaces, or {@code null}
	 */
	private @Nullable String getPrimeFacesRequiredMessage() {
		return AbstractFacesBuilder.escapeFacesText(getCurrentWidgetRequiredMessage(), getCurrentWidgetEscapeRequiredMessage());
	}

	/**
	 * Renders a button declared within a form.
	 *
	 * @param name action name
	 * @param label button label
	 * @param iconUrl icon URL
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param confirmationText confirmation text
	 * @param action action metadata
	 * @param button button metadata
	 */
	@Override
	public void renderFormButton(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull Action action,
									@Nonnull Button button) {
		renderButton(label,
						getCurrentWidgetColspan(),
						iconStyleClass,
						toolTip,
						confirmationText,
						action,
						button,
						containingDisabledCondition());
	}

	/**
	 * Renders a button outside a form context.
	 *
	 * @param name action name
	 * @param label button label
	 * @param iconUrl icon URL
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param confirmationText confirmation text
	 * @param action action metadata
	 * @param button button metadata
	 */
	@Override
	public void renderButton(@Nullable String name,
								@Nullable String label,
								@Nullable String iconUrl,
								@Nullable String iconStyleClass,
								@Nullable String toolTip,
								@Nullable String confirmationText,
								@Nonnull Action action,
								@Nonnull Button button) {
		renderButton(label, 0, iconStyleClass, toolTip, confirmationText, action, button, null);
	}

	/**
	 * Renders a button in the current context.
	 *
	 * @param label button label
	 * @param formColspan form colspan
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param confirmationText confirmation text
	 * @param action action metadata
	 * @param button button metadata
	 * @param formDisabledCondition form-level disabled condition
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private void renderButton(@Nullable String label,
								int formColspan,
								@Nullable String iconStyleClass,
								@Nullable String toolTip,
								@Nullable String confirmationText,
								@Nonnull Action action,
								@Nonnull Button button,
								@Nullable String formDisabledCondition) {
		ImplicitActionName name = action.getImplicitName();
		UIComponent c = null;
		if (ImplicitActionName.Report.equals(name)) {
			c = cb.reportButton(null,
									label,
									iconStyleClass,
									toolTip,
									confirmationText,
									button,
									formDisabledCondition,
									action);
		}
		else if (ImplicitActionName.Download.equals(name)) {
			c = cb.downloadButton(null,
									dataWidgetBinding,
									dataWidgetVar,
									label,
									iconStyleClass,
									toolTip,
									confirmationText,
									button,
									formDisabledCondition,
									action);
		}
		else if (ImplicitActionName.Upload.equals(name)) {
			c = cb.uploadButton(null,
									label,
									iconStyleClass,
									toolTip,
									confirmationText,
									button,
									formDisabledCondition,
									action);
		}
		else {
			c = cb.actionButton(null,
									dataWidgetBinding,
									dataWidgetVar,
									label,
									iconStyleClass,
									toolTip,
									confirmationText,
									button,
									formDisabledCondition,
									action);
		}
		addComponent(null,
						formColspan,
						null,
						action.getInvisibleCondition(),
						null,
						c,
						button.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders a zoom-in widget declared within a form.
	 *
	 * @param label resolved label
	 * @param iconUrl icon URL
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param zoomIn zoom-in metadata
	 */
	@Override
	public void renderFormZoomIn(@Nullable String label, @Nullable String iconUrl, @Nullable String iconStyleClass, @Nullable String toolTip, @Nonnull ZoomIn zoomIn) {
		renderZoomIn(label, getCurrentWidgetColspan(), iconStyleClass, toolTip, zoomIn, containingDisabledCondition());
	}

	/**
	 * Renders a zoom-in widget outside a form.
	 *
	 * @param label resolved label
	 * @param iconUrl icon URL
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param zoomIn zoom-in metadata
	 */
	@Override
	public void renderZoomIn(@Nullable String label, @Nullable String iconUrl, @Nullable String iconStyleClass, @Nullable String toolTip, @Nonnull ZoomIn zoomIn) {
		renderZoomIn(label, 0, iconStyleClass, toolTip, zoomIn, null);
	}

	/**
	 * Renders a zoom-in widget in the active context.
	 *
	 * @param label resolved label
	 * @param formColspan form colspan
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param zoomIn zoom-in metadata
	 * @param formDisabledCondition form-level disabled condition
	 */
	protected void renderZoomIn(@Nullable String label,
									int formColspan,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nonnull ZoomIn zoomIn,
									@Nullable String formDisabledCondition) {
		UIComponent z = cb.zoomIn(null, label, iconStyleClass, toolTip, zoomIn, formDisabledCondition);
		addComponent(null,
						formColspan,
						null,
						zoomIn.getInvisibleCondition(),
						null,
						z,
						zoomIn.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders a model-backed map widget.
	 *
	 * @param map map metadata
	 */
	@Override
	public void renderMap(@Nonnull MapDisplay map) {
		UIComponent m = cb.map(null, map, map.getModelName());
		addComponent(null,
						0,
						null,
						map.getInvisibleCondition(),
						null,
						m,
						map.getPixelWidth(),
						map.getResponsiveWidth(),
						map.getPercentageWidth(),
						map.getSm(),
						map.getMd(),
						map.getLg(),
						map.getXl());
	}

	/**
	 * Renders a chart widget.
	 *
	 * @param chart chart metadata
	 */
	@Override
	public void renderChart(@Nonnull Chart chart) {
		UIComponent c = cb.chart(null, chart);
		addComponent(null,
						0,
						null,
						chart.getInvisibleCondition(),
						null,
						c,
						chart.getPixelWidth(),
						chart.getResponsiveWidth(),
						chart.getPercentageWidth(),
						chart.getSm(),
						chart.getMd(),
						chart.getLg(),
						chart.getXl());
	}

	/**
	 * Renders geometry within a bound column.
	 *
	 * @param geometry geometry metadata
	 */
	@Override
	public void renderBoundColumnGeometry(@Nonnull Geometry geometry) {
		renderGeometry(0, geometry);
	}

	/**
	 * Renders geometry within a form.
	 *
	 * @param geometry geometry metadata
	 */
	@Override
	public void renderFormGeometry(@Nonnull Geometry geometry) {
		renderGeometry(getCurrentWidgetColspan(), geometry);
	}

	/**
	 * Renders geometry in the active context.
	 *
	 * @param formColspan form colspan
	 * @param geometry geometry metadata
	 */
	private void renderGeometry(int formColspan, @Nonnull Geometry geometry) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.geometry(null,
												dataWidgetVar,
												geometry,
												containingDisabledCondition(),
												title,
												requiredMessage,
												CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, AttributeType.geometry));
		if (c == null) {
			throw new IllegalStateException("The component builder produced no geometry component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						geometry.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						geometry.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Completes geometry rendering for bound columns.
	 *
	 * @param geometry geometry metadata
	 */
	@Override
	public void renderedBoundColumnGeometry(@Nonnull Geometry geometry) {
		renderedFormGeometry(geometry);
	}

	/**
	 * Completes geometry rendering for forms.
	 *
	 * @param geometry geometry metadata
	 */
	@Override
	public void renderedFormGeometry(@Nonnull Geometry geometry) {
		eventSource = null;
	}

	/**
	 * Renders a geometry map within a form.
	 *
	 * @param geometry geometry-map metadata
	 */
	@Override
	public void renderFormGeometryMap(@Nonnull GeometryMap geometry) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.geometryMap(null,
													geometry,
													containingDisabledCondition(),
													title,
													requiredMessage);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no geometryMap component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						getCurrentWidgetColspan(),
						requiredMessage,
						geometry.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						geometry.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedFormGeometryMap(@Nonnull GeometryMap geometry) {
		eventSource = null;
	}

	/**
	 * Renders a dialog button within a form.
	 *
	 * @param label button label
	 * @param button dialog-button metadata
	 */
	@Override
	public void renderFormDialogButton(@Nullable String label, @Nonnull DialogButton button) {
		renderDialogButton(label, getCurrentWidgetColspan(), button);
	}

	/**
	 * Renders a dialog button outside a form.
	 *
	 * @param label button label
	 * @param button dialog-button metadata
	 */
	@Override
	public void renderDialogButton(@Nullable String label, @Nonnull DialogButton button) {
		renderDialogButton(label, 0, button);
	}

	/**
	 * Renders a dialog button in the active context.
	 *
	 * @param label button label
	 * @param formColspan form colspan
	 * @param button dialog-button metadata
	 */
	private void renderDialogButton(@Nullable String label, int formColspan, @Nonnull DialogButton button) {
		UIComponent bn = cb.dialogButton(null,
											EscapableText.of(label, shouldEscape(button.getEscapeDisplayName())),
											button,
											containingDisabledCondition());
		addComponent(null,
						formColspan,
						null,
						button.getInvisibleCondition(),
						null,
						bn,
						null,
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders a spacer within a form.
	 *
	 * @param spacer spacer metadata
	 */
	@Override
	public void renderFormSpacer(@Nonnull Spacer spacer) {
		renderSpacer(getCurrentWidgetColspan(), spacer);
	}

	/**
	 * Renders a spacer outside a form.
	 *
	 * @param spacer spacer metadata
	 */
	@Override
	public void renderSpacer(@Nonnull Spacer spacer) {
		renderSpacer(0, spacer);
	}

	/**
	 * Renders a spacer in the active context.
	 *
	 * @param formColspan form colspan
	 * @param spacer spacer metadata
	 */
	private void renderSpacer(int formColspan, @Nonnull Spacer spacer) {
		UIComponent component = cb.spacer(null, spacer);
		if (component != null) {
			addComponent(null,
							formColspan,
							null,
							spacer.getInvisibleCondition(),
							null,
							component,
							spacer.getPixelWidth(),
							null,
							null,
							null,
							null,
							null,
							null);
		}
	}

	/**
	 * Renders a static image within a form.
	 *
	 * @param fileUrl image URL
	 * @param image static-image metadata
	 */
	@Override
	public void renderFormStaticImage(@Nonnull String fileUrl, @Nonnull StaticImage image) {
		renderStaticImage(fileUrl, getCurrentWidgetColspan(), image);
	}

	/**
	 * Renders a static image outside a form.
	 *
	 * @param fileUrl image URL
	 * @param image static-image metadata
	 */
	@Override
	public void renderStaticImage(@Nonnull String fileUrl, @Nonnull StaticImage image) {
		renderStaticImage(fileUrl, 0, image);
	}

	/**
	 * Renders a static image in the active context.
	 *
	 * @param fileUrl image URL
	 * @param formColspan form colspan
	 * @param image static-image metadata
	 */
	private void renderStaticImage(@Nonnull String fileUrl, int formColspan, @Nonnull StaticImage image) {
		UIComponent i = cb.staticImage(null, fileUrl, image);
		addComponent(null,
						formColspan,
						null,
						image.getInvisibleCondition(),
						null,
						i,
						image.getPixelWidth(),
						image.getResponsiveWidth(),
						image.getPercentageWidth(),
						image.getSm(),
						image.getMd(),
						image.getLg(),
						image.getXl());
	}

	/**
	 * Renders a static image within a container column.
	 *
	 * @param fileUrl image URL
	 * @param image static-image metadata
	 */
	@Override
	public void renderContainerColumnStaticImage(@Nonnull String fileUrl, @Nonnull StaticImage image) {
		renderStaticImage(fileUrl, image);
	}

	/**
	 * Renders a dynamic image within a container column.
	 *
	 * @param image dynamic-image metadata
	 */
	@Override
	public void renderContainerColumnDynamicImage(@Nonnull DynamicImage image) {
		renderDynamicImage(image);
	}

	/**
	 * Renders a dynamic image.
	 *
	 * @param image dynamic-image metadata
	 */
	@Override
	public void renderDynamicImage(@Nonnull DynamicImage image) {
		UIComponent i = cb.dynamicImage(null, image, module.getName(), document.getName());
		addComponent(null,
						0,
						null,
						image.getInvisibleCondition(),
						null,
						i,
						image.getPixelWidth(),
						image.getResponsiveWidth(),
						image.getPercentageWidth(),
						image.getSm(),
						image.getMd(),
						image.getLg(),
						image.getXl());
	}

	/**
	 * Renders a link within a form.
	 *
	 * @param value display value
	 * @param link link metadata
	 */
	@Override
	public void renderFormLink(@Nullable String value, @Nonnull Link link) {
		renderLink(value, getCurrentWidgetColspan(), link);
	}

	/**
	 * Renders a link within a container column.
	 *
	 * @param value display value
	 * @param link link metadata
	 */
	@Override
	public void renderContainerColumnLink(@Nullable String value, @Nonnull Link link) {
		renderLink(value, 0, link);
	}

	/**
	 * Renders a link outside form/container contexts.
	 *
	 * @param value display value
	 * @param link link metadata
	 */
	@Override
	public void renderLink(@Nullable String value, @Nonnull Link link) {
		renderLink(value, 0, link);
	}

	/**
	 * Renders a link in the active context.
	 *
	 * <p>Side effects: creates and adds the resolved link component to the current
	 * component tree. Edit-view link labels are passed raw to the component builder
	 * with {@code link/@escapeValue}; {@code null} and {@code Boolean.TRUE} escape at
	 * the child output-text boundary, and only {@code Boolean.FALSE} allows trusted
	 * markup.
	 *
	 * @param value display value
	 * @param formColspan form colspan
	 * @param link link metadata
	 */
	private void renderLink(@Nullable String value, int formColspan, @Nonnull Link link) {
		org.skyve.impl.metadata.view.reference.Reference outerReference = link.getReference();
		final ReferenceTarget target = link.getTarget();
		final AtomicReference<UIComponent> c = new AtomicReference<>();
		new ReferenceProcessor() {
			@Override
			public void processResourceReference(@Nonnull ResourceReference reference) {
				c.set(cb.label(null, "resource link")); // TODO link
			}

			@Override
			public void processReportReference(@Nonnull ReportReference reference) {
				c.set(cb.label(null, "report link")); // TODO link
			}

			@Override
			public void processQueryListViewReference(@Nonnull QueryListViewReference reference) {
				c.set(cb.label(null, "list view link")); // TODO link
			}

			@Override
			public void processImplicitActionReference(@Nonnull ImplicitActionReference reference) {
				c.set(cb.label(null, "implicit action link")); // TODO link
			}

			@Override
			public void processExternalReference(@Nonnull ExternalReference reference) {
				c.set(cb.label(null, "external link")); // TODO link
			}

			@Override
			public void processEditViewReference(@Nonnull EditViewReference reference) {
				StringBuilder href = new StringBuilder(128);
				href.append("./?a=").append(WebAction.e.toString()).append("&m=").append(reference.getModuleName());
				href.append("&d=").append(reference.getDocumentName()).append("&i={").append(reference.getBinding()).append('}');

				c.set(cb.outputLink(dataWidgetVar,
										EscapableText.of(value, shouldEscape(link.getEscapeValue())),
										href.toString(),
										link.getInvisibleCondition(),
										target));
			}

			@Override
			public void processDefaultListViewReference(@Nonnull DefaultListViewReference reference) {
				c.set(cb.label(null, "default list view link")); // TODO link
			}

			@Override
			public void processContentReference(@Nonnull ContentReference reference) {
				c.set(cb.label(null, "content link")); // TODO link
			}

			@Override
			@SuppressWarnings("synthetic-access")
			public void processActionReference(@Nonnull ActionReference reference) {
				Action action = obtainActionForActionReference(reference, customer, module, document, dataWidgetBinding, cb.userAgentType);
				if (action != null) {
					ActionShow show = action.getShow();
					String iconStyleClass = action.getIconStyleClass();
					if (ActionShow.text == show) {
						iconStyleClass = null;
					}
					c.set(cb.actionLink(null,
											dataWidgetBinding,
											dataWidgetVar,
											value,
											iconStyleClass,
											action.getLocalisedToolTip(),
											action.getLocalisedConfirmationText(),
											link,
											action));
				}
			}
		}.process(outerReference);

		UIComponent component = c.get();
		if (component != null) {
			addComponent(null,
							formColspan,
							null,
							link.getInvisibleCondition(),
							null,
							component,
							link.getPixelWidth(),
							null,
							null,
							null,
							null,
							null,
							null);
		}
	}

	/**
	 * Renders a blurb within a form.
	 *
	 * @param markup blurb markup
	 * @param blurb blurb metadata
	 */
	@Override
	public void renderFormBlurb(@Nullable String markup, @Nonnull Blurb blurb) {
		renderBlurb(markup, getCurrentWidgetColspan(), blurb);
	}

	/**
	 * Renders a blurb within a container column.
	 *
	 * @param markup blurb markup
	 * @param blurb blurb metadata
	 */
	@Override
	public void renderContainerColumnBlurb(@Nullable String markup, @Nonnull Blurb blurb) {
		renderBlurb(markup, 0, blurb);
	}

	/**
	 * Renders a blurb outside form/container contexts.
	 *
	 * @param markup blurb markup
	 * @param blurb blurb metadata
	 */
	@Override
	public void renderBlurb(@Nullable String markup, @Nonnull Blurb blurb) {
		renderBlurb(markup, 0, blurb);
	}

	/**
	 * Renders a blurb in the active context.
	 *
	 * @param markup blurb markup
	 * @param formColspan form colspan
	 * @param blurb blurb metadata
	 */
	private void renderBlurb(@Nullable String markup, int formColspan, @Nonnull Blurb blurb) {
		if (markup == null) { // ViewValidator rejects a blurb with no markup
			throw new MetaDataException("A Blurb in view " + view.getName() + " has no markup specified.");
		}
		String value = null;
		String binding = null;
		if (markup.indexOf('{') > -1) {
			binding = markup;
		}
		else {
			value = markup;
		}
		UIComponent c = cb.blurb(null, dataWidgetVar, value, binding, blurb);
		addComponent(null,
						formColspan,
						null,
						blurb.getInvisibleCondition(),
						null,
						c,
						blurb.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders a label within a form.
	 *
	 * @param value label value or binding
	 * @param boundValue whether the value argument is a binding
	 * @param label label metadata
	 */
	@Override
	public void renderFormLabel(@Nullable String value, boolean boundValue, @Nonnull Label label) {
		renderLabel(value, getCurrentWidgetColspan(), boundValue, label);
	}

	/**
	 * Renders a label within a container column.
	 *
	 * @param value label value
	 * @param label label metadata
	 */
	@Override
	public void renderContainerColumnLabel(@Nullable String value, @Nonnull Label label) {
		renderLabel(value, 0, false, label);
	}

	/**
	 * Renders a label outside form/container contexts.
	 *
	 * @param value label value or binding
	 * @param boundValue whether the value argument is a binding
	 * @param label label metadata
	 */
	@Override
	public void renderLabel(@Nullable String value, boolean boundValue, @Nonnull Label label) {
		renderLabel(value, 0, boundValue, label);
	}

	/**
	 * Renders a label in the active context.
	 *
	 * @param value label value or binding
	 * @param formColspan form colspan
	 * @param boundValue whether the value argument is a binding
	 * @param label label metadata
	 */
	private void renderLabel(@Nullable String value, int formColspan, boolean boundValue, @Nonnull Label label) {
		String ultimateValue = value;
		String binding = label.getBinding();
		if (boundValue) {
			binding = value;
			ultimateValue = null;
		}

		UIComponent c = cb.label(null, dataWidgetVar, ultimateValue, binding, label);
		addComponent(null,
						formColspan,
						null,
						label.getInvisibleCondition(),
						null,
						c,
						label.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders a progress bar within a form.
	 *
	 * @param progressBar progress-bar metadata
	 */
	@Override
	public void renderFormProgressBar(@Nonnull ProgressBar progressBar) {
		UIComponent p = cb.label(null, "progressBar"); // TODO progress bar
		addComponent(null,
						getCurrentWidgetColspan(),
						null,
						progressBar.getInvisibleCondition(),
						null,
						p,
						progressBar.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders a list grid.
	 *
	 * @param title resolved border title
	 * @param aggregateQuery whether the list model is aggregate
	 * @param grid list-grid metadata
	 */
	@Override
	public void renderListGrid(@Nullable String title, boolean aggregateQuery, @Nonnull ListGrid grid) {
		ComponentBuilder componentBuilder = cb;

		// Use the component builder specified by the listGrid property if it exists
		String componentBuilderClass = grid.getProperties().get(ComponentBuilder.COMPONENT_BUILDER_CLASS_KEY);
		if (componentBuilderClass != null) {
			componentBuilder = org.skyve.impl.web.faces.components.ListGrid.newComponentBuilder(componentBuilderClass);
	        componentBuilder.setManagedBeanName(cb.managedBeanName);
	        componentBuilder.setSAILManagedBean(cb.managedBean);
	    	componentBuilder.setProcess(cb.process);
	    	componentBuilder.setUpdate(cb.update);
	    	componentBuilder.setUserAgentType(cb.userAgentType);
	    	// SAIL rebuilds views to find the client ids of widgets: chain the view's builders after this one
	    	// so SAIL's collecting builder sees the list grid too (they return it unchanged)
	    	if ((cb instanceof ComponentBuilderChain chain) && chain.contains(SailComponentCollector.class)) {
	    		componentBuilder = new ComponentBuilderChain(componentBuilder, cb);
	    	}
		}
		
		String stickyHeaderAnchorSelector = listView ? DEFAULT_STICKY_HEADER_ANCHOR_SELECTOR : null;
		ListModel<Bean> model = getCurrentListWidgetModel();
		if (model == null) { // set while rendering a list widget
			throw new IllegalStateException("There is no current list widget model to render a list grid with");
		}
		UIComponent component = componentBuilder.listGrid(null,
															module.getName(),
															getCurrentListWidgetModelDocumentName(),
															getCurrentListWidgetModelName(),
															currentUxUi,
															model,
															document,
															grid,
															stickyHeaderAnchorSelector,
															aggregateQuery);
		if (component == null) {
			throw new IllegalStateException("The component builder produced no listGrid component");
		}

		addToContainerWithPotentialBorder(component,
											(title == null) ? Boolean.FALSE : Boolean.TRUE,
											title,
											grid,
											grid.getInvisibleCondition(),
											null,
											null);
		
		if ((! aggregateQuery) && (! grid.getContinueConversation()) && (! Boolean.FALSE.equals(grid.getShowZoom()))) {
			// Add as a sibling to the list grid
			component.getParent().getChildren().add(componentBuilder.listGridContextMenu(null, component.getId(), grid));
		}
	}

	/**
	 * Processes a projected column during list-grid rendering.
	 *
	 * @param column projected-column metadata
	 */
	@Override
	public void renderListGridProjectedColumn(@Nonnull MetaDataQueryProjectedColumn column) {
		// nothing to see here
	}

	/**
	 * Processes a content column during list-grid rendering.
	 *
	 * @param column content-column metadata
	 */
	@Override
	public void renderListGridContentColumn(@Nonnull MetaDataQueryContentColumn column) {
		// nothing to see here
	}

	/**
	 * Completes list-grid rendering.
	 *
	 * @param title resolved border title
	 * @param aggregateQuery whether the list model is aggregate
	 * @param grid list-grid metadata
	 */
	@Override
	public void renderedListGrid(@Nullable String title, boolean aggregateQuery, @Nonnull ListGrid grid) {
		addedToContainerWithPotentialBorder((title == null) ? Boolean.FALSE : Boolean.TRUE, null, null);
	}

	/**
	 * Renders a list repeater.
	 *
	 * @param title resolved border title
	 * @param repeater list-repeater metadata
	 */
	@Override
	public void renderListRepeater(@Nullable String title, @Nonnull ListRepeater repeater) {
		ListModel<Bean> model = getCurrentListWidgetModel();
		if (model == null) { // set while rendering a list widget
			throw new IllegalStateException("There is no current list widget model to render a list repeater with");
		}
		UIComponent component = cb.listRepeater(null,
													getCurrentListWidgetModelDocumentName(),
													getCurrentListWidgetModelName(),
													currentUxUi,
													model,
													repeater.getFilterParameters(),
													repeater.getParameters(),
													Boolean.TRUE.equals(repeater.getShowColumnHeaders()),
													Boolean.TRUE.equals(repeater.getShowGrid()));
		addToContainerWithPotentialBorder(component,
											(title == null) ? Boolean.FALSE : Boolean.TRUE,
											title,
											repeater,
											repeater.getInvisibleCondition(),
											null,
											null);
	}

	/**
	 * Processes a projected column during list-repeater rendering.
	 *
	 * @param column projected-column metadata
	 */
	@Override
	public void renderListRepeaterProjectedColumn(@Nonnull MetaDataQueryProjectedColumn column) {
		// nothing to see here
	}

	/**
	 * Processes a content column during list-repeater rendering.
	 *
	 * @param column content-column metadata
	 */
	@Override
	public void renderListRepeaterContentColumn(@Nonnull MetaDataQueryContentColumn column) {
		// nothing to see here
	}

	/**
	 * Completes list-repeater rendering.
	 *
	 * @param title resolved border title
	 * @param repeater list-repeater metadata
	 */
	@Override
	public void renderedListRepeater(@Nullable String title, @Nonnull ListRepeater repeater) {
		addedToContainerWithPotentialBorder((title == null) ? Boolean.FALSE : Boolean.TRUE, null, null);
	}

	/**
	 * Renders a tree grid.
	 *
	 * @param title resolved border title
	 * @param grid tree-grid metadata
	 */
	@Override
	public void renderTreeGrid(@Nullable String title, @Nonnull TreeGrid grid) {
		UIComponent l = cb.label(null, "treeGrid");
		addToContainer(l,
						grid.getPixelWidth(),
						grid.getResponsiveWidth(),
						grid.getPercentageWidth(),
						grid.getSm(),
						grid.getMd(),
						grid.getLg(),
						grid.getXl(),
						grid.getInvisibleCondition()); // TODO tree grid
	}

	/**
	 * Processes a projected column during tree-grid rendering.
	 *
	 * @param column projected-column metadata
	 */
	@Override
	public void renderTreeGridProjectedColumn(@Nonnull MetaDataQueryProjectedColumn column) {
		// nothing to see here
	}

	/**
	 * Processes a content column during tree-grid rendering.
	 *
	 * @param column content-column metadata
	 */
	@Override
	public void renderTreeGridContentColumn(@Nonnull MetaDataQueryContentColumn column) {
		// nothing to see here
	}

	/**
	 * Completes tree-grid rendering.
	 *
	 * @param title resolved border title
	 * @param grid tree-grid metadata
	 */
	@Override
	public void renderedTreeGrid(@Nullable String title, @Nonnull TreeGrid grid) {
		addedToContainer();
	}

	private String dataWidgetBinding;
	private String dataWidgetVar;

	/**
	 * Begins rendering of a data grid.
	 *
	 * @param title resolved border title
	 * @param grid data-grid metadata
	 */
	@Override
	public void renderDataGrid(@Nullable String title, @Nonnull DataGrid grid) {
		// Determine if the grid collection is ordered
		dataWidgetBinding = grid.getBinding();
		boolean ordered = false;
		final TargetMetaData target = getCurrentTarget();
		if (target != null) {
			Relation targetRelation = (Relation) target.getAttribute();
			if (targetRelation instanceof Collection collection) {
				ordered = Boolean.TRUE.equals(collection.getOrdered());
			}
		}

		// Create the datagrid faces component
		dataWidgetVar = BindUtil.sanitiseBinding(dataWidgetBinding) + "Row";
		UIComponent component = cb.dataGrid(null, dataWidgetVar, ordered, grid);
		addToContainerWithPotentialBorder(component,
											(title == null) ? Boolean.FALSE : Boolean.TRUE,
											title,
											grid,
											grid.getInvisibleCondition(),
											null,
											grid.getWidgetId());

		gridColumnExpression = new StringBuilder(512);

		// start rendering if appropriate
		if ((widgetId != null) && (widgetId.equals(grid.getWidgetId()))) {
			fragment = component;
		}
	}

	/**
	 * Completes rendering of a data grid.
	 *
	 * @param title resolved border title
	 * @param grid data-grid metadata
	 */
	@Override
	public void renderedDataGrid(@Nullable String title, @Nonnull DataGrid grid) {
		renderedDataWidget(title, grid);
	}

	/**
	 * Begins rendering of a data repeater.
	 *
	 * @param title resolved border title
	 * @param repeater data-repeater metadata
	 */
	@Override
	public void renderDataRepeater(@Nullable String title, @Nonnull DataRepeater repeater) {
		// Create the data repeater faces component
		dataWidgetBinding = repeater.getBinding();
		dataWidgetVar = BindUtil.sanitiseBinding(dataWidgetBinding) + "Row";
		UIComponent component = cb.dataRepeater(null, dataWidgetVar, repeater);
		addToContainerWithPotentialBorder(component,
											(title == null) ? Boolean.FALSE : Boolean.TRUE,
											title,
											repeater,
											repeater.getInvisibleCondition(),
											null,
											repeater.getWidgetId());
		gridColumnExpression = new StringBuilder(512);

		// start rendering if appropriate
		if ((widgetId != null) && (widgetId.equals(repeater.getWidgetId()))) {
			fragment = component;
		}
	}

	/**
	 * Completes rendering of a data repeater.
	 *
	 * @param title resolved border title
	 * @param repeater data-repeater metadata
	 */
	@Override
	public void renderedDataRepeater(@Nullable String title, @Nonnull DataRepeater repeater) {
		renderedDataWidget(title, repeater);
	}

	/**
	 * Completes rendering of a generic data widget.
	 *
	 * @param title resolved border title
	 * @param widget data-widget metadata
	 */
	private void renderedDataWidget(@Nullable String title, @Nonnull AbstractDataWidget widget) {
		// Determine the document alias
		String alias = null;
		boolean canCreate = false;
		boolean canDelete = false;
		TargetMetaData target = getCurrentTarget();
		if (target != null) {
			Relation targetRelation = (Relation) target.getAttribute();
			if (targetRelation != null) {
				final Document targetDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), targetRelation);
				alias = targetDocument.getLocalisedSingularAlias();
				canCreate = user.canCreateDocument(targetDocument);
				canDelete = user.canDeleteDocument(targetDocument);
			}
		}

		if (widget instanceof DataGrid grid) {
			current = cb.addDataGridActionColumn(null,
													current,
													grid,
													dataWidgetVar,
													gridColumnExpression.toString(),
													alias,
													Boolean.TRUE.equals(grid.getInline()),
													canCreate,
													canDelete);
		}
		dataWidgetBinding = null;
		dataWidgetVar = null;
		gridColumnExpression = null;
		gridColumnAlignment = null;

		addedToContainerWithPotentialBorder((title == null) ? Boolean.FALSE : Boolean.TRUE, null, widget.getWidgetId());
	}

	private StringBuilder gridColumnExpression;
	private HorizontalAlignment gridColumnAlignment;

	/**
	 * Begins rendering of a data-repeater bound column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderDataRepeaterBoundColumn(@Nullable String title, @Nonnull DataGridBoundColumn column) {
		renderDataGridBoundColumn(title, column);
	}

	/**
	 * Begins rendering of a data-grid bound column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderDataGridBoundColumn(@Nullable String title, @Nonnull DataGridBoundColumn column) {
		String binding = column.getBinding();
		gridColumnAlignment = column.getAlignment();
		Integer pixelWidth = column.getPixelWidth();

		TargetMetaData target = getCurrentTarget();
		AttributeType attributeType = AttributeType.text;
		
		if (binding == null) {
			binding = Bean.BIZ_KEY;
		}
		else if (target != null) {
			Attribute targetAttribute = target.getAttribute();
			if (targetAttribute != null) {
				attributeType = targetAttribute.getAttributeType();

				if (targetAttribute instanceof Association) {
					binding = BindUtil.createCompoundBinding(binding, Bean.BIZ_KEY);
				}
			}
		}

		Customisations customisations = CORE.getCustomisations();
		if (gridColumnAlignment == null) {
			gridColumnAlignment = customisations.determineDefaultColumnTextAlignment(currentUxUi, attributeType);
		}
		if (pixelWidth == null) {
			AbstractDataWidget dataWidget = getCurrentDataWidget();
			boolean editableDataGridColumn = (dataWidget instanceof DataGrid dataGrid) &&
					Boolean.TRUE.equals(dataGrid.getInline()) &&
					(! Boolean.FALSE.equals(dataGrid.getEditable())) &&
					(! Boolean.FALSE.equals(column.getEditable()));
			pixelWidth = editableDataGridColumn ?
					customisations.determineDefaultEditableColumnWidth(currentUxUi, attributeType) :
					customisations.determineDefaultColumnWidth(currentUxUi, attributeType);
		}

		AbstractDataWidget currentDataWidget = getCurrentDataWidget();
		if (currentDataWidget == null) { // set while rendering a data grid or data repeater
			throw new IllegalStateException("There is no current data widget to add a bound column to");
		}
		cb.setCurrentInputTitleEscape(shouldEscape(column.getEscapeTitle()));
		current = cb.addDataGridBoundColumn(null,
												current,
												currentDataWidget,
												column,
												dataWidgetVar,
												title,
												binding,
												gridColumnExpression,
												gridColumnAlignment,
												pixelWidth);
	}

	/**
	 * Completes rendering of a data-repeater bound column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderedDataRepeaterBoundColumn(@Nullable String title, @Nonnull DataGridBoundColumn column) {
		renderedDataGridBoundColumn(title, column);
	}

	/**
	 * Completes rendering of a data-grid bound column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderedDataGridBoundColumn(@Nullable String title, @Nonnull DataGridBoundColumn column) {
		current = cb.addedDataGridBoundColumn(null, current, gridColumnAlignment);
		cb.setCurrentInputTitleEscape(true);
	}

	/**
	 * Begins rendering of a data-repeater container column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderDataRepeaterContainerColumn(@Nullable String title, @Nonnull DataGridContainerColumn column) {
		renderDataGridContainerColumn(title, column);
	}

	/**
	 * Begins rendering of a data-grid container column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderDataGridContainerColumn(@Nullable String title, @Nonnull DataGridContainerColumn column) {
		TargetMetaData target = getCurrentTarget();
		HorizontalAlignment alignment = column.getAlignment();
		if (alignment == null) {
			AttributeType attributeType = AttributeType.text;
			if (target != null) {
				Attribute targetAttribute = target.getAttribute();
				if (targetAttribute != null) {
					attributeType = targetAttribute.getAttributeType();
				}
			}
			alignment = CORE.getCustomisations().determineDefaultColumnTextAlignment(currentUxUi, attributeType);
		}

		AbstractDataWidget currentDataWidget = getCurrentDataWidget();
		if (currentDataWidget == null) { // set while rendering a data grid or data repeater
			throw new IllegalStateException("There is no current data widget to add a container column to");
		}
		cb.setCurrentInputTitleEscape(shouldEscape(column.getEscapeTitle()));
		current = cb.addDataGridContainerColumn(null, current, currentDataWidget, title, column, alignment);
	}

	/**
	 * Completes rendering of a data-repeater container column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderedDataRepeaterContainerColumn(@Nullable String title, @Nonnull DataGridContainerColumn column) {
		renderedDataGridContainerColumn(title, column);
	}

	/**
	 * Completes rendering of a data-grid container column.
	 *
	 * @param title column title
	 * @param column column metadata
	 */
	@Override
	public void renderedDataGridContainerColumn(@Nullable String title, @Nonnull DataGridContainerColumn column) {
		current = cb.addedDataGridContainerColumn(null, current);
		cb.setCurrentInputTitleEscape(true);
	}

	/**
	 * Renders a checkbox within a bound column.
	 *
	 * @param checkBox checkbox metadata
	 */
	@Override
	public void renderBoundColumnCheckBox(@Nonnull CheckBox checkBox) {
		renderCheckBox(0, checkBox);
	}

	/**
	 * Renders a checkbox within a form.
	 *
	 * @param checkBox checkbox metadata
	 */
	@Override
	public void renderFormCheckBox(@Nonnull CheckBox checkBox) {
		renderCheckBox(getCurrentWidgetColspan(), checkBox);
	}

	/**
	 * Renders a checkbox in the active context.
	 *
	 * @param formColspan form colspan
	 * @param checkBox checkbox metadata
	 */
	private void renderCheckBox(int formColspan, @Nonnull CheckBox checkBox) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.checkBox(null,
												dataWidgetVar,
												checkBox,
												containingDisabledCondition(),
												title,
												requiredMessage);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no checkBox component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						checkBox.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						checkBox.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Completes checkbox rendering for bound columns.
	 *
	 * @param checkBox checkbox metadata
	 */
	@Override
	public void renderedBoundColumnCheckBox(@Nonnull CheckBox checkBox) {
		renderedFormCheckBox(checkBox);
	}

	/**
	 * Completes checkbox rendering for forms.
	 *
	 * @param checkBox checkbox metadata
	 */
	@Override
	public void renderedFormCheckBox(@Nonnull CheckBox checkBox) {
		eventSource = null;
	}

	/**
	 * Renders check-membership control.
	 *
	 * @param membership check-membership metadata
	 */
	@Override
	public void renderCheckMembership(@Nonnull CheckMembership membership) {
		UIComponentBase c = (UIComponentBase) cb.label(null, "checkMembership"); // TODO check membership
		eventSource = c;
		addToContainer(c, null, null, null, null, null, null, null, membership.getInvisibleCondition());
	}

	/**
	 * Completes check-membership rendering.
	 *
	 * @param membership check-membership metadata
	 */
	@Override
	public void renderedCheckMembership(@Nonnull CheckMembership membership) {
		addedToContainer();
		eventSource = null;
	}

	/**
	 * Renders a colour picker within a bound column.
	 *
	 * @param colour colour-picker metadata
	 */
	@Override
	public void renderBoundColumnColourPicker(@Nonnull ColourPicker colour) {
		renderColourPicker(0, colour);
	}

	/**
	 * Renders a colour picker within a form.
	 *
	 * @param colour colour-picker metadata
	 */
	@Override
	public void renderFormColourPicker(@Nonnull ColourPicker colour) {
		renderColourPicker(getCurrentWidgetColspan(), colour);
	}

	/**
	 * Renders a colour picker in the active context.
	 *
	 * @param formColspan form colspan
	 * @param colour colour-picker metadata
	 */
	private void renderColourPicker(int formColspan, @Nonnull ColourPicker colour) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType attributeType = (attribute == null) ? AttributeType.colour : attribute.getAttributeType();
		EventSourceComponent c = cb.colourPicker(null,
													dataWidgetVar,
													colour,
													containingDisabledCondition(),
													title,
													requiredMessage,
													CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, attributeType));
		if (c == null) {
			throw new IllegalStateException("The component builder produced no colourPicker component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						colour.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						colour.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Completes colour-picker rendering for bound columns.
	 *
	 * @param colour colour-picker metadata
	 */
	@Override
	public void renderedBoundColumnColourPicker(@Nonnull ColourPicker colour) {
		renderedFormColourPicker(colour);
	}

	/**
	 * Completes colour-picker rendering for forms.
	 *
	 * @param colour colour-picker metadata
	 */
	@Override
	public void renderedFormColourPicker(@Nonnull ColourPicker colour) {
		eventSource = null;
	}

	/**
	 * Renders a combo within a bound column.
	 *
	 * @param combo combo metadata
	 */
	@Override
	public void renderBoundColumnCombo(@Nonnull Combo combo) {
		renderCombo(0, combo);
	}

	/**
	 * Renders a combo within a form.
	 *
	 * @param combo combo metadata
	 */
	@Override
	public void renderFormCombo(@Nonnull Combo combo) {
		renderCombo(getCurrentWidgetColspan(), combo);
	}

	/**
	 * Renders a combo in the active context.
	 *
	 * @param formColspan form colspan
	 * @param combo combo metadata
	 */
	private void renderCombo(int formColspan, @Nonnull Combo combo) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.combo(null,
											dataWidgetVar,
											combo,
											containingDisabledCondition(),
											title,
											requiredMessage);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no combo component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						combo.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						combo.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Completes combo rendering for bound columns.
	 *
	 * @param combo combo metadata
	 */
	@Override
	public void renderedBoundColumnCombo(@Nonnull Combo combo) {
		renderedFormCombo(combo);
	}

	/**
	 * Completes combo rendering for forms.
	 *
	 * @param combo combo metadata
	 */
	@Override
	public void renderedFormCombo(@Nonnull Combo combo) {
		eventSource = null;
	}

	/**
	 * Renders content within a bound column.
	 *
	 * @param content content metadata; must not be {@code null}
	 */
	@Override
	public void renderBoundColumnContent(@Nonnull ContentUpload content) {
		renderContent(0, content, false);
	}

	/**
	 * Renders content within a container column.
	 *
	 * @param content content metadata; must not be {@code null}
	 */
	@Override
	public void renderContainerColumnContent(@Nonnull ContentUpload content) {
		renderContent(0, content, false);
	}

	/**
	 * Renders content within a form.
	 *
	 * @param content content metadata; must not be {@code null}
	 */
	@Override
	public void renderFormContent(@Nonnull ContentUpload content) {
		renderContent(getCurrentWidgetColspan(), content, true);
	}

	/**
	 * Renders content in the active context.
	 *
	 * @param formColspan form colspan
	 * @param content content metadata; must not be {@code null}
	 * @param formContext whether this is rendering into a form
	 */
	private void renderContent(int formColspan, @Nonnull ContentUpload content, boolean formContext) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType attributeType = (attribute == null) ? AttributeType.content : attribute.getAttributeType();
		boolean imageUpload = AttributeType.image.equals(attributeType) ||
								ContentDisplay.image.equals(content.getResolvedDisplay());
		UIComponent c = cb.content(null,
									dataWidgetVar,
									content,
									containingDisabledCondition(),
									title,
									requiredMessage,
									CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, attributeType),
									formContext,
									imageUpload);
		addComponent(title,
						formColspan,
						requiredMessage,
						content.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c,
						content.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders a content-signature input within a form.
	 *
	 * @param signature content-signature metadata
	 */
	@Override
	public void renderFormContentSignature(@Nonnull ContentSignature signature) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		UIComponent c = lb.contentSignatureLayout(null, signature);
		if (c == null) {
			throw new IllegalStateException("The layout builder produced no contentSignatureLayout component");
		}
		addComponent(title,
						getCurrentWidgetColspan(),
						requiredMessage,
						signature.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c,
						signature.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
		cb.addContentSignature(null,
								c,
								signature,
								containingDisabledCondition(),
								title,
								requiredMessage);
	}

	/**
	 * Renders HTML input within a bound column.
	 *
	 * @param html HTML metadata
	 */
	@Override
	public void renderBoundColumnHTML(@Nonnull HTML html) {
		renderHTML(0, html);
	}

	/**
	 * Renders HTML input within a form.
	 *
	 * @param html HTML metadata
	 */
	@Override
	public void renderFormHTML(@Nonnull HTML html) {
		renderHTML(getCurrentWidgetColspan(), html);
	}

	/**
	 * Renders HTML input in the active context.
	 *
	 * @param formColspan form colspan
	 * @param html HTML metadata
	 */
	private void renderHTML(int formColspan, @Nonnull HTML html) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		UIComponent c = cb.html(null,
									dataWidgetVar,
									html,
									containingDisabledCondition(),
									title,
									requiredMessage);
		addComponent(title,
						formColspan,
						requiredMessage,
						html.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c,
						html.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Renders list-membership control.
	 *
	 * <p>Side effects: creates a pick-list component, passes raw caption metadata,
	 * nullable escape flags and whether the membership's collection is ordered to the
	 * component builder, and adds the pick-list to the current container.
	 *
	 * @param candidatesHeading raw candidates heading
	 * @param membersHeading raw members heading
	 * @param membership list-membership metadata
	 */
	@Override
	public void renderListMembership(@Nullable String candidatesHeading, @Nullable String membersHeading, @Nonnull ListMembership membership) {
		// Determine if the membership's collection is ordered, as for a data grid
		boolean ordered = false;
		TargetMetaData target = getCurrentTarget();
		if ((target != null) && (target.getAttribute() instanceof Collection collection)) {
			ordered = Boolean.TRUE.equals(collection.getOrdered());
		}
		EventSourceComponent c = cb.listMembership(null,
													EscapableText.of(candidatesHeading, shouldEscape(membership.getEscapeCandidatesHeading())),
													EscapableText.of(membersHeading, shouldEscape(membership.getEscapeMembersHeading())),
													membership,
													ordered);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no listMembership component");
		}
		eventSource = c.getEventSource();
		Integer pixelWidth = membership.getPixelWidth();
		addToContainer(c.getComponent(),
						pixelWidth,
						null,
						null,
						null,
						null,
						null,
						null,
						membership.getInvisibleCondition());
	}

	/**
	 * Completes list-membership rendering.
	 *
	 * @param candidatesHeading candidates heading
	 * @param membersHeading members heading
	 * @param membership list-membership metadata
	 */
	@Override
	public void renderedListMembership(@Nullable String candidatesHeading, @Nullable String membersHeading, @Nonnull ListMembership membership) {
		addedToContainer();
		eventSource = null;
	}

	/**
	 * Renders comparison widget.
	 *
	 * @param comparison comparison metadata
	 */
	@Override
	public void renderComparison(@Nonnull Comparison comparison) {
		UIComponent c = cb.label(null, "comparison"); // TODO comparison
		addToContainer(c,
						comparison.getPixelWidth(),
						comparison.getResponsiveWidth(),
						comparison.getPercentageWidth(),
						comparison.getSm(),
						comparison.getMd(),
						comparison.getLg(),
						comparison.getXl(),
						comparison.getInvisibleCondition());
		addedToContainer();
	}

	/**
	 * Renders lookup-description input within a bound column.
	 *
	 * @param query lookup query definition
	 * @param canCreate whether create is permitted
	 * @param canUpdate whether update is permitted
	 * @param descriptionBinding description binding
	 * @param lookup lookup metadata
	 */
	@Override
	public void renderBoundColumnLookupDescription(@Nullable MetaDataQueryDefinition query,
													boolean canCreate,
													boolean canUpdate,
													@Nonnull String descriptionBinding,
													@Nonnull LookupDescription lookup) {
		renderLookupDescription(query, 0, descriptionBinding, lookup);
	}

	/**
	 * Renders lookup-description input within a form.
	 *
	 * @param query lookup query definition
	 * @param canCreate whether create is permitted
	 * @param canUpdate whether update is permitted
	 * @param descriptionBinding description binding
	 * @param lookup lookup metadata
	 */
	@Override
	public void renderFormLookupDescription(@Nullable MetaDataQueryDefinition query,
												boolean canCreate,
												boolean canUpdate,
												@Nonnull String descriptionBinding,
												@Nonnull LookupDescription lookup) {
		renderLookupDescription(query, getCurrentWidgetColspan(), descriptionBinding, lookup);
	}

	// No zoom in or create in PF lookup descriptions
	/**
	 * Renders lookup-description input in the active context.
	 *
	 * @param query lookup query definition
	 * @param formColspan form colspan
	 * @param descriptionBinding description binding
	 * @param lookup lookup metadata
	 */
	public void renderLookupDescription(@Nullable MetaDataQueryDefinition query,
											int formColspan,
											@Nonnull String descriptionBinding,
											@Nonnull LookupDescription lookup) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType attributeType = (attribute == null) ? AttributeType.association : attribute.getAttributeType();
		EventSourceComponent c = cb.lookupDescription(null,
														dataWidgetVar,
														lookup,
														containingDisabledCondition(),
														title,
														requiredMessage,
														CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, attributeType),
														descriptionBinding,
														query,
														document);

		if (c == null) {
			throw new IllegalStateException("The component builder produced no lookupDescription component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						lookup.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						lookup.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	/**
	 * Completes lookup-description rendering for bound columns.
	 */
	@Override
	public void renderedBoundColumnLookupDescription(@Nullable MetaDataQueryDefinition query,
														boolean canCreate,
														boolean canUpdate,
														@Nonnull String descriptionBinding,
														@Nonnull LookupDescription lookup) {
		renderedFormLookupDescription(query, canCreate, canUpdate, descriptionBinding, lookup);
	}

	/**
	 * Completes lookup-description rendering for forms.
	 */
	@Override
	public void renderedFormLookupDescription(@Nullable MetaDataQueryDefinition query,
												boolean canCreate,
												boolean canUpdate,
												@Nonnull String descriptionBinding,
												@Nonnull LookupDescription lookup) {
		eventSource = null;
	}

	@Override
	public void renderBoundColumnPassword(@Nonnull Password password) {
		renderPassword(0, password);
	}

	@Override
	public void renderFormPassword(@Nonnull Password password) {
		renderPassword(getCurrentWidgetColspan(), password);
	}

	private void renderPassword(int formColspan, @Nonnull Password password) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType attributeType = (attribute == null) ? AttributeType.text : attribute.getAttributeType();
		EventSourceComponent c = cb.password(null,
												dataWidgetVar,
												password,
												containingDisabledCondition(),
												title,
												requiredMessage,
												(attribute != null) ?
													CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, attributeType) :
													null);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no password component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						password.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						password.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedBoundColumnPassword(@Nonnull Password password) {
		renderedFormPassword(password);
	}

	@Override
	public void renderedFormPassword(@Nonnull Password password) {
		eventSource = null;
	}

	@Override
	public void renderBoundColumnRadio(@Nonnull Radio radio) {
		renderRadio(0, radio);
	}

	@Override
	public void renderFormRadio(@Nonnull Radio radio) {
		renderRadio(getCurrentWidgetColspan(), radio);
	}

	private void renderRadio(int formColspan, @Nonnull Radio radio) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.radio(null,
											dataWidgetVar,
											radio,
											containingDisabledCondition(),
											title,
											requiredMessage);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no radio component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						radio.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						radio.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedBoundColumnRadio(@Nonnull Radio radio) {
		renderedFormRadio(radio);
	}

	@Override
	public void renderedFormRadio(@Nonnull Radio radio) {
		eventSource = null;
	}

	@Override
	public void renderBoundColumnRichText(@Nonnull RichText text) {
		renderRichText(0, text);
	}

	@Override
	public void renderFormRichText(@Nonnull RichText text) {
		renderRichText(getCurrentWidgetColspan(), text);
	}

	private void renderRichText(int formColspan, @Nonnull RichText text) {
		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.richText(null,
												dataWidgetVar,
												text,
												containingDisabledCondition(),
												title,
												requiredMessage);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no richText component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						text.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						text.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedBoundColumnRichText(@Nonnull RichText text) {
		renderedFormRichText(text);
	}

	@Override
	public void renderedFormRichText(@Nonnull RichText text) {
		eventSource = null;
	}

	@Override
	public void renderBoundColumnSlider(@Nonnull Slider slider) {
		renderSlider(0, slider);
	}

	@Override
	public void renderFormSlider(@Nonnull Slider slider) {
		renderSlider(getCurrentWidgetColspan(), slider);
	}

	private void renderSlider(int formColspan, @Nonnull Slider slider) {
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType type = (attribute == null) ? AttributeType.text : attribute.getAttributeType();
		Converter<?> converter = null;
		if (attribute instanceof ConvertibleField convertible) {
			converter = convertible.getConverter();
		}

		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.slider(null,
												dataWidgetVar,
												slider,
												containingDisabledCondition(),
												title,
												requiredMessage,
												convertConverter(converter, type));
		if (c == null) {
			throw new IllegalStateException("The component builder produced no slider component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						slider.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						slider.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedBoundColumnSlider(@Nonnull Slider slider) {
		renderedFormSlider(slider);
	}

	@Override
	public void renderedFormSlider(@Nonnull Slider slider) {
		eventSource = null;
	}

	@Override
	public void renderBoundColumnSpinner(@Nonnull Spinner spinner) {
		renderSpinner(0, spinner);
	}

	@Override
	public void renderFormSpinner(@Nonnull Spinner spinner) {
		renderSpinner(getCurrentWidgetColspan(), spinner);
	}

	private void renderSpinner(int formColspan, @Nonnull Spinner spinner) {
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType attributeType = (attribute == null) ? AttributeType.text : attribute.getAttributeType();
		Converter<?> converter = null;
		if (attribute instanceof ConvertibleField convertibleField) {
			converter = convertibleField.getConverter();
		}

		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.spinner(null,
												dataWidgetVar,
												spinner,
												containingDisabledCondition(),
												title,
												requiredMessage,
												CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, attributeType),
												convertConverter(converter, attributeType));
		if (c == null) {
			throw new IllegalStateException("The component builder produced no spinner component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						spinner.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						spinner.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedBoundColumnSpinner(@Nonnull Spinner spinner) {
		renderedFormSpinner(spinner);
	}

	@Override
	public void renderedFormSpinner(@Nonnull Spinner spinner) {
		eventSource = null;
	}

	@Override
	public void renderBoundColumnTextArea(@Nonnull TextArea text) {
		renderTextArea(0, text);
	}

	@Override
	public void renderFormTextArea(@Nonnull TextArea text) {
		renderTextArea(getCurrentWidgetColspan(), text);
	}

	private void renderTextArea(int formColspan, @Nonnull TextArea text) {
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType attributeType = (attribute == null) ? AttributeType.text : attribute.getAttributeType();
		Integer length = null;
		if (attribute instanceof LengthField lengthField) {
			length = Integer.valueOf(lengthField.getLength());
		}

		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.textArea(null,
												dataWidgetVar,
												text,
												containingDisabledCondition(),
												title,
												requiredMessage,
												CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, attributeType),
												length);
		if (c == null) {
			throw new IllegalStateException("The component builder produced no textArea component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						text.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						text.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedBoundColumnTextArea(@Nonnull TextArea text) {
		renderedFormTextArea(text);
	}

	@Override
	public void renderedFormTextArea(@Nonnull TextArea text) {
		eventSource = null;
	}

	@Override
	public void renderBoundColumnTextField(@Nonnull TextField text) {
		renderTextField(0, text);
	}

	@Override
	public void renderFormTextField(@Nonnull TextField text) {
		renderTextField(getCurrentWidgetColspan(), text);
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	private void renderTextField(int formColspan, @Nonnull TextField text) {
		TargetMetaData target = getCurrentTarget();
		Attribute attribute = (target == null) ? null : target.getAttribute();
		AttributeType attributeType = (attribute == null) ? AttributeType.text : attribute.getAttributeType();
		TextFormat textFormat = (attribute instanceof Text textAttribute) ? textAttribute.getFormat() : null;
		Format<?> format = (textFormat == null) ? null : textFormat.getFormat();
		Integer length = null;
		if (attribute instanceof LengthField lengthField) {
			length = Integer.valueOf(lengthField.getLength());
		}
		Converter<?> converter = null;
		if (attribute instanceof ConvertibleField convertibleField) {
			converter = convertibleField.getConverter();
		}
		if (AttributeType.date.equals(attributeType)) {
			if (converter == null) {
				converter = customer.getDefaultDateConverter();
			}
		}
		else if (AttributeType.dateTime.equals(attributeType)) {
			if (converter == null) {
				converter = customer.getDefaultDateTimeConverter();
			}
		}
		else if (AttributeType.timestamp.equals(attributeType)) {
			if (converter == null) {
				converter = customer.getDefaultTimestampConverter();
			}
		}
		else if (AttributeType.time.equals(attributeType)) {
			if (converter == null) {
				converter = customer.getDefaultTimeConverter();
			}
		}

		String title = getCurrentWidgetLabel();
		String requiredMessage = getPrimeFacesRequiredMessage();
		EventSourceComponent c = cb.text(null,
											dataWidgetVar,
											text,
											containingDisabledCondition(),
											title,
											requiredMessage,
											CORE.getCustomisations().determineDefaultWidgetTextAlignment(currentUxUi, attributeType),
											length,
											converter,
											format,
											convertConverter(converter, attributeType));
		if (c == null) {
			throw new IllegalStateException("The component builder produced no text component");
		}
		eventSource = c.getEventSource();
		addComponent(title,
						formColspan,
						requiredMessage,
						text.getInvisibleCondition(),
						getCurrentWidgetHelp(),
						c.getComponent(),
						text.getPixelWidth(),
						null,
						null,
						null,
						null,
						null,
						null);
	}

	@Override
	public void renderedBoundColumnTextField(@Nonnull TextField text) {
		renderedFormTextField(text);
	}

	@Override
	public void renderedFormTextField(@Nonnull TextField text) {
		eventSource = null;
	}

	/**
	 * Converts a Skyve converter to an equivalent JSF converter.
	 *
	 * @param converter Skyve converter instance
	 * @param type attribute type used for default converter selection
	 * @return matching JSF converter, or {@code null}
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static @Nullable jakarta.faces.convert.Converter<?> convertConverter(@Nullable Converter<?> converter, @Nonnull AttributeType type) {
		jakarta.faces.convert.Converter<?> result = null;
		if (converter != null) {
			// Date
			if (converter instanceof org.skyve.domain.types.converters.date.DD_MM_YYYY) {
				result = new DD_MM_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.date.DD_MMM_YYYY) {
				result = new DD_MMM_YYYY();
			}
			else if (converter instanceof MM_DD_YYYY) {
				result = new org.skyve.impl.web.faces.converters.date.MM_DD_YYYY();
			}
			else if (converter instanceof MMM_DD_YYYY) {
				result = new org.skyve.impl.web.faces.converters.date.MMM_DD_YYYY();
			}
			else if (converter instanceof YYYY_MM_DD) {
				result = new org.skyve.impl.web.faces.converters.date.YYYY_MM_DD();
			}
			// Date/Time
			else if (converter instanceof org.skyve.domain.types.converters.datetime.DD_MM_YYYY_HH_MI) {
				result = new DD_MM_YYYY_HH_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.DD_MM_YYYY_HH24_MI) {
				result = new DD_MM_YYYY_HH24_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.DD_MM_YYYY) {
				result = new org.skyve.impl.web.faces.converters.datetime.DD_MM_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.DD_MMM_YYYY_HH_MI) {
				result = new DD_MMM_YYYY_HH_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.DD_MMM_YYYY_HH24_MI) {
				result = new DD_MMM_YYYY_HH24_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.DD_MMM_YYYY) {
				result = new org.skyve.impl.web.faces.converters.datetime.DD_MMM_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.MM_DD_YYYY_HH_MI) {
				result = new MM_DD_YYYY_HH_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.MM_DD_YYYY_HH24_MI) {
				result = new MM_DD_YYYY_HH24_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.MM_DD_YYYY) {
				result = new org.skyve.impl.web.faces.converters.datetime.MM_DD_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.MMM_DD_YYYY_HH_MI) {
				result = new MMM_DD_YYYY_HH_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.MMM_DD_YYYY_HH24_MI) {
				result = new MMM_DD_YYYY_HH24_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.MMM_DD_YYYY) {
				result = new org.skyve.impl.web.faces.converters.datetime.MMM_DD_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.YYYY_MM_DD_HH_MI) {
				result = new YYYY_MM_DD_HH_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.YYYY_MM_DD_HH24_MI) {
				result = new YYYY_MM_DD_HH24_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.datetime.YYYY_MM_DD) {
				result = new org.skyve.impl.web.faces.converters.datetime.YYYY_MM_DD();
			}
			// Currency
			else if (converter instanceof org.skyve.domain.types.converters.decimal.currency.Decimal10DollarsAndCents) {
				result = new Decimal10DollarsAndCents();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.currency.Decimal2DollarsAndCents) {
				result = new Decimal2DollarsAndCents();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.currency.Decimal2DollarsAndCentsAbsolute) {
				result = new Decimal2DollarsAndCentsAbsolute();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.currency.Decimal5DollarsAndCents) {
				result = new Decimal5DollarsAndCents();
			}
			// Decimal
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal10Converter) {
				result = new Decimal10Converter();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal10Integer) {
				result = new Decimal10Integer();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal10IntegerPercentage) {
				result = new Decimal10IntegerPercentage();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal10OneDecimalPlace) {
				result = new Decimal10OneDecimalPlace();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal10TwoDecimalPlaces) {
				result = new Decimal10TwoDecimalPlaces();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal10TwoDecimalPlacesPercentage) {
				result = new Decimal10TwoDecimalPlacesPercentage();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal2Converter) {
				result = new Decimal2Converter();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal2Integer) {
				result = new Decimal2Integer();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal2IntegerPercentage) {
				result = new Decimal2IntegerPercentage();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal2OneDecimalPlace) {
				result = new Decimal2OneDecimalPlace();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal5Converter) {
				result = new Decimal5Converter();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal5Integer) {
				result = new Decimal5Integer();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal5IntegerPercentage) {
				result = new Decimal5IntegerPercentage();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal5OneDecimalPlace) {
				result = new Decimal5OneDecimalPlace();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal5TimeDuration) {
				result = new Decimal5TimeDuration();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal5TwoDecimalPlaces) {
				result = new Decimal5TwoDecimalPlaces();
			}
			else if (converter instanceof org.skyve.domain.types.converters.decimal.Decimal5TwoDecimalPlacesPercentage) {
				result = new Decimal5TwoDecimalPlacesPercentage();
			}
			// No Faces DynamicEnumerationConverter
			// Geometry
			else if (converter instanceof org.skyve.domain.types.converters.geometry.GeometryConverter) {
				result = new GeometryConverter();
			}
			// Integer
			else if (converter instanceof org.skyve.domain.types.converters.integer.IntegerConverter) {
				result = new IntegerConverter();
			}
			else if (converter instanceof org.skyve.domain.types.converters.integer.IntegerSeparator) {
				result = new IntegerSeparator();
			}
			else if (converter instanceof org.skyve.domain.types.converters.integer.LongIntegerConverter) {
				result = new LongIntegerConverter();
			}
			else if (converter instanceof org.skyve.domain.types.converters.integer.LongIntegerSeparator) {
				result = new LongIntegerSeparator();
			}
			else if (converter instanceof org.skyve.domain.types.converters.integer.SimplePercentage) {
				result = new SimplePercentage();
			}
			// No corresponding Skyve lang converters for Boolean and String as these coercions are implicit
			// No select converters required as these are faces specific - no Skyve converters for these
			// Time
			else if (converter instanceof org.skyve.domain.types.converters.time.HH_MI_SS) {
				result = new HH_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.time.HH_MI) {
				result = new HH_MI();
			}
			else if (converter instanceof org.skyve.domain.types.converters.time.HH24_MI_SS) {
				result = new HH24_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.time.HH24_MI) {
				result = new HH24_MI();
			}
			// Timestamp
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.DD_MM_YYYY_HH_MI_SS) {
				result = new DD_MM_YYYY_HH_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.DD_MM_YYYY_HH24_MI_SS) {
				result = new DD_MM_YYYY_HH24_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.DD_MM_YYYY) {
				result = new org.skyve.impl.web.faces.converters.timestamp.DD_MM_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.DD_MMM_YYYY_HH_MI_SS) {
				result = new DD_MMM_YYYY_HH_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.DD_MMM_YYYY_HH24_MI_SS) {
				result = new DD_MMM_YYYY_HH24_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.DD_MMM_YYYY) {
				result = new org.skyve.impl.web.faces.converters.timestamp.DD_MMM_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.MM_DD_YYYY_HH_MI_SS) {
				result = new MM_DD_YYYY_HH_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.MM_DD_YYYY_HH24_MI_SS) {
				result = new MM_DD_YYYY_HH24_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.MM_DD_YYYY) {
				result = new org.skyve.impl.web.faces.converters.timestamp.MM_DD_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.MMM_DD_YYYY_HH_MI_SS) {
				result = new MMM_DD_YYYY_HH_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.MMM_DD_YYYY_HH24_MI_SS) {
				result = new MMM_DD_YYYY_HH24_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.MMM_DD_YYYY) {
				result = new org.skyve.impl.web.faces.converters.timestamp.MMM_DD_YYYY();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.YYYY_MM_DD_HH_MI_SS) {
				result = new org.skyve.impl.web.faces.converters.timestamp.YYYY_MM_DD_HH_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.YYYY_MM_DD_HH24_MI_SS) {
				result = new org.skyve.impl.web.faces.converters.timestamp.YYYY_MM_DD_HH24_MI_SS();
			}
			else if (converter instanceof org.skyve.domain.types.converters.timestamp.YYYY_MM_DD) {
				result = new org.skyve.impl.web.faces.converters.timestamp.YYYY_MM_DD();
			}
			else {
				throw new IllegalArgumentException(converter + " cannot be converted to a faces converter");
			}
		}
		else {
			// Set default faces numeric converters if none is set
			if (AttributeType.decimal2.equals(type)) {
				result = new Decimal2Converter();
			}
			else if (AttributeType.decimal5.equals(type)) {
				result = new Decimal5Converter();
			}
			else if (AttributeType.decimal10.equals(type)) {
				result = new Decimal10Converter();
			}
			else if (AttributeType.integer.equals(type)) {
				result = new IntegerConverter();
			}
			else if (AttributeType.longInteger.equals(type)) {
				result = new LongIntegerConverter();
			}
		}

		return result;
	}

	/**
	 * Renders inject metadata within a form.
	 *
	 * @param inject inject metadata
	 */
	@Override
	public void renderFormInject(@Nonnull Inject inject) {
		// do nothing - this is for web 2 ux uis only
	}

	/**
	 * Renders an inject widget outside form context.
	 *
	 * @param inject inject metadata
	 */
	@Override
	public void renderInject(@Nonnull Inject inject) {
		// do nothing - this is for web 2 ux uis only
	}

	/**
	 * Adds a component to the current container.
	 *
	 * @param component component to add
	 * @param pixelWidth optional fixed width
	 * @param responsiveWidth optional responsive width
	 * @param percentageWidth optional percentage width
	 * @param sm optional small breakpoint width
	 * @param md optional medium breakpoint width
	 * @param lg optional large breakpoint width
	 * @param xl optional extra-large breakpoint width
	 * @param invisibleCondition invisible-condition expression
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private void addToContainer(@Nullable UIComponent component,
									@Nullable Integer pixelWidth,
									@Nullable Integer responsiveWidth,
									@Nullable Integer percentageWidth,
									@Nullable Integer sm,
									@Nullable Integer md,
									@Nullable Integer lg,
									@Nullable Integer xl,
									@Nullable String invisibleCondition) {
		Deque<Container> currentContainers = getCurrentContainers();
		if (currentContainers.isEmpty()) {
			throw new IllegalStateException("Trying to add to a container but there is nothing in the stack of currentContainers!!");
		}
		Container currentContainer = currentContainers.peek();

		current = lb.addToContainer(null,
										currentContainer,
										current,
										component,
										pixelWidth,
										responsiveWidth,
										percentageWidth,
										sm,
										md,
										lg,
										xl,
										invisibleCondition);
	}

	/**
	 * Completes container insertion for the current component.
	 */
	private void addedToContainer() {
		Deque<Container> currentContainers = getCurrentContainers();
		if (currentContainers.isEmpty()) {
			throw new IllegalStateException("Trying to complete the add to a container but there is nothing in the stack of currentContainers!!");
		}
		Container currentContainer = currentContainers.peek();
		current = lb.addedToContainer(null, currentContainer, current);
	}
	
	/**
	 * Adds a component to the current container, wrapping it in a border when required.
	 *
	 * @param component component to add
	 * @param border whether border rendering is requested
	 * @param borderTitle border title
	 * @param size relative-size metadata
	 * @param invisibleCondition invisible-condition expression
	 * @param collapsible optional collapsible metadata
	 * @param thisWidgetId optional widget id for fragment rendering
	 */
	private void addToContainerWithPotentialBorder(@Nullable UIComponent component,
													@Nullable Boolean border,
													@Nullable String borderTitle,
													@Nonnull RelativeSize size,
													@Nullable String invisibleCondition,
													@Nullable Collapsible collapsible,
													@Nullable String thisWidgetId) {
		boolean bordered = (collapsible != null) || Boolean.TRUE.equals(border);
		
		validateCollapsible(collapsible, borderTitle);
		// Cater for a border if this thing has a border
		if (bordered) {
			cb.setCurrentInputTitleEscape(resolveBorderTitleEscape(size));
			UIComponent borderComponent;
			try {
				borderComponent = cb.border(null, borderTitle, invisibleCondition, size.getPixelWidth(), collapsible);
			}
			finally {
				cb.setCurrentInputTitleEscape(true);
			}
			addToContainer(borderComponent,
							size.getPixelWidth(),
							size.getResponsiveWidth(),
							size.getPercentageWidth(),
							size.getSm(),
							size.getMd(),
							size.getLg(),
							size.getXl(),
							invisibleCondition);
	
			lb.addBorderLayout(borderComponent, component);
	
			// start rendering if appropriate
			if ((widgetId != null) && (widgetId.equals(thisWidgetId))) {
				fragment = borderComponent;
			}
		}
		else {
			addToContainer(component,
							size.getPixelWidth(),
							size.getResponsiveWidth(),
							size.getPercentageWidth(),
							size.getSm(),
							size.getMd(),
							size.getLg(),
							size.getXl(),
							invisibleCondition);
	
			// start rendering if appropriate
			if ((widgetId != null) && (widgetId.equals(thisWidgetId))) {
				fragment = component;
			}
		}
		
		current = component;
	}

	/**
	 * Completes container insertion for a potentially bordered component.
	 *
	 * @param border whether border rendering was requested
	 * @param collapsible optional collapsible metadata
	 * @param thisWidgetId optional widget id for fragment rendering
	 */
	private void addedToContainerWithPotentialBorder(@Nullable Boolean border, @Nullable Collapsible collapsible, @Nullable String thisWidgetId) {
		// Cater for border, if one was added
		if ((collapsible != null) || Boolean.TRUE.equals(border)) {
			current = lb.addedBorderLayout(null, current);
		}
		addedToContainer();

		// stop rendering if appropriate
		if ((widgetId != null) && (widgetId.equals(thisWidgetId))) {
			moveFragmentToFacesView();
			fragment = null;
		}
	}

	private void moveFragmentToFacesView() {
		if (fragment == null) {
			return;
		}

		UIComponent parent = fragment.getParent();
		if (parent != null) {
			parent.getChildren().remove(fragment);
		}
		else if (current != null) {
			current.getChildren().remove(fragment);
		}

		fragment.setParent(null);
		facesView.getChildren().add(fragment);
	}
	
	/**
	 * Visits a server-side event action declaration.
	 *
	 * @param action owning action
	 * @param server server-side event action metadata
	 */
	@Override
	public void visitServerSideActionEventAction(@Nonnull Action action, @Nonnull ServerSideActionEventAction server) {
		// event actions are handled when visiting the action handlers
	}

	/**
	 * Renders a custom action entry in the action panel.
	 *
	 * @param name action name
	 * @param label action label
	 * @param iconUrl icon URL
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param confirmationText confirmation text
	 * @param action action metadata
	 */
	@Override
	public void renderCustomAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
		if (! Boolean.FALSE.equals(action.getInActionPanel())) {
			if (toolbarLayouts != null) {
				for (UIComponent toolbarLayout : toolbarLayouts) {
					toolbarLayout.getChildren().add(cb.action(null,
																dataWidgetBinding,
																dataWidgetVar,
																label,
																iconStyleClass,
																toolTip,
																confirmationText,
																null,
																action));
				}
			}
		}
	}

	/**
	 * Renders an add action entry.
	 */
	@Override
	public void renderAddAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
//		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Add);
	}

	/**
	 * Renders a remove action entry.
	 */
	@Override
	public void renderRemoveAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action,
									boolean canDelete) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Remove, canDelete);
	}

	/**
	 * Renders a zoom-out action entry.
	 */
	@Override
	public void renderZoomOutAction(@Nullable String name,
										@Nullable String label,
										@Nullable String iconUrl,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.ZoomOut, false);
	}

	/**
	 * Renders a navigate action entry.
	 */
	@Override
	public void renderNavigateAction(@Nullable String name,
										@Nullable String label,
										@Nullable String iconUrl,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull ActionImpl action) {
//		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Navigate, false);
	}

	/**
	 * Renders an OK action entry.
	 */
	@Override
	public void renderOKAction(@Nullable String name,
								@Nullable String label,
								@Nullable String iconUrl,
								@Nullable String iconStyleClass,
								@Nullable String toolTip,
								@Nullable String confirmationText,
								@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.OK, false);
	}

	/**
	 * Renders a save action entry.
	 */
	@Override
	public void renderSaveAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Save, false);
	}

	/**
	 * Renders a cancel action entry.
	 */
	@Override
	public void renderCancelAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Cancel, false);
	}

	/**
	 * Renders a delete action entry.
	 */
	@Override
	public void renderDeleteAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Delete, false);
	}

	/**
	 * Renders the report action as an implicit report button.
	 *
	 * @param name the action name
	 * @param label the action label
	 * @param iconUrl the icon URL
	 * @param iconStyleClass the icon style class
	 * @param toolTip tooltip text
	 * @param confirmationText confirmation text
	 * @param action the action metadata
	 */
	@Override
	public void renderReportAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Report, false);
	}

	/**
	 * Renders a business export action entry.
	 */
	@Override
	public void renderBizExportAction(@Nullable String name,
										@Nullable String label,
										@Nullable String iconUrl,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.BizExport, false);
	}

		/**
		 * Renders a business import action entry.
		 */
	@Override
	public void renderBizImportAction(@Nullable String name,
										@Nullable String label,
										@Nullable String iconUrl,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.BizImport, false);
	}

	/**
	 * Renders a download action entry.
	 */
	@Override
	public void renderDownloadAction(@Nullable String name,
										@Nullable String label,
										@Nullable String iconUrl,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Download, false);
	}

	/**
	 * Renders an upload action entry.
	 */
	@Override
	public void renderUploadAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.Upload, false);
	}

	/**
	 * Renders a new action entry.
	 */
	@Override
	public void renderNewAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
//		processImplicitAction(label, iconStyleClass, toolTip, confirmationText, action, ImplicitActionName.New, false);
	}

	/**
	 * Renders an edit action entry.
	 */
	@Override
	public void renderEditAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
//		processImplicitAction(action, ImplicitActionName.Edit);
	}

	/**
	 * Renders a print action entry.
	 */
	@Override
	public void renderPrintAction(@Nullable String name,
									@Nullable String label,
									@Nullable String iconUrl,
									@Nullable String iconStyleClass,
									@Nullable String toolTip,
									@Nullable String confirmationText,
									@Nonnull ActionImpl action) {
		// TODO implement
	}

	/**
	 * Adds an implicit action entry to each toolbar layout.
	 *
	 * @param label action label
	 * @param iconStyleClass icon style class
	 * @param toolTip tooltip text
	 * @param confirmationText confirmation text
	 * @param action action metadata
	 * @param name implicit action name
	 * @param canDelete whether delete is allowed
	 */
	private void processImplicitAction(@Nullable String label,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull Action action,
										@Nonnull ImplicitActionName name,
										boolean canDelete) {
		if (! Boolean.FALSE.equals(action.getInActionPanel())) {
			if (toolbarLayouts != null) {
				for (UIComponent toolbarLayout : toolbarLayouts) {
					if (ImplicitActionName.Report.equals(name)) {
						toolbarLayout.getChildren().add(cb.report(null, label, iconStyleClass, toolTip, confirmationText, action));
					}
					else if (ImplicitActionName.Download.equals(name)) {
						toolbarLayout.getChildren().add(cb.download(null,
																		dataWidgetBinding,
																		dataWidgetVar,
																		label,
																		iconStyleClass,
																		toolTip,
																		confirmationText,
																		action));
					}
					else if (ImplicitActionName.Upload.equals(name)) {
						toolbarLayout.getChildren().add(cb.upload(null, label, iconStyleClass, toolTip, confirmationText, action));
					}
					else if (ImplicitActionName.Remove.equals(name)) {
						toolbarLayout.getChildren().add(cb.remove(null, label, iconStyleClass, toolTip, confirmationText, action, canDelete));
					}
					else {
						toolbarLayout.getChildren().add(cb.action(null,
																	dataWidgetBinding,
																	dataWidgetVar,
																	label,
																	iconStyleClass,
																	toolTip,
																	confirmationText,
																	name,
																	action));
					}
				}
			}
		}
	}

	/**
	 * Visits an on-changed event handler and wires JSF change AJAX events.
	 */
	@Override
	public void visitOnChangedEventHandler(@Nonnull Changeable changeable, boolean parentVisible, boolean parentEnabled) {
		String binding = changeable.getBinding();
		List<EventAction> changedActions = changeable.getChangedActions();

		if (eventSource instanceof PickList) {
			cb.addAjaxBehavior(eventSource, "transfer", dataWidgetBinding, dataWidgetVar, binding, changedActions);
		}
		else {
			cb.addAjaxBehavior(eventSource, "change", dataWidgetBinding, dataWidgetVar, binding, changedActions);
			// No need to add dateSelect event to datePicker as "changed" fires on the input field when selected
/*
			if (eventSource instanceof DatePicker) {
				cb.addAjaxBehavior(eventSource, "dateSelect", dataWidgetBinding, dataWidgetVar, binding, changedActions);
			}
*/
		}
	}

	/**
	 * Completes visit for an on-changed event handler.
	 */
	@Override
	public void visitedOnChangedEventHandler(@Nonnull Changeable changeable, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	/**
	 * Visits an on-focus event handler and wires JSF focus AJAX events.
	 */
	@Override
	public void visitOnFocusEventHandler(@Nonnull Focusable blurable, boolean parentVisible, boolean parentEnabled) {
		String binding = (blurable instanceof Bound bound) ? bound.getBinding() : null;
		cb.addAjaxBehavior(eventSource, "focus", dataWidgetBinding, dataWidgetVar, binding, blurable.getFocusActions());
	}

	/**
	 * Completes visit for an on-focus event handler.
	 */
	@Override
	public void visitedOnFocusEventHandler(@Nonnull Focusable blurable, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	/**
	 * Visits an on-blur event handler and wires JSF blur AJAX events.
	 */
	@Override
	public void visitOnBlurEventHandler(@Nonnull Focusable blurable, boolean parentVisible, boolean parentEnabled) {
		String binding = (blurable instanceof Bound bound) ? bound.getBinding() : null;
		cb.addAjaxBehavior(eventSource, "blur", dataWidgetBinding, dataWidgetVar, binding, blurable.getBlurActions());
	}

	/**
	 * Completes visit for an on-blur event handler.
	 */
	@Override
	public void visitedOnBlurEventHandler(@Nonnull Focusable blurable, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	/**
	 * Visits on-added handler metadata.
	 */
	@Override
	public void visitOnAddedEventHandler(@Nonnull Addable addable, boolean parentVisible, boolean parentEnabled) {
		// Cannot edit/zoom in on lookup descriptions in these faces views, so ignore the event
		// TODO - need to account for data/list grids in here
	}

	/**
	 * Completes on-added handler visitation.
	 */
	@Override
	public void visitedOnAddedEventHandler(@Nonnull Addable addable, boolean parentVisible, boolean parentEnabled) {
		// Cannot edit/zoom in on lookup descriptions in these faces views, so ignore the event
		// TODO - need to account for data/list grids in here
	}

	/**
	 * Visits on-edited handler metadata.
	 */
	@Override
	public void visitOnEditedEventHandler(@Nonnull Editable editable, boolean parentVisible, boolean parentEnabled) {
		// Cannot edit/zoom in on lookup descriptions in these faces views, so ignore the event
		// TODO - need to account for data/list grids in here
	}

	/**
	 * Completes on-edited handler visitation.
	 */
	@Override
	public void visitedOnEditedEventHandler(@Nonnull Editable editable, boolean parentVisible, boolean parentEnabled) {
		// Cannot edit/zoom in on lookup descriptions in these faces views, so ignore the event
		// TODO - need to account for data/list grids in here
	}

	/**
	 * Visits on-removed handler metadata.
	 */
	@Override
	public void visitOnRemovedEventHandler(@Nonnull Removable removable, boolean parentVisible, boolean parentEnabled) {
		// Cannot edit/zoom in on lookup descriptions in these faces views, so ignore the event
		// TODO - need to account for data/list grids in here
	}

	/**
	 * Completes on-removed handler visitation.
	 */
	@Override
	public void visitedOnRemovedEventHandler(@Nonnull Removable removable, boolean parentVisible, boolean parentEnabled) {
		// Cannot edit/zoom in on lookup descriptions in these faces views, so ignore the event
		// TODO - need to account for data/list grids in here
	}

	/**
	 * Visits on-selected handler metadata.
	 */
	@Override
	public void visitOnSelectedEventHandler(@Nonnull Selectable selectable, boolean parentVisible, boolean parentEnabled) {
		// TODO - need to account for data/list/tree grids in here
	}

	/**
	 * Completes on-selected handler visitation.
	 */
	@Override
	public void visitedOnSelectedEventHandler(@Nonnull Selectable selectable, boolean parentVisible, boolean parentEnabled) {
		// TODO - need to account for data/list/tree grids in here
	}

	/**
	 * Visits on-picked handler metadata for lookup descriptions.
	 */
	@Override
	public void visitOnPickedEventHandler(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		cb.addAjaxBehavior(eventSource, "itemSelect", dataWidgetBinding, dataWidgetVar, lookup.getBinding(),
				lookup.getPickedActions());
	}

	/**
	 * Completes on-picked handler visitation.
	 */
	@Override
	public void visitedOnPickedEventHandler(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	/**
	 * Visits on-cleared handler metadata for lookup descriptions.
	 */
	@Override
	public void visitOnClearedEventHandler(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		cb.addAjaxBehavior(eventSource,
							"clear",
							dataWidgetBinding,
							dataWidgetVar,
							lookup.getBinding(),
							lookup.getClearedActions());
	}

	/**
	 * Completes on-cleared handler visitation.
	 */
	@Override
	public void visitedOnClearedEventHandler(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitRerenderEventAction(@Nonnull RerenderEventAction rerender,
											@Nonnull EventSource source,
											boolean parentVisible,
											boolean parentEnabled) {
		// event actions are handled when visiting the action handlers
	}

	@Override
	public void visitSetDisabledEventAction(@Nonnull SetDisabledEventAction setDisabled,
												boolean parentVisible,
												boolean parentEnabled) {
		// event actions are handled when visiting the action handlers
	}

	@Override
	public void visitSetInvisibleEventAction(@Nonnull SetInvisibleEventAction setInvisible,
												boolean parentVisible,
												boolean parentEnabled) {
		// event actions are handled when visiting the action handlers
	}

	@Override
	public void visitToggleDisabledEventAction(@Nonnull ToggleDisabledEventAction toggleDisabled,
												boolean parentVisible,
												boolean parentEnabled) {
		// event actions are handled when visiting the action handlers
	}

	@Override
	public void visitToggleVisibilityEventAction(@Nonnull ToggleVisibilityEventAction toggleVisibility,
													boolean parentVisible,
													boolean parentEnabled) {
		// event actions are handled when visiting the action handlers
	}

	/**
	 * Visits parameter metadata.
	 */
	@Override
	public void visitParameter(@Nonnull Parameter parameter, boolean parentVisible, boolean parentEnabled) {
		// nothing to see here
	}

	/**
	 * Visits filter-parameter metadata.
	 */
	@Override
	public void visitFilterParameter(@Nonnull FilterParameter parameter, boolean parentVisible, boolean parentEnabled) {
		// nothing to see here
	}

	/**
	 * Validates collapsible metadata.
	 *
	 * @param collapsible collapsible metadata
	 * @param borderTitle border title
	 */
	private static void validateCollapsible(@Nullable Collapsible collapsible, @Nullable String borderTitle) {
		if (collapsible != null && borderTitle == null) {
			throw new MetaDataException("Border title must be defined if the collapsible attribute is present");
		}
	}

	/**
	 * Returns the resolved escape decision paired with a rendered border title.
	 *
	 * @param size metadata object that owns the border title
	 * @return {@code true} to escape at the component boundary; {@code false} to
	 *         allow trusted markup
	 */
	private static boolean resolveBorderTitleEscape(@Nonnull RelativeSize size) {
		if (size instanceof Bordered bordered) {
			return shouldEscape(bordered.getEscapeBorderTitle());
		}
		if (size instanceof AbstractDataWidget widget) {
			return shouldEscape(widget.getEscapeTitle());
		}
		if (size instanceof AbstractListWidget widget) {
			return shouldEscape(widget.getEscapeTitle());
		}
		return true;
	}

	/**
	 * Begins sidebar rendering.
	 *
	 * @param sidebar sidebar metadata
	 */
	@Override
	public void renderSidebar(@Nonnull Sidebar sidebar) {
		facesSidebar = lb.sidebarLayout(null, sidebar, createView);
		
		// start rendering if appropriate
		if ((widgetId != null) && (widgetId.equals(sidebar.getWidgetId()))) {
			fragment = facesSidebar;
		}
		
		current = facesSidebar.getChildren().get(0);
		
		if ((widgetId == null) || (fragment != null)) {
			scripts.add(cb.sidebarScript(null, sidebar, createView, facesSidebar.getId()));
		}
	}

	/**
	 * Completes sidebar rendering.
	 *
	 * @param sidebar sidebar metadata
	 */
	@Override
	public void renderedSidebar(@Nonnull Sidebar sidebar) {
		// stop rendering if appropriate
		if ((widgetId != null) && (widgetId.equals(sidebar.getWidgetId()))) {
			// no need to de-parent the sidebar as it was never added as a child
			facesView.getChildren().add(fragment);
			fragment = null;
		}				
	}
}
