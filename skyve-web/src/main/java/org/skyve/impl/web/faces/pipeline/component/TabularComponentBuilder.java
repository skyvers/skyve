package org.skyve.impl.web.faces.pipeline.component;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.function.Consumer;

import org.primefaces.behavior.ajax.AjaxBehavior;
import org.primefaces.behavior.ajax.AjaxBehaviorListenerImpl;
import org.primefaces.component.accordionpanel.AccordionPanel;
import org.primefaces.component.autocomplete.AutoComplete;
import org.primefaces.component.barchart.BarChart;
import org.primefaces.component.button.Button;
import org.primefaces.component.colorpicker.ColorPicker;
import org.primefaces.component.column.Column;
import org.primefaces.component.commandbutton.CommandButton;
import org.primefaces.component.commandlink.CommandLink;
import org.primefaces.component.contextmenu.ContextMenu;
import org.primefaces.component.datalist.DataList;
import org.primefaces.component.datatable.DataTable;
import org.primefaces.component.datepicker.DatePicker;
import org.primefaces.component.dialog.Dialog;
import org.primefaces.component.donutchart.DonutChart;
import org.primefaces.component.graphicimage.GraphicImage;
import org.primefaces.component.inputmask.InputMask;
import org.primefaces.component.inputtext.InputText;
import org.primefaces.component.inputtextarea.InputTextarea;
import org.primefaces.component.linechart.LineChart;
import org.primefaces.component.menubutton.MenuButton;
import org.primefaces.component.menuitem.UIMenuItem;
import org.primefaces.component.message.Message;
import org.primefaces.component.outputlabel.OutputLabel;
import org.primefaces.component.overlaypanel.OverlayPanel;
import org.primefaces.component.panel.Panel;
import org.primefaces.component.password.Password;
import org.primefaces.component.picklist.PickList;
import org.primefaces.component.piechart.PieChart;
import org.primefaces.component.polarareachart.PolarAreaChart;
import org.primefaces.component.radarchart.RadarChart;
import org.primefaces.component.remotecommand.RemoteCommand;
import org.primefaces.component.selectbooleancheckbox.SelectBooleanCheckbox;
import org.primefaces.component.selectonemenu.SelectOneMenu;
import org.primefaces.component.selectoneradio.SelectOneRadio;
import org.primefaces.component.signature.Signature;
import org.primefaces.component.slider.Slider;
import org.primefaces.component.spacer.Spacer;
import org.primefaces.component.spinner.Spinner;
import org.primefaces.component.tabview.Tab;
import org.primefaces.component.tabview.TabView;
import org.primefaces.component.texteditor.TextEditor;
import org.primefaces.component.toolbar.Toolbar;
import org.primefaces.component.tristatecheckbox.TriStateCheckbox;
import org.primefaces.component.tristatecheckbox.TriStateCheckboxBase;
import org.primefaces.model.DualListModel;
import org.primefaces.model.charts.ChartModel;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.types.converters.Format;
import org.skyve.domain.types.converters.Format.TextCase;
import org.skyve.domain.types.converters.date.DD_MMM_YYYY;
import org.skyve.domain.types.converters.date.DD_MM_YYYY;
import org.skyve.domain.types.converters.date.MMM_DD_YYYY;
import org.skyve.domain.types.converters.date.MM_DD_YYYY;
import org.skyve.domain.types.converters.date.YYYY_MM_DD;
import org.skyve.domain.types.converters.datetime.DD_MMM_YYYY_HH24_MI;
import org.skyve.domain.types.converters.datetime.DD_MMM_YYYY_HH_MI;
import org.skyve.domain.types.converters.datetime.DD_MM_YYYY_HH24_MI;
import org.skyve.domain.types.converters.datetime.DD_MM_YYYY_HH_MI;
import org.skyve.domain.types.converters.datetime.MMM_DD_YYYY_HH24_MI;
import org.skyve.domain.types.converters.datetime.MMM_DD_YYYY_HH_MI;
import org.skyve.domain.types.converters.datetime.MM_DD_YYYY_HH24_MI;
import org.skyve.domain.types.converters.datetime.MM_DD_YYYY_HH_MI;
import org.skyve.domain.types.converters.datetime.YYYY_MM_DD_HH24_MI;
import org.skyve.domain.types.converters.datetime.YYYY_MM_DD_HH_MI;
import org.skyve.domain.types.converters.time.HH24_MI;
import org.skyve.domain.types.converters.time.HH24_MI_SS;
import org.skyve.domain.types.converters.time.HH_MI;
import org.skyve.domain.types.converters.time.HH_MI_SS;
import org.skyve.domain.types.converters.timestamp.DD_MMM_YYYY_HH24_MI_SS;
import org.skyve.domain.types.converters.timestamp.DD_MMM_YYYY_HH_MI_SS;
import org.skyve.domain.types.converters.timestamp.DD_MM_YYYY_HH24_MI_SS;
import org.skyve.domain.types.converters.timestamp.DD_MM_YYYY_HH_MI_SS;
import org.skyve.domain.types.converters.timestamp.MMM_DD_YYYY_HH24_MI_SS;
import org.skyve.domain.types.converters.timestamp.MMM_DD_YYYY_HH_MI_SS;
import org.skyve.domain.types.converters.timestamp.MM_DD_YYYY_HH24_MI_SS;
import org.skyve.domain.types.converters.timestamp.MM_DD_YYYY_HH_MI_SS;
import org.skyve.domain.types.converters.timestamp.YYYY_MM_DD_HH24_MI_SS;
import org.skyve.domain.types.converters.timestamp.YYYY_MM_DD_HH_MI_SS;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.generate.ViewRenderer;
import org.skyve.impl.metadata.model.document.InverseOne;
import org.skyve.impl.metadata.repository.module.MetaDataQueryContentColumnMetaData.DisplayType;
import org.skyve.impl.metadata.view.HorizontalAlignment;
import org.skyve.impl.metadata.view.LayoutUtil;
import org.skyve.impl.metadata.view.LoadingType;
import org.skyve.impl.metadata.view.RelativeSize;
import org.skyve.impl.metadata.view.container.Collapsible;
import org.skyve.impl.metadata.view.container.Sidebar;
import org.skyve.impl.metadata.view.container.TabPane;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Chart;
import org.skyve.impl.metadata.view.widget.Chart.ChartType;
import org.skyve.impl.metadata.view.widget.DialogButton;
import org.skyve.impl.metadata.view.widget.DynamicImage;
import org.skyve.impl.metadata.view.widget.Link;
import org.skyve.impl.metadata.view.widget.MapDisplay;
import org.skyve.impl.metadata.view.widget.StaticImage;
import org.skyve.impl.metadata.view.widget.bound.Label;
import org.skyve.impl.metadata.view.widget.bound.ZoomIn;
import org.skyve.impl.metadata.view.widget.bound.input.CheckBox;
import org.skyve.impl.metadata.view.widget.bound.input.ColourPicker;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.CompleteType;
import org.skyve.impl.metadata.view.widget.bound.input.ContentCapture;
import org.skyve.impl.metadata.view.widget.bound.input.ContentDisplay;
import org.skyve.impl.metadata.view.widget.bound.input.ContentSignature;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.metadata.view.widget.bound.input.Geometry;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryInputType;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.HTML;
import org.skyve.impl.metadata.view.widget.bound.input.KeyboardType;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.RichText;
import org.skyve.impl.metadata.view.widget.bound.input.TextArea;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractDataWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.util.ImageUtil;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.faces.converters.select.AssociationAutoCompleteConverter;
import org.skyve.impl.web.faces.converters.select.AssociationPickListConverter;
import org.skyve.impl.web.faces.converters.select.SelectItemsBeanConverter;
import org.skyve.impl.web.faces.converters.select.TriStateCheckboxBooleanConverter;
import org.skyve.impl.web.faces.models.BeanMapAdapter;
import org.skyve.impl.web.faces.models.SkyveLazyDataModel;
import org.skyve.metadata.FormatterName;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.Customisations;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryContentColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.model.list.DocumentQueryListModel;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.widget.FilterParameter;
import org.skyve.metadata.view.widget.bound.Parameter;
import org.skyve.report.ReportFormat;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.Icons;
import org.skyve.web.WebAction;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.MethodExpression;
import jakarta.el.ValueExpression;
import jakarta.faces.component.UICommand;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.UIComponentBase;
import jakarta.faces.component.UIInput;
import jakarta.faces.component.UIOutput;
import jakarta.faces.component.UIPanel;
import jakarta.faces.component.UISelectBoolean;
import jakarta.faces.component.UISelectItems;
import jakarta.faces.component.html.HtmlInputHidden;
import jakarta.faces.component.html.HtmlInputText;
import jakarta.faces.component.html.HtmlOutputLabel;
import jakarta.faces.component.html.HtmlOutputLink;
import jakarta.faces.component.html.HtmlOutputText;
import jakarta.faces.component.html.HtmlPanelGrid;
import jakarta.faces.component.html.HtmlPanelGroup;
import jakarta.faces.component.html.HtmlSelectOneMenu;
import jakarta.faces.convert.Converter;

@SuppressWarnings("java:S1192") // Repeated literals are deliberate JSF component script/style fragments.
public abstract class TabularComponentBuilder extends ComponentBuilder {
	public static final String EMPTY_DATA_TABLE_CAN_ADD_MESSAGE = "No Items to show. Click <span class=\"" + Icons.FONT_ADD + " skyveEmptyListAddIcon\"></span> to add a new Item.";
	public static final String EMPTY_DATA_TABLE_MESSAGE = "No Items to show.";
	public static final String SINGLE_ACTION_COLUMN_WIDTH = "60";
	public static final Integer SINGLE_ACTION_COLUMN_WIDTH_INTEGER = Integer.valueOf(60);
	public static final String DOUBLE_ACTION_COLUMN_WIDTH = "95";

	private static final String UPLOAD_CAPTURE_PROPERTY_NAME = "capture";
	private static final String FULL_SCREEN_DIALOG_WIDTH = "96vw";
	private static final String FULL_SCREEN_DIALOG_HEIGHT = "96vh";
	private static final String FULL_SCREEN_DIALOG_STYLE = "max-width:100vw;max-height:100vh;";
	private static final String FULL_SCREEN_IFRAME_ATTRIBUTES = " loading=\"eager\" scrolling=\"no\" style=\"display:block;width:100%;height:100%;border:none;overflow:hidden\"";
	private static final String LOCK_PAGE_SCROLL_SCRIPT = "SKYVE.PF.lockPageScroll()";
	private static final String UNLOCK_PAGE_SCROLL_SCRIPT = "SKYVE.PF.unlockPageScroll()";
	
	// 2:1 aspect ratio that will fit 95% of phone CSS widths
	private static final Integer DEFAULT_SIGNATURE_PIXEL_WIDTH = Integer.valueOf(350);
	private static final Integer DEFAULT_SIGNATURE_PIXEL_HEIGHT = Integer.valueOf(175);

	/**
	 * Creates a PrimeFaces dialog configured for Skyve full-screen iframe tools.
	 *
	 * <p>Side effects: creates a JSF component, assigns it a generated id, and
	 * applies the shared full-screen viewport sizing and dialog behaviour.
	 *
	 * @param header dialog header text; must not be {@code null}
	 * @return configured full-screen dialog; never {@code null}
	 */
	private @Nonnull Dialog createFullScreenDialog(@Nonnull String header) {
		Dialog result = (Dialog) a.createComponent(Dialog.COMPONENT_TYPE);
		setId(result, null);
		result.setModal(true);
		result.setResponsive(true);
		result.setFitViewport(true);
		result.setResizable(false);
		result.setCloseOnEscape(true);
		result.setWidth(FULL_SCREEN_DIALOG_WIDTH);
		result.setHeight(FULL_SCREEN_DIALOG_HEIGHT);
		result.setStyle(FULL_SCREEN_DIALOG_STYLE);
		result.setHeader(header);
		result.setAppendTo("@(body)"); // append to <body/> so dialog can always pop (didn't work in tabs)
		return result;
	}

	/**
	 * Creates an iframe markup component with the supplied DOM id and attributes.
	 *
	 * <p>Side effects: creates a JSF component, assigns it a generated id, and
	 * stores raw iframe markup in the component value.
	 *
	 * @param iframeId iframe DOM id; must not be {@code null}
	 * @param iframeAttributes raw iframe attributes including any leading space; must not be {@code null}
	 * @return output text component containing the iframe markup; never {@code null}
	 */
	private @Nonnull HtmlOutputText createIframe(@Nonnull String iframeId, @Nonnull String iframeAttributes) {
		HtmlOutputText result = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
		result.setEscape(false);
		result.setValue(String.format("<iframe id=\"%s\" src=\"\"%s></iframe>", iframeId, iframeAttributes));
		setId(result, null);
		return result;
	}

	/**
	 * Builds the JavaScript statement that opens a PrimeFaces widget.
	 *
	 * @param widgetVar PrimeFaces widget variable; must not be {@code null}
	 * @return script fragment without a trailing semicolon; never {@code null}
	 */
	private static @Nonnull String createPfShowScript(@Nonnull String widgetVar) {
		return "PF('" + widgetVar + "').show()";
	}

	/**
	 * Builds the JavaScript used by button/menu onclick handlers that only open a
	 * PrimeFaces widget.
	 *
	 * @param widgetVar PrimeFaces widget variable; must not be {@code null}
	 * @return script fragment that opens the widget and returns {@code false}; never {@code null}
	 */
	private static @Nonnull String createPfShowReturnFalseScript(@Nonnull String widgetVar) {
		return createPfShowScript(widgetVar) + ";return false";
	}

	/**
	 * Builds the default content overlay hide script.
	 *
	 * @param id generated content or panel id; must not be {@code null}
	 * @return script fragment without a trailing semicolon; never {@code null}
	 */
	private static @Nonnull String createContentOverlayOnHideScript(@Nonnull String id) {
		return "SKYVE.PF.contentOverlayOnHide('" + id + "')";
	}

	/**
	 * Builds the content overlay hide script with explicit iframe-preservation and
	 * scroll-unlock flags.
	 *
	 * @param id generated content or panel id; must not be {@code null}
	 * @param preserveIframeSrc whether the existing iframe source should be retained
	 * @param unlockScroll whether the shared full-screen scroll lock should be released
	 * @return script fragment without a trailing semicolon; never {@code null}
	 */
	private static @Nonnull String createContentOverlayOnHideScript(@Nonnull String id,
																		boolean preserveIframeSrc,
																		boolean unlockScroll) {
		return String.format("SKYVE.PF.contentOverlayOnHide('%s',%s,%s)",
								id,
								Boolean.toString(preserveIframeSrc),
								Boolean.toString(unlockScroll));
	}

	/**
	 * Builds the part of an upload action's hide script that refreshes the view, only if the upload page's upload
	 * action has run since it was shown (see {@code SKYVE.PF.afterActionUpload}). A page closed without an upload has
	 * changed nothing, and its refresh would be sent when the hide ends, after the request of the click that hid it,
	 * and re-render the view without that request's messages.
	 *
	 * @param panelId the upload overlay's or dialog's id; must not be {@code null}
	 * @param refreshId the name of the remote command that refreshes the view; must not be {@code null}
	 * @return script fragment starting with a semicolon, without a trailing one; never {@code null}
	 */
	private static @Nonnull String createRefreshIfActionUploadRanScript(@Nonnull String panelId, @Nonnull String refreshId) {
		return ";if(SKYVE.PF.actionUploadRan('" + panelId + "'))" + refreshId + "()";
	}

	/**
	 * Builds the mark-up dialog hide script and guarantees page scroll is unlocked.
	 *
	 * @param id generated content id; must not be {@code null}
	 * @return script fragment without a trailing semicolon; never {@code null}
	 */
	private static @Nonnull String createContentMarkupOnHideAndUnlockScript(@Nonnull String id) {
		return "try{SKYVE.PF.contentMarkupOnHide('" + id + "')}finally{" + UNLOCK_PAGE_SCROLL_SCRIPT + "}";
	}

	@Override
	public @Nonnull UIComponent view(@Nullable UIComponent component, boolean createView) {
		if (component != null) {
			return component;
		}

		HtmlPanelGroup result = panelGroup(true, false, false, null, null);

		// Don't render the view if there is no bean selected as
		// it'll cause a cascade of stack traces as the EL is evaluated
		StringBuilder rendered = new StringBuilder(64);
		rendered.append('(').append(managedBeanName).append(".currentBean ne null) and (");
		rendered.append(managedBeanName).append(".currentBean.getBean() ne null) and (not ");
		rendered.append(managedBeanName).append(".currentBean['").append(createView  ? "created" : "notCreated").append("'])");
		result.setValueExpression("rendered",
									createValueExpressionFromFragment(null,
																		false,
																		rendered.toString(),
																		false,
																		null,
																		Boolean.class,
																		false,
																		Sanitisation.none));
		return result;
	}

	@Override
	public @Nonnull List<UIComponent> toolbars(@Nullable List<UIComponent> components, @Nullable String widgetId) {
		if (components != null) {
			return components;
		}

		Toolbar toolbar = (Toolbar) a.createComponent(Toolbar.COMPONENT_TYPE);
		setId(toolbar, widgetId);
		toolbar.setStyle("width:100%");
		toolbar.setStyleClass(ACTION_BAR_STYLE_CLASS);

		List<UIComponent> result = new ArrayList<>(1);
		result.add(toolbar);
		return result;
	}

	@Override
	public @Nonnull UIComponent tabPane(@Nullable UIComponent component,
										@Nonnull TabPane tabPane,
										@Nonnull String moduleName,
										@Nonnull String documentName) {
		if (component != null) {
			return component;
		}

		StringBuilder expr = new StringBuilder(96);
		TabView result = (TabView) a.createComponent(TabView.COMPONENT_TYPE);
		// NB We can't turn prependId off as PF doesn't work.
		setInvisible(result, tabPane.getInvisibleCondition(), null);
		setId(result, tabPane.getWidgetId());
		String id = result.getId();
		String selectedTabIndexBinding = tabPane.getSelectedTabIndexBinding();
		if (selectedTabIndexBinding != null) {
			result.setValueExpression("activeIndex", createValueExpressionFromFragment(selectedTabIndexBinding, true, null, Number.class, false, Sanitisation.none));

			// Set display on based on whether there is a tab index defined
			expr.append("#{empty ").append(managedBeanName).append(".currentBean['").append(selectedTabIndexBinding).append("'] ? 'display:none' : ''}");
			result.setValueExpression("style", ef.createValueExpression(elc, expr.toString(), String.class));
		}
		else {
			result.setStyle("display:none");
		}

		result.setWidgetVar(id); // for subsequent tab script to work

		expr.setLength(0);
		expr.append("SKYVE.PF.tabChange('").append(moduleName).append("','").append(documentName).append("','").append(id).append("',index)");
		result.setOnTabChange(expr.toString());

		return result;
	}

	/**
	 * Creates a PrimeFaces tab whose metadata title is rendered through a
	 * {@code title} facet.
	 *
	 * <p>Side effects: creates and IDs a tab component, optionally attaches a
	 * title-facet output component, and applies disabled/rendered expressions.
	 * {@code null} and {@code Boolean.TRUE} title escape flags escape at the facet
	 * boundary; only {@code Boolean.FALSE} allows trusted title markup.
	 *
	 * @param component existing component to reuse; when non-{@code null}, returned unchanged
	 * @param title raw resolved title or title expression fragment; may be {@code null}
	 * @param tab tab metadata carrying escape, disabled, and invisible settings
	 * @return existing component or configured tab; never {@code null} when a new tab is created
	 */
	@Override
	public @Nonnull UIComponent tab(@Nullable UIComponent component, @Nullable String title, @Nonnull org.skyve.impl.metadata.view.container.Tab tab) {
		if (component != null) {
			return component;
		}

		Tab result = (Tab) a.createComponent(Tab.COMPONENT_TYPE);
		putOutputTextFacetValueOrValueExpression(result, "title", title, ViewRenderer.shouldEscape(tab.getEscapeTitle()));
		setDisabled(result, tab.getDisabledCondition(), null);
		setInvisible(result, tab.getInvisibleCondition(), null);
		setId(result, null);
		return result;
	}

	@Override
	public @Nonnull UIComponent tabPaneScript(@Nullable UIComponent component, @Nonnull TabPane tabPane, @Nonnull String moduleName, @Nonnull String documentName, @Nonnull String tabPaneComponentId) {
		UIOutput result = new UIOutput();

		StringBuilder expr = new StringBuilder(128);
		expr.append("<script type=\"text/javascript\">var t=PF('");
		expr.append(tabPaneComponentId).append("');if(t){t.jq.show();t.select(sessionStorage.tab_");
		expr.append(moduleName).append('_').append(documentName).append('_').append(tabPaneComponentId);
		expr.append("?sessionStorage.tab_");
		expr.append(moduleName).append('_').append(documentName).append('_').append(tabPaneComponentId);
		expr.append(":0);}else{$(document).ready(function(){var t=PF('");
		expr.append(tabPaneComponentId).append("');t.jq.show();t.select(sessionStorage.tab_");
		expr.append(moduleName).append('_').append(documentName).append('_').append(tabPaneComponentId);
		expr.append("?sessionStorage.tab_");
		expr.append(moduleName).append('_').append(documentName).append('_').append(tabPaneComponentId);
		expr.append(":0);});}</script>");
		result.setValue(expr.toString());

		String selectedTabIndexBinding = tabPane.getSelectedTabIndexBinding();
		if (selectedTabIndexBinding != null) {
			// Set script conditional rendering based on whether there is a tab index defined
			expr.setLength(0);
			expr.append("#{empty ").append(managedBeanName).append(".currentBean['").append(selectedTabIndexBinding).append("']}");
			result.setValueExpression("rendered", ef.createValueExpression(elc, expr.toString(), Boolean.class));
		}

		return result;
	}

	@Override
	public @Nonnull UIComponent sidebarScript(@Nullable UIComponent component,
												@Nonnull Sidebar sidebar,
												boolean createView,
												@Nonnull String sidebarComponentId) {
		String width = "360px";

		Integer pixel = sidebar.getPixelWidth();
		Integer responsive = sidebar.getResponsiveWidth();
		Integer percentage = sidebar.getPercentageWidth();
		if (pixel != null) {
			width = pixel.toString() + "px";
		}
		else if (responsive != null) {
			width = LayoutUtil.responsiveWidthToPercentageWidth(responsive.doubleValue()) + "%";
		}
		else if (percentage != null) {
			width = percentage.toString() + "%";
		}

		StringBuilder expr = new StringBuilder(128);
		expr.append("<script type=\"text/javascript\">SKYVE.PF.sidebar('");
		expr.append(sidebarComponentId).append("','").append(width).append("',");
		// Get the breakpoint - default to 1280
		Integer breakpoint = sidebar.getFloatingPixelWidthBreakpoint();
		@SuppressWarnings("null") // TabularComponentBuilderTest asserts the 1280 default for metadata built in code
		boolean breakpointMissing = (breakpoint == null);
		expr.append(breakpointMissing ? "1280" : breakpoint.toString()).append(',');
		// Get the floating pixel width - default to pixel width or 360.
		Integer floating = sidebar.getFloatingPixelWidth();
		if ((floating == null) && (pixel != null)) {
			floating = pixel;
		}
		expr.append((floating == null) ? "360" : floating.toString()).append(",'");
		expr.append(createView ? "Create" : "Edit").append("');</script>");

		UIOutput result = new UIOutput();
		result.setValue(expr.toString());

		return result;
	}

	@Override
	public @Nonnull UIComponent border(@Nullable UIComponent component,
										@Nullable String borderTitle,
										@Nullable String invisibleCondition,
										@Nullable Integer pixelWidth,
										@Nullable Collapsible collapsible) {
		if (component != null) {
			return component;
		}

		return panel(borderTitle, invisibleCondition, pixelWidth, collapsible, null);
	}

	@Override
	public @Nonnull UIComponent label(@Nullable UIComponent component, @Nonnull String value) {
		if (component != null) {
			return component;
		}

		OutputLabel result = (OutputLabel) a.createComponent(OutputLabel.COMPONENT_TYPE);
		setId(result, null);
		result.setValue(value);
		return result;
	}

	@Override
	public @Nonnull UIComponent zoomIn(@Nullable UIComponent component,
										@Nullable String label,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nonnull ZoomIn zoomIn,
										@Nullable String formDisabledCondition) {
		if (component != null) {
			return component;
		}

		CommandButton result = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);

		result.setValue(label);
		result.setEscape(! Boolean.FALSE.equals(zoomIn.getEscapeDisplayName()));
		result.setIcon(iconStyleClass);
		result.setTitle(sanitiseFacesText(toolTip));

		setSizeAndTextAlignStyle(result, null, zoomIn.getPixelWidth(), null, null, zoomIn.getPixelHeight(), null, null);
		setInvisible(result, zoomIn.getInvisibleCondition(), null);
		setDisabled(result, zoomIn.getDisabledCondition(), formDisabledCondition);
		setId(result, null);

		zoomInActionExpression(zoomIn.getBinding(), result);

		Map<String, String> properties = zoomIn.getProperties();
        String processOverride = properties.get(PROCESS_KEY);
        String updateOverride = properties.get(UPDATE_KEY);
		result.setProcess((processOverride == null) ? process : processOverride); // process the current form (by default)
		result.setUpdate((updateOverride == null) ? update : updateOverride); // update all forms (by default)

		return result;
	}

	protected void zoomInActionExpression(@Nullable String referenceBinding, @Nonnull UICommand command) {
		StringBuilder expression = new StringBuilder(64);
		expression.append("#{").append(managedBeanName).append(".navigate('").append(referenceBinding).append("')}");
		MethodExpression method = ef.createMethodExpression(elc, expression.toString(), null, STRING);
		command.setActionExpression(method);
	}

	@Override
	public @Nonnull UIComponent actionButton(@Nullable UIComponent component,
												@Nullable String dataWidgetBinding,
												@Nullable String dataWidgetVar,
												@Nullable String label,
												@Nullable String iconStyleClass,
												@Nullable String toolTip,
												@Nullable String confirmationText,
												@Nonnull org.skyve.impl.metadata.view.widget.Button button,
												@Nullable String formDisabledCondition,
												@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		Map<String, String> properties = button.getProperties();
		return actionButton(actionDisplayName(label, action),
								iconStyleClass,
				                actionToolTip(toolTip),
				                action.getImplicitName(),
				                action.getName(),
				                false,
				                dataWidgetBinding,
				                dataWidgetVar,
				                button.getPixelWidth(),
				                button.getPixelHeight(),
				                actionConfirmation(confirmationText, action),
				                action.getDisabledCondition(),
				                formDisabledCondition,
				                action.getInvisibleCondition(),
				                properties.get(PROCESS_KEY),
				                properties.get(UPDATE_KEY),
				                false);
	}

	@Override
	public @Nonnull UIComponent reportButton(@Nullable UIComponent component,
												@Nullable String label,
												@Nullable String iconStyleClass,
												@Nullable String toolTip,
												@Nullable String confirmationText,
												@Nonnull org.skyve.impl.metadata.view.widget.Button button,
												@Nullable String formDisabledCondition,
												@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		return reportButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								action.getParameters(),
								button.getPixelWidth(),
								button.getPixelHeight(),
								action.getClientValidation(),
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								formDisabledCondition,
								action.getInvisibleCondition());
	}

	@Override
	public @Nonnull UIComponent downloadButton(@Nullable UIComponent component,
												@Nullable String dataWidgetBinding,
												@Nullable String dataWidgetVar,
												@Nullable String label,
												@Nullable String iconStyleClass,
												@Nullable String toolTip,
												@Nullable String confirmationText,
												@Nonnull org.skyve.impl.metadata.view.widget.Button button,
												@Nullable String formDisabledCondition,
												@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		Map<String, String> properties = action.getProperties();

		return downloadButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								dataWidgetBinding,
								dataWidgetVar,
								action.getName(),
								button.getPixelWidth(),
								button.getPixelHeight(),
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								formDisabledCondition,
								action.getInvisibleCondition(),
								properties.get(PROCESS_KEY),
								properties.get(UPDATE_KEY));
	}

	@Override
	public @Nonnull UIComponent uploadButton(@Nullable UIComponent component,
												@Nullable String label,
												@Nullable String iconStyleClass,
												@Nullable String toolTip,
												@Nullable String confirmationText,
												@Nonnull org.skyve.impl.metadata.view.widget.Button button,
												@Nullable String formDisabledCondition,
												@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		ContentCapture capture = resolveActionUploadCapture(action);
		return uploadButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								action.getName(),
								button.getPixelWidth(),
								button.getPixelHeight(),
								action.getClientValidation(),
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								formDisabledCondition,
								action.getInvisibleCondition(),
								capture,
								useActionUploadDialog(capture));
	}

	@Override
	public @Nonnull UIComponent blurb(@Nullable UIComponent component,
										@Nullable String dataWidgetVar,
										@Nullable String value,
										@Nullable String binding,
										@Nonnull Blurb blurb) {
		if (component != null) {
			return component;
		}

		return outputText(dataWidgetVar,
							value,
							binding,
							blurb.getTextAlignment(),
							blurb.getPixelWidth(),
							blurb.getPixelHeight(),
							blurb.getInvisibleCondition(),
							! Boolean.FALSE.equals(blurb.getEscape()),
							blurb.getSanitise(),
							true);
	}

	/**
	 * Creates a PrimeFaces command button for dialog-button metadata.
	 *
	 * <p>Side effects: creates and IDs a command button, assigns raw display text
	 * and the metadata escape flag at the PrimeFaces output boundary, applies
	 * disabled/invisible conditions, and marks the button as client-side only until
	 * dialog invocation behaviour is implemented.
	 *
	 * @param component existing component to reuse; when non-{@code null}, returned unchanged
	 * @param label raw button label and nullable escape flag
	 * @param button dialog-button metadata
	 * @param formDisabledCondition optional form-level disabled condition
	 * @return existing component or configured command button; never {@code null} when newly created
	 */
	@Override
	public @Nonnull UIComponent dialogButton(@Nullable UIComponent component,
												@Nullable EscapableText label,
												@Nonnull DialogButton button,
												@Nullable String formDisabledCondition) {
		if (component != null) {
			return component;
		}

		CommandButton result = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setCommandButtonText(result, label);
		result.setType("button");
		setDisabled(result, button.getDisabledCondition(), formDisabledCondition);
		setInvisible(result, button.getInvisibleCondition(), null);
		setId(result, null);
		return result;
	}

	/**
	 * Returns raw action display text with its metadata escape decision.
	 *
	 * @param value resolved action display text; may be {@code null}
	 * @param action action metadata supplying the nullable escape flag; must not be {@code null}
	 * @return raw display text paired with its escape decision; never {@code null}
	 */
	private static @Nonnull EscapableText actionDisplayName(@Nullable String value, @Nonnull Action action) {
		return EscapableText.of(value, ViewRenderer.shouldEscape(action.getEscapeDisplayName()));
	}

	/**
	 * Returns plain action tooltip text for assignment to JSF/PrimeFaces browser
	 * title attributes.
	 *
	 * @param value resolved action tooltip text; may be {@code null}
	 * @return markup-stripped tooltip text, or {@code null}
	 */
	private static @Nullable String actionToolTip(@Nullable String value) {
		return sanitiseFacesText(value);
	}

	/**
	 * Returns raw action confirmation text with its metadata escape decision.
	 *
	 * @param value resolved confirmation text; may be {@code null}
	 * @param action action metadata supplying the nullable escape flag; must not be {@code null}
	 * @return raw confirmation text paired with its escape decision; never {@code null}
	 */
	private static @Nonnull EscapableText actionConfirmation(@Nullable String value, @Nonnull Action action) {
		return EscapableText.of(value, ViewRenderer.shouldEscape(action.getEscapeConfirm()));
	}

	@Override
	public @Nonnull UIComponent label(@Nullable UIComponent component,
										@Nullable String dataWidgetVar,
										@Nullable String value,
										@Nullable String binding,
										@Nonnull Label label) {
		if (component != null) {
			return component;
		}

		return outputText(dataWidgetVar,
							value,
							binding,
							label.getTextAlignment(),
							label.getPixelWidth(),
							label.getPixelHeight(),
							label.getInvisibleCondition(),
							! Boolean.FALSE.equals(label.getEscape()),
							label.getSanitise(),
							false);
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nonnull HtmlOutputText outputText(@Nullable String dataWidgetVar,
												@Nullable String value,
												@Nullable String binding,
												@Nullable HorizontalAlignment alignment,
												@Nullable Integer pixelWidth,
												@Nullable Integer pixelHeight,
												@Nullable String invisibleCondition,
												boolean escape,
												@Nullable Sanitisation sanitise,
												boolean blurb) {
		HtmlOutputText result = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
		setId(result, null);

		// To implement horizontal alignment we use a table to wrap
		String preAlign = (alignment == null) ? "" : "<table style=\"width:100%\"><tr><td align=\"" + alignment.toTextAlignmentString() + "\">";
		String postAlign = (alignment == null) ? "" : "</td></tr></table>";

		if (value != null) {
			result.setValue(preAlign + value + postAlign);
		}
		else {
			if (binding == null) { // a label or blurb has a value or a binding
				throw new IllegalStateException("An output text needs a value or a binding");
			}
			// escape bindings with ' as \' as the binding could be for blurb expressions
			String sanitisedBinding = preAlign + ((binding.indexOf('\'') >= 0) ? binding.replace("'", "\\'") : binding) + postAlign;
			if (dataWidgetVar != null) {
				result.setValueExpression("value", createValueExpressionFromFragment(dataWidgetVar, true, sanitisedBinding, true, null, Object.class, escape, sanitise));
			}
			else {
				result.setValueExpression("value", createValueExpressionFromFragment(sanitisedBinding, true, null, Object.class, escape, sanitise));
			}
		}
		result.setEscape(false);

		// Ensure the default width is 100% for blurbs (which could have a background style) or for labels or blurbs that have a text alignment attribute
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, pixelHeight, null, (blurb || (alignment != null)) ? ONE_HUNDRED : null);
		setInvisible(result, invisibleCondition, null);

		return result;
	}

	private int columnPriority;
	private int dataGridMinimumWidth;

	@Override
	public @Nonnull UIComponent dataGrid(@Nullable UIComponent component, @Nonnull String dataWidgetVar, boolean ordered, @Nonnull DataGrid grid) {
		if (component != null) {
			return component;
		}

		columnPriority = 1;
		dataGridMinimumWidth = ordered ? 34 : 0;

		String disabledCondition = grid.getDisabledCondition();
		String disableZoomCondition = grid.getDisableZoomCondition();
		@SuppressWarnings("java:S3358") // nest ternary if ok here
		String[] clickToZoomDisabledConditions = (disableZoomCondition == null) ?
														((disabledCondition == null) ?
															null :
															new String[] {disabledCondition}) :
														((disabledCondition == null) ?
															new String[] {disableZoomCondition} :
															new String[] {disableZoomCondition, disabledCondition});

		String binding = grid.getBinding();
		if (binding == null) { // ViewValidator rejects a data grid with no binding
			throw new MetaDataException("A data grid has no binding");
		}
		final DataTable dataTable = dataTable(binding,
												dataWidgetVar,
												grid.getInvisibleCondition(),
												((! Boolean.TRUE.equals(grid.getInline())) &&
														(! Boolean.FALSE.equals(grid.getShowZoom())) &&
														(! Boolean.FALSE.equals(grid.getEditable()))),
												clickToZoomDisabledConditions,
												grid.getSelectedIdBinding(),
												grid.getSelectedActions(),
												ordered,
												grid.getWidgetId());
		dataTable.setStyleClass("skyve-card-grid");
		if (ordered) {
			Column dragColumn = (Column) dataTable.getChildren().get(0);
			dragColumn.setResponsivePriority(0);
			dragColumn.setStyleClass("skyve-card-actions");
		}

		UIOutput emptyMessage = (UIOutput) a.createComponent(UIOutput.COMPONENT_TYPE);
		if ((! Boolean.FALSE.equals(grid.getEditable())) && (! Boolean.FALSE.equals(grid.getShowAdd()))) {
			emptyMessage.setValue(EMPTY_DATA_TABLE_CAN_ADD_MESSAGE);
		}
		else {
			emptyMessage.setValue(EMPTY_DATA_TABLE_MESSAGE);
		}
        dataTable.getFacets().put("emptyMessage", emptyMessage);

		return dataTable;
	}

	/*
	 * Data Repeater is just like a data grid - a data table but...
	 * The grid column headers can be turned off (uses prime.css)
	 * The grid (borders) can be turned off (uses prime.css)
	 * Any bound columns are editable inline.
	 */
	@Override
	public @Nonnull UIComponent dataRepeater(@Nullable UIComponent component, @Nonnull String dataWidgetVar, @Nonnull DataRepeater repeater) {
		if (component != null) {
			return component;
		}

		columnPriority = 1;

		String binding = repeater.getBinding();
		if (binding == null) { // ViewValidator rejects a data repeater with no binding
			throw new MetaDataException("A data repeater has no binding");
		}
		DataTable result = dataTable(binding,
										dataWidgetVar,
										repeater.getInvisibleCondition(),
										false,
										null,
										null,
										null,
										false,
										repeater.getWidgetId());
		result.setEmptyMessage("");
		result.setStyleClass(repeaterStyleClass(Boolean.TRUE.equals(repeater.getShowColumnHeaders()),
													Boolean.TRUE.equals(repeater.getShowGrid())));
		result.setReflow(true);
		return result;
	}

	@Override
	@SuppressWarnings("java:S3776") // complexity OK
	public @Nonnull UIComponent addDataGridBoundColumn(@Nullable UIComponent component,
														@Nonnull UIComponent current,
														@Nonnull AbstractDataWidget widget,
														@Nonnull DataGridBoundColumn column,
														@Nullable String dataWidgetVar,
														@Nullable String columnTitle,
														@Nonnull String columnBinding,
														@Nonnull StringBuilder gridColumnExpression,
														@Nullable HorizontalAlignment alignment,
														@Nullable Integer pixelWidth) {
		if (component != null) {
			return component;
		}

		Column result = column(dataWidgetVar,
								null,
								columnTitle,
								ViewRenderer.shouldEscape(column.getEscapeTitle()),
								alignment,
	                            false,
	                            pixelWidth);
		if (widget instanceof DataGrid) {
			result.setResponsivePriority(0);
			result.setStyleClass("skyve-card-cell");
			if (pixelWidth != null) {
				result.setStyle(result.getStyle() + "--skyve-card-width:" + pixelWidth + "px;");
				result.setStyleClass("skyve-card-cell skyve-card-fixed");
			}
			dataGridMinimumWidth += ((pixelWidth == null) ? 220 : pixelWidth.intValue()) + 24;
		}
		else {
			result.setResponsivePriority(columnPriority);
			if (columnPriority < 6) {
				columnPriority++;
			}
		}
		current.getChildren().add(result);

		// Output the value as boilerplate text in the table column if
		// this is not an inline grid or the column is not editable
		boolean inline = (widget instanceof DataGrid dataGrid) &&
							Boolean.TRUE.equals(dataGrid.getInline());
		if ((! inline) || Boolean.FALSE.equals(column.getEditable())) {
	        gridColumnExpression.setLength(0);
			FormatterName formatterName = column.getFormatterName();
			String customFormatterName = column.getCustomFormatterName();
			String formatter = null;
			if (formatterName != null) {
				formatter = formatterName.name();
			}
			else if (customFormatterName != null) {
				formatter = customFormatterName;
			}
			if (formatter != null) {
		        gridColumnExpression.append('{').append(columnBinding).append('|').append(formatter).append('}');
			}
			else {
		        gridColumnExpression.append('{').append(columnBinding).append('}');
			}

	        result.getChildren().add(columnOutputText(dataWidgetVar,
		        										gridColumnExpression.toString(),
		        										! Boolean.FALSE.equals(column.getEscape()),
		        										column.getSanitise()));
		}

		return result;
	}

	@Override
	public @Nullable UIComponent addedDataGridBoundColumn(@Nullable UIComponent component,
																@Nonnull UIComponent current,
																@Nonnull HorizontalAlignment alignment) {
		if (component != null) {
			return component;
		}

		// Insert <p:message> before the contents of the data grid column
		// and surround the lot with <div style="display:flex"></div>
		// The flex div ensures controls are laid out to available column width correctly (think combos)
		List<UIComponent> currentChildren = current.getChildren();
		String inputId = null;
		if (! currentChildren.isEmpty()) {
			UIComponent contents = currentChildren.get(0);
			String forId = contents.getId();
			if (contents instanceof UIInput) {
				inputId = forId;
			}

			// The message to the left
			Message message = message(forId);
			message.setStyle("float:left");

			// We have an input control in the column, surround it with the div
			if (contents instanceof UIInput) {
				HtmlPanelGroup div = panelGroup(true, true, true, null, null);
				div.setStyle("display:flex");

				List<UIComponent> divChildren = div.getChildren();
				divChildren.add(message);

				// Set the width of the input component to 100%, unless it is a check box
				// Note Ultima will display its "focus ring" over the 100% width div if we set the checkbox width to 100%
				// And justify the checkbox since its not 100% width
				if ((contents instanceof UISelectBoolean) || (contents instanceof TriStateCheckboxBase)) {
					StringBuilder flexbox = new StringBuilder(32);
					flexbox.append("display:flex");
					flexbox.append(";justify-content:").append(alignment.toFlexAlignmentString());
					div.setStyle(flexbox.toString());
				}
				else {
					contents.setValueExpression("style", ef.createValueExpression(elc, "width:100%", String.class));
				}

				// add all the column children to the div and add the div to the column
				while (! currentChildren.isEmpty()) {
					UIComponent child = currentChildren.remove(0);
					divChildren.add(child);
				}
				currentChildren.add(div);
			}
			// If a div is not required (no input control), insert the message into the column
			else {
				currentChildren.add(0, message);
			}
		}
		addDataGridCardLabel(current, inputId);

		return current.getParent(); // move from column to table
	}

	@Override
	public @Nonnull UIComponent addDataGridContainerColumn(@Nullable UIComponent component,
															@Nonnull UIComponent current,
															@Nonnull AbstractDataWidget widget,
															@Nullable String title,
															@Nonnull DataGridContainerColumn column,
															@Nullable HorizontalAlignment alignment) {
		if (component != null) {
			return component;
		}

		Column col = column(widget.getBinding(),
								null,
								title,
								ViewRenderer.shouldEscape(column.getEscapeTitle()),
								alignment,
				                false,
				                column.getPixelWidth());
		if (widget instanceof DataGrid) {
			col.setResponsivePriority(0);
			col.setStyleClass("skyve-card-cell");
			Integer columnWidth = column.getPixelWidth();
			if (columnWidth != null) {
				col.setStyle(col.getStyle() + "--skyve-card-width:" + columnWidth + "px;");
				col.setStyleClass("skyve-card-cell skyve-card-fixed");
			}
			dataGridMinimumWidth += ((columnWidth == null) ? 220 : columnWidth.intValue()) + 24;
		}
		else {
			col.setResponsivePriority(columnPriority);
			if (columnPriority < 6) {
				columnPriority++;
			}
		}
		current.getChildren().add(col);
		return col;
	}

	@Override
	public @Nullable UIComponent addedDataGridContainerColumn(@Nullable UIComponent component, @Nonnull UIComponent current) {
		if (component != null) {
			return component;
		}

		addDataGridCardLabel(current, null);
		return current.getParent(); // move from column to table
	}

	/** Adds the resolved column header as a visible label in card layout. */
	private void addDataGridCardLabel(@Nonnull UIComponent current, @Nullable String inputId) {
		if (! (current instanceof Column column)) {
			return;
		}
		String styleClass = column.getStyleClass();
		if ((styleClass == null) || (! styleClass.contains("skyve-card-cell"))) {
			return;
		}
		UIComponent header = column.getFacet("header");
		if (! (header instanceof HtmlOutputText headerText)) {
			return;
		}

		UIOutput label;
		if (inputId == null) {
			HtmlOutputText text = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
			text.setEscape(headerText.isEscape());
			label = text;
		}
		else {
			HtmlOutputLabel outputLabel = (HtmlOutputLabel) a.createComponent(HtmlOutputLabel.COMPONENT_TYPE);
			outputLabel.setFor(inputId);
			label = outputLabel;
		}
		setId(label, null);
		label.getAttributes().put("styleClass", "skyve-card-cell-label");
		ValueExpression valueExpression = headerText.getValueExpression("value");
		if (valueExpression == null) {
			label.setValue(headerText.getValue());
		}
		else {
			label.setValueExpression("value", valueExpression);
		}
		column.getChildren().add(0, label);
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public @Nonnull UIComponent addDataGridActionColumn(@Nullable UIComponent component,
														@Nonnull UIComponent current,
														@Nonnull DataGrid grid,
														@Nullable String dataWidgetVar,
														@Nonnull String gridColumnExpression,
														@Nullable String singularDocumentAlias,
														boolean inline,
														boolean canCreate,
														boolean canDelete) {
		if (component != null) {
			return component;
		}

		// only add a column if grid is editable
		if (! Boolean.FALSE.equals(grid.getEditable())) {
			String dataWidgetBinding = grid.getBinding();

				Column col = column(null,
										null,
										"",
										true,
									HorizontalAlignment.centre,
					                true,
					                SINGLE_ACTION_COLUMN_WIDTH_INTEGER);
			col.setResponsivePriority(0);
			col.setStyleClass("skyve-card-actions" +
					((canCreate && (! Boolean.FALSE.equals(grid.getShowAdd()))) ? " skyve-card-toolbar" : ""));
			List<UIComponent> children = col.getChildren();

			String disabledCondition = grid.getDisabledCondition();

			// column header is a vertical flex with a little bit of space between the 2 buttons if needed
			final HtmlPanelGroup columnHeader = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
			columnHeader.setLayout("block");
			columnHeader.setStyle("display:flex;flex-direction:column;height:40px;justify-content:space-evenly;align-items:center");
			col.getFacets().put("header", columnHeader);

			if (canCreate && (! Boolean.FALSE.equals(grid.getShowAdd()))) {
				CommandButton button = createDataGridAddButton(grid, dataWidgetVar, singularDocumentAlias, inline, dataWidgetBinding, disabledCondition);
				columnHeader.getChildren().add(button);
			}

			if (! Boolean.FALSE.equals(grid.getShowZoom())) {
				CommandButton button = createDataGridZoomButton(grid, dataWidgetVar, singularDocumentAlias, inline, dataWidgetBinding, disabledCondition);
				children.add(button);
			}

			if (canDelete && (! Boolean.FALSE.equals(grid.getShowRemove()))) {
				// Conditionally add some whitespace between buttons
				if (! col.getChildren().isEmpty()) {
					children.add(label(null, " "));
				}

				CommandButton button = createDataGridRemoveButton(grid, dataWidgetVar, singularDocumentAlias, dataWidgetBinding, disabledCondition);
				children.add(button);
			}

			// If any of the 'add','remove' or 'zoom' controls were added to the row
			// or header above, add the control column to the grid component
			if (! children.isEmpty() || !columnHeader.getChildren().isEmpty()) {
				if (children.size() > 1) {
					col.setWidth(DOUBLE_ACTION_COLUMN_WIDTH);
					col.setStyle("text-align:center !important");
				}
				current.getChildren().add(col);
				dataGridMinimumWidth += (children.size() > 1) ?
						Integer.parseInt(DOUBLE_ACTION_COLUMN_WIDTH) : SINGLE_ACTION_COLUMN_WIDTH_INTEGER.intValue();
			}
		}

		if (current instanceof DataTable dataTable) {
			String style = dataTable.getStyle();
			dataTable.setStyle(((style == null) ? "" : style + ';') +
					"--skyve-card-breakpoint:" + (dataGridMinimumWidth + 32) + "px");
		}
		return current;
	}

	protected @Nonnull UIComponent createDataTableFilterToggle(@Nonnull String dataTableId) {
		final Button button = (Button) a.createComponent(Button.COMPONENT_TYPE);
		setId(button, null);
		button.setValue(null);
		button.setTitle("Toggle filters");
		button.setIcon(Icons.FONT_FILTER);
		button.setOnclick(String.format("SKYVE.PF.toggleFilters('%s'); return false;", dataTableId));
		return button;
	}

	protected @Nonnull CommandButton createDataGridAddButton(@Nonnull DataGrid grid,
																@Nullable String dataWidgetVar,
																@Nullable String singularDocumentAlias,
																boolean inline,
																@Nullable String dataWidgetBinding,
																@Nullable String disabledCondition) {
		CommandButton result = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(result, null);
		result.setValue(null);
		result.setTitle(sanitiseFacesText("Add a new " + singularDocumentAlias));
		result.setIcon(Icons.FONT_ADD);
		action(result, ImplicitActionName.Add, null, dataWidgetBinding, dataWidgetVar, inline, null);
		result.setProcess(process);
		// if we are in an inline data grid, update the grid on a new record
		if (inline) {
			result.setUpdate("@namingcontainer"); // update the data table - the closest naming container
		}
		else { // else default update
			result.setUpdate(update);
		}
		String disableAddCondition = grid.getDisableAddCondition();
		@SuppressWarnings("java:S3358") // nest ternary if ok here
		String[] createDisabled = (disableAddCondition == null) ?
									((disabledCondition == null) ?
										null :
										new String[] {disabledCondition}) :
									((disabledCondition == null) ?
										new String[] {disableAddCondition} :
										new String[] {disableAddCondition, disabledCondition});
		ValueExpression disabled = createOredValueExpressionFromConditions(createDisabled);
		if (disabled != null) {
			result.setValueExpression("disabled", disabled);
		}

		return result;
	}

	protected @Nonnull CommandButton createDataGridRemoveButton(@Nonnull DataGrid grid, @Nullable String dataWidgetVar, @Nullable String singularDocumentAlias, @Nullable String dataWidgetBinding, @Nullable String disabledCondition) {
		CommandButton result = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(result, null);
		result.setValue(null);
		result.setTitle(sanitiseFacesText("Remove this " + singularDocumentAlias));
		result.setIcon(Icons.FONT_REMOVE);
		result.setProcess(process);
		// We cannot just update the data table ever when removing a row as
		// the grid may go invisible if the last row is removed.
		// There is no performance shortcut we can do as we don't know what is going on
		result.setUpdate(update); // update all forms (by default)

		action(result, ImplicitActionName.Remove, null, dataWidgetBinding, dataWidgetVar, true, grid.getRemovedActions());
		String disableRemoveCondition = grid.getDisableRemoveCondition();
		@SuppressWarnings("java:S3358") // nest ternary if ok here
		String[] removeDisabled = (disableRemoveCondition == null) ?
									((disabledCondition == null) ?
										null :
										new String[] {disabledCondition}) :
									((disabledCondition == null) ?
										new String[] {disableRemoveCondition} :
										new String[] {disableRemoveCondition, disabledCondition});
		if (removeDisabled != null) {
			result.setValueExpression("disabled",
										createOredValueExpressionFromConditions(removeDisabled));
		}
		return result;
	}

	protected @Nonnull CommandButton createDataGridZoomButton(@Nonnull DataGrid grid, @Nullable String dataWidgetVar, @Nullable String singularDocumentAlias, boolean inline, @Nullable String dataWidgetBinding, @Nullable String disabledCondition) {
		CommandButton result = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(result, null);
		result.setValue(null);
		result.setTitle(sanitiseFacesText("Edit this " + singularDocumentAlias));
		result.setIcon(Icons.FONT_ZOOM_IN);
		result.setProcess(process);
		result.setUpdate(update);
		action(result, ImplicitActionName.Navigate, null, dataWidgetBinding, dataWidgetVar, inline, null);
		String disableZoomCondition = grid.getDisableZoomCondition();
		@SuppressWarnings("java:S3358") // nest ternary if ok here
		String[] zoomDisabled = (disableZoomCondition == null) ?
									((disabledCondition == null) ?
										null :
										new String[] {disabledCondition}) :
									((disabledCondition == null) ?
										new String[] {disableZoomCondition} :
										new String[] {disableZoomCondition, disabledCondition});
		if (zoomDisabled != null) {
			result.setValueExpression("disabled",
										createOredValueExpressionFromConditions(zoomDisabled));
		}
		return result;
	}

	@Override
	public @Nonnull UIComponent map(@Nullable UIComponent component,
									@Nonnull MapDisplay map,
									@Nonnull String moduleName,
									@Nonnull String queryName,
									@Nonnull String geometryBinding) {
		if (component != null) {
			return component;
		}
		return map(map, moduleName, queryName, geometryBinding, null);
	}

	@Override
	public @Nonnull UIComponent map(@Nullable UIComponent component, @Nonnull MapDisplay map, @Nonnull String modelName) {
		if (component != null) {
			return component;
		}
		return map(map, null, null, null, modelName);
	}

	private @Nonnull UIComponent map(@Nonnull MapDisplay map,
										@Nullable String moduleName,
										@Nullable String queryName,
										@Nullable String geometryBinding,
										@Nullable String modelName) {
		HtmlPanelGroup result = mapDiv(map);

		UIOutput script = (UIOutput) a.createComponent(UIOutput.COMPONENT_TYPE);

		StringBuilder value = new StringBuilder(128);
		value.append("#{").append(managedBeanName).append(".getMapScript('").append(result.getChildren().get(0).getClientId());
		if (modelName != null) {
			value.append("', null, null, null, '").append(modelName).append("'");
		}
		else {
			value.append("', '").append(moduleName);
			value.append("', '").append(queryName);
			value.append("', '").append(geometryBinding).append("', null");
		}
		LoadingType loading = map.getLoading();
		value.append(", '").append((loading == null) ? LoadingType.eager : loading);
		value.append("', ").append(map.getRefreshTimeInSeconds());
		value.append(", ").append(map.getShowRefreshControls());
		value.append(", null, false, true)}");
		script.setValueExpression("value", ef.createValueExpression(elc, value.toString(), String.class));
		result.getChildren().add(script);

		return result;
	}

	private @Nonnull HtmlPanelGroup mapDiv(@Nonnull RelativeSize widget) {
		HtmlPanelGroup result = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
		result.setLayout("block");
		setId(result, null);

		Integer pixelHeight = widget.getPixelHeight();
		Integer percentageHeight = widget.getPercentageHeight();
		if ((pixelHeight == null) && (percentageHeight == null)) {
			pixelHeight = Integer.valueOf(300);
		}
		setSizeAndTextAlignStyle(result,
									null,
									widget.getPixelWidth(),
									widget.getResponsiveWidth(),
									widget.getPercentageWidth(),
									pixelHeight,
									percentageHeight,
									null);

		HtmlPanelGroup mapDiv = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
		mapDiv.setLayout("block");
		mapDiv.setStyle("margin:0;padding:0;height:100%;width:100%");
		setId(mapDiv, null);
		result.getChildren().add(mapDiv);

		return result;
	}

	@Override
	public @Nonnull EventSourceComponent geometry(@Nullable EventSourceComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull Geometry geometry,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage,
													@Nullable HorizontalAlignment textAlignment) {
		if (component != null) {
			return component;
		}

		HtmlPanelGrid result = (HtmlPanelGrid) a.createComponent(HtmlPanelGrid.COMPONENT_TYPE);
		setId(result, null);
		String id = result.getId();
		setId(result, null); // new id for the panel but we'll use the old id for the text value and the map
		result.setColumns(3);
		result.setColumnClasses(",shrink,");
		Integer pixelWidth = geometry.getPixelWidth();
		if (pixelWidth != null) {
			result.setWidth(pixelWidth + "px");
		}
		else {
			result.setStyleClass("inputComponent");
		}
		List<UIComponent> toAddTo = result.getChildren();

		String binding = geometry.getBinding();
		InputText textField = textField(dataWidgetVar,
											geometry.getBinding(),
											title,
											requiredMessage,
											textAlignment,
											false,
											geometry.getDisabledCondition(),
											formDisabledCondition,
											null,
											null,
											null,
											null,
											null);
		textField.setId(id + "_value");
		toAddTo.add(textField);
		editableGeometry(toAddTo,
							id,
							binding,
							geometry.getType(),
							geometry.getDisabledCondition(),
							formDisabledCondition);
		return new EventSourceComponent(result, textField);
	}

	/**
	 * Add the buttons and overlays etc
	 * 			<h:panelGrid> (from caller)
	 * 				...
	 *				<p:commandButton id="s03" icon="fa-solid fa-globe" title="Map" type="button" />
	 *			    <p:overlayPanel id="s04" for="s03" hideEffect="fade" dynamic="false" showCloseIcon="true" modal="true" style="width:50%;height:310px" onShow="SKYVE.PF.gmap({elementId:'poo',geometryBinding:'boundry',disabled:false})">
	 *					<h:panelGroup layout="block" style="height:280px">
	 *						<h:panelGroup id="poo" layout="block" style="margin:0;padding:0;height:100%;width:100%">
	 *							Loading Map
	 *						</h:panelGroup>
	 *					</h:panelGroup>
	 *			    </p:overlayPanel>
	 *			</h:panelGrid>
	 */
	private void editableGeometry(@Nonnull List<UIComponent> toAddTo,
									@Nonnull String id,
									@Nullable String binding,
									@Nullable GeometryInputType type,
									@Nullable String disabledCondition,
									@Nullable String formDisabledCondition) {
		CommandButton mapButton = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(mapButton, null);
		String mapButtonId = mapButton.getId();
		mapButton.setIcon(Icons.FONT_MAP);
		mapButton.setTitle("Map");
		mapButton.setValue(null);
		mapButton.setType("button"); // no process or update required
		setDisabled(mapButton, disabledCondition, formDisabledCondition);
		// for admin theme
		setSizeAndTextAlignStyle(mapButton, null, Integer.valueOf(30), null, null, Integer.valueOf(30), null, null);
		toAddTo.add(mapButton);

		UIPanel panel = null;
		if (useGeometryDialog()) {
			Dialog dialog = createFullScreenDialog("Map");
			String dialogVar = dialog.getId() + "Dialog";
			dialog.setWidgetVar(dialogVar);
			dialog.setOnHide(UNLOCK_PAGE_SCROLL_SCRIPT);
			mapButton.setOnclick(createPfShowReturnFalseScript(dialogVar));
			panel = dialog;
		}
		else {
			OverlayPanel overlay = (OverlayPanel) a.createComponent(OverlayPanel.COMPONENT_TYPE);
			setId(overlay, null);
			overlay.setFor(mapButtonId);
			overlay.setDynamic(false);
			overlay.setShowCloseIcon(true);
			overlay.setModal(false); // modal on PF8 causes the transparent modal mask to sit over the top of the overlay panel
			overlay.setStyle("width:50%;height:310px");
			panel = overlay;
		}

		MapDisplay display = new MapDisplay();
		if (panel instanceof Dialog) {
			display.setPercentageHeight(Integer.valueOf(100));
		}
		else {
			display.setPixelHeight(Integer.valueOf(280));
		}
		HtmlPanelGroup mapDivs = mapDiv(display);
		UIComponent mapDiv = mapDivs.getChildren().get(0);
		mapDiv.setId(id);
		panel.getChildren().add(mapDivs);

		toAddTo.add(panel);

		// Add the event once mapDiv.getClientId() can be determined as it is added to the component tree
		panel.setValueExpression("onShow", generateMapScriptExpression(mapDiv.getClientId(),
																			binding,
																			type,
																			disabledCondition,
																			formDisabledCondition,
																			false,
																			panel instanceof Dialog));

	}

	/**
	 * Indicates whether editable geometry should use a dialog instead of an
	 * overlay panel.
	 *
	 * @return {@code true} to render the geometry map picker as a dialog
	 */
	@SuppressWarnings("static-method") // Extension hook overridden by responsive builders.
	protected boolean useGeometryDialog() {
		return false;
	}

	@Override
	public @Nonnull EventSourceComponent geometryMap(@Nullable EventSourceComponent component,
														@Nonnull GeometryMap geometry,
														@Nullable String formDisabledCondition,
														@Nullable String title,
														@Nullable String requiredMessage) {
		if (component != null) {
			return component;
		}

		String binding = geometry.getBinding();

		HtmlPanelGroup result = mapDiv(geometry);
		UIComponent mapDiv = result.getChildren().get(0);

		// We use an input text here as there is no change event allowed on HtmlInputHidden
		HtmlInputText hidden = (HtmlInputText) input(HtmlInputText.COMPONENT_TYPE, null, binding, null, requiredMessage, null, null);
		setId(hidden, mapDiv.getId() + "_value");
		hidden.setStyle("display:none");
		result.getChildren().add(hidden);

		UIOutput script = (UIOutput) a.createComponent(UIOutput.COMPONENT_TYPE);
		script.setValueExpression("value", generateMapScriptExpression(mapDiv.getClientId(),
																		geometry.getBinding(),
																		geometry.getType(),
																		geometry.getDisabledCondition(),
																		formDisabledCondition,
																		true));
		result.getChildren().add(script);

		return new EventSourceComponent(result, hidden);
	}

	private @Nonnull ValueExpression generateMapScriptExpression(@Nonnull String mapDivClientId,
																	@Nullable String geometryBinding,
																	@Nullable GeometryInputType type,
																	@Nullable String disabledCondition,
																	@Nullable String formDisabledCondition,
																	boolean includeScriptTag) {
		return generateMapScriptExpression(mapDivClientId,
											geometryBinding,
											type,
											disabledCondition,
											formDisabledCondition,
											includeScriptTag,
											false);
	}

	private @Nonnull ValueExpression generateMapScriptExpression(@Nonnull String mapDivClientId,
																	@Nullable String geometryBinding,
																	@Nullable GeometryInputType type,
																	@Nullable String disabledCondition,
																	@Nullable String formDisabledCondition,
																	boolean includeScriptTag,
																	boolean lockScroll) {
		StringBuilder value = new StringBuilder(128);
		value.append("#{");
		if (lockScroll) {
			value.append('\'').append(LOCK_PAGE_SCROLL_SCRIPT).append(";'.concat(");
		}
		value.append(managedBeanName).append(".getMapScript('").append(mapDivClientId);
		value.append("', null, null, '").append(geometryBinding).append("', null, 'eager', null, null,");
		if (type == null) {
			value.append("null, ");
		}
		else {
			value.append("'").append(type).append("', ");
		}
		if (formDisabledCondition == null) {
			if (disabledCondition != null) {
				value.append(createOredValueExpressionFragmentFromConditions(new String[] {disabledCondition}));
			}
			else {
				value.append("false");
			}
		}
		else {
			if (disabledCondition == null) {
				value.append(createOredValueExpressionFragmentFromConditions(new String[] {formDisabledCondition}));
			}
			else {
				value.append(createOredValueExpressionFragmentFromConditions(new String[] {disabledCondition, formDisabledCondition}));
			}
		}
		value.append(", ").append(includeScriptTag).append(")}");
		if (lockScroll) {
			value.insert(value.length() - 1, ')');
		}
		return ef.createValueExpression(elc, value.toString(), String.class);
	}

	@Override
	public @Nonnull UIComponent chart(@Nullable UIComponent component, @Nonnull Chart chart) {
		if (component != null) {
			return component;
		}
		UIComponent result = null;
		ChartType type = chart.getType();
		switch (type) {
		case bar, horizontalBar:
			result = a.createComponent(BarChart.COMPONENT_TYPE);
			break;
		case doughnut:
			result = a.createComponent(DonutChart.COMPONENT_TYPE);
			break;
		case line, lineArea:
			result = a.createComponent(LineChart.COMPONENT_TYPE);
			break;
		case pie:
			result = a.createComponent(PieChart.COMPONENT_TYPE);
			break;
		case polarArea:
			result = a.createComponent(PolarAreaChart.COMPONENT_TYPE);
			break;
		case radar:
			result = a.createComponent(RadarChart.COMPONENT_TYPE);
			break;
		default:
			throw new IllegalArgumentException("Chart Type " + type + " is not supported.");
		}

		setId(result, null);

		Map<String, Object> attributes = result.getAttributes();
		attributes.put("skyveType", type);
		String modelName = chart.getModelName();
		if (modelName != null) {
			attributes.put("skyveModel", modelName);
		}
		else {
			attributes.put("skyveModel", chart.getModel());
		}
		StringBuilder value = new StringBuilder(64);
		value.append("#{").append(managedBeanName).append(".chartModel}");
		result.setValueExpression("model", ef.createValueExpression(elc, value.toString(), ChartModel.class));

		Integer pixelHeight = chart.getPixelHeight();
		Integer percentageHeight = chart.getPercentageHeight();
		Integer minPixelHeight = chart.getMinPixelHeight();
		// Set a minimum height
		if ((pixelHeight == null) && (percentageHeight == null)) {
			pixelHeight = (minPixelHeight != null) ? minPixelHeight : Integer.valueOf(300);
		}
		setSizeAndTextAlignStyle(result,
									null,
									chart.getPixelWidth(),
									chart.getResponsiveWidth(),
									chart.getPercentageWidth(),
									pixelHeight,
									percentageHeight,
									null);


		return result;
	}

	/*
		<p:dataTable id="list"
						var="row"
						value="#{skyve.getBeans(skyve.bizModuleParameter, skyve.bizDocumentParameter, skyve.queryNameParameter, skyve.modelName)}">
			<f:facet name="header">
				<p:outputPanel>
					Contacts
					<p:button href="./?a=#{WebAction.e.toString()}&amp;m=#{skyve.bizModuleParameter}&amp;d=#{skyve.bizDocumentParameter}" value="New" />
				</p:outputPanel>
			</f:facet>
			<p:column headerText="Name">
				<h:outputText value="#{row['bizKey']}" />
			</p:column>
			<p:column headerText="Actions" style="width:75px">
				<h:outputLink value="./">
					<h:outputText value="Edit" />
					<f:param name="a" value="#{WebAction.e.toString()}" />
					<f:param name="f" value="t" />
					<f:param name="m" value="#{row['bizModule']}" />
					<f:param name="d" value="#{row['bizDocument']}" />
					<f:param name="i" value="#{row['bizId']}" />
				</h:outputLink>
			</p:column>
		</p:dataTable>
	*/
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public @Nonnull UIComponent listGrid(@Nullable UIComponent component,
											@Nonnull String moduleName,
											@Nullable String modelDocumentName,
											@Nullable String modelName,
											@Nonnull String uxui,
											@Nonnull ListModel<Bean> model,
											@Nullable Document owningDocument,
											@Nonnull ListGrid grid,
											@Nullable String stickyHeaderAnchorSelector,
											boolean aggregateQuery) {
		if (component != null) {
			return component;
		}

		if (managedBean != null) {
			BeanMapAdapter currentBean = managedBean.getCurrentBean();
			if (currentBean != null) {
				Bean bean = currentBean.getBean();
				model.setBean(bean);
			}
		}
		Document drivingDocument = model.getDrivingDocument();
		if (drivingDocument == null) {
			throw new IllegalStateException("List model " + model.getClass().getName() + " has no driving document");
		}
		User user = CORE.getUser();
		boolean canCreateDocument = user.canCreateDocument(drivingDocument);
		String owningModuleName = drivingDocument.getOwningModuleName();
		Customer customer = user.getCustomer();
		Module owningModule = customer.getModule(owningModuleName);
		String drivingDocumentName = drivingDocument.getName();

		boolean createRendered = (! aggregateQuery) && (! Boolean.FALSE.equals(grid.getShowAdd()));
		String disableAddCondition = grid.getDisableAddCondition();
		String disabledCondition = grid.getDisabledCondition();
		@SuppressWarnings("java:S3358") // nest ternary if ok here
		String[] createDisabled = (disableAddCondition == null) ?
									((disabledCondition == null) ?
											null :
											new String[] {disabledCondition}) :
									((disabledCondition == null) ?
											new String[] {disableAddCondition} :
											new String[] {disableAddCondition, disabledCondition});
		boolean zoomRendered = (! aggregateQuery) && (! Boolean.FALSE.equals(grid.getShowZoom()));

		DataTable result = (DataTable) a.createComponent(DataTable.COMPONENT_TYPE);
        result.setVar("row");
        result.setLazy(true);
    	result.setRows(50);
		if (stickyHeaderAnchorSelector != null) {
			result.setStickyHeader(true);
			result.setStickyTopAt(stickyHeaderAnchorSelector);
		}


		UIOutput emptyMessage = (UIOutput) a.createComponent(UIOutput.COMPONENT_TYPE);
        emptyMessage.setValue((canCreateDocument && createRendered) ? EMPTY_DATA_TABLE_CAN_ADD_MESSAGE : EMPTY_DATA_TABLE_MESSAGE);
        result.getFacets().put("emptyMessage", emptyMessage);
        result.setSortMode("multiple");

        setId(result, null);
    	result.setWidgetVar(result.getId());

    	String selectedIdBinding = grid.getSelectedIdBinding();
    	if (selectedIdBinding != null) {
    		addDataTableSelection(result, selectedIdBinding, grid.getSelectedActions(), modelName, true);
    	}
    	else if (zoomRendered) {
    		if (grid.getDisableZoomCondition() == null) {
	    		result.setSelectionMode("single");
    		}
    		else {
	    		result.setValueExpression("selectionMode",
	    									ef.createValueExpression(elc, String.format("#{(%s) ? '' : 'single'}",
	    																					createOredValueExpressionFragmentFromConditions(new String[] {grid.getDisableZoomCondition()})),
	    																					String.class));
    		}

	        AjaxBehavior ajax = (AjaxBehavior) a.createBehavior(AjaxBehavior.BEHAVIOR_ID);
	        StringBuilder start = new StringBuilder(64);
	        start.append("var s=PF('").append(result.getId()).append("').selection[0];SKYVE.PF.pushHistory('");
			start.append("?a=").append(WebAction.e.toString()).append("&m='+s.substring(s.indexOf('.') + 1)+");
			start.append("'&d='+s.substring(s.indexOf('#') + 1, s.indexOf('.'))+");
			start.append("'&i='+s.substring(0, s.indexOf('#')));return false;");
			ajax.setOnstart(start.toString());
	        result.addClientBehavior("rowSelect", ajax);
    	}

        // Write out getLazyDataModel call as the value
        StringBuilder modelExpression = new StringBuilder(128);
		modelExpression.append("#{").append(managedBeanName).append(".getLazyDataModel('").append(moduleName).append("','");
		if (grid.getQueryName() != null) {
			modelExpression.append(drivingDocumentName).append("','").append(modelName).append("',null,");
		}
		else {
			modelExpression.append(modelDocumentName).append("',null,'").append(modelName).append("',");
		}

		// Add filter parameters to getLazyDataModel call
		StringBuilder createUrlParams = null;
		List<FilterParameter> filterParameters = grid.getFilterParameters();
		List<Parameter> parameters = grid.getParameters();
		if ((! filterParameters.isEmpty()) || (! parameters.isEmpty())) {
			createUrlParams = new StringBuilder(64);
			modelExpression.append('[');
			for (FilterParameter param : filterParameters) {
				String name = param.getFilterBinding();
				String binding = param.getValueBinding();
				String value = param.getValue();

				createUrlParams.append('&').append(name).append('=');
				modelExpression.append("['").append(name).append("','");
				modelExpression.append(param.getOperator()).append("',");
				if (binding != null) {
					createUrlParams.append("#{").append(managedBeanName).append(".currentBean['");
					Attribute targetAttribute = null;
					try {
						if (owningDocument != null) {
							Module m = customer.getModule(owningDocument.getOwningModuleName());
							TargetMetaData target = BindUtil.getMetaDataForBinding(customer, m, owningDocument, binding);
							targetAttribute = target.getAttribute();
						}
					}
					catch (@SuppressWarnings("unused") MetaDataException e) {
						// binding is not an attribute
					}
					if ((targetAttribute instanceof Association) || (targetAttribute instanceof InverseOne)) {
						createUrlParams.append(binding).append(".bizId']}");
					}
					else {
						createUrlParams.append('{').append(binding).append("}']}");
					}
					modelExpression.append("'{").append(binding).append("}'],");
				}
				else {
					if (value == null) {
						modelExpression.append("null],");
					}
					else {
						createUrlParams.append(value);
						modelExpression.append("'").append(value).append("'],");
					}
				}
			}
			for (Parameter param : parameters) {
				String name = param.getName();
				String binding = param.getValueBinding();
				String value = param.getValue();

				createUrlParams.append('&').append(name).append('=');
				modelExpression.append("['").append(name).append("',");
				if (binding != null) {
					createUrlParams.append("#{").append(managedBeanName).append(".currentBean['");
					Attribute targetAttribute = null;
					try {
						TargetMetaData target = BindUtil.getMetaDataForBinding(customer, owningModule, drivingDocument, binding);
						targetAttribute = target.getAttribute();
					}
					catch (@SuppressWarnings("unused") MetaDataException e) {
						// binding is not an attribute
					}
					if ((targetAttribute instanceof Association) || (targetAttribute instanceof InverseOne)) {
						createUrlParams.append(binding).append(".bizId']}");
					}
					else {
						createUrlParams.append('{').append(binding).append("}']}");
					}
					modelExpression.append("'{").append(binding).append("}'],");
				}
				else {
					if (value == null) {
						modelExpression.append("null],");
					}
					else {
						createUrlParams.append(value);
						modelExpression.append("'").append(value).append("'],");
					}
				}
			}
			modelExpression.setLength(modelExpression.length() - 1); // remove last comma
			modelExpression.append("])}");
		}
		else {
			modelExpression.append("null)}");
		}

		result.setValueExpression("value", ef.createValueExpression(elc, modelExpression.toString(), SkyveLazyDataModel.class));

		boolean showFilter = (! Boolean.FALSE.equals(grid.getShowFilter()));
		if (showFilter) {
			result.setFilterDelay(500);
		}

		List<UIComponent> children = result.getChildren();
        addListGridDataColumns(model, children, showFilter, result.getWidgetVar(), uxui);
        if ((canCreateDocument && createRendered) || zoomRendered || showFilter) {
        	final UIComponent actionColumn = createListGridActionColumn(owningModuleName,
									        								drivingDocumentName,
									        								canCreateDocument,
									        								createRendered,
									        								createDisabled,
									        								(createUrlParams == null) ? null : createUrlParams.toString(),
									        								zoomRendered,
									        								grid.getDisableZoomCondition(),
									        								showFilter,
																			result.getId(),
																			grid.getProperties());
			children.add(actionColumn);
        }

    	return result;
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	protected void addDataTableSelection(@Nonnull DataTable table,
										@Nonnull String selectedIdBinding,
										@Nullable List<EventAction> selectedActions,
										@Nullable String source,
										boolean rowKeyFromModel) {
		table.setSelectionMode("single");
		if (! rowKeyFromModel) {
			table.setValueExpression("rowKey", ef.createValueExpression(elc, String.format("#{%s['bizId']}", table.getVar()), String.class));
		}
		Map<String, Object> attributes = table.getAttributes();
		attributes.put("selectedIdBinding", selectedIdBinding);
		table.setValueExpression("selection", ef.createValueExpression(elc, String.format("#{%s.selectedRow}", managedBeanName), BeanMapAdapter.class));

		AjaxBehavior ajax = (AjaxBehavior) a.createBehavior(AjaxBehavior.BEHAVIOR_ID);
		if (selectedActions != null) {
			ActionFacesAttributes actionAttributes = determineActionFacesAttributes(selectedActions);
			if (actionAttributes.actionName == null) { // when no selected action defined (collection is empty)
				ajax.setProcess((actionAttributes.process == null) ? "@this" : actionAttributes.process);
				ajax.setUpdate((actionAttributes.update == null) ? "@none" : actionAttributes.update);
			}
			else {
				attributes.put("actionName", actionAttributes.actionName);
				if (Boolean.TRUE.toString().equals(actionAttributes.actionName) ||
						Boolean.FALSE.toString().equals(actionAttributes.actionName)) {
					attributes.put("source", source);
				}
				ajax.setProcess((actionAttributes.process == null) ? process : actionAttributes.process);
				ajax.setUpdate((actionAttributes.update == null) ? update : actionAttributes.update);
			}
        }
        else {
			ajax.setProcess("@this");
        	ajax.setUpdate("@none");
        }

		String expression = String.format("#{%s.selectGridRow}", managedBeanName);
		MethodExpression me = ef.createMethodExpression(elc, expression, null, new Class[0]);
		ajax.addAjaxBehaviorListener(new AjaxBehaviorListenerImpl(me, me));
        table.addClientBehavior("rowSelect", ajax);
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	protected void addListGridDataColumns(@Nonnull ListModel<? extends Bean> model,
											@Nonnull List<UIComponent> componentChildrenToAddTo,
											boolean showFilter,
											@Nonnull String tableVar,
											@Nonnull String uxui) {
		Customer customer = CORE.getUser().getCustomer();
		Document document = model.getDrivingDocument();
		if (document == null) {
			throw new IllegalStateException("List model " + model.getClass().getName() + " has no driving document");
		}
		Module module = customer.getModule(document.getOwningModuleName());
		Customisations customisations = CORE.getCustomisations();

		columnPriority = 1;

		for (MetaDataQueryColumn queryColumn : model.getColumns()) {
			MetaDataQueryProjectedColumn projectedQueryColumn = (queryColumn instanceof MetaDataQueryProjectedColumn projected) ?
																	projected :
																	null;
			if (queryColumn.isHidden() ||
					((projectedQueryColumn != null) && (! projectedQueryColumn.isProjected()))) {
				continue;
			}

			String name = queryColumn.getName();
			String binding = queryColumn.getBinding();
			// Sort out a display name and filter facet
			String displayName = model.determineColumnTitle(queryColumn);
			UIComponent specialFilterComponent = null;
			AttributeType attributeType = AttributeType.text;
			DomainType domainType = null;
			if (binding != null) {
				TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
				Attribute targetAttribute = target.getAttribute();
				if (targetAttribute != null) {
					attributeType = targetAttribute.getAttributeType();
					domainType = targetAttribute.getDomainType();
					if (showFilter &&
							(projectedQueryColumn != null) &&
							projectedQueryColumn.isFilterable() &&
							(domainType != DomainType.dynamic)) {
						specialFilterComponent = createSpecialColumnFilterFacetComponent(document,
																							binding,
																							targetAttribute,
																							tableVar);
					}
				}
			}

			// Create the column
			Column column = (Column) a.createComponent(Column.COMPONENT_TYPE);
			setId(column, null);
			putOutputTextFacetValueOrValueExpression(column, "header", displayName, true);
			column.setResponsivePriority(columnPriority);
			column.setStyleClass("hiddenFilter");
			if (columnPriority < 6) {
				columnPriority++;
			}
			column.setField((name != null) ? name : binding);

			// Unbound columns or content columns or unsortable columns should be set unsortable
			if ((binding == null) || (projectedQueryColumn == null) || (! projectedQueryColumn.isSortable())) {
				column.setSortable(false);
			}
			else {
				column.setValueExpression("sortBy",
											// NB no need to sanitise and escape here as the SkyveLazyDataModel does this to the underlying data
											createValueExpressionFromFragment("row", true, binding, true, null, Object.class, false, Sanitisation.none));
			}

			// Unbound columns, content columns, unfilterable columns, or dynamic domain columns should be set unfilterable
			if ((binding != null) &&
					showFilter &&
					(projectedQueryColumn != null) &&
					projectedQueryColumn.isFilterable() &&
					(domainType != DomainType.dynamic)) {
				column.setValueExpression("filterBy",
											// NB no need to sanitise and escape here as the SkyveLazyDataModel does this to the underlying data
											createValueExpressionFromFragment("row", true, binding, true, null, Object.class, false, Sanitisation.none));
				if (specialFilterComponent != null) {
					column.getFacets().put("filter", specialFilterComponent);
				}
			}
			else {
				column.setFilterable(false);
			}

			// Column styling
			StringBuilder style = new StringBuilder(64);
			Integer pixelWidth = queryColumn.getPixelWidth();
			if (pixelWidth == null) {
				pixelWidth = customisations.determineDefaultColumnWidth(uxui, attributeType);
			}
			HorizontalAlignment alignment = queryColumn.getAlignment();
			if (alignment == null) {
				alignment = customisations.determineDefaultColumnTextAlignment(uxui, attributeType);
			}

			String value = null;
			if (projectedQueryColumn != null) { // projected column
				FormatterName formatterName = projectedQueryColumn.getFormatterName();
				String customFormatterName = projectedQueryColumn.getCustomFormatterName();
				String formatter = null;
				if (formatterName != null) {
					formatter = formatterName.name();
				}
				else if (customFormatterName != null) {
					formatter = customFormatterName;
				}
				if (formatter != null) {
					value = new StringBuilder(64).append("#{row['{").append((name != null) ? name : binding).append('|').append(formatter).append("}']}").toString();
				}
				else {
					value = new StringBuilder(64).append("#{row['{").append((name != null) ? name : binding).append("}']}").toString();
				}
			}
			else { // content column
				MetaDataQueryContentColumn contentColumn = (MetaDataQueryContentColumn) queryColumn;
				DisplayType display = contentColumn.getDisplay();
				String emptyThumbnailRelativeFile = contentColumn.getEmptyThumbnailRelativeFile();
				Integer pixelHeight = contentColumn.getPixelHeight();
				String href = String.format("'content?_n='.concat(row['%s']).concat('&_doc=').concat(row['%s']).concat('.').concat(row['%s']).concat('&_b=%s')",
												binding,
												Bean.MODULE_KEY,
												Bean.DOCUMENT_KEY,
												binding);

				if (DisplayType.thumbnail.equals(display)) {
					@SuppressWarnings("java:S3358") // nest ternary if ok here
					String width = (pixelWidth == null) ?
			    						((pixelHeight == null) ? "64" : pixelHeight.toString()) :
										pixelWidth.toString();
					@SuppressWarnings("java:S3358") // nest ternary if ok here
					String height = (pixelHeight == null) ?
										((pixelWidth == null) ? "64" : pixelWidth.toString()) :
										pixelHeight.toString();

					// Adjust the table column
					// set content columns to have a padding of 5px on the left and right as the image served takes up
					// all of the available <td/>'s allotted space.
					// Also, increase the columns pixel width by 10px
					style.append("padding-left:5px;padding-right:5px;");
					pixelWidth = Integer.valueOf(Integer.parseInt(width) + 10);

					String empty = "''";
					if (emptyThumbnailRelativeFile != null) {
						empty = String.format("'<img src=\"resources?_n=%s'.concat('&_doc=').concat(row['%s']).concat('.').concat(row['%s']).concat('&_w=%s&_h=%s\" style=\"width:%spx;height:%spx;object-fit:contain\"/>')",
												emptyThumbnailRelativeFile,
												Bean.MODULE_KEY,
												Bean.DOCUMENT_KEY,
												width,
												height,
												width,
												height);
					}
					value = String.format("#{(empty row['%s']) ? %s : '<a href=\"'.concat(%s).concat('\" style=\"border:0\" target=\"_blank\"><img src=\"').concat(%s).concat('&_w=%s&_h=%s\" style=\"width:%spx;height:%spx;object-fit:contain\"/></a>')}",
											binding,
											empty,
											href,
											href,
					                		width,
					                		height,
						            		width,
						            		height);
				}
				else if (DisplayType.link.equals(display)) {
					value = String.format("#{(empty row['%s']) ? '' : '<a href=\"'.concat(%s).concat('\" style=\"border:0\" target=\"_blank\">Content</a>')}",
											binding,
											href);

				}
			}

			// Finish the column styling
			if (pixelWidth != null) {
				style.append("width:").append(pixelWidth).append("px;");
			}
			style.append("text-align:").append(alignment.toTextAlignmentString()).append(" !important;");

			if (! style.isEmpty()) {
				column.setStyle(style.toString());
			}

			HtmlOutputText outputText = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
			outputText.setValueExpression("value", ef.createValueExpression(elc, value, Object.class));
			outputText.setEscape(false);
			column.getChildren().add(outputText);
			componentChildrenToAddTo.add(column);
		}
	}

	protected @Nullable UIComponent createSpecialColumnFilterFacetComponent(@Nonnull Document modelDrivingDocument,
																				@Nonnull String columnBinding,
																				@Nonnull Attribute columnAttribute,
																				@Nonnull String tableVar) {
		// To keep the appropriate length of the filter input components inside the data table columns,
		// A <div style="display:flex" /> should be used, but nesting the control in a div breaks
		// the filtering processing of faces...so instead, the <div class=".ui-column-customfilter" />
		// already rendered by PF data table is hijacked into a flexbox in prime.css.
		UIComponent result = null;

		if (DomainType.constant.equals(columnAttribute.getDomainType())) {
			HtmlSelectOneMenu s = selectOneMenu(null, null, null, null, null, null, null);
			s.setStyle("width:100%");
			s.setOnchange(String.format("PF('%s').filter()", tableVar));
			UISelectItems i = selectItems(modelDrivingDocument.getOwningModuleName(),
											modelDrivingDocument.getName(),
											null,
											columnBinding,
											true);
			s.getChildren().add(i);
			result = s;
		}
		else {
			AttributeType type = columnAttribute.getAttributeType();
			if (AttributeType.bool.equals(type)) {
				TriStateCheckbox cb = (TriStateCheckbox) checkBoxInput(null, null, null, null, null, null, true);
				cb.setOnchange(String.format("PF('%s').filter()", tableVar));
				result = cb;
			}
		}

		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull UIComponent createListGridActionColumn(@Nonnull String moduleName,
													            @Nonnull String documentName,
													            boolean canCreateDocument,
													            boolean createRendered,
													            @Nullable String[] createDisabledConditions,
													            @Nullable String createUrlParams,
													            boolean zoomRendered,
													            @Nullable String zoomDisabledCondition,
													            boolean showFilter,
													            @Nonnull String parentId,
													            @Nonnull Map<String, String> properties) {
		Column column = (Column) a.createComponent(Column.COMPONENT_TYPE);
		column.setResponsivePriority(1);
		column.setWidth(SINGLE_ACTION_COLUMN_WIDTH);
		column.setStyle("text-align:center !important");

		// column header is a vertical flex with a little bit of space between the 2 buttons if needed
		final HtmlPanelGroup columnHeader = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
		columnHeader.setLayout("block");
		columnHeader.setStyle("display:flex;flex-direction:column;height:80px;justify-content:space-evenly;align-items:center");
		column.getFacets().put("header", columnHeader);
		List<UIComponent> columnHeaderChildren = columnHeader.getChildren();

		if (showFilter) {
			final UIComponent filterToggle = createDataTableFilterToggle(parentId);
			columnHeaderChildren.add(filterToggle);
		}

		if (canCreateDocument && createRendered) {
			CommandButton button = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
			setId(button, null);
			button.setValue(null);
			button.setTitle("New record");
			button.setIcon(Icons.FONT_NEW);
			button.setType("button"); // no process or update required
			ValueExpression disabled = createOredValueExpressionFromConditions(createDisabledConditions);
			if (disabled != null) {
				button.setValueExpression("disabled", disabled);
			}
			if (createUrlParams != null) {
				StringBuilder value = new StringBuilder(128);
				value.append("SKYVE.PF.pushHistory(\\'./?a=").append(WebAction.e.toString());
				value.append("&m=").append(moduleName);
				value.append("&d=").append(documentName);
				value.append(createUrlParams);
				value.append("\\');return false");
				button.setValueExpression("onclick", ef.createValueExpression(elc, value.toString(), String.class));
			}
			else {
				StringBuilder value = new StringBuilder(128);
				value.append("SKYVE.PF.pushHistory('./?a=").append(WebAction.e.toString());
				value.append("&m=").append(moduleName);
				value.append("&d=").append(documentName);
				value.append("');return false");
				button.setOnclick(value.toString());
			}
			columnHeaderChildren.add(button);
		}
		else {
			column.setHeaderText("");
		}

		if (zoomRendered) {
			final UIComponent button = createListGridZoomButton(zoomDisabledCondition, properties);
			column.getChildren().add(button);
		}

		return column;
	}

	protected @Nonnull UIComponent createListGridZoomButton(@Nullable String zoomDisabledCondition,
															@SuppressWarnings({"unused", "java:S1172"}) @Nonnull Map<String, String> properties) {
		final CommandButton button = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(button, null);
		button.setValue(null);
		button.setTitle("View Detail");
		button.setIcon(Icons.FONT_ZOOM_IN);
		button.setType("button"); // no process or update required
		if (zoomDisabledCondition != null) {
			button.setValueExpression("disabled",
					createValueExpressionFromCondition(zoomDisabledCondition, null));
		}
		StringBuilder value = new StringBuilder(128);
		value.append("SKYVE.PF.pushHistory(\\'./?a=").append(WebAction.e.toString());
		value.append("&m=#{row['bizModule']}&d=#{row['bizDocument']}&i=#{row['bizId']}\\');return false");
		button.setValueExpression("onclick", ef.createValueExpression(elc, value.toString(), String.class));

		return button;
	}

	@Override
	public @Nonnull UIComponent listGridContextMenu(@Nullable UIComponent component,
														@Nonnull String listGridId,
														@Nonnull ListGrid grid) {
		if (component != null) {
			return component;
		}

		StringBuilder script = new StringBuilder();

		// create context menu
		ContextMenu result = (ContextMenu) a.createComponent(ContextMenu.COMPONENT_TYPE);
		result.setFor(listGridId); // Set the target DataTable
		List<UIComponent> items = result.getChildren();

		ValueExpression disableZoom = null;
		String disableZoomCondition = grid.getDisableZoomCondition();
		if (disableZoomCondition != null) {
			disableZoom = createValueExpressionFromCondition(disableZoomCondition, null);
		}

		// Add Zoom In menu item
		UIMenuItem item = (UIMenuItem) a.createComponent(UIMenuItem.COMPONENT_TYPE);
		item.setValue("View Detail");
		item.setIcon(Icons.FONT_ZOOM_IN);
		item.setUrl("#");
		script.append("var s=PF('").append(listGridId).append("').selection[0];SKYVE.PF.pushHistory('");
		script.append("?a=").append(WebAction.e.toString()).append("&m='+s.substring(s.indexOf('.') + 1)+");
		script.append("'&d='+s.substring(s.indexOf('#') + 1, s.indexOf('.'))+");
		script.append("'&i='+s.substring(0, s.indexOf('#')));return false;");
		item.setOnclick(script.toString());
		if (disableZoom != null) {
			item.setValueExpression("disabled", disableZoom);
		}
		items.add(item);

		// Add zoom In New Tab menu item
		item = (UIMenuItem) a.createComponent(UIMenuItem.COMPONENT_TYPE);
		item.setValue("Popout Detail");
		item.setIcon("fa-solid fa-share-from-square");
		item.setUrl("#");
		script.setLength(0);
		script.append("var s=PF('").append(listGridId).append("').selection[0];window.open('");
		script.append("?a=").append(WebAction.e.toString()).append("&m='+s.substring(s.indexOf('.') + 1)+");
		script.append("'&d='+s.substring(s.indexOf('#') + 1, s.indexOf('.'))+");
		script.append("'&i='+s.substring(0, s.indexOf('#')),'_blank');return false;");
		item.setOnclick(script.toString());
		if (disableZoom != null) {
			item.setValueExpression("disabled", disableZoom);
		}
		items.add(item);

		return result;
	}

	/*
	 * List Repeater is just like a list grid - a data table but...
	 * The grid column headers can be turned off (uses prime.css)
	 * The grid (borders) can be turned off (uses prime.css)
	 * It implements infinite scrolling instead of the page controls.
	 * Any bound columns are editable inline.
	 * There is no action column.
	 * No CRUD.
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public @Nonnull UIComponent listRepeater(@Nullable UIComponent component,
												@Nullable String modelDocumentName,
												@Nullable String modelName,
												@Nonnull String uxui,
												@Nonnull ListModel<Bean> model,
												@Nullable List<FilterParameter> filterParameters,
												@Nullable List<Parameter> parameters,
												boolean showColumnHeaders,
												boolean showGrid) {
		if (component != null) {
			return component;
		}

		if (managedBean != null) {
			BeanMapAdapter currentBean = managedBean.getCurrentBean();
			if (currentBean != null) {
				Bean bean = currentBean.getBean();
				model.setBean(bean);
			}
		}
		Document drivingDocument = model.getDrivingDocument();
		if (drivingDocument == null) {
			throw new IllegalStateException("List model " + model.getClass().getName() + " has no driving document");
		}
		String moduleName = drivingDocument.getOwningModuleName();
		String drivingDocumentName = drivingDocument.getName();

		DataTable result = (DataTable) a.createComponent(DataTable.COMPONENT_TYPE);
        result.setVar("row");
        result.setPaginator(false);
        result.setLazy(true);
        result.setEmptyMessage("");

        setId(result, null);
    	result.setWidgetVar(result.getId());


        // Write out getLazyDataModel call as the value
        StringBuilder value = new StringBuilder(64);
		value.append("#{").append(managedBeanName).append(".getLazyDataModel('").append(moduleName).append("','");
		if (model instanceof DocumentQueryListModel) {
			value.append(drivingDocumentName).append("','").append(modelName).append("',null,");
		}
		else {
			value.append(modelDocumentName).append("',null,'").append(modelName).append("',");
		}

		// Add filter parameters to getLazyDataModel call
		if (((filterParameters != null) && (! filterParameters.isEmpty())) ||
				((parameters != null) && (! parameters.isEmpty()))) {
			value.append('[');
			if (filterParameters != null) {
				for (FilterParameter param : filterParameters) {
					String name = param.getFilterBinding();
					value.append("['").append(name).append("','");
					value.append(param.getOperator()).append("','");
					String binding = param.getValueBinding();
					if (binding != null) {
						value.append('{').append(binding).append("}'],");
					}
					else {
						value.append(param.getValue()).append("'],");
					}
				}
			}
			if (parameters != null) {
				for (Parameter param : parameters) {
					value.append("['").append(param.getName()).append("','");
					String binding = param.getValueBinding();
					if (binding != null) {
						value.append('{').append(binding).append("}'],");
					}
					else {
						value.append(param.getValue()).append("'],");
					}
				}
			}
			value.setLength(value.length() - 1); // remove last comma
			value.append("])}");
		}
		else {
			value.append("null)}");
		}

		result.setValueExpression("value", ef.createValueExpression(elc, value.toString(), SkyveLazyDataModel.class));

        List<UIComponent> children = result.getChildren();
        addListGridDataColumns(model, children, false, result.getWidgetVar(), uxui);

        result.setStyleClass(repeaterStyleClass(showColumnHeaders, showGrid));
        result.setEmptyMessage("");
        result.setReflow(true);

        result.setScrollable(true);
        result.setScrollRows(50);
		result.setLiveScroll(true);

        return result;
	}

	private static @Nonnull String repeaterStyleClass(boolean showColumnHeaders, boolean showGrid) {
        StringBuilder result = new StringBuilder(64);
        result.append("repeater");
        if (! showColumnHeaders) {
        	result.append(" repeater-no-headers");
        }
        if (! showGrid) {
        	result.append(" repeater-no-border");
        }
		return result.toString();
	}

	/**
	 * Creates a PrimeFaces pick-list with source and target caption facets.
	 *
	 * <p>Side effects: creates and IDs the pick-list and caption components, binds
	 * pick-list value/item expressions, and mutates the pick-list facet map.
	 * Caption metadata remains raw until each caption output component applies its
	 * escape flag; omitted captions use renderer-owned fallback text.
	 *
	 * @param component existing wrapper component to reuse; when non-{@code null}, returned unchanged
	 * @param candidatesHeading raw candidates-list heading and nullable escape flag; may be {@code null}
	 * @param membersHeading raw members-list heading and nullable escape flag; may be {@code null}
	 * @param membership list-membership metadata
	 * @return existing wrapper or configured pick-list wrapper; never {@code null} when newly created
	 */
	@Override
	public @Nonnull EventSourceComponent listMembership(@Nullable EventSourceComponent component,
														@Nullable EscapableText candidatesHeading,
														@Nullable EscapableText membersHeading,
														@Nonnull ListMembership membership) {
		if (component != null) {
			return component;
		}

		PickList result = (PickList) a.createComponent(PickList.COMPONENT_TYPE);
		setId(result, null);
		result.setShowSourceControls(false);
		result.setShowTargetControls(false);
		result.setShowSourceFilter(false);
		result.setShowTargetFilter(false);
		result.setResponsive(true);

        StringBuilder value = new StringBuilder(128);
        value.append("#{").append(managedBeanName).append(".dualListModels['");
        value.append(membership.getBinding()).append("']}");
        result.setValueExpression("value", ef.createValueExpression(elc, value.toString(), DualListModel.class));
		result.setConverter(new AssociationPickListConverter());

        result.setVar("item");
        result.setValueExpression("itemValue", ef.createValueExpression(elc, "#{item}", DomainValue.class));
        result.setValueExpression("itemLabel", ef.createValueExpression(elc, "#{item.localisedDescription}", String.class));

        Map<String, UIComponent> facets = result.getFacets();
		UIOutput text = outputText(defaultedCaption(candidatesHeading, "Candidates"));
		facets.put("sourceCaption", text);
		text = outputText(defaultedCaption(membersHeading, "Members"));
		facets.put("targetCaption", text);
		return new EventSourceComponent(result, result);
	}

	/**
	 * Creates the pick-list as the other overload does, and shows its target controls (the move up and down buttons of
	 * the members list) when the membership's collection is ordered, so that a user can put its members in a new order.
	 * The members are gathered in the order the list shows them (see {@code SkyveDualListModelMap.gather()}).
	 *
	 * @param component existing wrapper component to reuse; when non-{@code null}, returned unchanged
	 * @param candidatesHeading raw candidates-list heading and nullable escape flag; may be {@code null}
	 * @param membersHeading raw members-list heading and nullable escape flag; may be {@code null}
	 * @param membership list-membership metadata
	 * @param ordered whether the membership's collection is ordered
	 * @return existing wrapper or configured pick-list wrapper
	 */
	@Override
	public @Nonnull EventSourceComponent listMembership(@Nullable EventSourceComponent component,
														@Nullable EscapableText candidatesHeading,
														@Nullable EscapableText membersHeading,
														@Nonnull ListMembership membership,
														boolean ordered) {
		if (component != null) {
			return component;
		}
		EventSourceComponent result = listMembership(null, candidatesHeading, membersHeading, membership);
		if (ordered && (result.getComponent() instanceof PickList pickList)) {
			pickList.setShowTargetControls(true);
		}
		return result;
	}

	@Override
	public @Nonnull EventSourceComponent checkBox(@Nullable EventSourceComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull CheckBox checkBox,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage) {
		if (component != null) {
			return component;
		}

		UIInput result = checkBoxInput(dataWidgetVar,
									checkBox.getBinding(),
									title,
									requiredMessage,
									checkBox.getDisabledCondition(),
									formDisabledCondition,
									! Boolean.FALSE.equals(checkBox.getTriState()));
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent colourPicker(@Nullable EventSourceComponent component,
														@Nullable String dataWidgetVar,
														@Nonnull ColourPicker colour,
														@Nullable String formDisabledCondition,
														@Nullable String title,
														@Nullable String requiredMessage,
														@Nullable HorizontalAlignment textAlignment) {
		if (component != null) {
			return component;
		}

		ColorPicker result = colourPicker(dataWidgetVar,
											colour.getBinding(),
											title,
											requiredMessage,
											textAlignment,
											colour.getDisabledCondition(),
											formDisabledCondition,
											colour.getPixelWidth());
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent combo(@Nullable EventSourceComponent component,
												@Nullable String dataWidgetVar,
												@Nonnull Combo combo,
												@Nullable String formDisabledCondition,
												@Nullable String title,
												@Nullable String requiredMessage) {
		if (component != null) {
			return component;
		}

		String binding = combo.getBinding();
		HtmlSelectOneMenu result = selectOneMenu(dataWidgetVar,
													binding,
									                title,
									                requiredMessage,
									                combo.getDisabledCondition(),
									                formDisabledCondition,
									                null);
		UISelectItems i = selectItems(null, null, dataWidgetVar, binding, true);
		result.getChildren().add(i);

		return new EventSourceComponent(result, result);
	}

	/**
	 * Creates the PrimeFaces component tree for a unified content widget.
	 *
	 * <p>Side effects: creates JSF components, value expressions, and upload/markup
	 * menu actions. Auto display mode renders one link, image, and video candidate
	 * and lets server-classified media-kind expressions choose which candidate is
	 * visible.
	 *
	 * @param component existing component to preserve, or {@code null}
	 * @param dataWidgetVar data widget variable, or {@code null}
	 * @param content content widget metadata; must not be {@code null}
	 * @param formDisabledCondition form disabled condition, or {@code null}
	 * @param title field title, or {@code null}
	 * @param requiredMessage optional required-field message, or {@code null}
	 * @param textAlignment text alignment, or {@code null}
	 * @param formContext whether the widget is rendered in a form rather than a grid
	 * @param imageUpload whether uploads should use the image upload route during
	 *        the Phase 3 legacy upload-page seam
	 * @return the existing component when supplied, otherwise a new panel grid; never
	 *         {@code null}
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public @Nonnull UIComponent content(@Nullable UIComponent component,
											@Nullable String dataWidgetVar,
											@Nonnull ContentUpload content,
											@Nullable String formDisabledCondition,
											@Nullable String title,
											@Nullable String requiredMessage,
											@Nullable HorizontalAlignment textAlignment,
											boolean formContext,
											boolean imageUpload) {
		if (component != null) {
			return component;
		}

		HtmlPanelGrid result = (HtmlPanelGrid) a.createComponent(HtmlPanelGrid.COMPONENT_TYPE);
		setId(result, null);
		boolean editable = (! Boolean.FALSE.equals(content.getEditable()));
		boolean phoneResponsiveMedia = content.getPixelWidth() == null && content.getPixelHeight() == null;
		result.setColumns(editable ? 2 : 1);
		if (phoneResponsiveMedia) {
			result.setStyleClass("skyveContentPhoneResponsive");
		}
		String id = result.getId();
		List<UIComponent> toAddTo = result.getChildren();

		String binding = content.getBinding();
		if (binding == null) { // ViewValidator rejects a content widget with no binding
			throw new MetaDataException("A content widget has no binding");
		}
		@Nonnull String sanitisedBinding = Objects.requireNonNull(BindUtil.sanitiseBinding(binding), "sanitised binding");
		ContentDisplay display = content.getResolvedDisplay();
		boolean auto = ContentDisplay.auto.equals(display);
		boolean showMarkup = isContentMarkupAllowed(content, display);
		String disabledCondition = content.getDisabledCondition();
		List<UIComponent> mediaChildren = toAddTo;
		if (auto) {
			HtmlPanelGroup mediaGroup = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
			setId(mediaGroup, null);
			toAddTo.add(mediaGroup);
			mediaChildren = mediaGroup.getChildren();
		}

		ContentCapture capture = content.getResolvedCapture();
		boolean fullUploadDialog = editable && useContentUploadDialog(imageUpload, display, capture);
		@SuppressWarnings("java:S3358") // nest ternary if ok here
		String uploadOnclick = editable ? createDisabledAwareOnclick(createContentUploadOnclick(id,
																									sanitisedBinding,
																									id + "_" + sanitisedBinding + "Overlay",
																									display,
																									capture,
																									auto ? companionFieldName(binding) : null,
																									dataWidgetVar,
																									fullUploadDialog),
																		disabledCondition,
																		formDisabledCondition)
										: null;

		if (ContentDisplay.link.equals(display) || auto) {
			HtmlOutputLink link = contentLink(content.getPixelWidth(), textAlignment, dataWidgetVar, binding, uploadOnclick);
			link.setId(String.format("%s_%s_link", id, sanitisedBinding));
			if (auto) {
				setAutoContentVisibleStyleClass(link, dataWidgetVar, binding, "link");
			}
			mediaChildren.add(link);
		}
		String placeholderUploadOnclick = null;
		if (editable && (ContentDisplay.image.equals(display) || auto)) {
			placeholderUploadOnclick = uploadOnclick;
		}
		if (ContentDisplay.image.equals(display) || auto) {
			HtmlPanelGroup image = contentGraphicImage(resolveImageWidth(content),
														null,
														null,
														resolveImageHeight(content),
														null,
														binding,
														dataWidgetVar,
														phoneResponsiveMedia ? "skyveContentResponsiveImage" : null,
														placeholderUploadOnclick);
			image.getChildren().get(0).setId(String.format("%s_%s_image", id, sanitisedBinding));
			if (auto) {
				setAutoContentVisibleStyleClass(image, dataWidgetVar, binding, "image");
			}
			mediaChildren.add(image);
		}
		if (ContentDisplay.video.equals(display) || auto) {
			String placeholderVideoUploadOnclick = editable ? uploadOnclick : null;
			String videoId = String.format("%s_%s_video", id, sanitisedBinding);
			HtmlOutputText video = contentVideo(resolveVideoWidth(content),
												resolveVideoHeight(content),
												binding,
												dataWidgetVar,
												videoId,
												phoneResponsiveMedia,
												placeholderVideoUploadOnclick);
			if (auto) {
				setAutoContentVisibleStyleClass(video, dataWidgetVar, binding, "video");
			}
			mediaChildren.add(video);
		}
		if (editable) {
			editableContent(toAddTo,
								id,
								dataWidgetVar,
								binding,
								sanitisedBinding,
								requiredMessage,
								disabledCondition,
								formDisabledCondition,
								imageUpload,
								showMarkup,
								auto,
								display,
								capture);
		}

		return result;
	}

	/**
	 * Returns the configured image width.
	 *
	 * @param content content widget metadata; must not be {@code null}
	 * @return image width in pixels, or {@code null} for fluid sizing
	 */
	private static @Nullable Integer resolveImageWidth(@Nonnull ContentUpload content) {
		return content.getPixelWidth();
	}

	/**
	 * Returns the configured image height.
	 *
	 * @param content content widget metadata; must not be {@code null}
	 * @return image height in pixels, or {@code null} for fluid sizing
	 */
	private static @Nullable Integer resolveImageHeight(@Nonnull ContentUpload content) {
		return content.getPixelHeight();
	}

	/**
	 * Returns the configured video width.
	 *
	 * @param content content widget metadata; must not be {@code null}
	 * @return video width in pixels, or {@code null} for fluid sizing
	 */
	private static @Nullable Integer resolveVideoWidth(@Nonnull ContentUpload content) {
		return content.getPixelWidth();
	}

	/**
	 * Returns the configured video height.
	 *
	 * @param content content widget metadata; must not be {@code null}
	 * @return video height in pixels, or {@code null} for fluid sizing
	 */
	private static @Nullable Integer resolveVideoHeight(@Nonnull ContentUpload content) {
		return content.getPixelHeight();
	}

	/**
	 * Adds the media-kind visibility expression used by auto display mode.
	 *
	 * @param component component to guard; must not be {@code null}
	 * @param binding content binding; must not be {@code null}
	 * @param mediaKind expected media kind name; must not be {@code null}
	 */
	private void setAutoContentVisibleStyleClass(@Nonnull UIComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull String binding,
													@Nonnull String mediaKind) {
		String mediaKindExpression = contentMediaKindExpression(dataWidgetVar, binding);
		String expression;
		if ("link".equals(mediaKind)) {
			expression = String.format("#{(empty %s or %s eq 'link') ? '' : 'skyveContentHidden'}", mediaKindExpression, mediaKindExpression);
		}
		else {
			expression = String.format("#{%s eq '%s' ? '' : 'skyveContentHidden'}", mediaKindExpression, mediaKind);
		}
		component.setValueExpression("styleClass", ef.createValueExpression(elc, expression, String.class));
	}

	private @Nonnull String contentMediaKindExpression(@Nullable String dataWidgetVar, @Nonnull String binding) {
		if (dataWidgetVar == null) {
			return String.format("%s.getContentMediaKind('%s')", managedBeanName, binding);
		}
		return String.format("%s.getContentMediaKind(%s,'%s')", managedBeanName, dataWidgetVar, binding);
	}

	private @Nonnull String contentUrlExpression(@Nullable String dataWidgetVar, @Nonnull String binding, boolean image) {
		if (dataWidgetVar == null) {
			return String.format("%s.getContentUrl('%s', %s)", managedBeanName, binding, Boolean.toString(image));
		}
		return String.format("%s.getContentUrl(%s,'%s', %s)", managedBeanName, dataWidgetVar, binding, Boolean.toString(image));
	}

	private @Nonnull String contentValueExpression(@Nullable String dataWidgetVar, @Nonnull String binding) {
		if (dataWidgetVar == null) {
			return String.format("%s.currentBean['%s']", managedBeanName, binding);
		}
		return String.format("%s['%s']", dataWidgetVar, binding);
	}

	/**
	 * Creates a native-video output fragment bound to the protected content URL.
	 *
	 * @param pixelWidth video width in pixels, or {@code null} for fluid sizing
	 * @param pixelHeight video height in pixels, or {@code null} for fluid sizing
	 * @param binding content binding; must not be {@code null}
	 * @param videoId stable DOM id for callback refresh; must not be {@code null}
	 * @return output text containing the video markup expression; never {@code null}
	 */
	private @Nonnull HtmlOutputText contentVideo(@Nullable Integer pixelWidth,
													@Nullable Integer pixelHeight,
													@Nonnull String binding,
													@Nullable String dataWidgetVar,
													@Nonnull String videoId,
													boolean phoneResponsiveMedia,
													@Nullable String placeholderUploadOnclick) {
		HtmlOutputText result = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
		result.setEscape(false);
		StringBuilder expression = new StringBuilder(192);
		expression.append("<div id=\"").append(videoId).append('"');
		String previewClass = phoneResponsiveMedia ? "skyveContentPreview skyveContentResponsiveVideo" : "skyveContentPreview";
		String emptyClass = previewClass + " skyveContentEmpty skyveContentVideoEmpty";
		expression.append(" class=\"#{(empty ").append(contentValueExpression(dataWidgetVar, binding)).append(") ? '");
		expression.append(emptyClass).append("' : '").append(previewClass).append("'}\"");
		if (placeholderUploadOnclick != null) {
			expression.append(" onclick=\"").append(createContentLinkOnclick(dataWidgetVar, binding, placeholderUploadOnclick)).append('"');
		}
		expression.append(" style=\"");
		if (pixelWidth != null) {
			expression.append("width:").append(pixelWidth).append("px;");
		}
		if (pixelHeight != null) {
			expression.append("height:").append(pixelHeight).append("px;");
		}
		expression.append("border:1px solid #d6dee8;position:relative;overflow:hidden;\">");
		expression.append("#{empty ").append(contentValueExpression(dataWidgetVar, binding));
		expression.append(" ? '' : '<video controls preload=\"metadata\" style=\"width:100%;height:100%;object-fit:contain\" src=\"'.concat(");
		expression.append(contentUrlExpression(dataWidgetVar, binding, true));
		expression.append(").concat('\"></video>')}</div>");
		result.setValueExpression("value", ef.createValueExpression(elc, expression.toString(), String.class));
		result.setId(videoId + "_output");
		return result;
	}

	/**
	 * Returns the auto media-kind companion field name for a content binding.
	 *
	 * @param binding content binding; must not be {@code null}
	 * @return companion field name using Skyve binding sanitisation; never
	 *         {@code null}
	 */
	private static @Nonnull String companionFieldName(@Nonnull String binding) {
		return BindUtil.sanitiseBinding(binding) + "_media";
	}

	/**
	 *				<h:panelGrid id="one" columns="1">
	 *					<p:signature id="one_signature" style="width:350px;height:175px" rendered="#{empty skyve.currentBean['image']}" />
	 *					<p:graphicImage id="one_image" style="width:350px;height:175px;border:1px gray" rendered="#{not empty skyve.currentBean['image']}" />
	 *					<h:panelGrid columns="2" style="margin-left:auto">
	 *						<p:commandButton id="one_sign" value="Sign" icon="fa-solid fa-upload" title="Submit Signature" style="width:75px" action="#{skyve.sign('one', 'image')}" process="@this" update="one" rendered="#{empty skyve.currentBean['image']}" />
	 *						<p:commandButton id="one_client" value="Clear" icon="fa-solid fa-trash" title="Clear Signature" style="width:75px"  type="button" onclick="SKYVE.PF.getById('one_signature').signature('clear')" rendered="#{empty skyve.currentBean['image']}" />
	 *						<p:commandButton id="one_server" value="Clear" icon="fa-solid fa-trash" title="Clear Signature" style="width:75px" action="#{skyve.clear('image')}" process="@this" update="one" rendered="#{not empty skyve.currentBean['image']}" />
	 *					</h:panelGrid>
	 *				</h:panelGrid>
	 * See LayoutBuilder.contentSignatureLayout() for the outer panel grid.
	 */
	@Override
	public @Nonnull UIComponent addContentSignature(@Nullable UIComponent component,
													@Nonnull UIComponent layout,
													@Nonnull ContentSignature signature,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage) {
		if (component != null) {
			return component;
		}

		String binding = signature.getBinding();
		if (binding == null) { // ViewValidator rejects a content signature with no binding
			throw new MetaDataException("A content signature has no binding");
		}
		Integer pixelWidth = signature.getPixelWidth();
		if (pixelWidth == null) {
			pixelWidth = DEFAULT_SIGNATURE_PIXEL_WIDTH;
		}
		Integer pixelHeight = signature.getPixelHeight();
		if (pixelHeight == null) {
			pixelHeight = DEFAULT_SIGNATURE_PIXEL_HEIGHT;
		}

		String id = layout.getId();
		String clientId = layout.getClientId();
		List<UIComponent> toAddTo = layout.getChildren();

		// Signature
		Signature signatureComponent = (Signature) input(Signature.COMPONENT_TYPE, null, binding, title, requiredMessage, null, null);
		signatureComponent.setValueExpression("value", null);
		setId(signatureComponent, id + "_signature");
		signatureComponent.setGuideline(false);
		String rgbHexBackgroundColour = signature.getRgbHexBackgroundColour();
		signatureComponent.setBackgroundColor((rgbHexBackgroundColour == null) ? "#FFFFFF" : rgbHexBackgroundColour);
		String rgbHexForegroundColour = signature.getRgbHexForegroundColour();
		signatureComponent.setColor((rgbHexForegroundColour == null) ? "#000000" : rgbHexForegroundColour);
		StringBuilder sb = new StringBuilder(32);
		sb.append("width:").append(pixelWidth);
		sb.append("px;height:").append(pixelHeight).append("px");
		signatureComponent.setStyle(sb.toString());

		// Set signature rendered
		sb.setLength(0);
		sb.append("#{empty ").append(managedBeanName).append(".currentBean['").append(binding).append("']}");
		signatureComponent.setValueExpression("rendered", ef.createValueExpression(elc, sb.toString(), Boolean.class));

		// Set signature readonly
		String disabledCondition = signature.getDisabledCondition();
		if (disabledCondition != null) {
			if (formDisabledCondition == null) {
				signatureComponent.setValueExpression("readonly", createValueExpressionFromCondition(disabledCondition, null));
			}
			else {
				signatureComponent.setValueExpression("readonly", createOredValueExpressionFromConditions(new String[] {disabledCondition, formDisabledCondition}));
			}
		}
		else if (formDisabledCondition != null) {
			signatureComponent.setValueExpression("readonly", createValueExpressionFromCondition(formDisabledCondition, null));
		}

		toAddTo.add(signatureComponent);

		// Image
		HtmlPanelGroup contentImage = contentGraphicImage(pixelWidth, null, null, pixelHeight, null, binding, null, null, null);

		// Set image rendered
		sb.setLength(0);
		sb.append("#{not empty ").append(managedBeanName).append(".currentBean['").append(binding).append("']}");
		contentImage.setValueExpression("rendered", ef.createValueExpression(elc, sb.toString(), Boolean.class));

		toAddTo.add(contentImage);

		// The buttons
		HtmlPanelGrid grid = (HtmlPanelGrid) a.createComponent(HtmlPanelGrid.COMPONENT_TYPE);
		setId(grid, null);
		grid.setColumns(2);
		grid.setStyle("margin-left:auto");
		toAddTo.add(grid);
		toAddTo = grid.getChildren();

		CommandButton button = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(button, null);
		button.setValue("Sign");
		button.setIcon(Icons.FONT_UPLOAD);
		button.setTitle("Submit Signature");
		button.setStyle("width:75px");
		setDisabled(button, disabledCondition, formDisabledCondition);
		button.setProcess("@this"); // process the button
		button.setUpdate(id); // update the signature widget
		// action
		sb.setLength(0);
		sb.append("#{").append(managedBeanName).append(".sign('").append(clientId).append("','").append(binding).append("',");
		sb.append(pixelWidth).append(',').append(pixelHeight);
		if (rgbHexBackgroundColour == null) {
			sb.append(",null,");
		}
		else {
			sb.append(",'").append(rgbHexBackgroundColour).append("',");
		}
		if (rgbHexForegroundColour == null) {
			sb.append("null)}");
		}
		else {
			sb.append('\'').append(rgbHexForegroundColour).append("')}");
		}
		button.setActionExpression(ef.createMethodExpression(elc,
																sb.toString(),
																null,
																new Class[] {String.class, String.class, Integer.class, Integer.class, String.class, String.class}));
		// rendered
		sb.setLength(0);
		sb.append("#{empty ").append(managedBeanName).append(".currentBean['").append(binding).append("']}");
		button.setValueExpression("rendered", ef.createValueExpression(elc, sb.toString(), Boolean.class));
		// onstart
		sb.setLength(0);
		sb.append("if(SKYVE.PF.getById('").append(clientId).append("_signature').signature('isEmpty')){SKYVE.PF.onPushMessage([{type:'g',severity:'error',message:'Create your signature first'}]);return false}");
		button.setOnstart(sb.toString());

		toAddTo.add(button);

		// client-side clear button if we have no content sitting in the server state
		button = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(button, null);
		button.setValue("Clear");
		button.setIcon(Icons.FONT_CLEAR);
		button.setTitle("Clear Signature");
		button.setStyle("width:75px");
		button.setType("button"); // no process or update required
		setDisabled(button, disabledCondition, formDisabledCondition);
		// onclick
		sb.setLength(0);
		sb.append("SKYVE.PF.getById('").append(clientId).append("_signature').signature('clear')");
		button.setOnclick(sb.toString());
		// rendered
		sb.setLength(0);
		sb.append("#{empty ").append(managedBeanName).append(".currentBean['").append(binding).append("']}");
		button.setValueExpression("rendered", ef.createValueExpression(elc, sb.toString(), Boolean.class));

		toAddTo.add(button);

		// server-side clear button if we have some content in the signature
		button = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(button, null);
		button.setValue("Clear");
		button.setIcon(Icons.FONT_CLEAR);
		button.setTitle("Clear Signature");
		button.setStyle("width:75px");
		setDisabled(button, disabledCondition, formDisabledCondition);
		button.setProcess("@this"); // process the button
		button.setUpdate(id); // update the signature widget
		// action
		sb.setLength(0);
		sb.append("#{").append(managedBeanName).append(".clear('").append(binding).append("')}");
		button.setActionExpression(ef.createMethodExpression(elc, sb.toString(), null, STRING));
		// rendered
		sb.setLength(0);
		sb.append("#{not empty ").append(managedBeanName).append(".currentBean['").append(binding).append("']}");
		button.setValueExpression("rendered", ef.createValueExpression(elc, sb.toString(), Boolean.class));

		toAddTo.add(button);

		// This is only returned to short circuit any component builder chains
		return signatureComponent;
	}

	/**
	 * Add the buttons and overlays etc
	 * 			<h:panelGrid> (from caller)
	 * 				...
	 *				<h:inputHidden id="s01_hidden" value="#{skyve.poo}" />
	 *			    <p:commandButton id="s03" icon="fa-solid fa-upload" title="Upload Content" type="button" onclick="$(PrimeFaces.escapeClientId('s06')).attr('src', '/skyve/{content/image}Upload.xhtml')" />
	 *			    <p:overlayPanel id="s04" for="s03" hideEffect="fade" dynamic="true" showCloseIcon="true" modal="true" style="width:50%;height:310px">
	 *					<iframe id="s01_overlayiframe" src="/skyve/{content/image}Upload.xhtml" style="width:100%;height:280px;border:none"></iframe>
	 *			    </p:overlayPanel>
	 *				<p:commandButton id="s05" icon="fa-solid fa-trash" title="Clear Content" type="button" onclick="$(PrimeFaces.escapeClientId('s01_hidden')).val('')" />
	 *				...
	 *			</h:panelGrid>
	 *
	 * @param toAddTo
	 * @param binding
	 */
	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list and cognitive compleity OK
	private void editableContent(@Nonnull List<UIComponent> toAddTo,
									@Nonnull String id,
									@Nullable String dataWidgetVar,
									@Nonnull String binding,
									@Nonnull String sanitisedBinding,
									@Nullable String requiredMessage,
									@Nullable String disabledCondition,
									@Nullable String formDisabledCondition,
									boolean image,
									boolean showMarkup,
									boolean auto,
									@Nonnull ContentDisplay display,
									@Nonnull ContentCapture capture) {
		HtmlInputHidden hidden = (HtmlInputHidden) input(HtmlInputHidden.COMPONENT_TYPE, dataWidgetVar, binding, null, requiredMessage, null, null);
		setId(hidden, String.format("%s_%s_hidden", id, sanitisedBinding));

		HtmlPanelGroup actionGroup = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
		setId(actionGroup, null);
		toAddTo.add(actionGroup);
		List<UIComponent> actionGroupChildren = actionGroup.getChildren();
		actionGroupChildren.add(hidden);
		if (auto) {
			String mediaKind = (dataWidgetVar == null) ? managedBean.getContentMediaKind(binding) : null;
			if ((mediaKind != null) && mediaKind.trim().isEmpty()) {
				mediaKind = null;
			}
			HtmlOutputText companion = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
			companion.setEscape(false);
			companion.setValue(String.format("<input type=\"hidden\" id=\"%s_%s_hidden\" value=\"%s\">",
												id,
												companionFieldName(binding),
												mediaKind == null ? "" : mediaKind));
			setId(companion, null);
			actionGroupChildren.add(companion);
		}

		MenuButton actionButton = (MenuButton) a.createComponent(MenuButton.COMPONENT_TYPE);
		setId(actionButton, null);
		String actionButtonId = actionButton.getId();
		String contentActionNoun = contentActionNoun(display, capture, image);
		actionButton.setIcon("fa-solid fa-ellipsis-vertical");
		actionButton.setTitle(contentActionNoun + " Actions");
		actionButton.setAriaLabel(contentActionNoun + " Actions");
		actionButton.setValue(null);
		actionButton.setButtonStyle("width:30px;height:30px;text-align:center");
		actionButton.setButtonStyleClass("skyveContentActionButton");
		actionButton.setMenuStyleClass("skyveContentActionMenu");
		setDisabled(actionButton, disabledCondition, formDisabledCondition);
		actionGroupChildren.add(actionButton);
		List<UIComponent> actionItems = actionButton.getChildren();

		UIMenuItem uploadItem = createContentMenuItem("Upload " + contentActionNoun,
														Icons.FONT_UPLOAD,
														null,
														disabledCondition,
														formDisabledCondition);
		actionItems.add(uploadItem);

		String overlayVar = id + "_" + sanitisedBinding + "Overlay";
		boolean fullUploadDialog = useContentUploadDialog(image, display, capture);
		if (fullUploadDialog) {
			setContentUploadDialogOnclick(uploadItem,
											id,
											sanitisedBinding,
											overlayVar,
											display,
											capture,
											auto ? companionFieldName(binding) : null,
											dataWidgetVar);
		}

		UIPanel panel = null;
		if (fullUploadDialog) {
			Dialog dialog = createFullScreenDialog(contentActionNoun + " Upload");
			dialog.setWidgetVar(overlayVar);
			// clear the iframe src on hide so there is no flash next open
			dialog.setOnHide(createContentOverlayOnHideScript(id, false, true));
			panel = dialog;
		}
		else {
			OverlayPanel overlay = (OverlayPanel) a.createComponent(OverlayPanel.COMPONENT_TYPE);
			setId(overlay, null);
			overlay.setWidgetVar(overlayVar);
			overlay.setFor(actionButtonId);
			overlay.setShowEvent("skyveContentUpload");
			overlay.setHideEvent("skyveContentUpload");
			overlay.setDynamic(false);
			overlay.setShowCloseIcon(true);
			overlay.setModal(false); // modal on PF8 causes the transparent modal mask to sit over the top of the overlay panel
			overlay.setStyle("width:50%;height:330px");
			overlay.setAppendTo("@(body)"); // append to <body/> so overlay can always pop
			// clear the iframe src on hide so there is no flash next open
			overlay.setOnHide(createContentOverlayOnHideScript(id));
			panel = overlay;
		}

		StringBuilder value = new StringBuilder(64);
		if (! fullUploadDialog) {
			// $(PrimeFaces.escapeClientId('<id>')).attr('src', '<url>')
			value.append("#{'SKYVE.PF.contentOverlayOnShow(\\'").append(id).append("\\',\\''.concat(");
			appendContentUploadUrlExpression(value, sanitisedBinding, display, capture, auto ? companionFieldName(binding) : null, dataWidgetVar);
			value.append(").concat('\\')')}");
			panel.setValueExpression("onShow", ef.createValueExpression(elc, value.toString(), String.class));
			uploadItem.setOnclick(createPfShowReturnFalseScript(overlayVar));
		}
		actionGroupChildren.add(panel);

		// <iframe id="s06" src="" style="width:100%;height:280px;border:none"></iframe>
		String iframeAttributes = fullUploadDialog ? FULL_SCREEN_IFRAME_ATTRIBUTES
													: " loading=\"eager\" style=\"width:100%;height:300px;border:none\"";
		HtmlOutputText iframe = createIframe(id + "_overlayiframe", iframeAttributes);
		panel.getChildren().add(iframe);

		UIMenuItem clearItem = createContentMenuItem("Clear " + contentActionNoun,
														Icons.FONT_CLEAR,
														null,
														disabledCondition,
														formDisabledCondition);
		if (auto) {
			clearItem.setOnclick(String.format("SKYVE.PF.clearContent('%s','%s','%s');return false",
												sanitisedBinding,
												id,
												companionFieldName(binding)));
		}
		else if (image) {
			clearItem.setOnclick(String.format("SKYVE.PF.clearContentImage('%s','%s');return false", sanitisedBinding, id));
		}
		else {
			clearItem.setOnclick(String.format("SKYVE.PF.clearContentLink('%s','%s');return false", sanitisedBinding, id));
		}
			actionItems.add(clearItem);

			// Markup button (if required)
			if (showMarkup) {
				UIMenuItem markupItem = createContentMenuItem("Mark Up Image",
																Icons.FONT_EDIT,
																null,
																disabledCondition,
																formDisabledCondition);
				StringBuilder markupStyleClass = new StringBuilder(64);
				markupStyleClass.append("skyveContentMarkupAction skyveContentMarkupAction-").append(id).append('_').append(sanitisedBinding);
				if (! isContentMarkupInitiallyVisible(display, dataWidgetVar, binding)) {
					markupStyleClass.append(" skyveContentHidden");
				}
				markupItem.setContainerStyleClass(markupStyleClass.toString());
				actionItems.add(markupItem);

			overlayVar = id + "_" + sanitisedBinding + "Markup";
			value.setLength(0);
			value.append("var contentId=$('[id$=\"").append(id).append('_').append(sanitisedBinding);
			value.append("_hidden\"]').val();if(!contentId){return false}");
			if (auto) {
				value.append("var mediaKind=$('[id$=\"").append(id).append('_').append(companionFieldName(binding));
				value.append("_hidden\"]').val();if(mediaKind!=='image'){return false}");
			}
			value.append(createPfShowScript(overlayVar)).append(';');
			value.append("return false");
			markupItem.setOnclick(value.toString());

			Dialog dialog = createFullScreenDialog("Mark Up Image");
			dialog.setWidgetVar(overlayVar);
			// clear the iframe src on hide so there is no flash next open
			dialog.setOnHide(createContentMarkupOnHideAndUnlockScript(id));

			// $(PrimeFaces.escapeClientId('<id>')).attr('src', '<url>')
			value.setLength(0);
			value.append("#{'");
			value.append(LOCK_PAGE_SCROLL_SCRIPT).append(";SKYVE.PF.contentMarkupOnShow(\\'").append(id).append("\\',\\'").append(sanitisedBinding).append("\\',\\''.concat(");
			value.append(managedBeanName).append(".getContentMarkupUrl('").append(sanitisedBinding).append("')).concat('\\')");
			if (auto) {
				value.append(",\\'").append(companionFieldName(binding)).append("\\'");
			}
			value.append("')}");
			dialog.setValueExpression("onShow", ef.createValueExpression(elc, value.toString(), String.class));
			actionGroupChildren.add(dialog);

			// <iframe id="s06" src="" style="width:100%;height:280px;border:none"></iframe>
			iframe = createIframe(id + "_markupiframe", FULL_SCREEN_IFRAME_ATTRIBUTES);
			dialog.getChildren().add(iframe);
		}
	}

	private @Nonnull UIMenuItem createContentMenuItem(@Nonnull String value,
														@Nonnull String icon,
														@Nullable String onclick,
														@Nullable String disabledCondition,
														@Nullable String formDisabledCondition) {
		UIMenuItem result = (UIMenuItem) a.createComponent(UIMenuItem.COMPONENT_TYPE);
		setId(result, null);
		result.setValue(value);
		result.setIcon(icon);
		result.setUrl("javascript:void(0)");
		result.setAjax(false);
		if (onclick != null) {
			result.setOnclick(onclick);
		}
		setDisabled(result, disabledCondition, formDisabledCondition);
		return result;
	}

	private static @Nonnull String contentActionNoun(@Nonnull ContentDisplay display, @Nonnull ContentCapture capture, boolean image) {
		if (ContentDisplay.video.equals(display) || ContentCapture.video.equals(capture)) {
			return "Video";
		}
		if (image || ContentDisplay.image.equals(display) || ContentCapture.camera.equals(capture)) {
			return "Image";
		}
		return "Content";
	}

	/**
	 * Indicates whether the upload route can expose the camera capture button.
	 *
	 * @param display content display mode; must not be {@code null}
	 * @param capture content capture mode; must not be {@code null}
	 * @return {@code true} when the upload dialog should include camera capture
	 */
	private static boolean isCameraAffordanceAllowed(@Nonnull ContentDisplay display, @Nonnull ContentCapture capture) {
		return (ContentCapture.camera.equals(capture) || ContentCapture.all.equals(capture)) &&
				! ContentDisplay.video.equals(display);
	}

	/**
	 * Indicates whether editable content upload should use a full dialog rather
	 * than an overlay panel.
	 *
	 * @param image whether the upload route targets images
	 * @param display content display mode; must not be {@code null}
	 * @param capture content capture affordance; must not be {@code null}
	 * @return {@code true} to render the content upload action as a dialog
	 */
	@SuppressWarnings("static-method") // Extension hook overridden by responsive builders.
	protected boolean useContentUploadDialog(boolean image, @Nonnull ContentDisplay display, @Nonnull ContentCapture capture) {
		return image || isCameraAffordanceAllowed(display, capture);
	}

	/**
	 * Indicates whether the mark-up action should be available for this content.
	 *
	 * @param content content widget metadata; must not be {@code null}
	 * @param display content display mode; must not be {@code null}
	 * @return {@code true} when metadata permits mark-up and the widget can hold image content
	 */
	private static boolean isContentMarkupAllowed(@Nonnull ContentUpload content, @Nonnull ContentDisplay display) {
		if (Boolean.FALSE.equals(content.getShowMarkup())) {
			return false;
		}
		return ! ContentDisplay.video.equals(display);
	}

	/**
	 * Indicates whether the mark-up action should be visible when the page first renders.
	 *
	 * @param display content display mode; must not be {@code null}
	 * @param binding content binding; must not be {@code null}
	 * @return {@code true} when the current content is image-like in this display mode
	 */
	private boolean isContentMarkupInitiallyVisible(@Nonnull ContentDisplay display,
														@Nullable String dataWidgetVar,
														@Nonnull String binding) {
		if (ContentDisplay.image.equals(display)) {
			return true;
		}
		if (dataWidgetVar != null) {
			return false;
		}
		return "image".equals(managedBean.getContentMediaKind(binding));
	}

	/**
	 * Configures the image upload menu item to open the unified bound upload page in
	 * a full-screen dialog.
	 *
	 * <p>Side effects: sets a JSF value expression on {@code item}.
	 *
	 * @param item upload menu item to configure; must not be {@code null}
	 * @param id generated content component id; must not be {@code null}
	 * @param sanitisedBinding sanitised content binding; must not be {@code null}
	 * @param widgetVar PrimeFaces widget variable for the dialog; must not be {@code null}
	 * @param display content display mode; must not be {@code null}
	 * @param capture content capture mode; must not be {@code null}
	 * @param companionBinding optional auto-mode media-kind companion field
	 */
	@SuppressWarnings("java:S107") // Long parameter list OK
	private void setContentUploadDialogOnclick(@Nonnull UIMenuItem item,
												@Nonnull String id,
												@Nonnull String sanitisedBinding,
												@Nonnull String widgetVar,
												@Nonnull ContentDisplay display,
												@Nonnull ContentCapture capture,
												@Nullable String companionBinding,
												@Nullable String dataWidgetVar) {
		item.setValueExpression("onclick",
								ef.createValueExpression(elc,
															createContentUploadOnclick(id,
																						sanitisedBinding,
																						widgetVar,
																						display,
																						capture,
																						companionBinding,
																						dataWidgetVar,
																						true),
															String.class));
	}

	@SuppressWarnings("java:S107") // Long parameter list OK
	private @Nonnull String createContentUploadOnclick(@Nonnull String id,
														@Nonnull String sanitisedBinding,
														@Nonnull String widgetVar,
														@Nonnull ContentDisplay display,
														@Nonnull ContentCapture capture,
														@Nullable String companionBinding,
														@Nullable String dataWidgetVar,
														boolean fullUploadDialog) {
		StringBuilder value = new StringBuilder(192);
		if (fullUploadDialog) {
			value.append("#{'SKYVE.PF.contentOverlayOnShow(\\'").append(id).append("\\',\\''.concat(");
			appendContentUploadUrlExpression(value, sanitisedBinding, display, capture, companionBinding, dataWidgetVar);
			value.append(".concat('\\',true);PF(\\'").append(widgetVar);
			value.append("\\').show();");
			value.append("return false'))}");
		}
		else {
			value.append("PF('").append(widgetVar).append("').show();return false");
		}
		return value.toString();
	}

	/**
	 * Appends a JSF EL call to {@code FacesView.getContentUploadUrl(...)} for a
	 * bound content upload route.
	 *
	 * <p>Side effects: mutates {@code value}. The appended expression includes
	 * display, capture, and optional auto companion route state for {@code upload.xhtml}.
	 *
	 * @param value expression buffer to append to; must not be {@code null}
	 * @param sanitisedBinding sanitised content binding; must not be {@code null}
	 * @param display content display mode; must not be {@code null}
	 * @param capture content capture mode; must not be {@code null}
	 * @param companionBinding optional auto-mode media-kind companion field
	 */
	private void appendContentUploadUrlExpression(@Nonnull StringBuilder value,
													@Nonnull String sanitisedBinding,
													@Nonnull ContentDisplay display,
													@Nonnull ContentCapture capture,
													@Nullable String companionBinding,
													@Nullable String dataWidgetVar) {
		value.append(managedBeanName).append(".getContentUploadUrl('").append(sanitisedBinding).append("',");
		value.append('\'').append(display.name()).append("','").append(capture.name()).append("',");
		if (companionBinding == null) {
			value.append("null");
		}
		else {
			value.append("'").append(companionBinding).append('\'');
		}
		if (dataWidgetVar != null) {
			value.append(",'").append(dataWidgetVarToDataWidgetBinding(dataWidgetVar)).append("',");
			value.append(dataWidgetVar).append("['").append(Bean.DOCUMENT_ID).append("']");
		}
		value.append(')');
	}

	private static @Nonnull String dataWidgetVarToDataWidgetBinding(@Nonnull String dataWidgetVar) {
		if (dataWidgetVar.endsWith("Row")) {
			return dataWidgetVar.substring(0, dataWidgetVar.length() - 3);
		}
		return dataWidgetVar;
	}

	@Override
	public @Nonnull UIComponent html(@Nullable UIComponent component,
										@Nullable String dataWidgetVar,
										@Nonnull HTML html,
										@Nullable String formDisabledCondition,
										@Nullable String title,
										@Nullable String requiredMessage) {
		if (component != null) {
			return component;
		}

		return editor(dataWidgetVar,
						html.getBinding(),
						title,
						requiredMessage,
						html.getDisabledCondition(),
						formDisabledCondition,
						html.getSanitise());
	}

	@Override
	public @Nonnull EventSourceComponent lookupDescription(@Nullable EventSourceComponent component,
															@Nullable String dataWidgetVar,
															@Nonnull LookupDescription lookup,
															@Nullable String formDisabledCondition,
															@Nullable String title,
															@Nullable String requiredMessage,
															@Nullable HorizontalAlignment textAlignment,
															@Nonnull String displayBinding,
															@Nullable QueryDefinition query,
															@Nonnull Document owningDocument) {
		if (component != null) {
			return component;
		}

		AutoComplete result = lookupDescription(dataWidgetVar,
													lookup.getBinding(),
													title,
													requiredMessage,
													textAlignment,
													lookup.getDisabledCondition(),
													formDisabledCondition,
													displayBinding,
													query,
													lookup.getFilterParameters(),
													lookup.getParameters(),
													lookup.getPixelWidth(),
													false,
													owningDocument,
													lookup.getModelName(),
													lookup.getDropDownColumns());
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent password(@Nullable EventSourceComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull org.skyve.impl.metadata.view.widget.bound.input.Password password,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage,
													@Nullable HorizontalAlignment textAlignment) {
		if (component != null) {
			return component;
		}

		Password result = password(dataWidgetVar,
									password.getBinding(),
					                title,
					                requiredMessage,
					                textAlignment,
					                password.getDisabledCondition(),
					                formDisabledCondition,
					                password.getPixelWidth());
		result.setRedisplay(true);
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent radio(@Nullable EventSourceComponent component,
												@Nullable String dataWidgetVar,
												@Nonnull Radio radio,
												@Nullable String formDisabledCondition,
												@Nullable String title,
												@Nullable String requiredMessage) {
		if (component != null) {
			return component;
		}

		String binding = radio.getBinding();
        SelectOneRadio result = selectOneRadio(dataWidgetVar,
												binding,
				                                title,
				                                requiredMessage,
				                                radio.getDisabledCondition(),
				                                formDisabledCondition,
				                                Boolean.FALSE.equals(radio.getVertical()));
        result.getAttributes().put("binding", radio.getBinding());
        UISelectItems i = selectItems(null, null, dataWidgetVar, binding, false);
		result.getChildren().add(i);
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent richText(@Nullable EventSourceComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull RichText text,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage) {
		if (component != null) {
			return component;
		}

		TextEditor result = editor(dataWidgetVar,
									text.getBinding(),
									title,
									requiredMessage,
									text.getDisabledCondition(),
									formDisabledCondition,
									text.getSanitise());
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent spinner(@Nullable EventSourceComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull org.skyve.impl.metadata.view.widget.bound.input.Spinner spinner,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage,
													@Nullable HorizontalAlignment textAlignment,
													@Nullable Converter<?> facesConverter) {
		if (component != null) {
			return component;
		}

		Spinner result = spinner(dataWidgetVar,
									spinner.getBinding(),
									title,
									requiredMessage,
									textAlignment,
									spinner.getKeyboardType(),
									spinner.getMin(),
									spinner.getMax(),
									spinner.getStep(),
									spinner.getDisabledCondition(),
									formDisabledCondition,
									facesConverter,
									spinner.getPixelWidth());
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent slider(@Nullable EventSourceComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull org.skyve.impl.metadata.view.widget.bound.input.Slider slider,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage,
													@Nullable Converter<?> facesConverter) {
		if (component != null) {
			return component;
		}

		boolean vertical = Boolean.TRUE.equals(slider.getVertical());

		// Table to hold it all
		HtmlPanelGrid result = (HtmlPanelGrid) a.createComponent(HtmlPanelGrid.COMPONENT_TYPE);
		setId(result, null);
		result.setColumns(vertical ? 4 : 1);
		if (! vertical) {
			result.setColumnClasses("center");
			result.setStyle("width:100%");
		}
		List<UIComponent> toAddTo = result.getChildren();

		// Hidden component bound to data
		HtmlInputHidden hidden = (HtmlInputHidden) input(HtmlInputHidden.COMPONENT_TYPE, null, slider.getBinding(), null, requiredMessage, null, null);
		toAddTo.add(hidden);

		// Display value
		HtmlOutputText display = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
		setId(display, null);
		display.setValueExpression("value", hidden.getValueExpression("value"));

		// Slider
		Slider sliderComponent = (Slider) input(Slider.COMPONENT_TYPE,
										dataWidgetVar,
										slider.getBinding(),
										title,
										requiredMessage,
										slider.getDisabledCondition(),
										formDisabledCondition);
		sliderComponent.setFor(hidden.getId());
		sliderComponent.setDisplay(display.getId());
		sliderComponent.setDisplayTemplate("{value}");
		if (vertical) {
			sliderComponent.setType("vertical");
		}
		Double min = slider.getMin();
		if (min != null) {
			sliderComponent.setMinValue(min.doubleValue());
		}
		Double max = slider.getMax();
		if (max != null) {
			sliderComponent.setMaxValue(max.doubleValue());
		}

		// Convert discrete values and precision into steps.
		Integer precision = slider.getRoundingPrecision();
		Integer numberOfDiscreteValues = slider.getNumberOfDiscreteValues();
		if ((numberOfDiscreteValues != null) && (min != null) && (max != null)) {
			double range = max.doubleValue() - min.doubleValue();
			double step = range / numberOfDiscreteValues.doubleValue();
			if (precision != null) {
				step = BigDecimal.valueOf(step).setScale(precision.intValue(), RoundingMode.HALF_UP).doubleValue();
			}
			sliderComponent.setStep(step);
		}
		else {
			sliderComponent.setStep(1.0);
		}

		if (facesConverter != null) {
			sliderComponent.setConverter(facesConverter);
		}
		// NB Text alignment set with a style class
		setSizeAndTextAlignStyle(sliderComponent, null, slider.getPixelWidth(), null, null, slider.getPixelHeight(), null, null);

		// TODO - slider.getChangedActions() - there is 1 ajax event called slide end
		// <p:ajax event="slideEnd" listener="#{sliderBean.onSlideEnd}" update="@form" />
		// public void onSlideEnd(SlideEndEvent event) {
		//   int value = event.getValue();
		// }

		// Add all to table
		toAddTo.add(sliderComponent);
		// Add a spacer between the vertical slider and the display value
		if (vertical) {
			Spacer spacer = (Spacer) a.createComponent(Spacer.COMPONENT_TYPE);
			setId(spacer, null);
			spacer.setWidth("10px");
			toAddTo.add(spacer);
		}
		toAddTo.add(display);

		return new EventSourceComponent(result, sliderComponent);
	}

	@Override
	public @Nonnull EventSourceComponent textArea(@Nullable EventSourceComponent component,
													@Nullable String dataWidgetVar,
													@Nonnull TextArea text,
													@Nullable String formDisabledCondition,
													@Nullable String title,
													@Nullable String requiredMessage,
													@Nullable HorizontalAlignment textAlignment,
													@Nullable Integer length) {
		if (component != null) {
			return component;
		}

		InputTextarea result = textArea(dataWidgetVar,
											text.getBinding(),
											title,
											requiredMessage,
											textAlignment,
											Boolean.FALSE.equals(text.getEditable()),
											text.getDisabledCondition(),
											formDisabledCondition,
											length,
											text.getPixelWidth(),
											text.getPixelHeight());
		KeyboardType keyboardType = text.getKeyboardType();
		if (keyboardType != null) {
			Map<String, Object> passThroughAttributes = result.getPassThroughAttributes();
			passThroughAttributes.put("inputmode", keyboardType.toString());
		}
		return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull EventSourceComponent text(@Nullable EventSourceComponent component,
												@Nullable String dataWidgetVar,
												@Nonnull TextField text,
												@Nullable String formDisabledCondition,
												@Nullable String title,
												@Nullable String requiredMessage,
												@Nullable HorizontalAlignment textAlignment,
												@Nullable Integer length,
												@Nullable org.skyve.domain.types.converters.Converter<?> converter,
												@Nullable Format<?> format,
												@Nullable Converter<?> facesConverter) {
		if (component != null) {
			return component;
		}

		boolean useDatePicker = false;
		Format<?> mutableFormat = format;
		if (converter != null) {
			AttributeType converterAttributeType = converter.getAttributeType();
			// Date type and editable field - use readonly mask if not editable.
			useDatePicker = (! Boolean.FALSE.equals(text.getEditable())) &&
		        				(AttributeType.date.equals(converterAttributeType) ||
				        			AttributeType.time.equals(converterAttributeType) ||
	        						AttributeType.dateTime.equals(converterAttributeType) ||
	        						AttributeType.timestamp.equals(converterAttributeType));
	        if (mutableFormat == null) {
		        mutableFormat = converter.getFormat();
	        }
		}

		CompleteType complete = text.getComplete();
        UIComponentBase result = null;
        if (useDatePicker) {
        	if (facesConverter == null) { // a date picker needs a faces converter to determine its pattern
        		throw new IllegalStateException("A date picker for " + text.getBinding() + " has no faces converter");
        	}
            result = datePicker(dataWidgetVar,
		            				text.getBinding(),
		                            title,
		                            requiredMessage,
		                            textAlignment,
		                            text.getPixelWidth(),
		                            false,
		                            text.getDisabledCondition(),
		                            formDisabledCondition,
		                            facesConverter);
        }
        else if ((mutableFormat != null) && (mutableFormat.getMask() != null)) {
            result = maskField(dataWidgetVar,
								text.getBinding(),
								title,
								requiredMessage,
								textAlignment,
								Boolean.FALSE.equals(text.getEditable()),
								text.getDisabledCondition(),
								formDisabledCondition,
								length,
								mutableFormat,
								facesConverter,
								text.getKeyboardType(),
								text.getPixelWidth());
        }
        else if (complete != null) {
        	result = complete(dataWidgetVar,
	        					text.getBinding(),
	        					title,
	        					requiredMessage,
	        					textAlignment,
	        					text.getDisabledCondition(),
	        					length,
	        					formDisabledCondition,
	        					complete,
	        					text.getKeyboardType(),
	        					text.getPixelWidth());
        }
        else {
        	result = textField(dataWidgetVar,
								text.getBinding(),
								title,
								requiredMessage,
								textAlignment,
								Boolean.FALSE.equals(text.getEditable()),
								text.getDisabledCondition(),
								formDisabledCondition,
								length,
								(mutableFormat == null) ? null : mutableFormat.getTextCase(),
								facesConverter,
								text.getKeyboardType(),
								text.getPixelWidth());
        }

        return new EventSourceComponent(result, result);
	}

	@Override
	public @Nonnull UIComponent actionLink(@Nullable UIComponent component,
											@Nullable String dataWidgetBinding,
											@Nullable String dataWidgetVar,
											@Nullable String value,
											@Nullable String iconStyleClass,
											@Nullable String toolTip,
											@Nullable String confirmationText,
											@Nonnull Link link,
											@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		Map<String, String> properties = link.getProperties();

		ImplicitActionName name = action.getImplicitName();
		if (ImplicitActionName.Download.equals(name)) {
			return downloadLink(EscapableText.of(value, ViewRenderer.shouldEscape(link.getEscapeValue())),
									actionToolTip(toolTip),
									action.getName(),
									dataWidgetBinding,
									dataWidgetVar,
									link.getPixelWidth(),
									actionConfirmation(confirmationText, action),
									action.getDisabledCondition(),
									null,
									action.getInvisibleCondition(),
									properties.get(PROCESS_KEY),
									properties.get(UPDATE_KEY));
		}

		return actionLink(EscapableText.of(value, ViewRenderer.shouldEscape(link.getEscapeValue())),
							actionToolTip(toolTip),
							null,
							action.getName(),
							false,
							dataWidgetBinding,
							dataWidgetVar,
							link.getPixelWidth(),
							null,
							action.getClientValidation(),
							actionConfirmation(confirmationText, action),
							action.getDisabledCondition(),
							null,
							action.getInvisibleCondition(),
							properties.get(PROCESS_KEY),
							properties.get(UPDATE_KEY));
	}

	@Override
	public @Nonnull UIComponent report(@Nullable UIComponent component,
										@Nullable String label,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		return reportButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								action.getParameters(),
								null,
								null,
								action.getClientValidation(),
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								null,
								action.getInvisibleCondition());
	}

	@Override
	public @Nonnull UIComponent download(@Nullable UIComponent component,
											@Nullable String dataWidgetBinding,
											@Nullable String dataWidgetVar,
											@Nullable String label,
											@Nullable String iconStyleClass,
											@Nullable String toolTip,
											@Nullable String confirmationText,
											@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		Map<String, String> properties = action.getProperties();

		return downloadButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								dataWidgetBinding,
								dataWidgetVar,
								action.getName(),
								null,
								null,
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								null,
								action.getInvisibleCondition(),
								properties.get(PROCESS_KEY),
								properties.get(UPDATE_KEY));
	}

	@Override
	public @Nonnull UIComponent upload(@Nullable UIComponent component,
										@Nullable String label,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		ContentCapture capture = resolveActionUploadCapture(action);
		return uploadButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								action.getName(),
								null,
								null,
								action.getClientValidation(),
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								null,
								action.getInvisibleCondition(),
								capture,
								useActionUploadDialog(capture));
	}

	@Override
	public @Nonnull UIComponent remove(@Nullable UIComponent component,
										@Nullable String label,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nonnull Action action,
										boolean canDelete) {
		if (component != null) {
			return component;
		}

		Map<String, String> properties = action.getProperties();
		return actionButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								ImplicitActionName.Remove,
								action.getName(),
								false,
								null,
								null,
								null,
								null,
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								null,
								action.getInvisibleCondition(),
								properties.get(PROCESS_KEY),
								properties.get(UPDATE_KEY),
								canDelete);
	}

	@Override
	public @Nonnull UIComponent action(@Nullable UIComponent component,
										@Nullable String dataWidgetBinding,
										@Nullable String dataWidgetVar,
										@Nullable String label,
										@Nullable String iconStyleClass,
										@Nullable String toolTip,
										@Nullable String confirmationText,
										@Nullable ImplicitActionName name,
										@Nonnull Action action) {
		if (component != null) {
			return component;
		}

		Map<String, String> properties = action.getProperties();
		return actionButton(actionDisplayName(label, action),
								iconStyleClass,
								actionToolTip(toolTip),
								name,
								action.getName(),
								false,
								dataWidgetBinding,
								dataWidgetVar,
								null,
								null,
								actionConfirmation(confirmationText, action),
								action.getDisabledCondition(),
								null,
								action.getInvisibleCondition(),
								properties.get(PROCESS_KEY),
								properties.get(UPDATE_KEY),
								false);
	}

	/**
	 * Creates a PrimeFaces panel for bordered metadata containers.
	 *
	 * <p>Side effects: creates and IDs a panel, optionally attaches a header-facet
	 * output component, applies visibility/style settings, and attaches a toggle
	 * behaviour for collapsible panels. {@code null} and {@code Boolean.TRUE} escape
	 * flags escape the header at the facet boundary; only {@code Boolean.FALSE}
	 * allows trusted header markup.
	 *
	 * @param title raw resolved border title; may be {@code null}
	 * @param invisible optional invisible condition
	 * @param pixelWidth optional fixed width in pixels
	 * @param collapsible optional collapsible state
	 * @param widgetId optional component id
	 * @return configured panel; never {@code null}
	 */
	protected @Nonnull Panel panel(@Nullable String title, @Nullable String invisible, @Nullable Integer pixelWidth, @Nullable Collapsible collapsible, @Nullable String widgetId) {
		Panel result = (Panel) a.createComponent(Panel.COMPONENT_TYPE);
		putOutputTextFacetValueOrValueExpression(result, "header", title, getCurrentInputTitleEscape());
		setInvisible(result, invisible, null);
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null);
		setId(result, widgetId);

		if (collapsible != null) {
			result.setToggleable(true);
			result.setToggleableHeader(true);
			result.setCollapsed(Collapsible.closed.equals(collapsible));
			AjaxBehavior ajax = (AjaxBehavior) a.createBehavior(AjaxBehavior.BEHAVIOR_ID);
			ajax.setProcess("@this");
			ajax.setUpdate("@none");
			MethodExpression me = ef.createMethodExpression(elc, "#{" + managedBeanName + ".toggleCollapsible}", null, new Class[0]);
			ajax.addAjaxBehaviorListener(new AjaxBehaviorListenerImpl(me, me));
			result.addClientBehavior("toggle", ajax);
		}

		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull Password password(@Nullable String dataWidgetVar,
											@Nullable String binding,
											@Nullable String title,
											@Nullable String requiredMessage,
											@Nullable HorizontalAlignment textAlignment,
											@Nullable String disabled,
											@Nullable String formDisabled,
											@Nullable Integer pixelWidth) {
		Password result = (Password) input(Password.COMPONENT_TYPE, dataWidgetVar, binding, title, requiredMessage, disabled, formDisabled);
		result.setId(result.getId() + "password"); // ensures that the password field value is not logged in the request parameters on the server

		// Security settings
		result.setAutocomplete("off");
		Map<String, Object> passThroughAttributes = result.getPassThroughAttributes();
		passThroughAttributes.put("spellcheck", "false");
		passThroughAttributes.put("autocapitalize", "none");
		passThroughAttributes.put("autocorrect", "none");

		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null, textAlignment, null, null);
		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull InputText textField(@Nullable String dataWidgetVar,
											@Nullable String binding,
											@Nullable String title,
											@Nullable String requiredMessage,
											@Nullable HorizontalAlignment textAlignment,
											boolean readonly,
											@Nullable String disabled,
											@Nullable String formDisabled,
											@Nullable Integer maxLength,
											@Nullable TextCase textCase,
											@Nullable Converter<?> converter,
											@Nullable KeyboardType keyboardType,
											@Nullable Integer pixelWidth) {
		InputText result = (InputText) input(InputText.COMPONENT_TYPE,
												dataWidgetVar,
												binding,
												title,
												requiredMessage,
												disabled,
												formDisabled);
		if (readonly) {
			result.setReadonly(true);
		}
		if (maxLength != null) {
			result.setMaxlength(maxLength.intValue());
		}
		if (converter != null) {
			result.setConverter(converter);
		}
		if (keyboardType != null) {
			Map<String, Object> passThroughAttributes = result.getPassThroughAttributes();
			passThroughAttributes.put("inputmode", keyboardType.toString());
		}
		String existingStyle = determineTextTransformStyle(textCase);
		setSizeAndTextAlignStyle(result, existingStyle, pixelWidth, null, null, null, null, null, textAlignment, null, null);
		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nonnull InputMask maskField(@Nullable String dataWidgetVar,
											@Nullable String binding,
											@Nullable String title,
											@Nullable String requiredMessage,
											@Nullable HorizontalAlignment textAlignment,
											boolean readonly,
											@Nullable String disabled,
											@Nullable String formDisabled,
											@Nullable Integer maxLength,
											@Nonnull Format<?> format,
											@Nullable Converter<?> converter,
											@Nullable KeyboardType keyboardType,
											@Nullable Integer pixelWidth) {
		InputMask result = (InputMask) input(InputMask.COMPONENT_TYPE,
												dataWidgetVar,
												binding,
												title,
												requiredMessage,
												disabled,
												formDisabled);
		if (maxLength != null) {
			result.setMaxlength(maxLength.intValue());
		}
		if (readonly) {
			result.setReadonly(true);
		}
		result.setMask(determineMask(format));
		String existingStyle = determineTextTransformStyle(format.getTextCase());
		if (converter != null) {
			result.setConverter(converter);
		}
		if (keyboardType != null) {
			Map<String, Object> passThroughAttributes = result.getPassThroughAttributes();
			passThroughAttributes.put("inputmode", keyboardType.toString());
		}
		setSizeAndTextAlignStyle(result, existingStyle, pixelWidth, null, null, null, null, null, textAlignment, null, null);
		return result;
	}

	private static @Nullable String determineTextTransformStyle(@Nullable TextCase textCase) {
		String result = null;
		if (textCase != null) {
			switch (textCase) {
			case upper:
				result = "text-transform:uppercase;";
				break;
			case capital:
				result = "text-transform:capitalize;";
				break;
			case lower:
				result = "text-transform:lowercase;";
				break;
			default:
				throw new IllegalStateException(textCase + " is not supported");
			}
		}
		return result;
	}
	/**
	 * My spec is A - alphanumeric # - digit L - letter
	 *
	 * PF spec is
	 * Character Description
	 * 9 Digit (0 through 9)
	 * a Letter (A through Z)
	 * * Letter (A through Z) or number (0 through 9)
	 * ? Allow optional matching of the rest of the expression
	 *
	 * This method escapes anything that should be literal and then converts the
	 * expression taking into consideration the case setting.
	 *
	 * @param format
	 * @return
	 */
	private static @Nullable String determineMask(@Nullable Format<?> format) {
		String result = null;

		if (format != null) {
			result = format.getMask();
			if (result != null) {
				// first escape characters with meaning
				result = result.replace("9", "\\9");
				result = result.replace("a", "\\a");
				result = result.replace("*", "\\*");
				result = result.replace("?", "\\?");

				// transpose my spec to the PF spec
				result = result.replace("A", "*");
				result = result.replace("#", "9");
				result = result.replace("L", "a");
			}
		}

		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nonnull Spinner spinner(@Nullable String dataWidgetVar,
										@Nullable String binding,
										@Nullable String title,
										@Nullable String requiredMessage,
										@Nullable HorizontalAlignment textAlignment,
										@Nullable KeyboardType keyboardType,
										@Nullable Double min,
										@Nullable Double max,
										@Nullable Double step,
										@Nullable String disabled,
										@Nullable String formDisabled,
										@Nullable Converter<?> converter,
										@Nullable Integer pixelWidth) {
		Spinner result = (Spinner) input(Spinner.COMPONENT_TYPE, dataWidgetVar, binding, title, requiredMessage, disabled, formDisabled);

		if (keyboardType != null) {
			Map<String, Object> passThroughAttributes = result.getPassThroughAttributes();
			passThroughAttributes.put("inputmode", keyboardType.toString());
		}
		if (min != null) {
			result.setMin(min.doubleValue());
		}
		if (max != null) {
			result.setMax(max.doubleValue());
		}
		if (step != null) {
			result.setStepFactor(step.doubleValue());
		}
		if (converter != null) {
			result.setConverter(converter);
		}
		// NB Text alignment set with a style class
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null);
		if (textAlignment != null) {
			result.setValueExpression("styleClass", ef.createValueExpression("text-" + textAlignment.toTextAlignmentString(), String.class));
		}
		return result;
	}

	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
	private @Nonnull DatePicker datePicker(@Nullable String dataWidgetVar,
											@Nullable String binding,
											@Nullable String title,
											@Nullable String requiredMessage,
											@Nullable HorizontalAlignment textAlignment,
											@Nullable Integer pixelWidth,
											boolean mobile,
											@Nullable String disabled,
											@Nullable String formDisabled,
											@Nonnull Converter<?> converter) {
		DatePicker result = (DatePicker) input(DatePicker.COMPONENT_TYPE, dataWidgetVar, binding, title, requiredMessage, disabled, formDisabled);
		if (! mobile) {
			result.setShowIcon(true);
			result.setShowOnFocus(false);
		}
		result.setShowButtonBar(true);

		// NB we would like a relative year range for the year drop down in the date picker but it doesn't work.
		// prime docs (not faces) talks about using "-20:+20" for 20 years each side of current date for result.setYearRange()
		// but this doesn't work.
		// Using absolute range like "1900:2050" works but this isn't very useful.

		String converterName = converter.getClass().getSimpleName();
		if (DD_MM_YYYY.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MM_YYYY.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setMask("99/99/9999");
		}
		else if (DD_MM_YYYY_HH_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MM_YYYY_HH_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setMask("99/99/9999 99:99 aa");
		}
		else if (DD_MM_YYYY_HH24_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MM_YYYY_HH24_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setMask("99/99/9999 99:99");
		}
		else if (DD_MM_YYYY_HH_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MM_YYYY_HH_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setShowSeconds(true);
			result.setMask("99/99/9999 99:99:99 aa");
		}
		else if (DD_MM_YYYY_HH24_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MM_YYYY_HH24_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setShowSeconds(true);
			result.setMask("99/99/9999 99:99:99");
		}
		else if (DD_MMM_YYYY.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MMM_YYYY.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setMask("99-aaa-9999");
		}
		else if (DD_MMM_YYYY_HH_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MMM_YYYY_HH_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setMask("99-aaa-9999 99:99 aa");
		}
		else if (DD_MMM_YYYY_HH24_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MMM_YYYY_HH24_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setMask("99-aaa-9999 99:99");
		}
		else if (DD_MMM_YYYY_HH_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MMM_YYYY_HH_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setShowSeconds(true);
			result.setMask("99-aaa-9999 99:99:99 aa");
		}
		else if (DD_MMM_YYYY_HH24_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(DD_MMM_YYYY_HH24_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setShowSeconds(true);
			result.setMask("99-aaa-9999 99:99:99");
		}
		else if (MM_DD_YYYY.class.getSimpleName().equals(converterName)) {
			result.setPattern(MM_DD_YYYY.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setMask("99/99/9999");
		}
		else if (MM_DD_YYYY_HH_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(MM_DD_YYYY_HH_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setMask("99/99/9999 99:99 aa");
		}
		else if (MM_DD_YYYY_HH24_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(MM_DD_YYYY_HH24_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setMask("99/99/9999 99:99");
		}
		else if (MM_DD_YYYY_HH_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(MM_DD_YYYY_HH_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setShowSeconds(true);
			result.setMask("99/99/9999 99:99:99 aa");
		}
		else if (MM_DD_YYYY_HH24_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(MM_DD_YYYY_HH24_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setShowSeconds(true);
			result.setMask("99/99/9999 99:99:99");
		}
		else if (MMM_DD_YYYY.class.getSimpleName().equals(converterName)) {
			result.setPattern(MMM_DD_YYYY.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setMask("aaa-99-9999");
		}
		else if (MMM_DD_YYYY_HH_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(MMM_DD_YYYY_HH_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setMask("aaa-99-9999 99:99 aa");
		}
		else if (MMM_DD_YYYY_HH24_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(MMM_DD_YYYY_HH24_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setMask("aaa-99-9999 99:99");
		}
		else if (MMM_DD_YYYY_HH_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(MMM_DD_YYYY_HH_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setShowSeconds(true);
			result.setMask("aaa-99-9999 99:99:99 aa");
		}
		else if (MMM_DD_YYYY_HH24_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(MMM_DD_YYYY_HH24_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setShowSeconds(true);
			result.setMask("aaa-99-9999 99:99:99");
		}
		else if (YYYY_MM_DD.class.getSimpleName().equals(converterName)) {
			result.setPattern(YYYY_MM_DD.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setMask("9999/99/99");
		}
		else if (YYYY_MM_DD_HH_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(YYYY_MM_DD_HH_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setMask("9999/99/99 99:99 aa");
		}
		else if (YYYY_MM_DD_HH24_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(YYYY_MM_DD_HH24_MI.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setMask("9999/99/99 99:99");
		}
		else if (YYYY_MM_DD_HH_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(YYYY_MM_DD_HH_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setHourFormat("12");
			result.setShowSeconds(true);
			result.setMask("9999/99/99 99:99:99 aa");
		}
		else if (YYYY_MM_DD_HH24_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(YYYY_MM_DD_HH24_MI_SS.PATTERN);
			result.setMonthNavigator(true);
			result.setYearNavigator(true);
			result.setShowTime(true);
			result.setShowSeconds(true);
			result.setMask("9999/99/99 99:99:99");
		}
		else if (HH_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(HH_MI.PATTERN);
			result.setTimeOnly(true);
			result.setHourFormat("12");
			result.setMask("99:99 aa");
		}
		else if (HH24_MI.class.getSimpleName().equals(converterName)) {
			result.setPattern(HH24_MI.PATTERN);
			result.setTimeOnly(true);
			result.setMask("99:99");
		}
		else if (HH_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(HH_MI_SS.PATTERN);
			result.setTimeOnly(true);
			result.setHourFormat("12");
			result.setShowSeconds(true);
			result.setMask("99:99:99 aa");
		}
		else if (HH24_MI_SS.class.getSimpleName().equals(converterName)) {
			result.setPattern(HH24_MI_SS.PATTERN);
			result.setShowButtonBar(true);
			result.setTimeOnly(true);
			result.setShowSeconds(true);
			result.setMask("99:99:99");
		}
		else {
			throw new IllegalStateException(converterName + " is not supported");
		}

		result.setConverter(converter);

		// NB inputStyle attribute styles the text field
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null, textAlignment, "inputStyle", "0.5rem");

		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull InputTextarea textArea(@Nullable String dataWidgetVar,
												@Nullable String binding,
												@Nullable String title,
												@Nullable String requiredMessage,
												@Nullable HorizontalAlignment textAlignment,
												boolean readonly,
												@Nullable String disabled,
												@Nullable String formDisabled,
												@Nullable Integer maxLength,
												@Nullable Integer pixelWidth,
												@Nullable Integer pixelHeight) {
		InputTextarea result = (InputTextarea) input(InputTextarea.COMPONENT_TYPE,
														dataWidgetVar,
														binding,
														title,
														requiredMessage,
														disabled,
														formDisabled);
		if (readonly) {
			result.setReadonly(true);
		}
		if (maxLength != null) {
			result.setMaxlength(maxLength.intValue());
		}
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, pixelHeight, null, null, textAlignment, null, null);
		return result;
	}

	/**
	 * Creates a PrimeFaces command button for action metadata.
	 *
	 * <p>Side effects: creates and configures a command button, assigns action,
	 * rendered/disabled/process/update expressions, and attaches a confirmation
	 * behaviour when confirmation text is present. {@code title} and
	 * {@code confirmationText} remain raw until the PrimeFaces renderer or
	 * behaviour applies the paired escape flag; {@code null} and
	 * {@code Boolean.TRUE} escape, and only {@code Boolean.FALSE} allows trusted
	 * markup. {@code tooltip} is assigned raw to the component title property.
	 *
	 * @param title raw button text and nullable escape flag; may be {@code null}
	 * @param iconStyleClass optional icon style class
	 * @param tooltip optional raw tooltip/title property value
	 * @param implicitActionName optional implicit action name
	 * @param actionName action name used in the action expression; may be {@code null}
	 * @param inline whether the action is rendered inside an inline collection
	 * @param dataWidgetBinding optional data-widget binding
	 * @param dataWidgetVar optional data-widget variable
	 * @param pixelWidth optional button width in pixels
	 * @param pixelHeight optional button height in pixels
	 * @param confirmationText raw confirmation text and nullable escape flag; may be {@code null}
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form-level disabled condition
	 * @param invisible optional invisible condition
	 * @param processOverride optional PrimeFaces process expression
	 * @param updateOverride optional PrimeFaces update expression
	 * @param canDelete whether remove/delete actions are permitted for the current row
	 * @return configured command button; never {@code null}
	 */
	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
	protected @Nonnull CommandButton actionButton(@Nullable EscapableText title,
													@Nullable String iconStyleClass,
													@Nullable String tooltip,
													@Nullable ImplicitActionName implicitActionName,
													@Nullable String actionName,
													boolean inline,
													@Nullable String dataWidgetBinding,
													@Nullable String dataWidgetVar,
													@Nullable Integer pixelWidth,
													@Nullable Integer pixelHeight,
													@Nullable EscapableText confirmationText,
													@Nullable String disabled,
													@Nullable String formDisabled,
													@Nullable String invisible,
													@Nullable String processOverride,
													@Nullable String updateOverride,
													boolean canDelete) {
		CommandButton result = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);

		setCommandButtonText(result, title);
		result.setIcon(iconStyleClass);
		result.setTitle(sanitiseFacesText(tooltip));

		action(result, implicitActionName, actionName, dataWidgetBinding, dataWidgetVar, inline, null);
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, pixelHeight, null, null);
		setDisabled(result, disabled, formDisabled);
		setConfirmation(result, confirmationText);
		setId(result, null);

		// set a default icon if not already set and client Validation (immediate)
		if (implicitActionName != null) {
			switch (implicitActionName) {
				case Delete:
					// Add the standard confirmation text if none exists
					if ((confirmationText == null) || (confirmationText.getValue() == null)) {
						setConfirmation(result, EscapableText.of("Do you want to delete this data?", true));
					}
					break;
				case Cancel:
					result.setType("button"); // stop the post
					result.setOnclick("SKYVE.PF.popHistory(true)");
					break;
				case Remove:
					// Add the standard confirmation text if none exists
					if ((confirmationText == null) || (confirmationText.getValue() == null)) {
						setConfirmation(result, EscapableText.of("Do you want to remove this data?", true));
					}
					break;
				default:
					break;
			}
		}

		// show/hide the implicit buttons - TODO base this also on security privileges.
		if (ImplicitActionName.OK.equals(implicitActionName) ||
				ImplicitActionName.Save.equals(implicitActionName) ||
				ImplicitActionName.Cancel.equals(implicitActionName) ||
				ImplicitActionName.Delete.equals(implicitActionName)) {
			StringBuilder expression = new StringBuilder(128);
			expression.append("empty ").append(managedBeanName).append(".viewBinding");
			// As in SmartClient, there is nothing to delete until the bean has been persisted
			if (ImplicitActionName.Delete.equals(implicitActionName)) {
				expression.append(" and ").append(managedBeanName).append(".currentBean['").append(Bean.PERSISTED_KEY).append("']");
			}

/*
			// TODO Add check for security privileges
			expression.insert(0, "((");
			expression.append(") and ").append(managedBeanName).append(".hasHistory)");
*/

			// Add invisible condition to the mix
			if (invisible == null) {
				result.setValueExpression("rendered",
											createValueExpressionFromFragment(null,
																				false,
																				expression.toString(),
																				false,
																				null,
																				Boolean.class,
																				false,
																				Sanitisation.none));
			}
			else {
				setInvisible(result, invisible, expression.toString());
			}
		}
		else if (ImplicitActionName.ZoomOut.equals(implicitActionName) ||
					ImplicitActionName.Remove.equals(implicitActionName)) {
			if (! inline) { // inline grids don't need invisible expression on remove button or link
				StringBuilder expression = new StringBuilder(128);
				expression.append("not empty ").append(managedBeanName).append(".viewBinding");
				if (ImplicitActionName.Remove.equals(implicitActionName) && (! canDelete)) {
					expression.insert(0, '(');
					expression.append(" and ").append(managedBeanName).append(".currentBean['").append(Bean.NOT_PERSISTED_KEY).append("'])");
				}
				if (invisible == null) {
					result.setValueExpression("rendered",
												createValueExpressionFromFragment(null,
																					false,
																					expression.toString(),
																					false,
																					null,
																					Boolean.class,
																					false,
																					Sanitisation.none));
				}
				else {
					setInvisible(result, invisible, expression.toString());
				}
			}
		}
		else {
			setInvisible(result, invisible, null);
		}

		if (! ImplicitActionName.Cancel.equals(implicitActionName)) { // cancel is not ajax
			result.setProcess((processOverride == null) ? process : processOverride); // process the current form (by default)
			result.setUpdate((updateOverride == null) ? update : updateOverride); // update all forms (by default)
		}

		return result;
	}

	/**
	 * Creates a report link button with a generated report URL.
	 *
	 * <p>Side effects: creates and configures a PrimeFaces link button, including
	 * its generated href expression. {@code title} remains raw until PrimeFaces
	 * applies its button escape flag; {@code null} and {@code Boolean.TRUE} escape,
	 * and only {@code Boolean.FALSE} allows trusted markup. {@code tooltip} is
	 * assigned raw to the component title property. Confirmation text is accepted
	 * for API symmetry but cannot be attached because this PrimeFaces link button
	 * is not confirmable.
	 *
	 * @param title raw button text and nullable escape flag; may be {@code null}
	 * @param iconStyleClass optional icon style class
	 * @param tooltip optional raw tooltip/title property value
	 * @param parameters report parameters used to build the href; must not be {@code null}
	 * @param pixelWidth optional button width in pixels
	 * @param pixelHeight optional button height in pixels
	 * @param clientValidation currently unused validation flag
	 * @param confirmationText raw confirmation text and nullable escape flag; ignored
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form-level disabled condition
	 * @param invisible optional invisible condition
	 * @return configured report link button; never {@code null}
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nonnull Button reportButton(@Nullable EscapableText title,
											@Nullable String iconStyleClass,
											@Nullable String tooltip,
											@Nonnull List<Parameter> parameters,
											@Nullable Integer pixelWidth,
											@Nullable Integer pixelHeight,
											@Nullable Boolean clientValidation, // TODO not implemented
											// TODO LinkButton is not a Confirmable. ConfirmBehavior can only be attached to components that implement org.primefaces.component.api.Confirmable interface
											@Nullable EscapableText confirmationText,
											@Nullable String disabled,
											@Nullable String formDisabled,
											@Nullable String invisible) {
		StringBuilder href = new StringBuilder(128);
		String reportName = null;
		ReportFormat reportFormat = null;
		for (Parameter param : parameters) {
			String paramName = param.getName();
			String paramValue = param.getValue();
			String paramBinding = param.getValueBinding();
			if (AbstractWebContext.REPORT_NAME.equals(paramName)) {
				reportName = paramValue;
			}
			else if (AbstractWebContext.REPORT_FORMAT.equals(paramName)) {
				reportFormat = ReportFormat.valueOf(paramValue);
			}

			if (paramValue != null) {
				href.append(paramName).append('=').append(paramValue).append('&');
			}
			else if (paramBinding != null) {
				href.append(paramName).append("=#{").append(managedBeanName).append(".currentBean['{");
				href.append(paramBinding).append("}']}&");
			}
		}

		// add Web Id and Current Bean Id
		href.append(AbstractWebContext.CONTEXT_NAME).append("=#{").append(managedBeanName).append(".webContext.webId}&");
		href.append(AbstractWebContext.ID_NAME).append("=#{").append(managedBeanName).append(".currentBean['{");
		href.append(Bean.DOCUMENT_ID).append("}']}");

		// if no report format parameter set, add it
		if (reportFormat == null) {
			reportFormat = ReportFormat.pdf;
			href.append('&').append(AbstractWebContext.REPORT_FORMAT).append('=').append(reportFormat);
		}


		// NB yes this is backwards coz its inserted
		href.insert(0, '?').insert(0, reportFormat).insert(0, '.').insert(0, reportName).insert(0, "report/");

		return linkButton((iconStyleClass == null) ? Icons.FONT_REPORT : iconStyleClass,
							null,
							null,
							title,
							tooltip,
							href.toString(),
							pixelWidth,
							pixelHeight,
							disabled,
							formDisabled,
							invisible,
							ReportFormat.html.equals(reportFormat) ? "_blank" : null);
	}

	/**
	 * Creates a command button that performs a download action.
	 *
	 * <p>Side effects: creates and configures a command button, assigns the
	 * download action expression, process/update values, disabled/rendered
	 * expressions, and an optional confirmation behaviour. {@code title} and
	 * {@code confirmationText} remain raw until their PrimeFaces output boundary;
	 * {@code null} and {@code Boolean.TRUE} escape, and only {@code Boolean.FALSE}
	 * allows trusted markup. {@code tooltip} is assigned raw to the component title
	 * property.
	 *
	 * @param title raw button text and nullable escape flag; may be {@code null}
	 * @param iconStyleClass optional icon style class
	 * @param tooltip optional raw tooltip/title property value
	 * @param dataWidgetBinding optional data-widget binding
	 * @param dataWidgetVar optional data-widget variable
	 * @param downloadActionName download action name; must not be {@code null}
	 * @param pixelWidth optional button width in pixels
	 * @param pixelHeight optional button height in pixels
	 * @param confirmationText raw confirmation text and nullable escape flag; may be {@code null}
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form-level disabled condition
	 * @param invisible optional invisible condition
	 * @param processOverride optional PrimeFaces process expression
	 * @param updateOverride optional PrimeFaces update expression
	 * @return configured command button; never {@code null}
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nonnull CommandButton downloadButton(@Nullable EscapableText title,
													@Nullable String iconStyleClass,
													@Nullable String tooltip,
													@Nullable String dataWidgetBinding,
													@Nullable String dataWidgetVar,
													@Nonnull String downloadActionName,
													@Nullable Integer pixelWidth,
													@Nullable Integer pixelHeight,
													@Nullable EscapableText confirmationText,
													@Nullable String disabled,
													@Nullable String formDisabled,
													@Nullable String invisible,
													@Nullable String processOverride,
													@Nullable String updateOverride) {
		CommandButton result = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);

		setCommandButtonText(result, title);
		result.setIcon(iconStyleClass);
		result.setTitle(sanitiseFacesText(tooltip));

		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, pixelHeight, null, null);
		setInvisible(result, invisible, null);
		setDisabled(result, disabled, formDisabled);
		setConfirmation(result, confirmationText);
		setId(result, null);

		downloadActionExpression(downloadActionName, dataWidgetBinding, dataWidgetVar, result);

		result.setProcess((processOverride == null) ? process : processOverride); // process the current form (by default)
		result.setUpdate((updateOverride == null) ? update : updateOverride); // update all forms (by default)

		return result;
	}

	/**
	 * Add the buttons and overlay
	 *			    <p:commandButton id="s03" icon="fa-solid fa-upload" title="Upload Content" type="button" onclick="$(PrimeFaces.escapeClientId('s06')).attr('src', '/skyve/upload.xhtml')" />
	 *			    <p:overlayPanel id="s04" for="s03" hideEffect="fade" dynamic="true" showCloseIcon="true" modal="true" style="width:50%;height:310px">
	 *					<iframe id="s01_overlayiframe" src="/skyve/upload.xhtml" style="width:100%;height:280px;border:none"></iframe>
	 *			    </p:overlayPanel>
	 *
	 * <p>{@code title} and {@code confirmationText} remain raw until their
	 * PrimeFaces output boundary; {@code null} and {@code Boolean.TRUE} escape, and
	 * only {@code Boolean.FALSE} allows trusted markup. {@code tooltip} is assigned
	 * raw to the component title property.
	 *
	 * @param title raw button text and nullable escape flag; may be {@code null}
	 * @param iconStyleClass optional icon style class
	 * @param tooltip optional tooltip text
	 * @param actionName action name used by the upload route; must not be {@code null}
	 * @param pixelWidth optional button width in pixels
	 * @param pixelHeight optional button height in pixels
	 * @param clientValidation currently unused upload action validation flag
	 * @param confirmationText raw confirmation text and nullable escape flag; may be {@code null}
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form disabled condition
	 * @param invisible optional invisible condition
	 * @param capture upload capture affordance; must not be {@code null}
	 * @param useDialog whether to use a dialog instead of an overlay panel
	 * @return upload button component; never {@code null}
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull UIComponent uploadButton(@Nullable EscapableText title,
												@Nullable String iconStyleClass,
												@Nullable String tooltip,
												@Nonnull String actionName,
												@Nullable Integer pixelWidth,
												@Nullable Integer pixelHeight,
												@Nullable Boolean clientValidation, // TODO not implemented
												@Nullable EscapableText confirmationText,
												@Nullable String disabled,
												@Nullable String formDisabled,
												@Nullable String invisible,
												@Nonnull ContentCapture capture,
												boolean useDialog) {
		// A span as the top item so it can flow correctly in the action panel
		HtmlPanelGroup result = panelGroup(false, false, false, invisible, null);
		List<UIComponent> children = result.getChildren();

		// Refresh remote command that calls rerender when the panel is closed
		RemoteCommand refresh = (RemoteCommand) a.createComponent(RemoteCommand.COMPONENT_TYPE);
		setId(refresh, null);
		String refreshId = refresh.getId();
		refresh.setName(refreshId);
		refresh.setActionExpression(methodExpressionForRerender(actionName, false));
		refresh.setProcess(process); // default process
		refresh.setUpdate(update); // default update
		children.add(refresh);

		// Upload button that the panel is attached to
		CommandButton uploadButton = (CommandButton) a.createComponent(CommandButton.COMPONENT_TYPE);
		setId(uploadButton, null);
		String uploadButtonId = uploadButton.getId();
		setCommandButtonText(uploadButton, title);
		uploadButton.setIcon((iconStyleClass == null) ? Icons.FONT_UPLOAD : iconStyleClass);
		uploadButton.setTitle(sanitiseFacesText(tooltip));
		uploadButton.setType("button"); // no process or update required
		setSizeAndTextAlignStyle(uploadButton, null, pixelWidth, null, null, pixelHeight, null, null);
		setDisabled(uploadButton, disabled, formDisabled);
		setConfirmation(uploadButton, confirmationText);
		children.add(uploadButton);

		UIPanel panel = null;
		String panelId = null;
		if (useDialog) {
			// Dialog attached to the upload button that houses the iframe
			Dialog dialog = createFullScreenDialog("Upload");
			panelId = dialog.getId();
			String widgetVar = panelId + "Dialog";
			dialog.setWidgetVar(widgetVar);
			// clear the iframe src on hide so there is no flash next open, and call the refresh remote command if an upload ran
			dialog.setOnHide(createContentOverlayOnHideScript(panelId, false, true) + createRefreshIfActionUploadRanScript(panelId, refreshId));
			panel = dialog;

			uploadButton.setOnclick(createPfShowScript(widgetVar));
		} else {
			// Overlay panel attached to the upload button that houses the iframe
			OverlayPanel overlay = (OverlayPanel) a.createComponent(OverlayPanel.COMPONENT_TYPE);
			setId(overlay, null);
			panelId = overlay.getId();
			overlay.setWidgetVar(panelId + "Overlay");
			overlay.setFor(uploadButtonId);
			overlay.setDynamic(false);
			overlay.setShowCloseIcon(true);
			overlay.setModal(false); // modal on PF8 causes the opaque mask to sit over the top of the overlay panel
			// append to <body/> so the overlay is not clipped by a fixed or scrolling action bar
			overlay.setAppendTo("@(body)");
			overlay.setStyle("width:50%;height:310px");
			// clear the iframe src on hide so there is no flash next open, and call the refresh remote command if an upload ran
			overlay.setOnHide(createContentOverlayOnHideScript(panelId) + createRefreshIfActionUploadRanScript(panelId, refreshId));
			panel = overlay;
		}

		// show the overlay, reset the upload.xhtml iframe
		StringBuilder value = new StringBuilder(64);
		value.append("#{'SKYVE.PF.contentOverlayOnShow(\\'").append(panelId).append("\\',\\''.concat(");
		value.append(managedBeanName).append(".getFileUploadUrl('").append(actionName).append("','");
		value.append(capture.name()).append("'))");
		value.append(useDialog ? ".concat('\\',true)')}" : ".concat('\\')')}");
		panel.setValueExpression("onShow", ef.createValueExpression(elc, value.toString(), String.class));

		children.add(panel);

		// <iframe id="s01_overlayiframe" src="" style="width:100%;height:280px;border:none"></iframe>
		String iframeAttributes = useDialog ? FULL_SCREEN_IFRAME_ATTRIBUTES
											: " style=\"width:100%;height:285px;border:none\"";
		HtmlOutputText iframe = createIframe(panelId + "_overlayiframe", iframeAttributes);
		panel.getChildren().add(iframe);

		return result;
	}

	/**
	 * Builds an action-upload button using the default generic file chooser.
	 *
	 * <p>{@code title} and {@code confirmationText} remain raw until their
	 * PrimeFaces output boundary; {@code null} and {@code Boolean.TRUE} escape, and
	 * only {@code Boolean.FALSE} allows trusted markup. {@code tooltip} is assigned
	 * raw to the component title property.
	 *
	 * @param title raw button text and nullable escape flag; may be {@code null}
	 * @param iconStyleClass optional icon style class
	 * @param tooltip optional tooltip text
	 * @param actionName action name used by the upload route; must not be {@code null}
	 * @param pixelWidth optional button width in pixels
	 * @param pixelHeight optional button height in pixels
	 * @param clientValidation currently unused upload action validation flag
	 * @param confirmationText raw confirmation text and nullable escape flag; may be {@code null}
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form disabled condition
	 * @param invisible optional invisible condition
	 * @param useDialog whether to use a dialog instead of an overlay panel
	 * @return upload button component; never {@code null}
	 */
	@SuppressWarnings("java:S107") // Backward-compatible helper for existing builder specialisations and tests.
	protected @Nonnull UIComponent uploadButton(@Nullable EscapableText title,
												@Nullable String iconStyleClass,
												@Nullable String tooltip,
												@Nonnull String actionName,
												@Nullable Integer pixelWidth,
												@Nullable Integer pixelHeight,
												@Nullable Boolean clientValidation,
												@Nullable EscapableText confirmationText,
												@Nullable String disabled,
												@Nullable String formDisabled,
												@Nullable String invisible,
												boolean useDialog) {
		return uploadButton(title,
								iconStyleClass,
								tooltip,
								actionName,
								pixelWidth,
								pixelHeight,
								clientValidation,
								confirmationText,
								disabled,
								formDisabled,
								invisible,
								ContentCapture.none,
								useDialog);
	}

	/**
	 * Resolves an action upload capture property stored during metadata conversion.
	 *
	 * @param action runtime action metadata; must not be {@code null}
	 * @return configured capture affordance, or {@link ContentCapture#none} when unset
	 * @throws IllegalArgumentException if the stored property is not a {@link ContentCapture} name
	 */
	protected static @Nonnull ContentCapture resolveActionUploadCapture(@Nonnull Action action) {
		String capture = action.getProperties().get(UPLOAD_CAPTURE_PROPERTY_NAME);
		if ((capture == null) || capture.trim().isEmpty()) {
			return ContentCapture.none;
		}
		return ContentCapture.valueOf(capture.trim());
	}

	/**
	 * Determine if we need upload dialog or overlay.
	 * @param capture	The capture type
	 * @return	true for dialog, false for overlay
	 */
	protected static boolean useActionUploadDialog(@Nonnull ContentCapture capture) {
		return ContentCapture.camera.equals(capture) || ContentCapture.all.equals(capture);
	}

	/**
	 * Creates a command link that performs a download action.
	 *
	 * <p>Side effects: creates and configures a command link, adds child output
	 * text for the visible label, assigns the download action expression,
	 * disabled/rendered/process/update values, and an optional confirmation
	 * behaviour. {@code title} and {@code confirmationText} remain raw until their
	 * output boundaries; {@code null} and {@code Boolean.TRUE} escape, and only
	 * {@code Boolean.FALSE} allows trusted markup. {@code tooltip} is assigned raw
	 * to the component title property.
	 *
	 * @param title raw link text and nullable escape flag; may be {@code null}
	 * @param tooltip optional raw tooltip/title property value
	 * @param actionName download action name; must not be {@code null}
	 * @param dataWidgetBinding optional data-widget binding
	 * @param dataWidgetVar optional data-widget variable
	 * @param pixelWidth optional link width in pixels
	 * @param confirmationText raw confirmation text and nullable escape flag; may be {@code null}
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form-level disabled condition
	 * @param invisible optional invisible condition
	 * @param processOverride optional PrimeFaces process expression
	 * @param updateOverride optional PrimeFaces update expression
	 * @return configured command link; never {@code null}
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull CommandLink downloadLink(@Nullable EscapableText title,
												@Nullable String tooltip,
												@Nonnull String actionName,
												@Nullable String dataWidgetBinding,
												@Nullable String dataWidgetVar,
												@Nullable Integer pixelWidth,
												@Nullable EscapableText confirmationText,
												@Nullable String disabled,
												@Nullable String formDisabled,
												@Nullable String invisible,
												@Nullable String processOverride,
												@Nullable String updateOverride) {
		CommandLink result = (CommandLink) a.createComponent(CommandLink.COMPONENT_TYPE);

		addCommandLinkText(result, title);
		result.setTitle(sanitiseFacesText(tooltip));

		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null);
		setDisabled(result, dataWidgetVar, disabled, formDisabled);
		setInvisible(result, dataWidgetVar, invisible, null);
		setConfirmation(result, confirmationText);
		setId(result, null);

		downloadActionExpression(actionName, dataWidgetBinding, dataWidgetVar, result);

		result.setProcess((processOverride == null) ? process : processOverride); // process the current form (by default)
		result.setUpdate((updateOverride == null) ? update : updateOverride); // update all forms (by default)

		return result;
	}

	/**
	 * Creates a command link for an implicit or explicit action.
	 *
	 * <p>Side effects: creates and configures a command link, adds child output
	 * text for the visible label, assigns the action expression, disabled/rendered
	 * and optional process/update values, and an optional confirmation behaviour.
	 * {@code title} and {@code confirmationText} remain raw until their output
	 * boundaries; {@code null} and {@code Boolean.TRUE} escape, and only
	 * {@code Boolean.FALSE} allows trusted markup. {@code tooltip} is assigned raw
	 * to the component title property.
	 *
	 * @param title raw link text and nullable escape flag; may be {@code null}
	 * @param tooltip optional raw tooltip/title property value
	 * @param implicitActionName optional implicit action name
	 * @param actionName action name used in the action expression; may be {@code null}
	 * @param inline whether the action is rendered inside an inline collection
	 * @param dataWidgetBinding optional data-widget binding
	 * @param dataWidgetVar optional data-widget variable
	 * @param pixelWidth optional link width in pixels
	 * @param pixelHeight optional link height in pixels
	 * @param clientValidation currently unused validation flag
	 * @param confirmationText raw confirmation text and nullable escape flag; may be {@code null}
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form-level disabled condition
	 * @param invisible optional invisible condition
	 * @param processOverride optional PrimeFaces process expression
	 * @param updateOverride optional PrimeFaces update expression
	 * @return configured command link; never {@code null}
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull CommandLink actionLink(@Nullable EscapableText title,
												@Nullable String tooltip,
												@Nullable ImplicitActionName implicitActionName,
												@Nullable String actionName,
												boolean inline,
												@Nullable String dataWidgetBinding,
												@Nullable String dataWidgetVar,
												@Nullable Integer pixelWidth,
												@Nullable Integer pixelHeight,
												@Nullable Boolean clientValidation,
												@Nullable EscapableText confirmationText,
												@Nullable String disabled,
												@Nullable String formDisabled,
												@Nullable String invisible,
												@Nullable String processOverride,
												@Nullable String updateOverride) {
		CommandLink result = (CommandLink) a.createComponent(CommandLink.COMPONENT_TYPE);

		addCommandLinkText(result, title);
		result.setTitle(sanitiseFacesText(tooltip));

		action(result, implicitActionName, actionName, dataWidgetBinding, dataWidgetVar, inline, null);

		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, pixelHeight, null, null);
		setDisabled(result, dataWidgetVar, disabled, formDisabled);
		setInvisible(result, dataWidgetVar, invisible, null);
		setConfirmation(result, confirmationText);
		setId(result, null);

		if (ImplicitActionName.Cancel.equals(implicitActionName) || ImplicitActionName.OK.equals(implicitActionName)) {
			result.setAjax(false);
		}
		else {
			result.setProcess((processOverride == null) ? process : processOverride); // process the current form (by default)
			result.setUpdate((updateOverride == null) ? update : updateOverride); // update all forms (by default)
		}

		return result;
	}

	private void action(@Nonnull UICommand command,
							@Nullable ImplicitActionName implicitActionName,
							@Nullable String actionName,
							@Nullable String collectionBinding,
							@Nullable String dataWidgetVar,
							boolean inline,
							@Nullable List<EventAction> eventHandlerActions) {
		// Marshall the event actions into strings for the remove EL
		// NB rerender action represented as true/false for client validation true/false
		List<String> eventHandlerActionNames = null;
		if ((eventHandlerActions != null) && (! eventHandlerActions.isEmpty())) {
			eventHandlerActionNames = new ArrayList<>(eventHandlerActions.size());
			for (EventAction eventAction : eventHandlerActions) {
				if (eventAction instanceof ServerSideActionEventAction server) {
					eventHandlerActionNames.add(server.getActionName());
				}
				else if (eventAction instanceof RerenderEventAction rerender) {
					if (Boolean.FALSE.equals(rerender.getClientValidation())) {
						eventHandlerActionNames.add(Boolean.FALSE.toString());
					}
					else {
						eventHandlerActionNames.add(Boolean.TRUE.toString());
					}
				}
			}
		}
		command.setActionExpression(methodExpressionForAction(implicitActionName, actionName, collectionBinding, dataWidgetVar, inline, eventHandlerActionNames));
	}

	/**
	 * Creates a PrimeFaces link button with raw visible text and a generated href.
	 *
	 * <p>Side effects: creates and configures a link button, assigns a value
	 * expression for {@code href}, and applies disabled/rendered/style settings.
	 * {@code value} remains raw until PrimeFaces applies the button escape flag;
	 * {@code null} and {@code Boolean.TRUE} escape, and only {@code Boolean.FALSE}
	 * allows trusted markup. {@code title} is assigned raw to the component title
	 * property.
	 *
	 * @param icon optional icon style class
	 * @param styleClass optional style class
	 * @param style optional inline style
	 * @param value raw button text and nullable escape flag; may be {@code null}
	 * @param title optional raw tooltip/title property value
	 * @param href link destination expression; must not be {@code null}
	 * @param pixelWidth optional button width in pixels
	 * @param pixelHeight optional button height in pixels
	 * @param disabled optional disabled condition
	 * @param formDisabled optional form-level disabled condition
	 * @param invisible optional invisible condition
	 * @param target optional link target
	 * @return configured link button; never {@code null}
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nonnull Button linkButton(@Nullable String icon,
										@Nullable String styleClass,
										@Nullable String style,
										@Nullable EscapableText value,
										@Nullable String title,
										@Nonnull String href,
										@Nullable Integer pixelWidth,
										@Nullable Integer pixelHeight,
										@Nullable String disabled,
										@Nullable String formDisabled,
										@Nullable String invisible,
										@Nullable String target) {
		Button result = button(icon, styleClass, style);
		result.setValue((value == null) ? null : value.getValue());
		result.setEscape((value == null) || value.shouldEscape());
		result.setTitle(sanitiseFacesText(title));
		result.setValueExpression("href", ef.createValueExpression(elc, href, String.class));
		result.setTarget(target);

		setId(result, null);
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, pixelHeight, null, null);
		setDisabled(result, disabled, formDisabled);
		setInvisible(result, invisible, null);

		return result;
	}

	private @Nonnull UIOutput columnOutputText(@Nullable String dataWidgetVar, @Nonnull String binding, boolean escape, @Nullable Sanitisation sanitise) {
		// escape bindings with ' as \' as the binding could be for blurb expressions
		String sanitisedBinding = ((binding.indexOf('\'') >= 0) ? binding.replace("'", "\\'") : binding);
		ValueExpression ve = createValueExpressionFromFragment(dataWidgetVar, true, sanitisedBinding, true, null, String.class, escape, sanitise);
		UIOutput result = new UIOutput();
		result.setValueExpression("value", ve);
		setId(result, null);
		return result;
	}

	@Override
	public @Nullable UIComponent spacer(@Nullable UIComponent component, @Nonnull org.skyve.impl.metadata.view.widget.Spacer spacer) {
		if (component != null) {
			return component;
		}

		Spacer result = (Spacer) a.createComponent(Spacer.COMPONENT_TYPE);
		setSizeAndTextAlignStyle(result, null, spacer.getPixelWidth(), null, null, spacer.getPixelHeight(), null, null);
		setInvisible(result, spacer.getInvisibleCondition(), null);
		setId(result, null);

		return result;
	}

	@Override
	public @Nonnull UIComponent staticImage(@Nullable UIComponent component, @Nonnull String fileUrl, @Nonnull StaticImage image) {
		if (component != null) {
			return component;
		}

		GraphicImage result = (GraphicImage) a.createComponent(GraphicImage.COMPONENT_TYPE);
		result.setUrl(fileUrl);
		setSizeAndTextAlignStyle(result,
									null,
									image.getPixelWidth(),
									image.getResponsiveWidth(),
									image.getPercentageWidth(),
									image.getPixelHeight(),
									image.getPercentageHeight(),
									null);
		setInvisible(result, image.getInvisibleCondition(), null);
		setId(result, null);
		return result;
	}

	@Override
	public @Nonnull UIComponent dynamicImage(@Nullable UIComponent component,
												@Nonnull DynamicImage image,
												@Nonnull String moduleName,
												@Nonnull String documentName) {
		if (component != null) {
			return component;
		}

		GraphicImage result = (GraphicImage) a.createComponent(GraphicImage.COMPONENT_TYPE);

		String name = image.getName();
		Integer pixelWidth = image.getPixelHeight();
		Integer pixelHeight = image.getPixelHeight();
		Integer initialPixelWidth = image.getImageInitialPixelWidth();
		Integer initialPixelHeight = image.getImageInitialPixelHeight();

		String expression = String.format("#{%s.getDynamicImageUrl('%s','%s','%s',%s,%s,%s,%s)}",
											managedBeanName,
											name,
											moduleName,
											documentName,
											(pixelWidth == null) ? "null" : pixelWidth.toString(),
											(pixelHeight == null) ? "null" : pixelHeight.toString(),
											(initialPixelWidth == null) ? "null" : initialPixelWidth.toString(),
											(initialPixelHeight == null) ? "null" : initialPixelHeight.toString());
		result.setValueExpression("value", ef.createValueExpression(elc, expression, String.class));

		setSizeAndTextAlignStyle(result,
									"border:1px solid gray;",
									pixelWidth,
									image.getResponsiveWidth(),
									image.getPercentageWidth(),
									pixelHeight,
									image.getPercentageHeight(),
									null);
		setInvisible(result, image.getInvisibleCondition(), null);
		setId(result, null);
		return result;
	}

	/**
	 * Returns the thumbnail size to request for an image preview box.
	 * The box's larger side is rounded up to a {@link ImageUtil#thumbnailStep(int) step} that doubles from 64,
	 * where the last step is {@link UtilImpl#THUMBNAIL_MAXIMUM_DIMENSION}, so the thumbnail cache holds only
	 * a few sizes per image, however boxes are sized. With the default of 2048 the steps are 64, 128, 256, 512, 1024 and 2048.
	 * The servlet fits the image inside this square, keeping its aspect ratio.
	 * This matches {@code SKYVE.Util.contentPreviewSize()} used by SmartClient, which also allows for the screen's pixel ratio.
	 *
	 * @param pixelWidth box width in pixels, or {@code null} if not fixed
	 * @param pixelHeight box height in pixels, or {@code null} if not fixed
	 * @return the step; 1024 (or the maximum if smaller) when neither side is fixed, as for responsive boxes
	 */
	static int contentPreviewSize(@Nullable Integer pixelWidth, @Nullable Integer pixelHeight) {
		int side = Math.max((pixelWidth == null) ? 0 : pixelWidth.intValue(),
								(pixelHeight == null) ? 0 : pixelHeight.intValue());
		if (side <= 0) {
			return Math.min(1024, UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION);
		}
		return ImageUtil.thumbnailStep(side);
	}

	// To enable a scaled image to keep its aspect ratio, construct something like
	// <div><img/></div> & set the size of the div to what is required
	// and set the image as width:100%;height:100%;object-fit:contain;
	@SuppressWarnings("java:S107") // parameter number ok
	private @Nonnull HtmlPanelGroup contentGraphicImage(@Nullable Integer pixelWidth,
														@Nullable Integer responsiveWidth,
														@Nullable Integer percentageWidth,
														@Nullable Integer pixelHeight,
														@Nullable Integer percentageHeight,
														@Nonnull String binding,
														@Nullable String dataWidgetVar,
														@Nullable String phoneResponsiveClass,
														@Nullable String placeholderUploadOnclick) {
		HtmlPanelGroup result = panelGroup(true, true, true, null, null);
		setId(result, null);
		setSizeAndTextAlignStyle(result, "border:1px solid #d6dee8;position:relative;overflow:hidden;", pixelWidth, responsiveWidth, percentageWidth, pixelHeight, percentageHeight, null);
		String previewClass = (phoneResponsiveClass == null) ? "skyveContentPreview" : "skyveContentPreview " + phoneResponsiveClass;
		String emptyClass = (phoneResponsiveClass == null) ? "skyveContentPreview skyveContentEmpty" : "skyveContentPreview " + phoneResponsiveClass + " skyveContentEmpty";
		String expression = String.format("#{(empty %s) ? '%s' : '%s'}", contentValueExpression(dataWidgetVar, binding), emptyClass, previewClass);
		result.setValueExpression("styleClass", ef.createValueExpression(elc, expression, String.class));
		if (placeholderUploadOnclick != null) {
			if (placeholderUploadOnclick.startsWith("#{")) {
				result.setValueExpression("onclick", ef.createValueExpression(elc, placeholderUploadOnclick, String.class));
			}
			else {
				result.setOnclick(placeholderUploadOnclick);
			}
		}

		GraphicImage image = (GraphicImage) a.createComponent(GraphicImage.COMPONENT_TYPE);
		setId(image, null);
		// Request a thumbnail sized to the box, rounded up so few sizes are cached per image
		String contentUrl = contentUrlExpression(dataWidgetVar, binding, true);
		int previewSize = contentPreviewSize(pixelWidth, pixelHeight);
		expression = String.format(Locale.ENGLISH, // ASCII digits in the URL whatever the JVM's locale
									"#{(empty %s) ? %s : %s.concat('&_w=%d&_h=%d')}",
									contentValueExpression(dataWidgetVar, binding),
									contentUrl,
									contentUrl,
									Integer.valueOf(previewSize),
									Integer.valueOf(previewSize));
		image.setValueExpression("value", ef.createValueExpression(elc, expression, String.class));
		// So SKYVE.PF asks for the same thumbnail size after an upload or mark up
		image.getPassThroughAttributes().put("data-skyve-preview-size", String.valueOf(previewSize));
		image.setStyle("width:100%;height:100%;object-fit:contain;cursor:pointer");
		expression = String.format("#{(empty %s) ? 'skyveContentHidden' : ''}", contentValueExpression(dataWidgetVar, binding));
		image.setValueExpression("styleClass", ef.createValueExpression(elc, expression, String.class));
		// Open the original image, not the thumbnail
		image.setOnclick("window.open(this.src.replace(/&_[wh]=\\d*/g, ''), '_blank');if(event){event.stopPropagation()}");
		result.getChildren().add(image);

		return result;
	}

	private @Nonnull HtmlOutputLink contentLink(@Nullable Integer pixelWidth,
												@Nullable HorizontalAlignment textAlignment,
												@Nullable String dataWidgetVar,
												@Nonnull String binding,
												@Nullable String emptyOnclick) {
		HtmlOutputLink result = (HtmlOutputLink) a.createComponent(HtmlOutputLink.COMPONENT_TYPE);

		String expression = String.format("#{%s}", contentUrlExpression(dataWidgetVar, binding, false));
		result.setValueExpression("value", ef.createValueExpression(elc, expression, String.class));

		UIOutput outputText = (UIOutput) a.createComponent(UIOutput.COMPONENT_TYPE);
		expression = String.format("#{(empty %s) ? '&lt;Empty&gt;' : 'Content'}", contentValueExpression(dataWidgetVar, binding));
		outputText.setValueExpression("value", ef.createValueExpression(elc, expression, String.class));
		result.getChildren().add(outputText);

		expression = createContentLinkOnclick(dataWidgetVar, binding, emptyOnclick);
		result.setValueExpression("onclick", ef.createValueExpression(elc, expression, String.class));

		result.setTarget("_blank");
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null, textAlignment, null, null);
		setId(result, null);

		return result;
	}

	private @Nonnull String createContentLinkOnclick(@Nullable String dataWidgetVar, @Nonnull String binding, @Nullable String emptyOnclick) {
		String contentExpression = contentValueExpression(dataWidgetVar, binding);
		if (emptyOnclick == null) {
			return String.format("#{(empty %s) ? 'return false' : null}", contentExpression);
		}
		if (emptyOnclick.startsWith("#{") && emptyOnclick.endsWith("}")) {
			String onclickBody = emptyOnclick.substring(2, emptyOnclick.length() - 1);
			return String.format("#{(empty %s) ? (%s) : null}", contentExpression, onclickBody);
		}
		String escapedOnclick = emptyOnclick.replace("\\", "\\\\").replace("\"", "\\\"");
		return String.format("#{(empty %s) ? \"%s\" : null}", contentExpression, escapedOnclick);
	}

	private @Nonnull String createDisabledAwareOnclick(@Nonnull String onclick,
														@Nullable String disabledCondition,
														@Nullable String formDisabledCondition) {
		String disabledExpression = createDisabledExpression(disabledCondition, formDisabledCondition);
		if (disabledExpression == null) {
			return onclick;
		}

		String onclickBody;
		if (onclick.startsWith("#{") && onclick.endsWith("}")) {
			onclickBody = onclick.substring(2, onclick.length() - 1);
		}
		else {
			onclickBody = "\"" + onclick.replace("\\", "\\\\").replace("\"", "\\\"") + "\"";
		}
		return String.format("#{(%s) ? 'return false' : %s}", disabledExpression, onclickBody);
	}

	private @Nullable String createDisabledExpression(@Nullable String disabledCondition, @Nullable String formDisabledCondition) {
		if (disabledCondition == null) {
			return (formDisabledCondition == null) ? null : createOredValueExpressionFragmentFromConditions(new String[] {formDisabledCondition});
		}
		if (formDisabledCondition == null) {
			return createOredValueExpressionFragmentFromConditions(new String[] {disabledCondition});
		}
		return createOredValueExpressionFragmentFromConditions(new String[] {disabledCondition, formDisabledCondition});
	}

	// TODO do the grids

	protected @Nonnull UIInput checkBoxInput(@Nullable String dataWidgetVar,
								@Nullable String binding,
								@Nullable String title,
								@Nullable String requiredMessage,
								@Nullable String disabled,
								@Nullable String formDisabled,
								boolean triState) {
		if (triState) {
			TriStateCheckbox result = (TriStateCheckbox) input(TriStateCheckbox.COMPONENT_TYPE,
																dataWidgetVar,
																binding,
																title,
																requiredMessage,
																disabled,
																formDisabled);
			result.setConverter(new TriStateCheckboxBooleanConverter());
			return result;
		}

		return input(SelectBooleanCheckbox.COMPONENT_TYPE, dataWidgetVar, binding, title, requiredMessage, disabled, formDisabled);
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull ColorPicker colourPicker(@Nullable String dataWidgetVar,
												@Nullable String binding,
												@Nullable String title,
												@Nullable String requiredMessage,
												@Nullable HorizontalAlignment textAlignment,
												@Nullable String disabled,
												@Nullable String formDisabled,
												@Nullable Integer pixelWidth) {
		ColorPicker result = (ColorPicker) input(ColorPicker.COMPONENT_TYPE,
													dataWidgetVar,
													binding,
													title,
													requiredMessage,
													disabled,
													formDisabled);
		// NB Use "style" for textAlignStyleAttributeName so we get the right padding for the colour picker button
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null, textAlignment, null, "2.5rem");
		return result;
	}

	private @Nonnull SelectOneMenu selectOneMenu(@Nullable String dataWidgetVar,
													@Nullable String binding,
													@Nullable String title,
													@Nullable String requiredMessage,
													@Nullable String disabled,
													@Nullable String formDisabled,
													@Nullable Integer pixelWidth) {
		SelectOneMenu result = (SelectOneMenu) input(SelectOneMenu.COMPONENT_TYPE,
														dataWidgetVar,
														binding,
														title,
														requiredMessage,
														disabled,
														formDisabled);
		// Do not default pixel width to 100% as it causes renderering issues on the drop button on the end.
		// The control sets its width by default based on the font metrics of the drop-down values.
		// Note: We can't set text alignment of a selectOneMenu easily through inline styling
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null);
		result.setFilter(true);
		result.setFilterMatchMode("contains");
		result.setFilterPlaceholder("Search");
		result.setConverter(new SelectItemsBeanConverter());
		return result;
	}

	private @Nonnull SelectOneRadio selectOneRadio(@Nullable String dataWidgetVar,
													@Nullable String binding,
													@Nullable String title,
													@Nullable String requiredMessage,
													@Nullable String disabled,
													@Nullable String formDisabled,
													boolean horizontal) {
		SelectOneRadio result = (SelectOneRadio) input(SelectOneRadio.COMPONENT_TYPE,
														dataWidgetVar,
														binding,
														title,
														requiredMessage,
														disabled,
														formDisabled);
		result.setConverter(new SelectItemsBeanConverter());
		if (horizontal) {
			 result.setLayout("lineDirection");
		}
		else {
			 result.setLayout("pageDirection");
		}
		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull AutoComplete lookupDescription(@Nullable String dataWidgetVar,
														@Nullable String binding,
														@Nullable String title,
														@Nullable String requiredMessage,
														@Nullable HorizontalAlignment textAlignment,
														@Nullable String disabled,
														@Nullable String formDisabled,
														@Nonnull String displayBinding,
														@Nullable QueryDefinition query,
														@Nonnull List<FilterParameter> filterParameters,
														@Nonnull List<Parameter> parameters,
														@Nullable Integer pixelWidth,
														boolean dontDisplay,
														@Nonnull Document owningDocument,
														@Nullable String modelName,
														@Nonnull List<LookupDescriptionColumn> dropDownColumns) {
		AutoComplete result = (AutoComplete) input(AutoComplete.COMPONENT_TYPE,
													dataWidgetVar,
													binding,
													title,
													requiredMessage,
													disabled,
													formDisabled);
		// Escaped here because the column can't escaped and sanitised in SkyveLazyDataModel,
		// otherwise it'll be copied into the autocomplete text field with escaped values.
		// We have to leave it to PF to escape in the drop down and unescape when putting into the input element.
		result.setEscape(true);
		result.setForceSelection(true);
		result.setDropdown(true);
		String variable = BindUtil.sanitiseBinding(binding) + "Row";
		result.setVar(variable);
		StringBuilder expression = new StringBuilder(32);
		// Sanitisation and escaping is done in the list model
		result.setValueExpression("itemLabel",
									createValueExpressionFromFragment(variable, false, displayBinding, true, null, String.class, false, Sanitisation.none));
		result.setValueExpression("itemValue",
									createValueExpressionFromFragment(null, false, variable, false, null, BeanMapAdapter.class, false, Sanitisation.none));
		result.setConverter(new AssociationAutoCompleteConverter());
		result.setScrollHeight(200);

		expression.setLength(0);
		expression.append("#{").append(managedBeanName).append(".lookup}");
		result.setCompleteMethod(ef.createMethodExpression(elc,
															expression.toString(),
															List.class,
															new Class[] {String.class}));

		Map<String, Object> attributes = result.getAttributes();
		if (modelName != null) {
			attributes.put("module", owningDocument.getOwningModuleName());
			attributes.put("document", owningDocument.getName());
			attributes.put("model", modelName);
		}
		else if (query != null) {
			attributes.put("module", query.getOwningModule().getName());
			attributes.put("query", query.getName());
		}
		attributes.put("display", displayBinding);
		attributes.put("filterParameters", filterParameters);
		attributes.put("parameters", parameters);

		if (! dropDownColumns.isEmpty()) {
			Customer customer = CORE.getCustomer();
			ListModel<Bean> model;
			if (modelName != null) {
				model = owningDocument.getListModel(customer, modelName, true);
			}
			else {
				if (query == null) { // a lookup description has a model or a query
					throw new IllegalStateException("A lookup description of " + binding + " has neither a model nor a query");
				}
				model = new DocumentQueryListModel<>((MetaDataQueryDefinition) query);
				model.postConstruct(customer, false);
			}
			addLookupDropDownColumns(result, dropDownColumns, model, customer);
		}

		// NB inputStyle attribute styles the text field
		setSizeAndTextAlignStyle(result,
									dontDisplay ? "display:none" : null,
									pixelWidth,
									null,
									null,
									null,
									null,
									// width cannot be set correctly on this component when laid out in a table
									null,
									textAlignment,
									"inputStyle",
									"0.5rem");

		return result;
	}

	/** 
	 * Adds projected lookup columns and records the fields eligible for typed searches. 
	 */
	@SuppressWarnings({"java:S3776", "java:S135"}) // complexity and multiple loop exits OK here
	protected void addLookupDropDownColumns(@Nonnull AutoComplete result,
												@Nonnull List<LookupDescriptionColumn> dropDownColumns,
												@Nonnull ListModel<Bean> model,
												@Nonnull Customer customer) {
		Document document = model.getDrivingDocument();
		if (document == null) {
			throw new IllegalStateException("List model " + model.getClass().getName() + " has no driving document");
		}
		Module module = customer.getModule(document.getOwningModuleName());
		List<String> filterFields = new ArrayList<>();
		for (MetaDataQueryColumn queryColumn : model.getColumns()) {
			if (! (queryColumn instanceof MetaDataQueryProjectedColumn projected) || ! projected.isProjected()) {
				continue;
			}
			String name = (queryColumn.getName() == null) ? queryColumn.getBinding() : queryColumn.getName();
			if (name == null) { // a query column has a name or a binding
				throw new IllegalStateException("A query column of list model " + model.getClass().getName() + " has no name or binding");
			}
			LookupDescriptionColumn dropDown = dropDownColumns.stream()
					.filter(c -> name.equals(c.getName())).findFirst().orElse(null);
			if (dropDown == null) {
				continue;
			}
			Column column = (Column) a.createComponent(Column.COMPONENT_TYPE);
			setId(column, null);
			putOutputTextFacetValueOrValueExpression(column, "header", model.determineColumnTitle(queryColumn), true);
			StringBuilder style = new StringBuilder();
			if (queryColumn.getPixelWidth() != null) {
				style.append("width:").append(queryColumn.getPixelWidth()).append("px;");
			}
			HorizontalAlignment alignment = queryColumn.getAlignment();
			if (alignment != null) {
				style.append("text-align:").append(alignment.toTextAlignmentString()).append(';');
			}
			column.setStyle(style.toString());
			FormatterName formatterName = projected.getFormatterName();
			String formatter = (formatterName == null) ? projected.getCustomFormatterName() : formatterName.name();
			String value = "#{" + result.getVar() + "['{" + name + ((formatter == null) ? "" : "|" + formatter) + "}']}";
			HtmlOutputText text = (HtmlOutputText) a.createComponent(HtmlOutputText.COMPONENT_TYPE);
			text.setValueExpression("value", ef.createValueExpression(elc, value, Object.class));
			// Lookup rows are sanitised, but not escaped, so their labels can populate the input.
			text.setEscape(queryColumn.isEscape());
			column.getChildren().add(text);
			result.getChildren().add(column);

			boolean filterable = Boolean.TRUE.equals(dropDown.getFilterable());
			String binding = queryColumn.getBinding();
			if ((dropDown.getFilterable() == null) && projected.isFilterable() && (binding != null)) {
				Attribute attribute = BindUtil.getMetaDataForBinding(customer, module, document, binding).getAttribute();
				if (attribute != null) {
					AttributeType type = attribute.getAttributeType();
					DomainType domain = attribute.getDomainType();
					filterable = (type != AttributeType.enumeration) && ((domain == DomainType.variant) ||
							((domain == null) && ((type == AttributeType.text) || (type == AttributeType.memo) ||
									(type == AttributeType.markup) || (type == AttributeType.colour))));
				}
			}
			if (filterable) {
				filterFields.add(name);
			}
		}
		result.getAttributes().put("filterFields", filterFields);
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected @Nonnull AutoComplete complete(@Nullable String dataWidgetVar,
												@Nullable String binding,
												@Nullable String title,
												@Nullable String requiredMessage,
												@Nullable HorizontalAlignment textAlignment,
												@Nullable String disabled,
												@Nullable Integer length,
												@Nullable String formDisabled,
												@Nonnull CompleteType complete,
												@Nullable KeyboardType keyboardType,
												@Nullable Integer pixelWidth) {
		AutoComplete result = (AutoComplete) input(AutoComplete.COMPONENT_TYPE,
													dataWidgetVar,
													binding,
													title,
													requiredMessage,
													disabled,
													formDisabled);
		// Escaped here because Skyve doesn't have an option to escape or sanitise complete values
		// We have to leave it to PF to escape and unescape.
		// Anyway, even if we could escape, it'll be copied into the autocomplete text field with the escaped values.
		result.setEscape(true);
		result.setForceSelection(complete == CompleteType.constrain);
		result.setDropdown(true);
		if (length != null) {
			result.setMaxlength(length.intValue());
		}
		result.setScrollHeight(200);

		StringBuilder expression = new StringBuilder(32);
		expression.append("#{").append(managedBeanName).append(".complete}");
		result.setCompleteMethod(ef.createMethodExpression(elc,
															expression.toString(),
															List.class,
															new Class[] {String.class}));

		Map<String, Object> attributes = result.getAttributes();
		attributes.put("binding", binding);
		attributes.put("complete", complete);

		if (keyboardType != null) {
			Map<String, Object> passThroughAttributes = result.getPassThroughAttributes();
			passThroughAttributes.put("inputmode", keyboardType.toString());
		}

		// NB width cannot be set correctly on this component when laid out in a table
		// NB inputStyle attribute styles the text field
		setSizeAndTextAlignStyle(result, null, pixelWidth, null, null, null, null, null, textAlignment, "inputStyle", "0.5rem");

		return result;
	}

	protected @Nonnull Button button(@Nullable String icon, @Nullable String styleClass, @Nullable String style) {
		Button result = (Button) a.createComponent(Button.COMPONENT_TYPE);
		if (icon != null) {
			result.setIcon(icon);
		}
		if (styleClass != null) {
			result.setStyleClass(styleClass);
		}
		if (style != null) {
			result.setStyle(style);
		}
		setId(result, null);

		return result;
	}

	// this has a customisable toolbar for rich and html skyve editors.
	private @Nonnull TextEditor editor(@Nullable String dataWidgetVar,
									@Nullable String binding,
									@Nullable String title,
									@Nullable String requiredMessage,
									@Nullable String disabled,
									@Nullable String formDisabled,
									@Nullable Sanitisation sanitise) {
		TextEditor result = (TextEditor) input(TextEditor.COMPONENT_TYPE, dataWidgetVar, binding, title, requiredMessage, disabled, formDisabled);
		if (sanitise == Sanitisation.none) {
			result.setSecure(false);
		}
		else {
			result.setSecure(true);
			if (sanitise == Sanitisation.text) {
				result.setAllowFormatting(false);
				result.setAllowBlocks(false);
				result.setAllowImages(false);
				result.setAllowLinks(false);
				result.setAllowStyles(false);
			}
			else {
				result.setAllowFormatting(true);
				if (sanitise != Sanitisation.simple) {
					result.setAllowBlocks(true);
					result.setAllowImages(true);
					result.setAllowLinks(true);
					if (sanitise != Sanitisation.basic) {
						result.setAllowStyles(true);
					}
				}
			}
		}
		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nonnull DataTable dataTable(@Nonnull String binding,
											@Nullable String dataWidgetVar,
											@Nullable String invisible,
											boolean clickToZoom,
											@Nullable String[] clickToZoomDisabledConditions,
											@Nullable String selectedIdBinding,
											@Nullable List<EventAction> selectedActions,
											boolean ordered,
											@Nullable String widgetId) {
		DataTable result = (DataTable) a.createComponent(DataTable.COMPONENT_TYPE);
		setId(result, widgetId);
		setInvisible(result, invisible, null);

		result.setVar(dataWidgetVar);
		result.setValueExpression("value", createValueExpressionFromFragment(binding, true, null, List.class, false, Sanitisation.none));

		if (selectedIdBinding != null) {
			addDataTableSelection(result, selectedIdBinding, selectedActions, binding, false);
		}
		else if (clickToZoom) {
			String id = result.getId();
			result.setWidgetVar(id);
			result.setSelectionMode("single");
			result.setValueExpression("rowKey",
										createValueExpressionFromFragment(dataWidgetVar,
																			false,
																			Bean.DOCUMENT_ID,
																			true,
																			null,
																			String.class,
																			false,
																			Sanitisation.text));
			AjaxBehavior ajax = (AjaxBehavior) a.createBehavior(AjaxBehavior.BEHAVIOR_ID);
			StringBuilder expression = new StringBuilder(64);
			expression.append("#{").append(managedBeanName).append('.');
			expression.append(ImplicitActionName.Navigate.name().toLowerCase()).append('}');
			MethodExpression me = ef.createMethodExpression(elc, expression.toString(), null, new Class[0]);
			ajax.addAjaxBehaviorListener(new AjaxBehaviorListenerImpl(me, me));
			ajax.setProcess(process);

			ValueExpression disabled = createOredValueExpressionFromConditions(clickToZoomDisabledConditions);
			if (disabled != null) {
				ajax.setValueExpression("disabled", disabled);
			}
			result.addClientBehavior("rowSelect", ajax);
		}
		if (ordered) {
            result.setDraggableRows(true);
            result.getAttributes().put(COLLECTION_BINDING_ATTRIBUTE_KEY, binding);

            final AjaxBehavior ajax = (AjaxBehavior) a.createBehavior(AjaxBehavior.BEHAVIOR_ID);
            final MethodExpression me = ef.createMethodExpression(elc, String.format("#{%s.onRowReorder}", managedBeanName), null, new Class[0]);
            ajax.addAjaxBehaviorListener(new AjaxBehaviorListenerImpl(me, me));
            // Re-render the table so each moved row's inputs take its new row index; otherwise the
            // next submit applies them by their old index and undoes the reorder.
            ajax.setUpdate("@this");
            result.addClientBehavior("rowReorder", ajax);

            final Column dragHandleColumn = (Column) a.createComponent(Column.COMPONENT_TYPE);
            setId(dragHandleColumn, null);
            dragHandleColumn.setWidth("10");
            dragHandleColumn.setResponsivePriority(1);

            final HtmlPanelGroup dragHandle = (HtmlPanelGroup) a.createComponent(HtmlPanelGroup.COMPONENT_TYPE);
			dragHandle.setStyleClass(Icons.FONT_ORDERED);
            dragHandleColumn.getChildren().add(dragHandle);

            result.getChildren().add(dragHandleColumn);
		}

		return result;
	}

	protected @Nonnull DataList dataList(@Nonnull String binding, @Nullable String dataWidgetVar, @Nullable String invisible, @Nullable String widgetId) {
		DataList result = (DataList) a.createComponent(DataList.COMPONENT_TYPE);
		setId(result, widgetId);
		setInvisible(result, invisible, null);

		result.setVar(dataWidgetVar);
		result.setValueExpression("value", createValueExpressionFromFragment(binding, true, null, List.class, false, Sanitisation.none));

		return result;
	}

	protected @Nonnull AccordionPanel accordionPanel(@Nullable String invisible, @Nullable String widgetId) {
		AccordionPanel result = (AccordionPanel) a.createComponent(AccordionPanel.COMPONENT_TYPE);
		setId(result, widgetId);
		setInvisible(result, invisible, null);
		return result;
	}

	/**
	 * Creates a PrimeFaces table column with metadata title output in a header facet.
	 *
	 * <p>Side effects: creates and IDs a column, optionally attaches a header-facet
	 * output component, applies sort/style settings, and increments no external
	 * counters. Empty renderer-owned headers remain shortcut header text. For
	 * metadata titles, {@code null} and {@code Boolean.TRUE} escape at the facet
	 * boundary; only {@code Boolean.FALSE} allows trusted markup.
	 *
	 * @param dataWidgetVar row variable used by sort expressions
	 * @param sortBinding optional sort binding
	 * @param title raw resolved column title; may be {@code null}
	 * @param escapeTitle {@code true} to escape at the component boundary;
	 *        {@code false} to allow trusted title markup
	 * @param alignment optional text alignment
	 * @param noWrap whether cell text should avoid wrapping
	 * @param pixelWidth optional fixed width in pixels
	 * @return configured column; never {@code null}
	 */
	private @Nonnull Column column(@Nullable String dataWidgetVar,
									@Nullable String sortBinding,
									@Nullable String title,
									boolean escapeTitle,
									@Nullable HorizontalAlignment alignment,
									boolean noWrap,
									@Nullable Integer pixelWidth) {
		Column result = (Column) a.createComponent(Column.COMPONENT_TYPE);
		setId(result, null);

		if ("".equals(title)) {
			result.setHeaderText("");
		}
		else {
			putOutputTextFacetValueOrValueExpression(result, "header", title, escapeTitle);
		}
		if (sortBinding != null) {
			result.setValueExpression("sortBy",
										// NB no need to sanitise and escape here as the SkyveLazyDataModel does this to the underlying data
										createValueExpressionFromFragment(dataWidgetVar, true, sortBinding, true, null, Object.class, false, Sanitisation.none));
		}

		StringBuilder style = new StringBuilder(64);
		if (pixelWidth != null) {
			style.append("width:").append(pixelWidth).append("px;");
		}
		if (noWrap) {
			style.append("white-space:nowrap;");
		}

		if (alignment != null) {
			style.append("text-align:").append(alignment.toTextAlignmentString()).append(" !important;");
		}

		if (! style.isEmpty()) {
			result.setStyle(style.toString());
		}

		return result;
	}

	private @Nonnull UISelectItems selectItems(@Nullable String moduleName,
												@Nullable String documentName,
												@Nullable String dataWidgetVar,
												@Nullable String binding,
												boolean includeEmptyItems) {
		UISelectItems result = (UISelectItems) a.createComponent(UISelectItems.COMPONENT_TYPE);
		setId(result, null);
		String expression = null;
		ValueExpression valueExpression = null;
		if ((moduleName != null) && (documentName != null)) { // module and document, use FacesView.getSelectItems()
			expression = String.format("getSelectItems('%s','%s','%s',%s)",
										moduleName,
										documentName,
										binding,
										String.valueOf(includeEmptyItems));
			valueExpression = createValueExpressionFromFragment(managedBeanName, false, expression, false, null, List.class, false, Sanitisation.none);
		}
		else { // use the FacesView.currentBean.getSelectItems()
			expression = String.format("getSelectItems('%s',%s)", binding, String.valueOf(includeEmptyItems));
			if (dataWidgetVar != null) {
				valueExpression = createValueExpressionFromFragment(dataWidgetVar, true, expression, false, null, List.class, false, Sanitisation.none);
			}
			else {
				valueExpression = createValueExpressionFromFragment(expression, false, null, List.class, false, Sanitisation.none);
			}
		}
		result.setValueExpression("value", valueExpression);

		return result;
	}

	private @Nonnull UIInput input(@Nonnull String componentType,
									@Nullable String dataWidgetVar,
									@Nullable String binding,
									@Nullable String title,
									@Nullable String requiredMessage,
									@Nullable String disabled,
									@Nullable String formDisabled) {
		boolean required = (requiredMessage != null);
		UIInput result = (UIInput) a.createComponent(componentType);
		setId(result, null);
		if (binding != null) { // data table filter components don't set a binding
			if (dataWidgetVar != null) {
				result.setValueExpression("value",
											createValueExpressionFromFragment(dataWidgetVar, true, binding, true, null, Object.class, false, Sanitisation.none));
			}
			else {
				result.setValueExpression("value", createValueExpressionFromFragment(binding, true, null, Object.class, false, Sanitisation.none));
			}
		}
		if (title != null) {
			String escapedTitle = sanitiseFacesText(title);
			result.setValueExpression("title",
										ef.createValueExpression(elc, required ? escapedTitle + " *" : escapedTitle, String.class));
		}

		// Cannot utilise the faces required attributes as some requests need to ignore required-ness.
		// eg - triggered actions on widget events.
		// Setting required attribute to an expression worked server-side but the client-side message integration didn't.
		// So we use the requiredMessage to perform the check ourselves based on clientValidation attribute
		if (required) {
			result.setRequiredMessage(requiredMessage);
		}
		setDisabled(result, disabled, formDisabled);
		return result;
	}

	/**
	 * Assigns raw metadata text and its escape decision to a PrimeFaces command
	 * button.
	 *
	 * <p>Side effects: mutates {@code button} by assigning the value and escape flag.
	 * the resolved escape decision controls the PrimeFaces renderer boundary.
	 *
	 * @param button command button receiving visible text; must not be {@code null}
	 * @param text raw metadata text and resolved escape decision; may be {@code null}
	 */
	private static void setCommandButtonText(@Nonnull CommandButton button, @Nullable EscapableText text) {
		button.setValue((text == null) ? null : text.getValue());
		button.setEscape((text == null) || text.shouldEscape());
	}

	/**
	 * Adds raw metadata text to a command link through a child output component.
	 *
	 * <p>Side effects: mutates {@code link.getChildren()} when {@code text} has a
	 * value. The resolved escape decision controls the child output-text boundary.
	 *
	 * <p>The text's span has PrimeFaces' {@code ui-c} class, as a PrimeFaces button's
	 * text has. A data table selects (and a data grid zooms into) a row clicked on any
	 * {@code span:not(.ui-c)}, so without it a click on a row's link would also select
	 * the row, instead of only running the link's action.
	 *
	 * @param link command link receiving visible child text; must not be {@code null}
	 * @param text raw metadata text and resolved escape decision; may be {@code null}
	 */
	private void addCommandLinkText(@Nonnull CommandLink link, @Nullable EscapableText text) {
		if ((text != null) && (text.getValue() != null)) {
			HtmlOutputText linkText = outputText(text);
			linkText.setStyleClass("ui-c");
			link.getChildren().add(linkText);
		}
	}

	/**
	 * Adds a PrimeFaces confirmation behaviour carrying raw text and the metadata
	 * escape decision.
	 *
	 * <p>Side effects: mutates {@code component} by adding a {@code click}
	 * confirmation behaviour when a message is present. The resolved escape
	 * decision controls the PrimeFaces confirm boundary.
	 *
	 * @param component component receiving the behaviour; must not be {@code null}
	 * @param confirmationText raw confirmation text and resolved escape decision; may be {@code null}
	 */
	private void setConfirmation(@Nonnull UIComponentBase component, @Nullable EscapableText confirmationText) {
		addConfirmBehavior(component, confirmationText);
	}

	protected void setValueOrValueExpression(@Nullable String value, @Nonnull Consumer<String> valueSetter, @Nonnull String valueExpressionName, @Nonnull UIComponent component) {
		setValueOrValueExpression(value, false, valueSetter, valueExpressionName, component);
	}

	/**
	 * Adds an output-text facet for static metadata text or an expression-backed
	 * metadata fragment.
	 *
	 * <p>Side effects: creates and IDs an {@code h:outputText} component and mutates
	 * {@code component.getFacets()} when {@code value} is present. Expression-backed
	 * values are resolved raw. The resolved escape decision controls the output-text
	 * boundary.
	 *
	 * @param component component receiving the facet; must not be {@code null}
	 * @param facetName facet key to add or replace; must not be {@code null}
	 * @param value static text or binding fragment; may be {@code null}
	 * @param escape {@code true} to escape at the component boundary; {@code false}
	 *        to allow trusted markup
	 * @return the added output-text facet, or {@code null} when no text value is present
	 */
	protected @Nullable HtmlOutputText putOutputTextFacetValueOrValueExpression(@Nonnull UIComponent component, @Nonnull String facetName, @Nullable String value, boolean escape) {
		if (value == null) {
			return null;
		}

		boolean expressionBacked = value.indexOf('{') > -1;
		HtmlOutputText result = outputText(EscapableText.of(expressionBacked ? null : value, escape));
		if (expressionBacked) {
			String sanitisedBinding = (value.indexOf('\'') >= 0) ? value.replace("'", "\\'") : value;
			result.setValueExpression("value", createValueExpressionFromFragment(sanitisedBinding,
																					true,
																					null,
																					String.class,
																					false,
																					Sanitisation.none));
		}
		component.getFacets().put(facetName, result);
		return result;
	}

	/**
	 * Returns a caption with renderer-owned fallback text when metadata omits a
	 * list-membership caption.
	 *
	 * @param caption raw metadata caption and resolved escape decision; may be {@code null}
	 * @param fallback renderer-owned caption text used when the metadata value is {@code null}
	 * @return caption text and escape decision; never {@code null}
	 */
	private static @Nonnull EscapableText defaultedCaption(@Nullable EscapableText caption, @Nonnull String fallback) {
		if ((caption == null) || (caption.getValue() == null)) {
			return EscapableText.of(fallback, true);
		}
		return caption;
	}

	/**
	 * Assigns static text or a binding expression to a component property after
	 * applying metadata-controlled escaping.
	 *
	 * @param value resolved text or binding fragment
	 * @param escape {@code true} to escape at the component boundary; {@code false}
	 *        to allow trusted markup
	 * @param valueSetter setter for static values
	 * @param valueExpressionName component property name for expression values
	 * @param component component receiving expression values
	 */
	protected void setValueOrValueExpression(@Nullable String value, boolean escape, @Nonnull Consumer<String> valueSetter, @Nonnull String valueExpressionName, @Nonnull UIComponent component) {
		if (value != null && value.indexOf('{') > -1) {
			final String sanitisedBinding = ((value.indexOf('\'') >= 0) ? value.replace("'", "\\'") : value);
			final ValueExpression ve = createValueExpressionFromFragment(sanitisedBinding,
																			true,
																			null,
																			String.class,
																			escape,
																			Sanitisation.text);
			component.setValueExpression(valueExpressionName, ve);
		} else if (value != null) {
			valueSetter.accept(escapeFacesText(value, escape));
		}
	}
}
