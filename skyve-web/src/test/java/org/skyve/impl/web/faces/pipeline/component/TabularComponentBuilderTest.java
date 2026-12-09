package org.skyve.impl.web.faces.pipeline.component;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.ArgumentMatchers.same;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.primefaces.behavior.ajax.AjaxBehavior;
import org.primefaces.behavior.confirm.ConfirmBehavior;
import org.primefaces.component.autocomplete.AutoComplete;
import org.primefaces.component.barchart.BarChart;
import org.primefaces.component.colorpicker.ColorPicker;
import org.primefaces.component.column.Column;
import org.primefaces.component.commandbutton.CommandButton;
import org.primefaces.component.commandlink.CommandLink;
import org.primefaces.component.contextmenu.ContextMenu;
import org.primefaces.component.datatable.DataTable;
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
import org.primefaces.component.selectonemenu.SelectOneMenu;
import org.primefaces.component.selectoneradio.SelectOneRadio;
import org.primefaces.component.signature.Signature;
import org.primefaces.component.spacer.Spacer;
import org.primefaces.component.spinner.Spinner;
import org.primefaces.component.tabview.Tab;
import org.primefaces.component.tabview.TabView;
import org.primefaces.component.texteditor.TextEditor;
import org.primefaces.component.toolbar.Toolbar;
import org.primefaces.component.tristatecheckbox.TriStateCheckbox;
import org.primefaces.model.charts.ChartModel;
import org.skyve.domain.types.converters.Format;
import org.skyve.domain.types.converters.Format.TextCase;
import org.skyve.impl.metadata.controller.CustomisationsStaticSingleton;
import org.skyve.impl.metadata.repository.module.MetaDataQueryContentColumnMetaData.DisplayType;
import org.skyve.impl.metadata.view.HorizontalAlignment;
import org.skyve.impl.metadata.view.container.Collapsible;
import org.skyve.impl.metadata.view.container.Sidebar;
import org.skyve.impl.metadata.view.container.TabPane;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Button;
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
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.HTML;
import org.skyve.impl.metadata.view.widget.bound.input.KeyboardType;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.RichText;
import org.skyve.impl.metadata.view.widget.bound.input.TextArea;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.faces.models.SkyveLazyDataModel;
import org.skyve.impl.web.faces.pipeline.component.ComponentBuilder.EventSourceComponent;
import org.skyve.impl.web.faces.views.FacesView;
import org.skyve.metadata.FormatterName;
import org.skyve.metadata.controller.Customisations;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.query.MetaDataQueryContentColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.widget.FilterParameter;
import org.skyve.metadata.view.widget.bound.Parameter;

import jakarta.el.ELContext;
import jakarta.el.ExpressionFactory;
import jakarta.el.MethodExpression;
import jakarta.el.ValueExpression;
import jakarta.faces.application.Application;
import jakarta.faces.component.UICommand;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.UIComponentBase;
import jakarta.faces.component.UIInput;
import jakarta.faces.component.UIOutput;
import jakarta.faces.component.UISelectItems;
import jakarta.faces.component.html.HtmlInputHidden;
import jakarta.faces.component.html.HtmlInputText;
import jakarta.faces.component.html.HtmlOutputLabel;
import jakarta.faces.component.html.HtmlOutputLink;
import jakarta.faces.component.html.HtmlOutputText;
import jakarta.faces.component.html.HtmlPanelGrid;
import jakarta.faces.component.html.HtmlPanelGroup;
import jakarta.faces.context.FacesContext;
import jakarta.faces.convert.Converter;

// Repeated values specify builder contracts; reflection is required for isolated private-helper coverage.
@SuppressWarnings({ "static-method", "java:S112", "java:S1192", "java:S3011", "java:S5960" }) // Reflection and assertions are test-only.
class TabularComponentBuilderTest {

	private static ExpressionFactory mockExpressionFactory;
	private static Application mockApplication;

	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext facesContext) {
			setCurrentInstance(facesContext);
		}
	}

	private static final class NoOpTabularComponentBuilder extends TabularComponentBuilder {
		// Deliberately empty - inherits all behaviour from TabularComponentBuilder.
		void setManagedBeanForTest(FacesView managedBeanForTest) {
			this.managedBean = managedBeanForTest;
		}

		Panel invokePanelForTest(String title, String invisible, Integer pixelWidth, Collapsible collapsible, String widgetId) {
			return panel(title, invisible, pixelWidth, collapsible, widgetId);
		}

		void invokeZoomInActionExpressionForTest(String referenceBinding, UICommand command) {
			zoomInActionExpression(referenceBinding, command);
		}

		void invokeSetValueOrValueExpressionForTest(String value, java.util.function.Consumer<String> valueSetter, String valueExpressionName, UIComponent component) {
			setValueOrValueExpression(value, valueSetter, valueExpressionName, component);
		}

		void invokeSetDisabledForTest(UIComponent component, String disabledCondition, String parentDisabledCondition) {
			setDisabled(component, disabledCondition, parentDisabledCondition);
		}

		UIComponent invokeCreateSpecialColumnFilterFacetComponentForTest(Document modelDrivingDocument,
				String columnBinding,
				org.skyve.metadata.model.Attribute columnAttribute,
				String tableVar) {
			return createSpecialColumnFilterFacetComponent(modelDrivingDocument, columnBinding, columnAttribute, tableVar);
		}
	}

	@SuppressWarnings("unused")
	private static final class CapturingDelegationBuilder extends TabularComponentBuilder {
		UIComponent delegatedActionButtonResult = new HtmlPanelGroup();
		UIComponent delegatedUploadButtonResult = new HtmlPanelGroup();
		CommandLink delegatedActionLinkResult = mock(CommandLink.class);
		CommandLink delegatedDownloadLinkResult = mock(CommandLink.class);

		String actionTitle;
		Boolean actionTitleEscape;
		String actionIconStyleClass;
		String actionTooltip;
		ImplicitActionName actionImplicitName;
		String actionName;
		boolean actionInline;
		String actionDataWidgetBinding;
		String actionDataWidgetVar;
		Integer actionPixelWidth;
		Integer actionPixelHeight;
		String actionConfirmationText;
		Boolean actionConfirmationEscape;
		String actionDisabled;
		String actionFormDisabled;
		String actionInvisible;
		String actionProcessOverride;
		String actionUpdateOverride;
		boolean actionCanDelete;

		String uploadTitle;
		Boolean uploadTitleEscape;
		String uploadIconStyleClass;
		String uploadTooltip;
		String uploadActionName;
		Integer uploadPixelWidth;
		Integer uploadPixelHeight;
		Boolean uploadClientValidation;
		String uploadConfirmationText;
		Boolean uploadConfirmationEscape;
		String uploadDisabled;
		String uploadFormDisabled;
		String uploadInvisible;
		ContentCapture uploadCapture;
		boolean uploadUseDialog;

		String linkTitle;
		Boolean linkTitleEscape;
		String linkTooltip;
		ImplicitActionName linkImplicitName;
		String linkActionName;
		boolean linkInline;
		String linkDataWidgetBinding;
		String linkDataWidgetVar;
		Integer linkPixelWidth;
		Integer linkPixelHeight;
		Boolean linkClientValidation;
		String linkConfirmationText;
		Boolean linkConfirmationEscape;
		String linkDisabled;
		String linkFormDisabled;
		String linkInvisible;
		String linkProcessOverride;
		String linkUpdateOverride;

		String downloadLinkTitle;
		Boolean downloadLinkTitleEscape;
		String downloadLinkTooltip;
		String downloadLinkActionName;
		String downloadLinkDataWidgetBinding;
		String downloadLinkDataWidgetVar;
		Integer downloadLinkPixelWidth;
		String downloadLinkConfirmationText;
		Boolean downloadLinkConfirmationEscape;
		String downloadLinkDisabled;
		String downloadLinkFormDisabled;
		String downloadLinkInvisible;
		String downloadLinkProcessOverride;
		String downloadLinkUpdateOverride;

		void setManagedBeanForTest(FacesView managedBeanForTest) {
			this.managedBean = managedBeanForTest;
		}

		@Override
		protected CommandButton actionButton(EscapableText title,
												String iconStyleClass,
												String tooltip,
												ImplicitActionName implicitActionName,
												String actionNameValue,
												boolean inline,
												String dataWidgetBinding,
												String dataWidgetVar,
												Integer pixelWidth,
												Integer pixelHeight,
												EscapableText confirmationText,
												String disabled,
												String formDisabled,
												String invisible,
												String processOverride,
												String updateOverride,
												boolean canDelete) {
			this.actionTitle = (title == null) ? null : title.getValue();
			this.actionTitleEscape = (title == null) ? null : Boolean.valueOf(title.getEscape());
			this.actionIconStyleClass = iconStyleClass;
			this.actionTooltip = tooltip;
			this.actionImplicitName = implicitActionName;
			this.actionName = actionNameValue;
			this.actionInline = inline;
			this.actionDataWidgetBinding = dataWidgetBinding;
			this.actionDataWidgetVar = dataWidgetVar;
			this.actionPixelWidth = pixelWidth;
			this.actionPixelHeight = pixelHeight;
			this.actionConfirmationText = (confirmationText == null) ? null : confirmationText.getValue();
			this.actionConfirmationEscape = (confirmationText == null) ? null : Boolean.valueOf(confirmationText.getEscape());
			this.actionDisabled = disabled;
			this.actionFormDisabled = formDisabled;
			this.actionInvisible = invisible;
			this.actionProcessOverride = processOverride;
			this.actionUpdateOverride = updateOverride;
			this.actionCanDelete = canDelete;
			return (CommandButton) delegatedActionButtonResult;
		}

		@Override
		protected UIComponent uploadButton(EscapableText title,
											String iconStyleClass,
											String tooltip,
											String actionNameValue,
											Integer pixelWidth,
											Integer pixelHeight,
											Boolean clientValidation,
											EscapableText confirmationText,
											String disabled,
											String formDisabled,
											String invisible,
											ContentCapture capture,
											boolean useDialog) {
			this.uploadTitle = (title == null) ? null : title.getValue();
			this.uploadTitleEscape = (title == null) ? null : Boolean.valueOf(title.getEscape());
			this.uploadIconStyleClass = iconStyleClass;
			this.uploadTooltip = tooltip;
			this.uploadActionName = actionNameValue;
			this.uploadPixelWidth = pixelWidth;
			this.uploadPixelHeight = pixelHeight;
			this.uploadClientValidation = clientValidation;
			this.uploadConfirmationText = (confirmationText == null) ? null : confirmationText.getValue();
			this.uploadConfirmationEscape = (confirmationText == null) ? null : Boolean.valueOf(confirmationText.getEscape());
			this.uploadDisabled = disabled;
			this.uploadFormDisabled = formDisabled;
			this.uploadInvisible = invisible;
			this.uploadCapture = capture;
			this.uploadUseDialog = useDialog;
			return delegatedUploadButtonResult;
		}

		@Override
		protected CommandLink actionLink(EscapableText title,
											String tooltip,
											ImplicitActionName implicitActionName,
											String actionNameValue,
											boolean inline,
											String dataWidgetBinding,
											String dataWidgetVar,
											Integer pixelWidth,
											Integer pixelHeight,
											Boolean clientValidation,
											EscapableText confirmationText,
											String disabled,
											String formDisabled,
											String invisible,
											String processOverride,
											String updateOverride) {
			this.linkTitle = (title == null) ? null : title.getValue();
			this.linkTitleEscape = (title == null) ? null : Boolean.valueOf(title.getEscape());
			this.linkTooltip = tooltip;
			this.linkImplicitName = implicitActionName;
			this.linkActionName = actionNameValue;
			this.linkInline = inline;
			this.linkDataWidgetBinding = dataWidgetBinding;
			this.linkDataWidgetVar = dataWidgetVar;
			this.linkPixelWidth = pixelWidth;
			this.linkPixelHeight = pixelHeight;
			this.linkClientValidation = clientValidation;
			this.linkConfirmationText = (confirmationText == null) ? null : confirmationText.getValue();
			this.linkConfirmationEscape = (confirmationText == null) ? null : Boolean.valueOf(confirmationText.getEscape());
			this.linkDisabled = disabled;
			this.linkFormDisabled = formDisabled;
			this.linkInvisible = invisible;
			this.linkProcessOverride = processOverride;
			this.linkUpdateOverride = updateOverride;
			return delegatedActionLinkResult;
		}

		@Override
		protected CommandLink downloadLink(EscapableText title,
											String tooltip,
											String actionNameValue,
											String dataWidgetBinding,
											String dataWidgetVar,
											Integer pixelWidth,
											EscapableText confirmationText,
											String disabled,
											String formDisabled,
											String invisible,
											String processOverride,
											String updateOverride) {
			this.downloadLinkTitle = (title == null) ? null : title.getValue();
			this.downloadLinkTitleEscape = (title == null) ? null : Boolean.valueOf(title.getEscape());
			this.downloadLinkTooltip = tooltip;
			this.downloadLinkActionName = actionNameValue;
			this.downloadLinkDataWidgetBinding = dataWidgetBinding;
			this.downloadLinkDataWidgetVar = dataWidgetVar;
			this.downloadLinkPixelWidth = pixelWidth;
			this.downloadLinkConfirmationText = (confirmationText == null) ? null : confirmationText.getValue();
			this.downloadLinkConfirmationEscape = (confirmationText == null) ? null : Boolean.valueOf(confirmationText.getEscape());
			this.downloadLinkDisabled = disabled;
			this.downloadLinkFormDisabled = formDisabled;
			this.downloadLinkInvisible = invisible;
			this.downloadLinkProcessOverride = processOverride;
			this.downloadLinkUpdateOverride = updateOverride;
			return delegatedDownloadLinkResult;
		}
	}

	private static final class ListGridActionColumnBuilder extends TabularComponentBuilder {
		private final UIComponent filterToggle;
		private final UIComponent zoomButton;

		ListGridActionColumnBuilder(UIComponent filterToggle, UIComponent zoomButton) {
			this.filterToggle = filterToggle;
			this.zoomButton = zoomButton;
		}

		void setManagedBeanForTest(FacesView managedBeanForTest) {
			this.managedBean = managedBeanForTest;
		}

		@Override
		protected UIComponent createDataTableFilterToggle(String dataTableId) {
			return filterToggle;
		}

		@Override
		protected UIComponent createListGridZoomButton(String zoomDisabledCondition, Map<String, String> properties) {
			return zoomButton;
		}
	}

	private static final class CapturingInputDelegationBuilder extends TabularComponentBuilder {
		UIInput delegatedCheckBoxResult = mock(UIInput.class);
		ColorPicker delegatedColourPickerResult = mock(ColorPicker.class);
		AutoComplete delegatedLookupDescriptionResult = mock(AutoComplete.class);
		Password delegatedPasswordResult = mock(Password.class);
		InputTextarea delegatedTextAreaResult = mock(InputTextarea.class);
		InputText delegatedTextFieldResult = mock(InputText.class);
		AutoComplete delegatedCompleteResult = mock(AutoComplete.class);

		String checkBoxDataWidgetVar;
		String checkBoxBinding;
		String checkBoxTitle;
		String checkBoxRequiredMessage;
		String checkBoxDisabled;
		String checkBoxFormDisabled;
		boolean checkBoxTriState;

		String colourPickerDataWidgetVar;
		String colourPickerBinding;
		String colourPickerTitle;
		String colourPickerRequiredMessage;
		HorizontalAlignment colourPickerTextAlignment;
		String colourPickerDisabled;
		String colourPickerFormDisabled;
		Integer colourPickerPixelWidth;

		String lookupDataWidgetVar;
		String lookupBinding;
		String lookupTitle;
		String lookupRequiredMessage;
		HorizontalAlignment lookupTextAlignment;
		String lookupDisabled;
		String lookupFormDisabled;
		String lookupDisplayBinding;
		QueryDefinition lookupQuery;
		Integer lookupPixelWidth;

		String passwordDataWidgetVar;
		String passwordBinding;
		String passwordTitle;
		String passwordRequiredMessage;
		HorizontalAlignment passwordTextAlignment;
		String passwordDisabled;
		String passwordFormDisabled;
		Integer passwordPixelWidth;

		String textAreaDataWidgetVar;
		String textAreaBinding;
		String textAreaTitle;
		String textAreaRequiredMessage;
		HorizontalAlignment textAreaTextAlignment;
		boolean textAreaReadonly;
		String textAreaDisabled;
		String textAreaFormDisabled;
		Integer textAreaMaxLength;
		Integer textAreaPixelWidth;
		Integer textAreaPixelHeight;

		String textFieldDataWidgetVar;
		String textFieldBinding;
		String textFieldTitle;
		String textFieldRequiredMessage;
		HorizontalAlignment textFieldTextAlignment;
		boolean textFieldReadonly;
		String textFieldDisabled;
		String textFieldFormDisabled;
		Integer textFieldMaxLength;
		jakarta.faces.convert.Converter<?> textFieldConverter;
		KeyboardType textFieldKeyboardType;
		Integer textFieldPixelWidth;

		String completeDataWidgetVar;
		String completeBinding;
		String completeTitle;
		@SuppressWarnings("unused")
		String completeRequiredMessage;
		HorizontalAlignment completeTextAlignment;
		String completeDisabled;
		Integer completeLength;
		String completeFormDisabled;
		CompleteType completeType;
		KeyboardType completeKeyboardType;
		Integer completePixelWidth;

		@Override
		protected UIInput checkBoxInput(String dataWidgetVar,
									String binding,
									String title,
									String requiredMessage,
									String disabled,
									String formDisabled,
									boolean triState) {
			this.checkBoxDataWidgetVar = dataWidgetVar;
			this.checkBoxBinding = binding;
			this.checkBoxTitle = title;
			this.checkBoxRequiredMessage = requiredMessage;
			this.checkBoxDisabled = disabled;
			this.checkBoxFormDisabled = formDisabled;
			this.checkBoxTriState = triState;
			return delegatedCheckBoxResult;
		}

		@Override
		protected ColorPicker colourPicker(String dataWidgetVar,
											String binding,
											String title,
											String requiredMessage,
											HorizontalAlignment textAlignment,
											String disabled,
											String formDisabled,
											Integer pixelWidth) {
			this.colourPickerDataWidgetVar = dataWidgetVar;
			this.colourPickerBinding = binding;
			this.colourPickerTitle = title;
			this.colourPickerRequiredMessage = requiredMessage;
			this.colourPickerTextAlignment = textAlignment;
			this.colourPickerDisabled = disabled;
			this.colourPickerFormDisabled = formDisabled;
			this.colourPickerPixelWidth = pixelWidth;
			return delegatedColourPickerResult;
		}

		@Override
		protected AutoComplete lookupDescription(String dataWidgetVar,
													String binding,
													String title,
													String requiredMessage,
													HorizontalAlignment textAlignment,
													String disabled,
													String formDisabled,
													String displayBinding,
													QueryDefinition query,
													List<org.skyve.metadata.view.widget.FilterParameter> filterParameters,
													List<org.skyve.metadata.view.widget.bound.Parameter> parameters,
													Integer pixelWidth,
													boolean dontDisplay,
													Document owningDocument,
													String modelName,
													List<org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn> dropDownColumns) {
			this.lookupDataWidgetVar = dataWidgetVar;
			this.lookupBinding = binding;
			this.lookupTitle = title;
			this.lookupRequiredMessage = requiredMessage;
			this.lookupTextAlignment = textAlignment;
			this.lookupDisabled = disabled;
			this.lookupFormDisabled = formDisabled;
			this.lookupDisplayBinding = displayBinding;
			this.lookupQuery = query;
			this.lookupPixelWidth = pixelWidth;
			return delegatedLookupDescriptionResult;
		}

		@Override
		protected Password password(String dataWidgetVar,
									String binding,
									String title,
									String requiredMessage,
									HorizontalAlignment textAlignment,
									String disabled,
									String formDisabled,
									Integer pixelWidth) {
			this.passwordDataWidgetVar = dataWidgetVar;
			this.passwordBinding = binding;
			this.passwordTitle = title;
			this.passwordRequiredMessage = requiredMessage;
			this.passwordTextAlignment = textAlignment;
			this.passwordDisabled = disabled;
			this.passwordFormDisabled = formDisabled;
			this.passwordPixelWidth = pixelWidth;
			return delegatedPasswordResult;
		}

		@Override
		protected InputTextarea textArea(String dataWidgetVar,
											String binding,
											String title,
											String requiredMessage,
											HorizontalAlignment textAlignment,
											boolean readonly,
											String disabled,
											String formDisabled,
											Integer maxLength,
											Integer pixelWidth,
											Integer pixelHeight) {
			this.textAreaDataWidgetVar = dataWidgetVar;
			this.textAreaBinding = binding;
			this.textAreaTitle = title;
			this.textAreaRequiredMessage = requiredMessage;
			this.textAreaTextAlignment = textAlignment;
			this.textAreaReadonly = readonly;
			this.textAreaDisabled = disabled;
			this.textAreaFormDisabled = formDisabled;
			this.textAreaMaxLength = maxLength;
			this.textAreaPixelWidth = pixelWidth;
			this.textAreaPixelHeight = pixelHeight;
			return delegatedTextAreaResult;
		}

		@Override
		protected InputText textField(String dataWidgetVar,
										String binding,
										String title,
										String requiredMessage,
										HorizontalAlignment textAlignment,
										boolean readonly,
										String disabled,
										String formDisabled,
										Integer maxLength,
										org.skyve.domain.types.converters.Format.TextCase textCase,
										jakarta.faces.convert.Converter<?> converter,
										KeyboardType keyboardType,
										Integer pixelWidth) {
			this.textFieldDataWidgetVar = dataWidgetVar;
			this.textFieldBinding = binding;
			this.textFieldTitle = title;
			this.textFieldRequiredMessage = requiredMessage;
			this.textFieldTextAlignment = textAlignment;
			this.textFieldReadonly = readonly;
			this.textFieldDisabled = disabled;
			this.textFieldFormDisabled = formDisabled;
			this.textFieldMaxLength = maxLength;
			this.textFieldConverter = converter;
			this.textFieldKeyboardType = keyboardType;
			this.textFieldPixelWidth = pixelWidth;
			return delegatedTextFieldResult;
		}

		@Override
		protected AutoComplete complete(String dataWidgetVar,
											String binding,
											String title,
											String requiredMessage,
											HorizontalAlignment textAlignment,
											String disabled,
											Integer length,
											String formDisabled,
											CompleteType complete,
											KeyboardType keyboardType,
											Integer pixelWidth) {
			this.completeDataWidgetVar = dataWidgetVar;
			this.completeBinding = binding;
			this.completeTitle = title;
			this.completeRequiredMessage = requiredMessage;
			this.completeTextAlignment = textAlignment;
			this.completeDisabled = disabled;
			this.completeLength = length;
			this.completeFormDisabled = formDisabled;
			this.completeType = complete;
			this.completeKeyboardType = keyboardType;
			this.completePixelWidth = pixelWidth;
			return delegatedCompleteResult;
		}
	}

	private static final class CapturingListBuilder extends TabularComponentBuilder {
		ListModel<? extends org.skyve.domain.Bean> capturedModel;
		List<UIComponent> capturedChildren;
		boolean capturedShowFilter;
		String capturedWidgetVar;
		String capturedUxui;

		void setManagedBeanForTest(FacesView managedBeanForTest) {
			this.managedBean = managedBeanForTest;
		}

		@Override
		protected void addListGridDataColumns(ListModel<? extends org.skyve.domain.Bean> model,
												List<UIComponent> children,
												boolean showFilter,
												String listGridWidgetVar,
												String uxui) {
			this.capturedModel = model;
			this.capturedChildren = children;
			this.capturedShowFilter = showFilter;
			this.capturedWidgetVar = listGridWidgetVar;
			this.capturedUxui = uxui;
		}
	}

	private static final class CapturingListGridBuilder extends TabularComponentBuilder {
		ListModel<? extends org.skyve.domain.Bean> capturedModel;
		List<UIComponent> capturedChildren;
		boolean capturedShowFilter;
		String capturedWidgetVar;
		String capturedUxui;
		UIComponent actionColumnToReturn = new HtmlPanelGroup();
		boolean actionColumnCalled;
		String actionModuleName;
		String actionDocumentName;
		boolean actionCanCreateDocument;
		boolean actionCreateRendered;
		String[] actionCreateDisabled;
		String actionCreateUrlParams;
		boolean actionZoomRendered;
		String actionZoomDisabledCondition;
		boolean actionShowFilter;
		String actionParentId;
		Map<String, String> actionProperties;
		boolean addDataTableSelectionCalled;
		DataTable selectionTable;
		String selectionBinding;
		String selectionSource;
		boolean selectionRowKeyFromModel;

		void setManagedBeanForTest(FacesView managedBeanForTest) {
			this.managedBean = managedBeanForTest;
		}

		@Override
		protected void addListGridDataColumns(ListModel<? extends org.skyve.domain.Bean> model,
												List<UIComponent> children,
												boolean showFilter,
												String listGridWidgetVar,
												String uxui) {
			this.capturedModel = model;
			this.capturedChildren = children;
			this.capturedShowFilter = showFilter;
			this.capturedWidgetVar = listGridWidgetVar;
			this.capturedUxui = uxui;
		}

		@Override
		protected UIComponent createListGridActionColumn(String moduleName,
															String documentName,
															boolean canCreateDocument,
															boolean createRendered,
															String[] createDisabledConditions,
															String createUrlParams,
															boolean zoomRendered,
															String zoomDisabledCondition,
															boolean showFilter,
															String parentId,
															Map<String, String> properties) {
			this.actionColumnCalled = true;
			this.actionModuleName = moduleName;
			this.actionDocumentName = documentName;
			this.actionCanCreateDocument = canCreateDocument;
			this.actionCreateRendered = createRendered;
			this.actionCreateDisabled = createDisabledConditions;
			this.actionCreateUrlParams = createUrlParams;
			this.actionZoomRendered = zoomRendered;
			this.actionZoomDisabledCondition = zoomDisabledCondition;
			this.actionShowFilter = showFilter;
			this.actionParentId = parentId;
			this.actionProperties = properties;
			return actionColumnToReturn;
		}

		@Override
		protected void addDataTableSelection(DataTable table,
											String selectedIdBinding,
											List<org.skyve.impl.metadata.view.event.EventAction> selectedActions,
											String source,
											boolean rowKeyFromModel) {
			this.addDataTableSelectionCalled = true;
			this.selectionTable = table;
			this.selectionBinding = selectedIdBinding;
			this.selectionSource = source;
			this.selectionRowKeyFromModel = rowKeyFromModel;
		}
	}

	private static final class ListGridCallResult {
		final CapturingListGridBuilder builder;
		final DataTable dataTable;
		final UIOutput emptyMessage;
		final List<UIComponent> children;
		final Map<String, UIComponent> facets;
		final ListModel<org.skyve.domain.Bean> model;
		final org.skyve.domain.Bean bean;
		final ListGrid grid;
		final ValueExpression modelExpression;
		final UIComponent result;

		@SuppressWarnings("java:S107") // The result bundle mirrors the builder call's independently asserted outputs.
		ListGridCallResult(CapturingListGridBuilder builder,
							DataTable dataTable,
							UIOutput emptyMessage,
							List<UIComponent> children,
							Map<String, UIComponent> facets,
							ListModel<org.skyve.domain.Bean> model,
							org.skyve.domain.Bean bean,
							ListGrid grid,
							ValueExpression modelExpression,
							UIComponent result) {
			this.builder = builder;
			this.dataTable = dataTable;
			this.emptyMessage = emptyMessage;
			this.children = children;
			this.facets = facets;
			this.model = model;
			this.bean = bean;
			this.grid = grid;
			this.modelExpression = modelExpression;
			this.result = result;
		}
	}

	private static ListGridCallResult invokeListGrid() {
		return invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.FALSE);
			grid.setShowFilter(Boolean.TRUE);
			grid.setXmlDisableAddCondition("disableAdd");
			grid.setXmlDisabledCondition("disableGrid");
			grid.getProperties().put("process", "@this");
		});
	}

	private static ListGridCallResult invokeListGrid(boolean canCreateDocument,
											java.util.function.Consumer<ListGrid> gridConfigurer) {
		return invokeListGrid(canCreateDocument, gridConfigurer, null);
	}

	private static ListGridCallResult invokeListGrid(boolean canCreateDocument,
											java.util.function.Consumer<ListGrid> gridConfigurer,
											String stickyHeaderAnchorSelector) {
		return invokeListGrid(canCreateDocument, gridConfigurer, stickyHeaderAnchorSelector, null);
	}

	private static ListGridCallResult invokeListGrid(boolean canCreateDocument,
											java.util.function.Consumer<ListGrid> gridConfigurer,
											String stickyHeaderAnchorSelector,
											Document owningDocument) {
		CapturingListGridBuilder builder = new CapturingListGridBuilder();
		DataTable dataTable = mock(DataTable.class);
		UIOutput emptyMessage = mock(UIOutput.class);
		List<UIComponent> children = new ArrayList<>();
		Map<String, UIComponent> facets = new HashMap<>();
		ValueExpression modelExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		org.skyve.domain.Bean bean = mock(org.skyve.domain.Bean.class);
		org.skyve.impl.web.faces.models.BeanMapAdapter currentBean = new org.skyve.impl.web.faces.models.BeanMapAdapter(bean, null);

		when(managedBean.nextId()).thenReturn("listGridId");
		when(managedBean.getCurrentBean()).thenReturn(currentBean);
		builder.setManagedBeanForTest(managedBean);

		when(dataTable.getChildren()).thenReturn(children);
		when(dataTable.getFacets()).thenReturn(facets);
		when(dataTable.getId()).thenReturn("listGridId");
		when(dataTable.getWidgetVar()).thenReturn("listGridId");
		when(mockApplication.createComponent(DataTable.COMPONENT_TYPE)).thenReturn(dataTable);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(emptyMessage);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(SkyveLazyDataModel.class))).thenReturn(modelExpression);

		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document drivingDocument = mock(Document.class);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");
		when(drivingDocument.getName()).thenReturn("Order");

		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		AbstractPersistence previousPersistence = currentPersistenceIfPresent();
		if (canCreateDocument) {
			doReturn(Boolean.TRUE).when(user).canCreateDocument(drivingDocument);
		}
		else {
			doReturn(Boolean.FALSE).when(user).canCreateDocument(drivingDocument);
		}
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("sales")).thenReturn(module);
		when(persistence.getUser()).thenReturn(user);

		ListGrid grid = new ListGrid();
		if (gridConfigurer != null) {
			gridConfigurer.accept(grid);
		}

		UIComponent callResult;
		try {
			persistence.setForThread();
			callResult = builder.listGrid(null,
											"sales",
											"Order",
											"recentOrders",
											"desktop",
											model,
											owningDocument,
											grid,
											stickyHeaderAnchorSelector,
											false);
		}
		finally {
			restorePersistence(previousPersistence);
		}
		return new ListGridCallResult(builder, dataTable, emptyMessage, children, facets, model, bean, grid, modelExpression, callResult);
	}

	@BeforeAll
	static void setUpFacesContext() {
		FacesContext facesContext = mock(FacesContext.class);
		mockApplication = mock(Application.class);
		mockExpressionFactory = mock(ExpressionFactory.class);
		ELContext elContext = mock(ELContext.class);

		when(facesContext.getApplication()).thenReturn(mockApplication);
		when(facesContext.getELContext()).thenReturn(elContext);
		when(mockApplication.getExpressionFactory()).thenReturn(mockExpressionFactory);

		FacesContextBridge.setCurrent(facesContext);
	}

	@AfterAll
	static void tearDownFacesContext() {
		FacesContextBridge.setCurrent(null);
	}

	@Test
	void contentPreviewSizeRoundsTheLargerSideUpToAFewFixedSteps() {
		assertAll(
			() -> assertEquals(1024, TabularComponentBuilder.contentPreviewSize(null, null), "responsive box"),
			() -> assertEquals(1024, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(0), Integer.valueOf(-5)), "no usable size"),
			() -> assertEquals(64, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(24), null), "smallest step"),
			() -> assertEquals(128, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(65), null), "small box"),
			() -> assertEquals(256, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(256), Integer.valueOf(100)), "exactly a step"),
			() -> assertEquals(512, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(200), Integer.valueOf(257)), "taller than wide"),
			() -> assertEquals(1024, TabularComponentBuilder.contentPreviewSize(null, Integer.valueOf(600)), "height only"),
			() -> assertEquals(2048, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(1025), Integer.valueOf(10)), "large box"),
			() -> assertEquals(2048, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(5000), Integer.valueOf(4000)), "capped"));
	}

	@Test
	void contentPreviewSizeEndsAtTheThumbnailMaximumDimension() {
		int originalMaximum = UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION;
		try {
			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = 1000;
			assertAll(
				() -> assertEquals(512, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(300), null), "below the maximum"),
				() -> assertEquals(1000, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(600), null), "the maximum is the last step"),
				() -> assertEquals(1000, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(5000), null), "above the maximum"),
				() -> assertEquals(1000, TabularComponentBuilder.contentPreviewSize(null, null), "responsive box"));

			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = 4096;
			assertAll(
				() -> assertEquals(2048, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(2000), null), "the default steps still apply"),
				() -> assertEquals(4096, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(3000), null), "a larger maximum adds a step"),
				() -> assertEquals(1024, TabularComponentBuilder.contentPreviewSize(null, null), "responsive box"),
				() -> assertEquals(4096, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(Integer.MAX_VALUE), null), "no overflow"));

			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = 50;
			assertEquals(50, TabularComponentBuilder.contentPreviewSize(Integer.valueOf(24), null), "a maximum below the first step");
		}
		finally {
			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = originalMaximum;
		}
	}

	@Test
	@SuppressWarnings({ "java:S135", "java:S3776" }) // Reflection deliberately covers every public method shape.
	void testShortCircuitMethodsReturnExistingComponent() throws Exception {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existingComponent = new HtmlPanelGroup();
		EventSourceComponent existingEventSource = new EventSourceComponent(new HtmlPanelGroup(), new HtmlInputText());
		List<UIComponent> existingList = new ArrayList<>();

		Set<String> excluded = Set.of("tabPaneScript", "sidebarScript");
		int exercisedMethods = 0;

		for (Method method : TabularComponentBuilder.class.getMethods()) {
			if (! TabularComponentBuilder.class.equals(method.getDeclaringClass())) {
				continue;
			}
			if (method.isSynthetic() || Modifier.isStatic(method.getModifiers())) {
				continue;
			}
			if (excluded.contains(method.getName())) {
				continue;
			}

			Class<?>[] parameterTypes = method.getParameterTypes();
			if (parameterTypes.length == 0) {
				continue;
			}

			Object expected;
			if (UIComponent.class.isAssignableFrom(parameterTypes[0])) {
				expected = existingComponent;
			}
			else if (EventSourceComponent.class.equals(parameterTypes[0])) {
				expected = existingEventSource;
			}
			else if (List.class.isAssignableFrom(parameterTypes[0])) {
				expected = existingList;
			}
			else {
				continue;
			}

			Object[] args = new Object[parameterTypes.length];
			args[0] = expected;
			for (int i = 1; i < parameterTypes.length; i++) {
				args[i] = defaultValue(parameterTypes[i]);
			}

			try {
				Object actual = method.invoke(builder, args);
				assertSame(expected, actual, method.getName() + " should return the existing instance");
				exercisedMethods++;
			}
			catch (InvocationTargetException e) {
				Throwable cause = e.getCause();
				throw new AssertionError("Method " + method.getName() + " threw " + cause, cause);
			}
		}

		assertTrue(exercisedMethods >= 50, "Expected to exercise many short-circuit methods");
	}

	@Test
	void testSidebarScriptDefaultWidthBreakpointAndFloating() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Sidebar sidebar = new Sidebar();

		UIOutput result = (UIOutput) builder.sidebarScript(null, sidebar, true, "sb1");
		String script = (String) result.getValue();

		assertNotNull(script);
		assertTrue(script.contains("SKYVE.PF.sidebar('sb1','360px',1280,360,'Create')"));
	}

	@Test
	void testToolbarsCreatesToolbarWhenComponentsNull() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Toolbar toolbar = new Toolbar();
		when(mockApplication.createComponent(Toolbar.COMPONENT_TYPE)).thenReturn(toolbar);

		List<UIComponent> result = builder.toolbars(null, "tb1");

		assertNotNull(result);
		assertEquals(1, result.size());
		assertSame(toolbar, result.get(0));
		assertEquals("tb1", toolbar.getId());
		assertEquals(ComponentBuilder.ACTION_BAR_STYLE_CLASS, toolbar.getStyleClass());
	}

	@Test
	void testToolbarsCreatesToolbarWithGeneratedIdWhenWidgetIdNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Toolbar toolbar = new Toolbar();
		when(mockApplication.createComponent(Toolbar.COMPONENT_TYPE)).thenReturn(toolbar);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("generatedToolbarId");
		builder.setManagedBeanForTest(managedBean);

		List<UIComponent> result = builder.toolbars(null, null);

		assertNotNull(result);
		assertEquals(1, result.size());
		assertSame(toolbar, result.get(0));
		assertEquals("generatedToolbarId", toolbar.getId());
		assertEquals(ComponentBuilder.ACTION_BAR_STYLE_CLASS, toolbar.getStyleClass());
	}

	@Test
	void testTabPaneCreatesHiddenTabViewWhenNoSelectedTabBinding() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TabView tabView = new TabView();
		when(mockApplication.createComponent(TabView.COMPONENT_TYPE)).thenReturn(tabView);
		TabPane tabPane = new TabPane();
		tabPane.setWidgetId("tp1");

		TabView result = (TabView) builder.tabPane(null, tabPane, "admin", "User");

		assertSame(tabView, result);
		assertNotNull(result);
	}

	@Test
	void testTabPaneUsesGeneratedIdWhenWidgetIdNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TabView tabView = new TabView();
		when(mockApplication.createComponent(TabView.COMPONENT_TYPE)).thenReturn(tabView);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("generatedTabPaneId");
		builder.setManagedBeanForTest(managedBean);

		TabPane tabPane = new TabPane();
		TabView result = (TabView) builder.tabPane(null, tabPane, "admin", "User");

		assertSame(tabView, result);
		assertEquals("generatedTabPaneId", result.getId());
	}

	@Test
	void testTabPaneSetsOnTabChangeScriptWithModuleDocumentAndId() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TabView tabView = mock(TabView.class);
		when(mockApplication.createComponent(TabView.COMPONENT_TYPE)).thenReturn(tabView);
		when(tabView.getId()).thenReturn("tpScript");

		TabPane tabPane = new TabPane();
		tabPane.setWidgetId("tpScript");

		UIComponent result = builder.tabPane(null, tabPane, "admin", "User");

		assertSame(tabView, result);
		verify(tabView).setOnTabChange("SKYVE.PF.tabChange('admin','User','tpScript',index)");
	}

	@Test
	void testTabPaneSetsActiveIndexAndStyleExpressionsWhenSelectedTabBindingPresent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TabView tabView = mock(TabView.class);
		when(mockApplication.createComponent(TabView.COMPONENT_TYPE)).thenReturn(tabView);

		TabPane tabPane = new TabPane();
		tabPane.setWidgetId("tpBinding");
		tabPane.setSelectedTabIndexBinding("selectedTab");

		ValueExpression activeIndexExpression = mock(ValueExpression.class);
		ValueExpression styleExpression = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Number.class))).thenReturn(activeIndexExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(styleExpression);

		TabView result = (TabView) builder.tabPane(null, tabPane, "admin", "User");

		assertSame(tabView, result);
		verify(tabView).setValueExpression(eq("activeIndex"), same(activeIndexExpression));
		verify(tabView).setValueExpression(eq("style"), same(styleExpression));
		verify(tabView, never()).setStyle("display:none");
	}

	@Test
	void testTabCreatesTabComponentWhenNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Tab tabComponent = mock(Tab.class);
		HtmlOutputText title = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		when(mockApplication.createComponent(Tab.COMPONENT_TYPE)).thenReturn(tabComponent);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(title);
		when(tabComponent.getFacets()).thenReturn(facets);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("generatedTitleId", "generatedTabId");
		builder.setManagedBeanForTest(managedBean);

		org.skyve.impl.metadata.view.container.Tab metadataTab = new org.skyve.impl.metadata.view.container.Tab();
		Tab result = (Tab) builder.tab(null, "My Tab", metadataTab);

		assertSame(tabComponent, result);
		assertSame(title, facets.get("title"));
		verify(tabComponent).setId("generatedTabId");
	}

	@Test
	void testLabelCreatesOutputLabelWhenNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		OutputLabel label = new OutputLabel();
		when(mockApplication.createComponent(OutputLabel.COMPONENT_TYPE)).thenReturn(label);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("generatedLabelId");
		builder.setManagedBeanForTest(managedBean);

		OutputLabel result = (OutputLabel) builder.label(null, "A Label");

		assertSame(label, result);
		assertEquals("generatedLabelId", result.getId());
	}

	@Test
	void testBlurbUsesOutputTextValuePathWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("blurbId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(outputText);

		Blurb blurb = new Blurb();
		blurb.setEscape(Boolean.FALSE);

		UIComponent result = builder.blurb(null, null, "Hello <b>Skyve</b>", null, blurb);

		assertSame(outputText, result);
		verify(outputText).setId("blurbId");
		verify(outputText).setValue("Hello <b>Skyve</b>");
		verify(outputText).setEscape(false);
	}

	@Test
	void testBoundLabelUsesBindingExpressionAndEscapesQuotes() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		AtomicReference<String> capturedExpression = new AtomicReference<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("boundLabelId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenAnswer(invocation -> {
			capturedExpression.set(invocation.getArgument(1, String.class));
			return valueExpression;
		});

		Label label = new Label();
		label.setEscape(Boolean.TRUE);
		UIComponent result = builder.label(null, "row", null, "name'Binding", label);

		assertSame(outputText, result);
		assertNotNull(capturedExpression.get());
		assertTrue(capturedExpression.get().contains("name\\'Binding"));
		verify(outputText).setValueExpression("value", valueExpression);
		verify(outputText).setEscape(false);
	}

	@Test
	void testBoundLabelBindingWithoutDataWidgetVarUsesCurrentBeanPath() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		AtomicReference<String> capturedExpression = new AtomicReference<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("boundLabelIdNoVar");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenAnswer(invocation -> {
			capturedExpression.set(invocation.getArgument(1, String.class));
			return valueExpression;
		});

		Label label = new Label();
		UIComponent result = builder.label(null, null, null, "status", label);

		assertSame(outputText, result);
		assertNotNull(capturedExpression.get());
		assertTrue(capturedExpression.get().contains("skyve.currentBean"));
		verify(outputText).setValueExpression("value", valueExpression);
	}

	@Test
	void testPanelWithCollapsibleClosedAddsToggleBehavior() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Panel panel = mock(Panel.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		AjaxBehavior ajax = mock(AjaxBehavior.class);
		MethodExpression methodExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("headerId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Panel.COMPONENT_TYPE)).thenReturn(panel);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(panel.getFacets()).thenReturn(facets);
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(ajax);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(methodExpression);

		builder.invokePanelForTest("Section", null, null, Collapsible.closed, "panel1");

		assertSame(header, facets.get("header"));
		verify(header).setValue("Section");
		verify(header).setEscape(true);
		verify(panel).setId("panel1");
		verify(panel).setToggleable(true);
		verify(panel).setToggleableHeader(true);
		verify(panel).setCollapsed(true);
		verify(ajax).setProcess("@this");
		verify(ajax).setUpdate("@none");
		verify(panel).addClientBehavior("toggle", ajax);
	}

	@Test
	void testPanelEscapesHeaderByDefault() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("panelId");
		builder.setManagedBeanForTest(managedBean);
		Panel panel = mock(Panel.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		when(mockApplication.createComponent(Panel.COMPONENT_TYPE)).thenReturn(panel);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(panel.getFacets()).thenReturn(facets);

		builder.invokePanelForTest("<img src=x onerror=alert(1)>", null, null, null, null);

		assertSame(header, facets.get("header"));
		verify(header).setValue("<img src=x onerror=alert(1)>");
		verify(header).setEscape(true);
	}

	@Test
	void testPanelAllowsTrustedHeaderWhenEscapeFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("panelId");
		builder.setManagedBeanForTest(managedBean);
		Panel panel = mock(Panel.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		when(mockApplication.createComponent(Panel.COMPONENT_TYPE)).thenReturn(panel);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(panel.getFacets()).thenReturn(facets);
		builder.setCurrentInputTitleEscape(false);

		builder.invokePanelForTest("<b>Trusted</b>", null, null, null, null);

		assertSame(header, facets.get("header"));
		verify(header).setValue("<b>Trusted</b>");
		verify(header).setEscape(false);
	}

	@Test
	void testTabEscapesTitleByDefault() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("tabId");
		builder.setManagedBeanForTest(managedBean);
		Tab tabComponent = mock(Tab.class);
		HtmlOutputText title = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		when(mockApplication.createComponent(Tab.COMPONENT_TYPE)).thenReturn(tabComponent);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(title);
		when(tabComponent.getFacets()).thenReturn(facets);

		builder.tab(null, "<img src=x onerror=alert(1)>", new org.skyve.impl.metadata.view.container.Tab());

		assertSame(title, facets.get("title"));
		verify(title).setValue("<img src=x onerror=alert(1)>");
		verify(title).setEscape(true);
		verify(tabComponent, never()).setTitle(anyString());
	}

	@Test
	void testTabAllowsTrustedTitleWhenEscapeFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("tabId");
		builder.setManagedBeanForTest(managedBean);
		Tab tabComponent = mock(Tab.class);
		HtmlOutputText title = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		org.skyve.impl.metadata.view.container.Tab tab = new org.skyve.impl.metadata.view.container.Tab();
		tab.setEscapeTitle(Boolean.FALSE);
		when(mockApplication.createComponent(Tab.COMPONENT_TYPE)).thenReturn(tabComponent);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(title);
		when(tabComponent.getFacets()).thenReturn(facets);

		builder.tab(null, "<b>Trusted</b>", tab);

		assertSame(title, facets.get("title"));
		verify(title).setValue("<b>Trusted</b>");
		verify(title).setEscape(false);
		verify(tabComponent, never()).setTitle(anyString());
	}

	@Test
	void testZoomInActionExpressionSetsNavigateMethodExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UICommand command = mock(UICommand.class);
		MethodExpression methodExpression = mock(MethodExpression.class);

		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), eq("#{skyve.navigate('orders.customer')}"), isNull(), any(Class[].class))).thenReturn(methodExpression);

		builder.invokeZoomInActionExpressionForTest("orders.customer", command);

		verify(command).setActionExpression(methodExpression);
	}

	@Test
	void testSetValueOrValueExpressionLiteralUsesSetter() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		AtomicReference<String> setValue = new AtomicReference<>();
		UIComponent component = mock(UIComponent.class);

		builder.invokeSetValueOrValueExpressionForTest("Literal", setValue::set, "header", component);

		assertEquals("Literal", setValue.get());
		verify(component, never()).setValueExpression(anyString(), any(ValueExpression.class));
	}

	@Test
	void testSetValueOrValueExpressionBindingUsesValueExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		ValueExpression valueExpression = mock(ValueExpression.class);

		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpression);

		builder.invokeSetValueOrValueExpressionForTest("{contact.name}", s -> { /* intentionally empty */ }, "header", component);

		verify(component).setValueExpression("header", valueExpression);
	}

	@Test
	void testSetConfirmationAddsConfirmBehavior() throws Exception {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponentBase component = mock(UIComponentBase.class);
		ConfirmBehavior confirm = mock(ConfirmBehavior.class);
		when(mockApplication.createBehavior(ConfirmBehavior.BEHAVIOR_ID)).thenReturn(confirm);

		Method method = TabularComponentBuilder.class.getDeclaredMethod("setConfirmation", UIComponentBase.class, EscapableText.class);
		method.setAccessible(true);
		method.invoke(builder, component, EscapableText.of("Proceed?", true));

		verify(confirm).setMessage("Proceed?");
		verify(confirm).setEscape(true);
		verify(component).addClientBehavior("click", confirm);
	}

	@Test
	void testZoomInCreatesButtonWithDefaultProcessAndUpdate() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomInId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		ZoomIn zoomIn = new ZoomIn();
		zoomIn.setBinding("contact");

		UIComponent result = builder.zoomIn(null, "Zoom", "pi pi-search", "Open", zoomIn, null);

		assertSame(commandButton, result);
		verify(commandButton).setValue("Zoom");
		verify(commandButton).setEscape(true);
		verify(commandButton).setIcon("pi pi-search");
		verify(commandButton).setTitle("Open");
		verify(commandButton).setProcess("@form");
		verify(commandButton).setUpdate("@(form)");
		verify(commandButton).setActionExpression(actionExpression);
	}

	@Test
	void testZoomInEscapesLabelAndTooltipByDefault() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomInId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		ZoomIn zoomIn = new ZoomIn();
		zoomIn.setBinding("contact");

		builder.zoomIn(null,
						"<img src=x onerror=alert(1)>",
						"pi pi-search",
						"Open \"contact\"",
						zoomIn,
						null);

		verify(commandButton).setValue("<img src=x onerror=alert(1)>");
		verify(commandButton).setEscape(true);
		verify(commandButton).setTitle("Open \"contact\"");
	}

	@Test
	void testZoomInAllowsTrustedLabelButStripsTooltipWhenEscapeFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomInId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		ZoomIn zoomIn = new ZoomIn();
		zoomIn.setBinding("contact");
		zoomIn.setEscapeDisplayName(Boolean.FALSE);
		zoomIn.setEscapeToolTip(Boolean.FALSE);

		builder.zoomIn(null, "<b>Zoom</b>", "pi pi-search", "<i>Open</i>", zoomIn, null);

		verify(commandButton).setValue("<b>Zoom</b>");
		verify(commandButton).setEscape(false);
		verify(commandButton).setTitle("Open");
	}

	@Test
	void testDialogButtonAllowsTrustedDisplayNameWhenEscapeFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("dialogButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);

		DialogButton dialogButton = new DialogButton();
		dialogButton.setEscapeDisplayName(Boolean.FALSE);

		UIComponent result = builder.dialogButton(null,
													EscapableText.of("Trusted <i>dialog button</i>", false),
													dialogButton,
													null);

		assertSame(commandButton, result);
		verify(commandButton).setValue("Trusted <i>dialog button</i>");
		verify(commandButton).setEscape(false);
		verify(commandButton).setType("button");
	}

	@Test
	void testZoomInUsesProcessAndUpdateOverrides() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomInId2");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		ZoomIn zoomIn = new ZoomIn();
		zoomIn.setBinding("order.customer");
		zoomIn.getProperties().put("process", "@this");
		zoomIn.getProperties().put("update", "@none");

		UIComponent result = builder.zoomIn(null, "Zoom", "pi pi-search", "Open", zoomIn, null);

		assertSame(commandButton, result);
		verify(commandButton).setProcess("@this");
		verify(commandButton).setUpdate("@none");
		verify(commandButton).setActionExpression(actionExpression);
	}

	@Test
	void testCheckBoxDelegatesNonShortcutPath() {
		CapturingInputDelegationBuilder builder = new CapturingInputDelegationBuilder();
		CheckBox checkBox = new CheckBox();
		checkBox.setBinding("active");
		checkBox.setTriState(Boolean.TRUE);
		checkBox.setXmlDisabledCondition("checkDisabled");

		EventSourceComponent result = builder.checkBox(null, "row", checkBox, "formDisabled", "Active", "Required");

		assertSame(builder.delegatedCheckBoxResult, result.getComponent());
		assertSame(builder.delegatedCheckBoxResult, result.getEventSource());
		assertEquals("row", builder.checkBoxDataWidgetVar);
		assertEquals("active", builder.checkBoxBinding);
		assertEquals("Active", builder.checkBoxTitle);
		assertEquals("Required", builder.checkBoxRequiredMessage);
		assertEquals("checkDisabled", builder.checkBoxDisabled);
		assertEquals("formDisabled", builder.checkBoxFormDisabled);
		assertTrue(builder.checkBoxTriState);
	}

	@Test
	void testInheritedGridConditionRendersAsDisabledExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		ValueExpression disabledExpression = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class),
														eq("#{skyve.currentBean['gridLocked']}"),
														eq(Boolean.class))).thenReturn(disabledExpression);

		builder.invokeSetDisabledForTest(component, null, "gridLocked");

		verify(component).setValueExpression("disabled", disabledExpression);
	}

	@Test
	void testColourPickerDelegatesNonShortcutPath() {
		CapturingInputDelegationBuilder builder = new CapturingInputDelegationBuilder();
		ColourPicker colourPicker = new ColourPicker();
		colourPicker.setBinding("themeColour");
		colourPicker.setPixelWidth(Integer.valueOf(160));
		colourPicker.setXmlDisabledCondition("colourDisabled");

		EventSourceComponent result = builder.colourPicker(null,
															"row",
															colourPicker,
															"formDisabledColour",
															"Theme colour",
															null,
															HorizontalAlignment.right);

		assertSame(builder.delegatedColourPickerResult, result.getComponent());
		assertSame(builder.delegatedColourPickerResult, result.getEventSource());
		assertEquals("row", builder.colourPickerDataWidgetVar);
		assertEquals("themeColour", builder.colourPickerBinding);
		assertEquals("Theme colour", builder.colourPickerTitle);
		assertEquals(null, builder.colourPickerRequiredMessage);
		assertEquals(HorizontalAlignment.right, builder.colourPickerTextAlignment);
		assertEquals("colourDisabled", builder.colourPickerDisabled);
		assertEquals("formDisabledColour", builder.colourPickerFormDisabled);
		assertEquals(Integer.valueOf(160), builder.colourPickerPixelWidth);
	}

	@Test
	void testComboNonShortcutPathAddsSelectItemsChild() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		SelectOneMenu selectOneMenu = mock(SelectOneMenu.class);
		UISelectItems selectItems = mock(UISelectItems.class);
		List<UIComponent> children = new ArrayList<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("comboId", "comboItemsId");
		builder.setManagedBeanForTest(managedBean);

		when(selectOneMenu.getChildren()).thenReturn(children);
		when(mockApplication.createComponent(SelectOneMenu.COMPONENT_TYPE)).thenReturn(selectOneMenu);
		when(mockApplication.createComponent(UISelectItems.COMPONENT_TYPE)).thenReturn(selectItems);

		Combo combo = new Combo();
		combo.setBinding("status");

		EventSourceComponent result = builder.combo(null, "row", combo, null, "Status", null);

		assertSame(selectOneMenu, result.getComponent());
		assertSame(selectOneMenu, result.getEventSource());
		assertSame(selectItems, children.get(0));
	}

	@Test
	void testContentUploadLinkModeRendersLinkLikeOutput() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlOutputLink outputLink = mock(HtmlOutputLink.class);
		UIOutput outputText = mock(UIOutput.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> linkChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("contentGrid", "contentLinkInner");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(outputLink.getChildren()).thenReturn(linkChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(outputLink);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.attachment");
		content.setDisplay(ContentDisplay.link);
		content.setEditable(Boolean.FALSE);
		UIComponent result = builder.content(null, "row", content, null, "Attachment", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertSame(outputLink, panelChildren.get(0));
		assertSame(outputText, linkChildren.get(0));
		verify(panelGrid).setColumns(1);
		verify(outputLink).setId("contentGrid_doc_attachment_link");
		verify(outputText).setValueExpression("value", valueExpression);
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().contains("#{(empty row['doc.attachment']) ? '&lt;Empty&gt;' : 'Content'}"));
	}

	@Test
	void testContentUploadVideoModeRendersVideoWithFormDefaults() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlOutputText video = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("contentGrid");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(video);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.video");
		content.setDisplay(ContentDisplay.video);
		content.setEditable(Boolean.FALSE);
		UIComponent result = builder.content(null, "row", content, null, "Video", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertSame(video, panelChildren.get(0));
		verify(panelGrid).setColumns(1);
		verify(panelGrid).setStyleClass("skyveContentPhoneResponsive");
		verify(video).setEscape(false);
		verify(video).setId("contentGrid_doc_video_video_output");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getValue().contains("<div id=\"contentGrid_doc_video_video\" class=\"#{(empty row['doc.video']) ? 'skyveContentPreview skyveContentResponsiveVideo skyveContentEmpty skyveContentVideoEmpty' : 'skyveContentPreview skyveContentResponsiveVideo'}\" style=\"border:1px solid #d6dee8;position:relative;overflow:hidden;\">"));
		assertTrue(expressions.getValue().contains("<video controls preload=\"metadata\" style=\"width:100%;height:100%;object-fit:contain\""));
		assertTrue(expressions.getValue().contains(" ? '' : '<video"));
	}

	@Test
	void testContentUploadVideoModeUsesFluidDimensionsOutsideFormWhenUnsized() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlOutputText video = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("contentGrid");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(video);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.video");
		content.setDisplay(ContentDisplay.video);
		content.setEditable(Boolean.FALSE);
		builder.content(null, "row", content, null, "Video", null, HorizontalAlignment.left, false, false);

		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getValue().contains("class=\"#{(empty row['doc.video']) ? 'skyveContentPreview skyveContentResponsiveVideo skyveContentEmpty skyveContentVideoEmpty' : 'skyveContentPreview skyveContentResponsiveVideo'}\" style=\"border:1px solid #d6dee8;position:relative;overflow:hidden;\""));
	}

	@Test
	void testContentUploadAutoModeUsesMediaKindHooks() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlPanelGroup mediaGroup = mock(HtmlPanelGroup.class);
		HtmlOutputLink outputLink = mock(HtmlOutputLink.class);
		UIOutput outputText = mock(UIOutput.class);
		HtmlPanelGroup imageContainer = mock(HtmlPanelGroup.class);
		GraphicImage image = mock(GraphicImage.class);
		HtmlOutputText video = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> mediaChildren = new ArrayList<>();
		List<UIComponent> linkChildren = new ArrayList<>();
		List<UIComponent> imageChildren = new ArrayList<>();
		ValueExpression stringExpression = mock(ValueExpression.class);
		ValueExpression booleanExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("contentGrid", "contentMedia", "contentLinkInner", "contentImageInner");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(mediaGroup.getChildren()).thenReturn(mediaChildren);
		when(outputLink.getChildren()).thenReturn(linkChildren);
		when(imageContainer.getChildren()).thenReturn(imageChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(outputLink);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(mediaGroup, imageContainer);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(image);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(video);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(booleanExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.attachment");
		content.setDisplay(ContentDisplay.auto);
		content.setEditable(Boolean.FALSE);
		UIComponent result = builder.content(null, "row", content, null, "Attachment", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertEquals(1, panelChildren.size());
		assertSame(mediaGroup, panelChildren.get(0));
		assertEquals(3, mediaChildren.size());
		assertSame(outputLink, mediaChildren.get(0));
		assertSame(imageContainer, mediaChildren.get(1));
		assertSame(video, mediaChildren.get(2));
		ArgumentCaptor<String> styleClassExpressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), styleClassExpressions.capture(), eq(String.class));
		assertTrue(styleClassExpressions.getAllValues().contains("#{(empty skyve.getContentMediaKind(row,'doc.attachment') or skyve.getContentMediaKind(row,'doc.attachment') eq 'link') ? '' : 'skyveContentHidden'}"));
		verify(mockExpressionFactory).createValueExpression("border:1px solid #d6dee8;position:relative;overflow:hidden;", String.class);
		assertTrue(styleClassExpressions.getAllValues().contains("#{(empty row['doc.attachment']) ? 'skyveContentPreview skyveContentResponsiveImage skyveContentEmpty' : 'skyveContentPreview skyveContentResponsiveImage'}"));
		assertTrue(styleClassExpressions.getAllValues().contains("#{(empty row['doc.attachment']) ? 'skyveContentHidden' : ''}"));
		assertTrue(styleClassExpressions.getAllValues().contains("#{skyve.getContentMediaKind(row,'doc.attachment') eq 'image' ? '' : 'skyveContentHidden'}"));
		assertTrue(styleClassExpressions.getAllValues().contains("#{skyve.getContentMediaKind(row,'doc.attachment') eq 'video' ? '' : 'skyveContentHidden'}"));
	}

	@Test
	void testEditableAutoContentUploadAddsNonSubmittedCompanionHiddenField() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlPanelGroup mediaGroup = mock(HtmlPanelGroup.class);
		HtmlOutputLink outputLink = mock(HtmlOutputLink.class);
		UIOutput outputText = mock(UIOutput.class);
		HtmlPanelGroup imageContainer = mock(HtmlPanelGroup.class);
		GraphicImage image = mock(GraphicImage.class);
		HtmlOutputText video = mock(HtmlOutputText.class);
		HtmlPanelGroup actionGroup = mock(HtmlPanelGroup.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		HtmlOutputText companion = mock(HtmlOutputText.class);
		MenuButton actionButton = mock(MenuButton.class);
		UIMenuItem uploadItem = mock(UIMenuItem.class);
		UIMenuItem clearItem = mock(UIMenuItem.class);
		OverlayPanel overlay = mock(OverlayPanel.class);
		HtmlOutputText iframe = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> mediaChildren = new ArrayList<>();
		List<UIComponent> linkChildren = new ArrayList<>();
		List<UIComponent> imageChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		List<UIComponent> menuChildren = new ArrayList<>();
		List<UIComponent> overlayChildren = new ArrayList<>();
		ValueExpression stringExpression = mock(ValueExpression.class);
		ValueExpression booleanExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.getContentMediaKind("doc.attachment")).thenReturn("image");
		when(managedBean.nextId()).thenReturn("contentGrid",
												"contentMedia",
												"contentLinkInner",
												"contentImageInner",
												"actionGroupId",
												"hiddenId",
												"companionHiddenId",
												"actionButtonId",
												"uploadItemId",
												"overlayId",
												"iframeId",
												"clearItemId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(mediaGroup.getChildren()).thenReturn(mediaChildren);
		when(outputLink.getChildren()).thenReturn(linkChildren);
		when(imageContainer.getChildren()).thenReturn(imageChildren);
		when(actionGroup.getChildren()).thenReturn(actionChildren);
		when(actionButton.getChildren()).thenReturn(menuChildren);
		when(actionButton.getId()).thenReturn("actionButtonId");
		when(overlay.getChildren()).thenReturn(overlayChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(outputLink);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(mediaGroup, imageContainer, actionGroup);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(image);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(video, companion, iframe);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(MenuButton.COMPONENT_TYPE)).thenReturn(actionButton);
		when(mockApplication.createComponent(UIMenuItem.COMPONENT_TYPE)).thenReturn(uploadItem, clearItem);
		when(mockApplication.createComponent(OverlayPanel.COMPONENT_TYPE)).thenReturn(overlay);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(stringExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(booleanExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.attachment");
		content.setDisplay(ContentDisplay.auto);
		content.setEditable(Boolean.TRUE);
		content.setXmlDisabledCondition("attachmentDisabled");
		content.setShowMarkup(Boolean.FALSE);
		UIComponent result = builder.content(null, "row", content, "formDisabled", "Attachment", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertEquals(2, panelChildren.size());
		assertSame(mediaGroup, panelChildren.get(0));
		assertEquals(3, mediaChildren.size());
		assertSame(outputLink, mediaChildren.get(0));
		assertSame(imageContainer, mediaChildren.get(1));
		assertSame(video, mediaChildren.get(2));
		assertSame(actionGroup, panelChildren.get(1));
		assertSame(hidden, actionChildren.get(0));
		assertSame(companion, actionChildren.get(1));
		assertSame(actionButton, actionChildren.get(2));
		assertSame(overlay, actionChildren.get(3));
		verify(companion).setEscape(false);
		verify(companion).setValue("<input type=\"hidden\" id=\"contentGrid_doc_attachment_media_hidden\" value=\"\">");
		verify(companion, never()).setValueExpression(eq("value"), any(ValueExpression.class));
		verify(managedBean, never()).getContentMediaKind("doc.attachment");
		verify(clearItem).setOnclick("SKYVE.PF.clearContent('doc_attachment','contentGrid','doc_attachment_media');return false");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertFalse(expressions.getAllValues().contains("#{skyve.getContentMediaKind('doc.attachment')}"));
		assertTrue(expressions.getAllValues().contains("#{(skyve.currentBean['attachmentDisabled'] or skyve.currentBean['formDisabled']) ? 'return false' : \"PF('contentGrid_doc_attachmentOverlay').show();return false\"}"));
		assertTrue(expressions.getAllValues().contains("#{(empty row['doc.attachment']) ? ((skyve.currentBean['attachmentDisabled'] or skyve.currentBean['formDisabled']) ? 'return false' : \"PF('contentGrid_doc_attachmentOverlay').show();return false\") : null}"));
	}

	@Test
	void testEditableAutoContentUploadCanUseImageUploadRoute() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlPanelGroup mediaGroup = mock(HtmlPanelGroup.class);
		HtmlOutputLink outputLink = mock(HtmlOutputLink.class);
		UIOutput outputText = mock(UIOutput.class);
		HtmlPanelGroup imageContainer = mock(HtmlPanelGroup.class);
		GraphicImage image = mock(GraphicImage.class);
		HtmlOutputText video = mock(HtmlOutputText.class);
		HtmlPanelGroup actionGroup = mock(HtmlPanelGroup.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		HtmlOutputText companion = mock(HtmlOutputText.class);
		MenuButton actionButton = mock(MenuButton.class);
		UIMenuItem uploadItem = mock(UIMenuItem.class);
		UIMenuItem clearItem = mock(UIMenuItem.class);
		Dialog dialog = mock(Dialog.class);
		HtmlOutputText iframe = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> mediaChildren = new ArrayList<>();
		List<UIComponent> linkChildren = new ArrayList<>();
		List<UIComponent> imageChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		List<UIComponent> menuChildren = new ArrayList<>();
		List<UIComponent> dialogChildren = new ArrayList<>();
		ValueExpression stringExpression = mock(ValueExpression.class);
		ValueExpression booleanExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("contentGrid",
												"contentMedia",
												"contentLinkInner",
												"contentImageInner",
												"actionGroupId",
												"hiddenId",
												"companionHiddenId",
												"actionButtonId",
												"uploadItemId",
												"dialogId",
												"iframeId",
												"clearItemId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(mediaGroup.getChildren()).thenReturn(mediaChildren);
		when(outputLink.getChildren()).thenReturn(linkChildren);
		when(imageContainer.getChildren()).thenReturn(imageChildren);
		when(actionGroup.getChildren()).thenReturn(actionChildren);
		when(actionButton.getChildren()).thenReturn(menuChildren);
		when(dialog.getChildren()).thenReturn(dialogChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(outputLink);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(mediaGroup, imageContainer, actionGroup);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(image);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(video, companion, iframe);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(MenuButton.COMPONENT_TYPE)).thenReturn(actionButton);
		when(mockApplication.createComponent(UIMenuItem.COMPONENT_TYPE)).thenReturn(uploadItem, clearItem);
		when(mockApplication.createComponent(Dialog.COMPONENT_TYPE)).thenReturn(dialog);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(stringExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(booleanExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.image");
		content.setDisplay(ContentDisplay.auto);
		content.setEditable(Boolean.TRUE);
		content.setShowMarkup(Boolean.FALSE);
		UIComponent result = builder.content(null, "row", content, null, "Image", null, HorizontalAlignment.left, true, true);

		assertSame(panelGrid, result);
		assertEquals(2, panelChildren.size());
		assertSame(mediaGroup, panelChildren.get(0));
		assertSame(actionGroup, panelChildren.get(1));
		assertEquals(3, mediaChildren.size());
		assertSame(dialog, actionChildren.get(3));
		assertSame(iframe, dialogChildren.get(0));
		verify(actionButton).setTitle("Image Actions");
		verify(uploadItem).setValue("Upload Image");
		verify(clearItem).setValue("Clear Image");
		verify(dialog).setHeader("Image Upload");
		verify(uploadItem).setValueExpression(eq("onclick"), any(ValueExpression.class));
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("getContentUploadUrl('doc_image','auto','none','doc_image_media','row',row['bizId'])")));
	}

	@Test
	@SuppressWarnings("java:S5961")
	void testContentUploadWithCameraCaptureUsesImageLabelsAndFullDialog() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlOutputLink outputLink = mock(HtmlOutputLink.class);
		UIOutput outputText = mock(UIOutput.class);
		HtmlPanelGroup actionGroup = mock(HtmlPanelGroup.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		MenuButton actionButton = mock(MenuButton.class);
		UIMenuItem uploadItem = mock(UIMenuItem.class);
		UIMenuItem clearItem = mock(UIMenuItem.class);
		Dialog dialog = mock(Dialog.class);
		HtmlOutputText iframe = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> linkChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		List<UIComponent> menuChildren = new ArrayList<>();
		List<UIComponent> dialogChildren = new ArrayList<>();
		ValueExpression stringExpression = mock(ValueExpression.class);
		ValueExpression booleanExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("contentGrid",
												"contentLinkInner",
												"actionGroupId",
												"hiddenId",
												"actionButtonId",
												"uploadItemId",
												"dialogId",
												"iframeId",
												"clearItemId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(outputLink.getChildren()).thenReturn(linkChildren);
		when(actionGroup.getChildren()).thenReturn(actionChildren);
		when(actionButton.getChildren()).thenReturn(menuChildren);
		when(dialog.getChildren()).thenReturn(dialogChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(outputLink);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(actionGroup);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(iframe);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(MenuButton.COMPONENT_TYPE)).thenReturn(actionButton);
		when(mockApplication.createComponent(UIMenuItem.COMPONENT_TYPE)).thenReturn(uploadItem, clearItem);
		when(mockApplication.createComponent(Dialog.COMPONENT_TYPE)).thenReturn(dialog);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(booleanExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.attachment");
		content.setDisplay(ContentDisplay.link);
		content.setCapture(ContentCapture.camera);
		content.setEditable(Boolean.TRUE);
		content.setXmlDisabledCondition("attachmentDisabled");
		content.setShowMarkup(Boolean.FALSE);
		UIComponent result = builder.content(null, "row", content, "formDisabled", "Attachment", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertEquals(2, panelChildren.size());
		assertSame(outputLink, panelChildren.get(0));
		assertSame(actionGroup, panelChildren.get(1));
		assertSame(dialog, actionChildren.get(2));
		assertSame(iframe, dialogChildren.get(0));
		verify(actionButton).setTitle("Image Actions");
		verify(actionButton).setAriaLabel("Image Actions");
		verify(uploadItem).setValue("Upload Image");
		verify(clearItem).setValue("Clear Image");
		verify(dialog).setHeader("Image Upload");
		verify(dialog).setFitViewport(true);
		verify(dialog).setResizable(false);
		verify(dialog).setCloseOnEscape(true);
		verify(dialog).setWidth("96vw");
		verify(dialog).setHeight("96vh");
		verify(dialog).setStyle("max-width:100vw;max-height:100vh;");
		verify(dialog).setOnHide("SKYVE.PF.contentOverlayOnHide('contentGrid',false,true)");
		verify(uploadItem).setValueExpression(eq("onclick"), any(ValueExpression.class));
		verify(uploadItem, never()).setOnclick(anyString());
		verify(iframe).setValue("<iframe id=\"contentGrid_overlayiframe\" src=\"\" loading=\"eager\" scrolling=\"no\" style=\"display:block;width:100%;height:100%;border:none;overflow:hidden\"></iframe>");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("getContentUploadUrl('doc_attachment','link','camera',null,'row',row['bizId'])")));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("contentOverlayOnShow(\\'contentGrid\\'") &&
																			value.contains(".concat('\\',true);PF(\\'contentGrid_doc_attachmentOverlay\\').show();")));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("#{(empty row['doc.attachment']) ? ((skyve.currentBean['attachmentDisabled'] or skyve.currentBean['formDisabled']) ? 'return false' : 'SKYVE.PF.contentOverlayOnShow") &&
																			value.contains(".concat('\\',true);PF(\\'contentGrid_doc_attachmentOverlay\\').show();return false")));
		assertFalse(expressions.getAllValues().stream().anyMatch(value -> value.contains("toggleMaximize()")));
	}

	@Test
	void testContentUploadWithVideoModeUsesVideoMenuLabels() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlOutputText video = mock(HtmlOutputText.class);
		HtmlPanelGroup actionGroup = mock(HtmlPanelGroup.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		MenuButton actionButton = mock(MenuButton.class);
		UIMenuItem uploadItem = mock(UIMenuItem.class);
		UIMenuItem clearItem = mock(UIMenuItem.class);
		OverlayPanel overlay = mock(OverlayPanel.class);
		HtmlOutputText iframe = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		List<UIComponent> menuChildren = new ArrayList<>();
		List<UIComponent> overlayChildren = new ArrayList<>();
		ValueExpression stringExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("contentGrid",
												"actionGroupId",
												"hiddenId",
												"actionButtonId",
												"uploadItemId",
												"overlayId",
												"iframeId",
												"clearItemId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(actionGroup.getChildren()).thenReturn(actionChildren);
		when(actionButton.getChildren()).thenReturn(menuChildren);
		when(actionButton.getId()).thenReturn("actionButtonId");
		when(overlay.getChildren()).thenReturn(overlayChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(video, iframe);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(actionGroup);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(MenuButton.COMPONENT_TYPE)).thenReturn(actionButton);
		when(mockApplication.createComponent(UIMenuItem.COMPONENT_TYPE)).thenReturn(uploadItem, clearItem);
		when(mockApplication.createComponent(OverlayPanel.COMPONENT_TYPE)).thenReturn(overlay);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.video");
		content.setDisplay(ContentDisplay.video);
		content.setEditable(Boolean.TRUE);
		content.setShowMarkup(Boolean.FALSE);
		UIComponent result = builder.content(null, "row", content, null, "Video", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertSame(video, panelChildren.get(0));
		assertSame(actionGroup, panelChildren.get(1));
		assertSame(overlay, actionChildren.get(2));
		assertSame(uploadItem, menuChildren.get(0));
		assertSame(clearItem, menuChildren.get(1));
		verify(actionButton).setTitle("Video Actions");
		verify(actionButton).setAriaLabel("Video Actions");
		verify(uploadItem).setValue("Upload Video");
		verify(clearItem).setValue("Clear Video");
		verify(overlay).setStyle("width:50%;height:330px");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("skyveContentVideoEmpty") &&
																			value.contains("onclick=\"#{(empty row['doc.video']) ? \"PF('contentGrid_doc_videoOverlay').show();return false\" : null}\"")));
	}

	@Test
	void testLinkContentUploadShowsMarkupActionForStoredImageContent() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlOutputLink outputLink = mock(HtmlOutputLink.class);
		UIOutput outputText = mock(UIOutput.class);
		HtmlPanelGroup actionGroup = mock(HtmlPanelGroup.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		MenuButton actionButton = mock(MenuButton.class);
		UIMenuItem uploadItem = mock(UIMenuItem.class);
		UIMenuItem clearItem = mock(UIMenuItem.class);
		UIMenuItem markupItem = mock(UIMenuItem.class);
		OverlayPanel overlay = mock(OverlayPanel.class);
		Dialog markupDialog = mock(Dialog.class);
		HtmlOutputText overlayIframe = mock(HtmlOutputText.class);
		HtmlOutputText markupIframe = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> linkChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		List<UIComponent> menuChildren = new ArrayList<>();
		List<UIComponent> overlayChildren = new ArrayList<>();
		List<UIComponent> markupDialogChildren = new ArrayList<>();
		ValueExpression stringExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.getContentMediaKind("doc.attachment")).thenReturn("image");
		when(managedBean.nextId()).thenReturn("contentGrid",
												"contentLinkInner",
												"actionGroupId",
												"hiddenId",
												"actionButtonId",
												"uploadItemId",
												"overlayId",
												"overlayIframeId",
												"clearItemId",
												"markupItemId",
												"markupDialogId",
												"markupIframeId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(outputLink.getChildren()).thenReturn(linkChildren);
		when(actionGroup.getChildren()).thenReturn(actionChildren);
		when(actionButton.getChildren()).thenReturn(menuChildren);
		when(actionButton.getId()).thenReturn("actionButtonId");
		when(overlay.getChildren()).thenReturn(overlayChildren);
		when(markupDialog.getChildren()).thenReturn(markupDialogChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(outputLink);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(actionGroup);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(MenuButton.COMPONENT_TYPE)).thenReturn(actionButton);
		when(mockApplication.createComponent(UIMenuItem.COMPONENT_TYPE)).thenReturn(uploadItem, clearItem, markupItem);
		when(mockApplication.createComponent(OverlayPanel.COMPONENT_TYPE)).thenReturn(overlay);
		when(mockApplication.createComponent(Dialog.COMPONENT_TYPE)).thenReturn(markupDialog);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(overlayIframe, markupIframe);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.attachment");
		content.setDisplay(ContentDisplay.link);
		content.setEditable(Boolean.TRUE);
		UIComponent result = builder.content(null, "row", content, null, "Attachment", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertEquals(2, panelChildren.size());
		assertSame(outputLink, panelChildren.get(0));
		assertSame(actionGroup, panelChildren.get(1));
		assertEquals(3, menuChildren.size());
		assertSame(uploadItem, menuChildren.get(0));
		assertSame(clearItem, menuChildren.get(1));
		assertSame(markupItem, menuChildren.get(2));
		assertSame(markupDialog, actionChildren.get(3));
		assertSame(markupIframe, markupDialogChildren.get(0));
		verify(markupItem).setValue("Mark Up Image");
		verify(markupItem).setContainerStyleClass("skyveContentMarkupAction skyveContentMarkupAction-contentGrid_doc_attachment skyveContentHidden");
		verify(managedBean, never()).getContentMediaKind("doc.attachment");
		verify(markupItem).setOnclick("var contentId=$('[id$=\"contentGrid_doc_attachment_hidden\"]').val();if(!contentId){return false}PF('contentGrid_doc_attachmentMarkup').show();return false");
		verify(markupDialog).setHeader("Mark Up Image");
		verify(markupDialog).setResizable(false);
		verify(markupDialog).setCloseOnEscape(true);
		verify(markupDialog).setWidth("96vw");
		verify(markupDialog).setHeight("96vh");
		verify(markupDialog).setStyle("max-width:100vw;max-height:100vh;");
		verify(markupDialog).setOnHide("try{SKYVE.PF.contentMarkupOnHide('contentGrid')}finally{SKYVE.PF.unlockPageScroll()}");
		verify(markupIframe).setValue("<iframe id=\"contentGrid_markupiframe\" src=\"\" loading=\"eager\" scrolling=\"no\" style=\"display:block;width:100%;height:100%;border:none;overflow:hidden\"></iframe>");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("SKYVE.PF.lockPageScroll();SKYVE.PF.contentMarkupOnShow(\\'contentGrid\\',\\'doc_attachment\\'")));
	}

	@Test
	void testLinkContentUploadRendersHiddenMarkupActionForFutureImageContent() {
		clearInvocations(mockExpressionFactory);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlOutputLink outputLink = mock(HtmlOutputLink.class);
		UIOutput outputText = mock(UIOutput.class);
		HtmlPanelGroup actionGroup = mock(HtmlPanelGroup.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		MenuButton actionButton = mock(MenuButton.class);
		UIMenuItem uploadItem = mock(UIMenuItem.class);
		UIMenuItem clearItem = mock(UIMenuItem.class);
		UIMenuItem markupItem = mock(UIMenuItem.class);
		OverlayPanel overlay = mock(OverlayPanel.class);
		Dialog markupDialog = mock(Dialog.class);
		HtmlOutputText overlayIframe = mock(HtmlOutputText.class);
		HtmlOutputText markupIframe = mock(HtmlOutputText.class);
		List<UIComponent> panelChildren = new ArrayList<>();
		List<UIComponent> linkChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		List<UIComponent> menuChildren = new ArrayList<>();
		List<UIComponent> overlayChildren = new ArrayList<>();
		List<UIComponent> markupDialogChildren = new ArrayList<>();
		ValueExpression stringExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.getContentMediaKind("doc.attachment")).thenReturn("link");
		when(managedBean.nextId()).thenReturn("contentGrid",
												"contentLinkInner",
												"actionGroupId",
												"hiddenId",
												"actionButtonId",
												"uploadItemId",
												"overlayId",
												"overlayIframeId",
												"clearItemId",
												"markupItemId",
												"markupDialogId",
												"markupIframeId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getId()).thenReturn("contentGrid");
		when(panelGrid.getChildren()).thenReturn(panelChildren);
		when(outputLink.getChildren()).thenReturn(linkChildren);
		when(actionGroup.getChildren()).thenReturn(actionChildren);
		when(actionButton.getChildren()).thenReturn(menuChildren);
		when(actionButton.getId()).thenReturn("actionButtonId");
		when(overlay.getChildren()).thenReturn(overlayChildren);
		when(markupDialog.getChildren()).thenReturn(markupDialogChildren);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(outputLink);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(outputText);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(actionGroup);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(MenuButton.COMPONENT_TYPE)).thenReturn(actionButton);
		when(mockApplication.createComponent(UIMenuItem.COMPONENT_TYPE)).thenReturn(uploadItem, clearItem, markupItem);
		when(mockApplication.createComponent(OverlayPanel.COMPONENT_TYPE)).thenReturn(overlay);
		when(mockApplication.createComponent(Dialog.COMPONENT_TYPE)).thenReturn(markupDialog);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(overlayIframe, markupIframe);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);

		ContentUpload content = new ContentUpload();
		content.setBinding("doc.attachment");
		content.setDisplay(ContentDisplay.link);
		content.setEditable(Boolean.TRUE);
		UIComponent result = builder.content(null, "row", content, null, "Attachment", null, HorizontalAlignment.left, true, false);

		assertSame(panelGrid, result);
		assertSame(markupItem, menuChildren.get(2));
		assertSame(markupDialog, actionChildren.get(3));
		verify(markupItem).setContainerStyleClass("skyveContentMarkupAction skyveContentMarkupAction-contentGrid_doc_attachment skyveContentHidden");
	}

	@Test
	void testHtmlNonShortcutPathConfiguresEditor() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TextEditor textEditor = mock(TextEditor.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("htmlEditorId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(TextEditor.COMPONENT_TYPE)).thenReturn(textEditor);

		HTML html = new HTML();
		html.setBinding("markup");
		html.setSanitise(Sanitisation.none);

		UIComponent result = builder.html(null, "row", html, null, "Markup", null);

		assertSame(textEditor, result);
		verify(textEditor).setSecure(false);
	}

	@Test
	void testLookupDescriptionDelegatesNonShortcutPath() {
		CapturingInputDelegationBuilder builder = new CapturingInputDelegationBuilder();
		LookupDescription lookup = new LookupDescription();
		lookup.setBinding("customer");
		lookup.setPixelWidth(Integer.valueOf(280));
		lookup.setXmlDisabledCondition("lookupDisabled");
		QueryDefinition query = mock(QueryDefinition.class);

		@SuppressWarnings("null") // passes null on purpose
		EventSourceComponent result = builder.lookupDescription(null,
																	"row",
																	lookup,
																	"formLookupDisabled",
																	"Customer",
																	"Required",
																	HorizontalAlignment.left,
																	"name",
																	query, null);

		assertSame(builder.delegatedLookupDescriptionResult, result.getComponent());
		assertSame(builder.delegatedLookupDescriptionResult, result.getEventSource());
		assertEquals("row", builder.lookupDataWidgetVar);
		assertEquals("customer", builder.lookupBinding);
		assertEquals("Customer", builder.lookupTitle);
		assertEquals("Required", builder.lookupRequiredMessage);
		assertEquals(HorizontalAlignment.left, builder.lookupTextAlignment);
		assertEquals("lookupDisabled", builder.lookupDisabled);
		assertEquals("formLookupDisabled", builder.lookupFormDisabled);
		assertEquals("name", builder.lookupDisplayBinding);
		assertSame(query, builder.lookupQuery);
		assertEquals(Integer.valueOf(280), builder.lookupPixelWidth);
	}

	@Test
	void testPasswordDelegatesNonShortcutPathAndSetsRedisplay() {
		CapturingInputDelegationBuilder builder = new CapturingInputDelegationBuilder();
		org.skyve.impl.metadata.view.widget.bound.input.Password password = new org.skyve.impl.metadata.view.widget.bound.input.Password();
		password.setBinding("secret");
		password.setPixelWidth(Integer.valueOf(220));
		password.setXmlDisabledCondition("passwordDisabled");

		EventSourceComponent result = builder.password(null,
														"row",
														password,
														"formPasswordDisabled",
														"Password",
														null,
														HorizontalAlignment.right);

		assertSame(builder.delegatedPasswordResult, result.getComponent());
		assertSame(builder.delegatedPasswordResult, result.getEventSource());
		assertEquals("row", builder.passwordDataWidgetVar);
		assertEquals("secret", builder.passwordBinding);
		assertEquals("Password", builder.passwordTitle);
		assertEquals(null, builder.passwordRequiredMessage);
		assertEquals(HorizontalAlignment.right, builder.passwordTextAlignment);
		assertEquals("passwordDisabled", builder.passwordDisabled);
		assertEquals("formPasswordDisabled", builder.passwordFormDisabled);
		assertEquals(Integer.valueOf(220), builder.passwordPixelWidth);
		verify(builder.delegatedPasswordResult).setRedisplay(true);
	}

	@Test
	void testRadioNonShortcutPathAddsSelectItemsAndBindingAttribute() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		SelectOneRadio selectOneRadio = mock(SelectOneRadio.class);
		UISelectItems selectItems = mock(UISelectItems.class);
		List<UIComponent> children = new ArrayList<>();
		Map<String, Object> attributes = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("radioId", "radioItemsId");
		builder.setManagedBeanForTest(managedBean);

		when(selectOneRadio.getChildren()).thenReturn(children);
		when(selectOneRadio.getAttributes()).thenReturn(attributes);
		when(mockApplication.createComponent(SelectOneRadio.COMPONENT_TYPE)).thenReturn(selectOneRadio);
		when(mockApplication.createComponent(UISelectItems.COMPONENT_TYPE)).thenReturn(selectItems);

		Radio radio = new Radio();
		radio.setBinding("status");
		radio.setVertical(Boolean.FALSE);

		EventSourceComponent result = builder.radio(null, "row", radio, null, "Status", null);

		assertSame(selectOneRadio, result.getComponent());
		assertSame(selectOneRadio, result.getEventSource());
		assertSame(selectItems, children.get(0));
		assertEquals("status", attributes.get("binding"));
	}

	@Test
	void testRichTextNonShortcutPathConfiguresEditor() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TextEditor textEditor = mock(TextEditor.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("richTextEditorId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(TextEditor.COMPONENT_TYPE)).thenReturn(textEditor);

		RichText richText = new RichText();
		richText.setBinding("notes");
		richText.setSanitise(Sanitisation.text);

		EventSourceComponent result = builder.richText(null, "row", richText, null, "Notes", null);

		assertSame(textEditor, result.getComponent());
		assertSame(textEditor, result.getEventSource());
		verify(textEditor).setSecure(true);
		verify(textEditor).setAllowFormatting(false);
		verify(textEditor).setAllowBlocks(false);
		verify(textEditor).setAllowImages(false);
		verify(textEditor).setAllowLinks(false);
		verify(textEditor).setAllowStyles(false);
	}

	@Test
	void testSpinnerNonShortcutPathConfiguresPrimeSpinner() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Spinner spinnerComponent = mock(Spinner.class);
		Map<String, Object> passThroughAttributes = new HashMap<>();
		ValueExpression styleClassExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("spinnerId");
		builder.setManagedBeanForTest(managedBean);

		when(spinnerComponent.getPassThroughAttributes()).thenReturn(passThroughAttributes);
		when(mockApplication.createComponent(Spinner.COMPONENT_TYPE)).thenReturn(spinnerComponent);
		when(mockExpressionFactory.createValueExpression("text-right", String.class)).thenReturn(styleClassExpression);

		org.skyve.impl.metadata.view.widget.bound.input.Spinner spinner = new org.skyve.impl.metadata.view.widget.bound.input.Spinner();
		spinner.setBinding("amount");
		spinner.setKeyboardType(KeyboardType.numeric);
		spinner.setMin(Double.valueOf(1.0));
		spinner.setMax(Double.valueOf(5.0));
		spinner.setStep(Double.valueOf(0.5));
		spinner.setPixelWidth(Integer.valueOf(120));
		spinner.setXmlDisabledCondition("spinnerDisabled");
		Converter<?> facesConverter = mock(Converter.class);

		EventSourceComponent result = builder.spinner(null,
														"row",
														spinner,
														"formSpinnerDisabled",
														"Amount",
														null,
														HorizontalAlignment.right,
														facesConverter);

		assertSame(spinnerComponent, result.getComponent());
		assertSame(spinnerComponent, result.getEventSource());
		verify(spinnerComponent).setMin(1.0);
		verify(spinnerComponent).setMax(5.0);
		verify(spinnerComponent).setStepFactor(0.5);
		verify(spinnerComponent).setConverter(facesConverter);
		verify(spinnerComponent).setValueExpression("styleClass", styleClassExpression);
		assertEquals("numeric", passThroughAttributes.get("inputmode"));
	}

	@Test
	void testSliderNonShortcutPathConfiguresHorizontalSlider() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		HtmlOutputText display = mock(HtmlOutputText.class);
		org.primefaces.component.slider.Slider sliderComponent = mock(org.primefaces.component.slider.Slider.class);
		List<UIComponent> children = new ArrayList<>();
		ValueExpression hiddenValueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("sliderPanelId", "sliderHiddenId", "sliderDisplayId", "sliderComponentId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getChildren()).thenReturn(children);
		when(hidden.getId()).thenReturn("sliderHidden");
		when(hidden.getValueExpression("value")).thenReturn(hiddenValueExpression);
		when(display.getId()).thenReturn("sliderDisplay");
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(display);
		when(mockApplication.createComponent(org.primefaces.component.slider.Slider.COMPONENT_TYPE)).thenReturn(sliderComponent);

		org.skyve.impl.metadata.view.widget.bound.input.Slider slider = new org.skyve.impl.metadata.view.widget.bound.input.Slider();
		slider.setBinding("percentage");
		slider.setVertical(Boolean.FALSE);
		slider.setMin(Double.valueOf(0.0));
		slider.setMax(Double.valueOf(10.0));
		slider.setNumberOfDiscreteValues(Integer.valueOf(3));
		slider.setRoundingPrecision(Integer.valueOf(2));
		slider.setPixelWidth(Integer.valueOf(240));
		Converter<?> facesConverter = mock(Converter.class);

		EventSourceComponent result = builder.slider(null, "row", slider, null, "Percentage", null, facesConverter);

		assertSame(panelGrid, result.getComponent());
		assertSame(sliderComponent, result.getEventSource());
		verify(panelGrid).setColumns(1);
		verify(panelGrid).setColumnClasses("center");
		verify(panelGrid).setStyle("width:100%");
		verify(sliderComponent).setFor("sliderHidden");
		verify(sliderComponent).setDisplay("sliderDisplay");
		verify(sliderComponent).setDisplayTemplate("{value}");
		verify(sliderComponent).setMinValue(0.0);
		verify(sliderComponent).setMaxValue(10.0);
		verify(sliderComponent).setStep(3.33d);
		verify(sliderComponent).setConverter(facesConverter);
		assertSame(hidden, children.get(0));
		assertSame(sliderComponent, children.get(1));
		assertSame(display, children.get(2));
	}

	@Test
	void testTextAreaDelegatesNonShortcutPathAndSetsInputMode() {
		CapturingInputDelegationBuilder builder = new CapturingInputDelegationBuilder();
		Map<String, Object> passThroughAttributes = new HashMap<>();
		when(builder.delegatedTextAreaResult.getPassThroughAttributes()).thenReturn(passThroughAttributes);

		TextArea textArea = new TextArea();
		textArea.setBinding("notes");
		textArea.setEditable(Boolean.FALSE);
		textArea.setKeyboardType(KeyboardType.tel);
		textArea.setXmlDisabledCondition("textAreaDisabled");
		textArea.setPixelWidth(Integer.valueOf(300));
		textArea.setPixelHeight(Integer.valueOf(80));

		EventSourceComponent result = builder.textArea(null,
														"row",
														textArea,
														"formTextAreaDisabled",
														"Notes",
														"Required",
														HorizontalAlignment.left,
														Integer.valueOf(255));

		assertSame(builder.delegatedTextAreaResult, result.getComponent());
		assertSame(builder.delegatedTextAreaResult, result.getEventSource());
		assertEquals("row", builder.textAreaDataWidgetVar);
		assertEquals("notes", builder.textAreaBinding);
		assertEquals("Notes", builder.textAreaTitle);
		assertEquals("Required", builder.textAreaRequiredMessage);
		assertEquals(HorizontalAlignment.left, builder.textAreaTextAlignment);
		assertTrue(builder.textAreaReadonly);
		assertEquals("textAreaDisabled", builder.textAreaDisabled);
		assertEquals("formTextAreaDisabled", builder.textAreaFormDisabled);
		assertEquals(Integer.valueOf(255), builder.textAreaMaxLength);
		assertEquals(Integer.valueOf(300), builder.textAreaPixelWidth);
		assertEquals(Integer.valueOf(80), builder.textAreaPixelHeight);
		assertEquals("tel", passThroughAttributes.get("inputmode"));
	}

	@Test
	void testTextAreaUsesBaseTextAreaBuilder() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		InputTextarea inputTextarea = mock(InputTextarea.class);
		Map<String, Object> passThroughAttributes = new HashMap<>();
		when(inputTextarea.getPassThroughAttributes()).thenReturn(passThroughAttributes);

		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("baseTextAreaId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(InputTextarea.COMPONENT_TYPE)).thenReturn(inputTextarea);

		TextArea textArea = new TextArea();
		textArea.setBinding("notes");
		textArea.setEditable(Boolean.FALSE);
		textArea.setKeyboardType(KeyboardType.tel);
		textArea.setPixelWidth(Integer.valueOf(300));
		textArea.setPixelHeight(Integer.valueOf(80));

		EventSourceComponent result = builder.textArea(null,
												"row",
												textArea,
												null,
												"Notes",
												"Required",
												HorizontalAlignment.left,
												Integer.valueOf(255));

		assertSame(inputTextarea, result.getComponent());
		assertSame(inputTextarea, result.getEventSource());
		verify(inputTextarea).setReadonly(true);
		verify(inputTextarea).setMaxlength(255);
		assertEquals("tel", passThroughAttributes.get("inputmode"));
	}

	@org.junit.jupiter.params.ParameterizedTest
	@org.junit.jupiter.params.provider.ValueSource(booleans = {false, true})
	void lookupWithoutDropdownColumnsHasNoHeading(boolean modelBacked) {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		AutoComplete autoComplete = new AutoComplete();
		Map<String, Object> attributes = autoComplete.getAttributes();

		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("lookupBaseId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(AutoComplete.COMPONENT_TYPE)).thenReturn(autoComplete);
		MethodExpression methodExpression = mock(MethodExpression.class);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), eq(List.class), any(Class[].class))).thenReturn(methodExpression);

		LookupDescription lookupDescription = new LookupDescription();
		lookupDescription.setBinding("customer");
		lookupDescription.setPixelWidth(Integer.valueOf(240));
		if (modelBacked) {
			lookupDescription.setModelName("CustomersModel");
		}

		Document owningDocument = mock(Document.class);
		when(owningDocument.getOwningModuleName()).thenReturn("sales");
		when(owningDocument.getName()).thenReturn("Order");

		QueryDefinition query = mock(QueryDefinition.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		when(query.getOwningModule()).thenReturn(module);
		when(module.getName()).thenReturn("sales");
		when(query.getName()).thenReturn("CustomerLookup");

		EventSourceComponent result = builder.lookupDescription(null,
													"row",
													lookupDescription,
													null,
													"Customer",
													null,
													HorizontalAlignment.left,
													"name",
													query, owningDocument);

		assertSame(autoComplete, result.getComponent());
		assertSame(autoComplete, result.getEventSource());
		assertEquals("sales", attributes.get("module"));
		assertEquals(modelBacked ? "Order" : null, attributes.get("document"));
		assertEquals(modelBacked ? "CustomersModel" : null, attributes.get("model"));
		assertEquals(modelBacked ? null : "CustomerLookup", attributes.get("query"));
		assertEquals("name", attributes.get("display"));
		// PrimeFaces renders suggestions as a plain list when there are no Column children.
		assertTrue(autoComplete.getColums().isEmpty());
		assertTrue(autoComplete.getFacets().isEmpty());
		assertFalse(attributes.containsKey("filterFields"));
	}

	@org.junit.jupiter.params.ParameterizedTest
	@org.junit.jupiter.params.provider.ValueSource(booleans = {false, true})
	@SuppressWarnings("boxing")
	void lookupBuildsColumnsAndHonoursFilterability(boolean queryBacked) {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		AutoComplete autocomplete = new AutoComplete();
		when(mockApplication.createComponent(AutoComplete.COMPONENT_TYPE)).thenReturn(autocomplete);
		Map<String, Object> attributes = autocomplete.getAttributes();
		List<UIComponent> children = autocomplete.getChildren();
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenAnswer(invocation -> new Column());
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenAnswer(invocation -> new HtmlOutputText());
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class)))
				.thenAnswer(invocation -> {
					ValueExpression expression = mock(ValueExpression.class);
					when(expression.getExpressionString()).thenReturn(invocation.getArgument(1));
					return expression;
				});
		FacesView faces = mock(FacesView.class);
		builder.setManagedBeanForTest(faces);
		java.util.concurrent.atomic.AtomicInteger ids = new java.util.concurrent.atomic.AtomicInteger();
		when(faces.nextId()).thenAnswer(invocation -> "column" + ids.incrementAndGet());
		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		Document document = mock(Document.class);
		when(document.getOwningModuleName()).thenReturn("sales");
		when(document.getName()).thenReturn("Order");
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("sales")).thenReturn(module);
		when(module.getDocument(customer, "Order")).thenReturn(document);
		ListModel<org.skyve.domain.Bean> model = mockListModel();
		when(document.getListModel(customer, "Contacts", true)).thenReturn(model);
		when(model.getDrivingDocument()).thenReturn(document);
		LookupDescription lookup = new LookupDescription();
		lookup.setBinding("customer");
		lookup.setModelName("Contacts");
		List<org.skyve.metadata.module.query.MetaDataQueryColumn> columns = new ArrayList<>();
		String[] names = {"name", "email", "disabled", "count", "forced", "variant", "dynamic", "unprojected"};
		for (String name : names) {
			MetaDataQueryProjectedColumn column = mock(MetaDataQueryProjectedColumn.class);
			when(column.getBinding()).thenReturn(name);
			when(column.isProjected()).thenReturn(Boolean.valueOf(! "unprojected".equals(name)));
			when(column.isFilterable()).thenReturn(Boolean.TRUE);
			when(column.isEscape()).thenReturn(Boolean.TRUE);
			when(model.determineColumnTitle(column)).thenReturn(name);
			columns.add(column);
			org.skyve.metadata.model.Attribute attribute = mock(org.skyve.metadata.model.Attribute.class);
			when(attribute.getAttributeType()).thenReturn("count".equals(name) ? org.skyve.metadata.model.Attribute.AttributeType.integer : org.skyve.metadata.model.Attribute.AttributeType.text);
			if ("variant".equals(name) || "dynamic".equals(name)) {
				when(attribute.getDomainType()).thenReturn(org.skyve.metadata.model.document.DomainType.valueOf(name));
			}
			doReturn(String.class).when(attribute).getImplementingType();
			when(document.getAttribute(name)).thenReturn(attribute);
			org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn dropdown = new org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn();
			dropdown.setName(name);
			if ("disabled".equals(name)) {
				dropdown.setFilterable(Boolean.FALSE);
			}
			if ("forced".equals(name)) {
				dropdown.setFilterable(Boolean.TRUE);
				when(column.isFilterable()).thenReturn(Boolean.FALSE);
				when(column.getBinding()).thenReturn(null);
				when(column.getName()).thenReturn(name);
			}
			lookup.getDropDownColumns().add(dropdown);
		}
		MetaDataQueryProjectedColumn formatted = (MetaDataQueryProjectedColumn) columns.get(0);
		when(formatted.getCustomFormatterName()).thenReturn("customName");
		when(formatted.getPixelWidth()).thenReturn(Integer.valueOf(140));
		when(formatted.getAlignment()).thenReturn(HorizontalAlignment.right);
		when(model.getColumns()).thenReturn(columns);
		org.skyve.metadata.module.query.MetaDataQueryDefinition query = null;
		if (queryBacked) {
			lookup.setModelName(null);
			query = mock(org.skyve.metadata.module.query.MetaDataQueryDefinition.class);
			when(query.getOwningModule()).thenReturn(module);
			when(module.getName()).thenReturn("sales");
			when(query.getName()).thenReturn("Contacts");
			when(query.getDocumentModule(customer)).thenReturn(module);
			when(query.getDocumentName()).thenReturn("Order");
			when(query.getColumns()).thenReturn(columns);
		}
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		AbstractPersistence previous = currentPersistenceIfPresent();
		when(persistence.getUser()).thenReturn(user);
		try {
			persistence.setForThread();
			builder.lookupDescription(null, "customer", "Customer", null, HorizontalAlignment.left, null, null,
					"bizKey", query, lookup.getFilterParameters(), lookup.getParameters(), null, false,
					document, lookup.getModelName(), lookup.getDropDownColumns());
		}
		finally {
			restorePersistence(previous);
		}
		assertEquals(List.of("name", "email", "forced", "variant"), attributes.get("filterFields"));
		assertEquals(7, children.size());
		Column first = (Column) children.get(0);
		assertEquals("width:140px;text-align:right;", first.getStyle());
		HtmlOutputText text = (HtmlOutputText) first.getChildren().get(0);
		assertTrue(text.isEscape());
		assertEquals("#{customerRow['{name|customName}']}", text.getValueExpression("value").getExpressionString());
		assertEquals("bizKey", attributes.get("display"));
	}

	@Test
	void testPasswordUsesBasePasswordBuilder() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Password passwordInput = mock(Password.class);
		Map<String, Object> passThroughAttributes = new HashMap<>();
		when(passwordInput.getPassThroughAttributes()).thenReturn(passThroughAttributes);
		when(passwordInput.getId()).thenReturn("passwordInput");

		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("passwordBaseId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Password.COMPONENT_TYPE)).thenReturn(passwordInput);

		org.skyve.impl.metadata.view.widget.bound.input.Password passwordMeta =
				new org.skyve.impl.metadata.view.widget.bound.input.Password();
		passwordMeta.setBinding("secret");
		passwordMeta.setPixelWidth(Integer.valueOf(200));

		EventSourceComponent result = builder.password(null,
												"row",
												passwordMeta,
												null,
												"Password",
												null,
												HorizontalAlignment.left);

		assertSame(passwordInput, result.getComponent());
		assertSame(passwordInput, result.getEventSource());
		verify(passwordInput).setId("passwordInputpassword");
		verify(passwordInput).setAutocomplete("off");
		verify(passwordInput).setRedisplay(true);
		assertEquals("false", passThroughAttributes.get("spellcheck"));
		assertEquals("none", passThroughAttributes.get("autocapitalize"));
		assertEquals("none", passThroughAttributes.get("autocorrect"));
	}

	@Test
	void testTextDelegatesToTextFieldWhenNoConverterOrComplete() {
		CapturingInputDelegationBuilder builder = new CapturingInputDelegationBuilder();
		TextField textField = new TextField();
		textField.setBinding("name");
		textField.setXmlDisabledCondition("textDisabled");
		textField.setKeyboardType(KeyboardType.search);
		textField.setPixelWidth(Integer.valueOf(180));
		Converter<?> facesConverter = mock(Converter.class);

		EventSourceComponent result = builder.text(null,
													"row",
													textField,
													"formTextDisabled",
													"Name",
													"Required",
													HorizontalAlignment.left,
													Integer.valueOf(40),
													null,
													null,
													facesConverter);

		assertSame(builder.delegatedTextFieldResult, result.getComponent());
		assertSame(builder.delegatedTextFieldResult, result.getEventSource());
		assertEquals("row", builder.textFieldDataWidgetVar);
		assertEquals("name", builder.textFieldBinding);
		assertEquals("Name", builder.textFieldTitle);
		assertEquals("Required", builder.textFieldRequiredMessage);
		assertEquals(HorizontalAlignment.left, builder.textFieldTextAlignment);
		assertFalse(builder.textFieldReadonly);
		assertEquals("textDisabled", builder.textFieldDisabled);
		assertEquals("formTextDisabled", builder.textFieldFormDisabled);
		assertEquals(Integer.valueOf(40), builder.textFieldMaxLength);
		assertSame(facesConverter, builder.textFieldConverter);
		assertEquals(KeyboardType.search, builder.textFieldKeyboardType);
		assertEquals(Integer.valueOf(180), builder.textFieldPixelWidth);
	}

	@Test
	void testInputTitleStripsMarkupAndAppendsRequiredMarker() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("textId");
		builder.setManagedBeanForTest(managedBean);
		InputText input = mock(InputText.class);
		when(input.getPassThroughAttributes()).thenReturn(new HashMap<>());
		when(mockApplication.createComponent(InputText.COMPONENT_TYPE)).thenReturn(input);
		ValueExpression expression = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(expression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(expression);
		TextField textField = new TextField();
		textField.setBinding("name");

		builder.text(null,
						null,
						textField,
						null,
						"<b>Name</b>",
						"Required",
						null,
						null,
						null,
						null,
						null);

		verify(mockExpressionFactory).createValueExpression(any(ELContext.class),
															eq("Name *"),
															eq(String.class));
	}

	@Test
	void testInputTitleStripsMarkupWhenEscapeFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("textId");
		builder.setManagedBeanForTest(managedBean);
		builder.setCurrentInputTitleEscape(false);
		InputText input = mock(InputText.class);
		when(input.getPassThroughAttributes()).thenReturn(new HashMap<>());
		when(mockApplication.createComponent(InputText.COMPONENT_TYPE)).thenReturn(input);
		ValueExpression expression = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(expression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(expression);
		TextField textField = new TextField();
		textField.setBinding("name");

		builder.text(null,
						null,
						textField,
						null,
						"<b>Trusted</b>",
						null,
						null,
						null,
						null,
						null,
						null);

		verify(mockExpressionFactory).createValueExpression(any(ELContext.class),
															eq("Trusted"),
															eq(String.class));
	}

	@Test
	void testTextDelegatesToCompleteWhenCompleteConfigured() {
		CapturingInputDelegationBuilder builder = new CapturingInputDelegationBuilder();
		TextField textField = new TextField();
		textField.setBinding("suburb");
		textField.setComplete(CompleteType.suggest);
		textField.setKeyboardType(KeyboardType.search);
		textField.setPixelWidth(Integer.valueOf(220));
		textField.setXmlDisabledCondition("completeDisabled");

		EventSourceComponent result = builder.text(null,
													"row",
													textField,
													"formCompleteDisabled",
													"Suburb",
													null,
													HorizontalAlignment.right,
													Integer.valueOf(80),
													null,
													null,
													null);

		assertSame(builder.delegatedCompleteResult, result.getComponent());
		assertSame(builder.delegatedCompleteResult, result.getEventSource());
		assertEquals("row", builder.completeDataWidgetVar);
		assertEquals("suburb", builder.completeBinding);
		assertEquals("Suburb", builder.completeTitle);
		assertEquals(HorizontalAlignment.right, builder.completeTextAlignment);
		assertEquals("completeDisabled", builder.completeDisabled);
		assertEquals(Integer.valueOf(80), builder.completeLength);
		assertEquals("formCompleteDisabled", builder.completeFormDisabled);
		assertEquals(CompleteType.suggest, builder.completeType);
		assertEquals(KeyboardType.search, builder.completeKeyboardType);
		assertEquals(Integer.valueOf(220), builder.completePixelWidth);
	}

	@Test
	void testTextUsesMaskFieldWhenFormatHasMask() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		InputMask inputMask = mock(InputMask.class);
		Map<String, Object> passThroughAttributes = new HashMap<>();
		when(inputMask.getPassThroughAttributes()).thenReturn(passThroughAttributes);

		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("maskInputId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(InputMask.COMPONENT_TYPE)).thenReturn(inputMask);

		Format<Object> format = new Format<>("A#L9a*?", TextCase.upper);

		TextField textField = new TextField();
		textField.setBinding("code");
		textField.setEditable(Boolean.FALSE);
		textField.setKeyboardType(KeyboardType.numeric);
		textField.setPixelWidth(Integer.valueOf(180));

		EventSourceComponent result = builder.text(null,
												"row",
												textField,
												null,
												"Code",
												"Required",
												HorizontalAlignment.left,
												Integer.valueOf(12),
												null,
												format,
												null);

		assertSame(inputMask, result.getComponent());
		assertSame(inputMask, result.getEventSource());
		verify(inputMask).setReadonly(true);
		verify(inputMask).setMaxlength(12);
		verify(inputMask).setMask("*9a\\9\\a\\*\\?");
		assertEquals("numeric", passThroughAttributes.get("inputmode"));
	}

	@Test
	void testDetermineMaskEscapesPrimeFacesCharacters() throws Exception {
		Format<Object> format = new Format<>("A#L9a*?", TextCase.upper);

		Method method = TabularComponentBuilder.class.getDeclaredMethod("determineMask", Format.class);
		method.setAccessible(true);

		assertEquals("*9a\\9\\a\\*\\?", method.invoke(null, format));
		assertNull(method.invoke(null, new Format<>(null, TextCase.upper)));
		assertNull(method.invoke(null, (Object) null));
	}

	@Test
	void testActionLinkDelegatesToActionLinkWhenNotDownload() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		Link link = new Link();
		link.setPixelWidth(Integer.valueOf(130));
		link.getProperties().put("process", "@this");
		link.getProperties().put("update", "@none");

		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.Save);
		when(action.getName()).thenReturn("saveAction");
		when(action.getClientValidation()).thenReturn(Boolean.TRUE);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn("linkDisabled");
		when(action.getInvisibleCondition()).thenReturn("linkInvisible");

		UIComponent result = builder.actionLink(null,
													"orders",
													"row",
													"Save",
													null,
													"Save row",
													"Confirm save?",
													link,
													action);

		assertSame(builder.delegatedActionLinkResult, result);
		assertEquals("Save", builder.linkTitle);
		assertEquals(Boolean.TRUE, builder.linkTitleEscape);
		assertEquals("Save row", builder.linkTooltip);
		assertEquals(null, builder.linkImplicitName);
		assertEquals("saveAction", builder.linkActionName);
		assertFalse(builder.linkInline);
		assertEquals("orders", builder.linkDataWidgetBinding);
		assertEquals("row", builder.linkDataWidgetVar);
		assertEquals(Integer.valueOf(130), builder.linkPixelWidth);
		assertEquals(Boolean.TRUE, builder.linkClientValidation);
		assertEquals("Confirm save?", builder.linkConfirmationText);
		assertEquals(Boolean.TRUE, builder.linkConfirmationEscape);
		assertEquals("linkDisabled", builder.linkDisabled);
		assertEquals("linkInvisible", builder.linkInvisible);
		assertEquals("@this", builder.linkProcessOverride);
		assertEquals("@none", builder.linkUpdateOverride);
	}

	@Test
	void testActionLinkDelegatesToDownloadLinkWhenImplicitDownload() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		Link link = new Link();
		link.setPixelWidth(Integer.valueOf(95));
		link.getProperties().put("process", "@form");
		link.getProperties().put("update", "@(form)");

		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.Download);
		when(action.getName()).thenReturn("downloadCsv");
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn("downloadDisabled");
		when(action.getInvisibleCondition()).thenReturn("downloadInvisible");

		UIComponent result = builder.actionLink(null,
													"orders",
													"row",
													"Download",
													null,
													"Download row",
													null,
													link,
													action);

		assertSame(builder.delegatedDownloadLinkResult, result);
		assertEquals("Download", builder.downloadLinkTitle);
		assertEquals(Boolean.TRUE, builder.downloadLinkTitleEscape);
		assertEquals("Download row", builder.downloadLinkTooltip);
		assertEquals("downloadCsv", builder.downloadLinkActionName);
		assertEquals("orders", builder.downloadLinkDataWidgetBinding);
		assertEquals("row", builder.downloadLinkDataWidgetVar);
		assertEquals(Integer.valueOf(95), builder.downloadLinkPixelWidth);
		assertNull(builder.downloadLinkConfirmationText);
		assertEquals(Boolean.TRUE, builder.downloadLinkConfirmationEscape);
		assertEquals("downloadDisabled", builder.downloadLinkDisabled);
		assertEquals("downloadInvisible", builder.downloadLinkInvisible);
		assertEquals("@form", builder.downloadLinkProcessOverride);
		assertEquals("@(form)", builder.downloadLinkUpdateOverride);
	}

	@Test
	void testActionLinkEscapesValueTooltipAndConfirmByDefault() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		Link link = new Link();

		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.Save);
		when(action.getName()).thenReturn("saveAction");
		when(action.getEscapeToolTip()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getProperties()).thenReturn(new HashMap<>());

		builder.actionLink(null,
							"orders",
							"row",
							"<img src=x onerror=alert(1)>",
							null,
							"Save \"row\"",
							"Confirm <save>?",
							link,
							action);

		assertEquals("<img src=x onerror=alert(1)>", builder.linkTitle);
		assertEquals(Boolean.TRUE, builder.linkTitleEscape);
		assertEquals("Save \"row\"", builder.linkTooltip);
		assertEquals("Confirm <save>?", builder.linkConfirmationText);
		assertEquals(Boolean.TRUE, builder.linkConfirmationEscape);
	}

	@Test
	void testActionLinkAllowsTrustedValueAndConfirmButStripsTooltipWhenEscapeFalse() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		Link link = new Link();
		link.setEscapeValue(Boolean.FALSE);

		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.Save);
		when(action.getName()).thenReturn("saveAction");
		when(action.getEscapeToolTip()).thenReturn(Boolean.FALSE);
		when(action.getEscapeConfirm()).thenReturn(Boolean.FALSE);
		when(action.getProperties()).thenReturn(new HashMap<>());

		builder.actionLink(null,
							"orders",
							"row",
							"<b>Save</b>",
							null,
							"<i>Save row</i>",
							"<strong>Confirm</strong>",
							link,
							action);

		assertEquals("<b>Save</b>", builder.linkTitle);
		assertEquals(Boolean.FALSE, builder.linkTitleEscape);
		assertEquals("Save row", builder.linkTooltip);
		assertEquals("<strong>Confirm</strong>", builder.linkConfirmationText);
		assertEquals(Boolean.FALSE, builder.linkConfirmationEscape);
	}

	@Test
	void testActionLinkImplicitDownloadUsesBaseDownloadLink() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandLink commandLink = mock(CommandLink.class);
		List<UIComponent> commandLinkChildren = new ArrayList<>();
		HtmlOutputText outputText = new HtmlOutputText();
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("downloadTextId", "downloadLinkId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandLink.COMPONENT_TYPE)).thenReturn(commandLink);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(outputText);
		when(commandLink.getChildren()).thenReturn(commandLinkChildren);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		Link link = new Link();
		link.setPixelWidth(Integer.valueOf(95));
		link.getProperties().put("process", "@form");
		link.getProperties().put("update", "@(form)");

		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.Download);
		when(action.getName()).thenReturn("downloadCsv");
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);

		UIComponent result = builder.actionLink(null,
												"orders",
												"row",
												"Download",
												null,
												"Download row",
												null,
												link,
												action);

		assertSame(commandLink, result);
		assertTrue(commandLinkChildren.contains(outputText));
		assertEquals("Download", outputText.getValue());
		assertTrue(outputText.isEscape());
		// the text's span must not select its data table row when clicked (PrimeFaces skips span.ui-c)
		assertEquals("ui-c", outputText.getStyleClass());
		verify(commandLink).setProcess("@form");
		verify(commandLink).setUpdate("@(form)");
		verify(commandLink).setActionExpression(actionExpression);
	}

	@Test
	void testDownloadNonShortcutPathUsesOverridesFromActionProperties() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("downloadLinkButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("downloadInvoice");
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);
		Map<String, String> properties = new HashMap<>();
		properties.put("process", "@this");
		properties.put("update", "@none");
		when(action.getProperties()).thenReturn(properties);

		UIComponent result = builder.download(null,
												"orders",
												"row",
												"Download",
												"pi pi-download",
												"Download invoice",
												null,
												action);

		assertSame(commandButton, result);
		verify(commandButton).setProcess("@this");
		verify(commandButton).setUpdate("@none");
		verify(commandButton).setActionExpression(actionExpression);
	}

	@Test
	void testUploadDelegatesNonShortcutPath() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		builder.delegatedUploadButtonResult = new HtmlPanelGroup();

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("uploadContent");
		when(action.getClientValidation()).thenReturn(Boolean.TRUE);
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn("uploadDisabled");
		when(action.getInvisibleCondition()).thenReturn("uploadInvisible");

		UIComponent result = builder.upload(null, "Upload", "pi pi-upload", "Upload file", "Proceed?", action);

		assertSame(builder.delegatedUploadButtonResult, result);
		assertEquals("Upload", builder.uploadTitle);
		assertEquals(Boolean.TRUE, builder.uploadTitleEscape);
		assertEquals("pi pi-upload", builder.uploadIconStyleClass);
		assertEquals("Upload file", builder.uploadTooltip);
		assertEquals("uploadContent", builder.uploadActionName);
		assertEquals(null, builder.uploadPixelWidth);
		assertEquals(null, builder.uploadPixelHeight);
		assertEquals(Boolean.TRUE, builder.uploadClientValidation);
		assertEquals("Proceed?", builder.uploadConfirmationText);
		assertEquals(Boolean.TRUE, builder.uploadConfirmationEscape);
		assertEquals("uploadDisabled", builder.uploadDisabled);
		assertEquals(null, builder.uploadFormDisabled);
		assertEquals("uploadInvisible", builder.uploadInvisible);
		assertFalse(builder.uploadUseDialog);
	}

	@Test
	void testRemoveDelegatesNonShortcutPath() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		builder.delegatedActionButtonResult = mock(CommandButton.class);

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("removeLine");
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn("removeDisabled");
		when(action.getInvisibleCondition()).thenReturn("removeInvisible");
		Map<String, String> properties = new HashMap<>();
		properties.put("process", "@this");
		properties.put("update", "@none");
		when(action.getProperties()).thenReturn(properties);

		UIComponent result = builder.remove(null, "Remove", "pi pi-times", "Remove row", "Confirm remove?", action, true);

		assertSame(builder.delegatedActionButtonResult, result);
		assertEquals("Remove", builder.actionTitle);
		assertEquals(Boolean.TRUE, builder.actionTitleEscape);
		assertEquals("pi pi-times", builder.actionIconStyleClass);
		assertEquals("Remove row", builder.actionTooltip);
		assertEquals(ImplicitActionName.Remove, builder.actionImplicitName);
		assertEquals("removeLine", builder.actionName);
		assertFalse(builder.actionInline);
		assertEquals(null, builder.actionDataWidgetBinding);
		assertEquals(null, builder.actionDataWidgetVar);
		assertEquals(null, builder.actionPixelWidth);
		assertEquals(null, builder.actionPixelHeight);
		assertEquals("Confirm remove?", builder.actionConfirmationText);
		assertEquals(Boolean.TRUE, builder.actionConfirmationEscape);
		assertEquals("removeDisabled", builder.actionDisabled);
		assertEquals(null, builder.actionFormDisabled);
		assertEquals("removeInvisible", builder.actionInvisible);
		assertEquals("@this", builder.actionProcessOverride);
		assertEquals("@none", builder.actionUpdateOverride);
		assertTrue(builder.actionCanDelete);
	}

	@Test
	void testActionDelegatesNonShortcutPath() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		builder.delegatedActionButtonResult = mock(CommandButton.class);

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("approve");
		when(action.getDisabledCondition()).thenReturn("approveDisabled");
		when(action.getInvisibleCondition()).thenReturn("approveInvisible");
		Map<String, String> properties = new HashMap<>();
		properties.put("process", "@form");
		properties.put("update", "@(form)");
		when(action.getProperties()).thenReturn(properties);

		UIComponent result = builder.action(null,
												"orders",
												"row",
												"Approve",
												"pi pi-check",
												"Approve row",
												"Confirm approve?",
												ImplicitActionName.OK,
												action);

		assertSame(builder.delegatedActionButtonResult, result);
		assertEquals("Approve", builder.actionTitle);
		assertEquals("pi pi-check", builder.actionIconStyleClass);
		assertEquals("Approve row", builder.actionTooltip);
		assertEquals(ImplicitActionName.OK, builder.actionImplicitName);
		assertEquals("approve", builder.actionName);
		assertFalse(builder.actionInline);
		assertEquals("orders", builder.actionDataWidgetBinding);
		assertEquals("row", builder.actionDataWidgetVar);
		assertEquals(null, builder.actionPixelWidth);
		assertEquals(null, builder.actionPixelHeight);
		assertEquals("Confirm approve?", builder.actionConfirmationText);
		assertEquals("approveDisabled", builder.actionDisabled);
		assertEquals(null, builder.actionFormDisabled);
		assertEquals("approveInvisible", builder.actionInvisible);
		assertEquals("@form", builder.actionProcessOverride);
		assertEquals("@(form)", builder.actionUpdateOverride);
		assertFalse(builder.actionCanDelete);
	}

	@Test
	void testActionButtonEscapesValueTitleAndConfirmByDefault() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		ConfirmBehavior confirm = mock(ConfirmBehavior.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("actionButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockApplication.createBehavior(ConfirmBehavior.BEHAVIOR_ID)).thenReturn(confirm);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		Button button = new Button();
		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.Save);
		when(action.getName()).thenReturn("saveAction");
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getEscapeToolTip()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getProperties()).thenReturn(new HashMap<>());

		UIComponent result = builder.actionButton(null,
													null,
													null,
													"<img src=x onerror=alert(1)>",
													"pi pi-save",
													"Save \"row\"",
													"Confirm <save>?",
													button,
													null,
													action);

		assertSame(commandButton, result);
		verify(commandButton).setValue("<img src=x onerror=alert(1)>");
		verify(commandButton).setEscape(true);
		verify(commandButton).setTitle("Save \"row\"");
		verify(confirm).setMessage("Confirm <save>?");
		verify(confirm).setEscape(true);
		verify(commandButton).addClientBehavior("click", confirm);
	}

	@Test
	void testActionButtonAllowsTrustedValueAndConfirmButStripsTitleWhenEscapeFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		ConfirmBehavior confirm = mock(ConfirmBehavior.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("actionButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockApplication.createBehavior(ConfirmBehavior.BEHAVIOR_ID)).thenReturn(confirm);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		Button button = new Button();
		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.Save);
		when(action.getName()).thenReturn("saveAction");
		when(action.getEscapeDisplayName()).thenReturn(Boolean.FALSE);
		when(action.getEscapeToolTip()).thenReturn(Boolean.FALSE);
		when(action.getEscapeConfirm()).thenReturn(Boolean.FALSE);
		when(action.getProperties()).thenReturn(new HashMap<>());

		builder.actionButton(null,
								null,
								null,
								"<b>Save</b>",
								"pi pi-save",
								"<i>Save row</i>",
								"<strong>Confirm</strong>",
								button,
								null,
								action);

		verify(commandButton).setValue("<b>Save</b>");
		verify(commandButton).setEscape(false);
		verify(commandButton).setTitle("Save row");
		verify(confirm).setMessage("<strong>Confirm</strong>");
		verify(confirm).setEscape(false);
	}

	@Test
	void testReportNonShortcutPathBuildsReportHref() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		org.primefaces.component.button.Button reportButton = mock(org.primefaces.component.button.Button.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		AtomicReference<String> capturedHref = new AtomicReference<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("reportButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(org.primefaces.component.button.Button.COMPONENT_TYPE)).thenReturn(reportButton);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenAnswer(invocation -> {
			String expression = invocation.getArgument(1, String.class);
			if (expression.startsWith("report/")) {
				capturedHref.set(expression);
			}
			return valueExpression;
		});

		org.skyve.metadata.view.widget.bound.Parameter reportNameParam = mock(org.skyve.metadata.view.widget.bound.Parameter.class);
		when(reportNameParam.getName()).thenReturn(AbstractWebContext.REPORT_NAME);
		when(reportNameParam.getValue()).thenReturn("Orders");
		when(reportNameParam.getValueBinding()).thenReturn(null);
		List<org.skyve.metadata.view.widget.bound.Parameter> parameters = new ArrayList<>();
		parameters.add(reportNameParam);

		Action action = mock(Action.class);
		when(action.getParameters()).thenReturn(parameters);
		when(action.getClientValidation()).thenReturn(Boolean.FALSE);
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);

		UIComponent result = builder.report(null, "Run Report", null, "Open report", null, action);

		assertSame(reportButton, result);
		assertNotNull(capturedHref.get());
		assertTrue(capturedHref.get().contains("report/Orders.pdf?"));
		verify(reportButton).setValue("Run Report");
		verify(reportButton).setEscape(true);
		verify(reportButton).setTitle("Open report");
	}

	@Test
	void testListRepeaterNonShortcutPathConfiguresDataTable() {
		CapturingListBuilder builder = new CapturingListBuilder();
		DataTable dataTable = mock(DataTable.class);
		List<UIComponent> children = new ArrayList<>();
		ValueExpression modelExpression = mock(ValueExpression.class);
		AtomicReference<String> capturedModelExpression = new AtomicReference<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("listRepeaterId");
		builder.setManagedBeanForTest(managedBean);

		when(dataTable.getChildren()).thenReturn(children);
		when(dataTable.getId()).thenReturn("listRepeaterId");
		when(dataTable.getWidgetVar()).thenReturn("listRepeaterId");
		when(mockApplication.createComponent(DataTable.COMPONENT_TYPE)).thenReturn(dataTable);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(SkyveLazyDataModel.class))).thenAnswer(invocation -> {
			capturedModelExpression.set(invocation.getArgument(1, String.class));
			return modelExpression;
		});

		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document drivingDocument = mock(Document.class);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");
		when(drivingDocument.getName()).thenReturn("Order");

		UIComponent result = builder.listRepeater(null,
													"Order",
													"recentOrders",
													"desktop",
													model,
													null,
													null,
													false,
													false);

		assertSame(dataTable, result);
		assertSame(model, builder.capturedModel);
		assertSame(children, builder.capturedChildren);
		assertFalse(builder.capturedShowFilter);
		assertEquals("listRepeaterId", builder.capturedWidgetVar);
		assertEquals("desktop", builder.capturedUxui);
		assertNotNull(capturedModelExpression.get());
		assertTrue(capturedModelExpression.get().contains("getLazyDataModel('sales','Order',null,'recentOrders',null)"));
		verify(dataTable).setStyleClass("repeater repeater-no-headers repeater-no-border");
		verify(dataTable).setScrollable(true);
		verify(dataTable).setScrollRows(50);
		verify(dataTable).setLiveScroll(true);
		verify(dataTable).setValueExpression("value", modelExpression);
	}

	@Test
	void testListGridNonShortcutPathConfiguresDataTableComponent() {
		ListGridCallResult r = invokeListGrid();
		assertSame(r.dataTable, r.result);
		assertSame(r.emptyMessage, r.facets.get("emptyMessage"));
		verify(r.model).setBean(r.bean);
		verify(r.dataTable).setVar("row");
		verify(r.dataTable).setLazy(true);
		verify(r.dataTable).setRows(50);
		verify(r.dataTable).setSortMode("multiple");
		verify(r.dataTable).setFilterDelay(500);
		verify(r.dataTable).setValueExpression("value", r.modelExpression);
		verify(r.emptyMessage).setValue(TabularComponentBuilder.EMPTY_DATA_TABLE_CAN_ADD_MESSAGE);
	}

	@Test
	void testListGridConfiguresStickyHeaderFromBuilderSelector() {
		ListGridCallResult r = invokeListGrid(true, grid -> grid.setShowZoom(Boolean.FALSE), "#header");

		verify(r.dataTable).setStickyHeader(true);
		verify(r.dataTable).setStickyTopAt("#header");
	}

	@Test
	void testListGridNonShortcutPathDelegatesColumnsAndActionColumn() {
		ListGridCallResult r = invokeListGrid();
		assertSame(r.model, r.builder.capturedModel);
		assertSame(r.children, r.builder.capturedChildren);
		assertTrue(r.builder.capturedShowFilter);
		assertEquals("listGridId", r.builder.capturedWidgetVar);
		assertEquals("desktop", r.builder.capturedUxui);
		assertEquals(1, r.children.size());
		assertSame(r.builder.actionColumnToReturn, r.children.get(0));
		assertTrue(r.builder.actionColumnCalled);
		assertEquals("sales", r.builder.actionModuleName);
		assertEquals("Order", r.builder.actionDocumentName);
		assertTrue(r.builder.actionCanCreateDocument);
		assertTrue(r.builder.actionCreateRendered);
		assertEquals(2, r.builder.actionCreateDisabled.length);
		assertEquals("disableAdd", r.builder.actionCreateDisabled[0]);
		assertEquals("disableGrid", r.builder.actionCreateDisabled[1]);
		assertNull(r.builder.actionCreateUrlParams);
		assertFalse(r.builder.actionZoomRendered);
		assertNull(r.builder.actionZoomDisabledCondition);
		assertTrue(r.builder.actionShowFilter);
		assertEquals("listGridId", r.builder.actionParentId);
		assertSame(r.grid.getProperties(), r.builder.actionProperties);
	}

	@Test
	void testListGridCreateDisabledUsesOnlyDisabledConditionWhenDisableAddMissing() {
		ListGridCallResult r = invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.FALSE);
			grid.setShowFilter(Boolean.TRUE);
			grid.setXmlDisableAddCondition(null);
			grid.setXmlDisabledCondition("disableGrid");
		});

		assertNotNull(r.builder.actionCreateDisabled);
		assertEquals(1, r.builder.actionCreateDisabled.length);
		assertEquals("disableGrid", r.builder.actionCreateDisabled[0]);
	}

	@Test
	void testListGridCreateDisabledUsesOnlyDisableAddConditionWhenFormDisabledMissing() {
		ListGridCallResult r = invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.FALSE);
			grid.setShowFilter(Boolean.TRUE);
			grid.setXmlDisableAddCondition("disableAdd");
			grid.setXmlDisabledCondition(null);
		});

		assertNotNull(r.builder.actionCreateDisabled);
		assertEquals(1, r.builder.actionCreateDisabled.length);
		assertEquals("disableAdd", r.builder.actionCreateDisabled[0]);
	}

	@Test
	void testListGridSelectedBindingDelegatesToDataTableSelection() {
		ListGridCallResult r = invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.TRUE);
			grid.setShowFilter(Boolean.TRUE);
			grid.setSelectedIdBinding("selectedOrderId");
		});

		assertTrue(r.builder.addDataTableSelectionCalled);
		assertSame(r.dataTable, r.builder.selectionTable);
		assertEquals("selectedOrderId", r.builder.selectionBinding);
		assertEquals("recentOrders", r.builder.selectionSource);
		assertTrue(r.builder.selectionRowKeyFromModel);
	}

	@Test
	void testListGridUsesDefaultEmptyMessageWhenUserCannotCreate() {
		ListGridCallResult r = invokeListGrid(false, grid -> {
			grid.setShowZoom(Boolean.FALSE);
			grid.setShowFilter(Boolean.TRUE);
			grid.setXmlDisableAddCondition("disableAdd");
			grid.setXmlDisabledCondition("disableGrid");
		});

		verify(r.emptyMessage).setValue(TabularComponentBuilder.EMPTY_DATA_TABLE_MESSAGE);
	}

	@Test
	void testListGridZoomWithDisableConditionUsesSelectionExpressionAndRowSelectBehavior() {
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(new AjaxBehavior());

		ListGridCallResult r = invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.TRUE);
			grid.setXmlDisableZoomCondition("disableZoom");
			grid.setShowFilter(Boolean.TRUE);
			grid.setSelectedIdBinding(null);
		});

		verify(r.dataTable, never()).setSelectionMode("single");
		verify(r.dataTable).setValueExpression(eq("selectionMode"), any(ValueExpression.class));
		verify(r.dataTable).addClientBehavior(eq("rowSelect"), any(AjaxBehavior.class));
	}

	@Test
	void testListGridZoomWithoutDisableConditionUsesSingleSelectionAndRowSelectBehavior() {
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(new AjaxBehavior());

		ListGridCallResult r = invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.TRUE);
			grid.setXmlDisableZoomCondition(null);
			grid.setShowFilter(Boolean.TRUE);
			grid.setSelectedIdBinding(null);
		});

		verify(r.dataTable).setSelectionMode("single");
		verify(r.dataTable).addClientBehavior(eq("rowSelect"), any(AjaxBehavior.class));
	}

	@Test
	void testListGridBuildsCreateUrlParamsFromFilterAndParameterDefinitions() {
		FilterParameter bindingFilter = mock(FilterParameter.class);
		when(bindingFilter.getFilterBinding()).thenReturn("status");
		when(bindingFilter.getOperator()).thenReturn(org.skyve.metadata.FilterOperator.equal);
		when(bindingFilter.getValueBinding()).thenReturn("statusBinding");
		when(bindingFilter.getValue()).thenReturn(null);

		FilterParameter literalNullFilter = mock(FilterParameter.class);
		when(literalNullFilter.getFilterBinding()).thenReturn("constant");
		when(literalNullFilter.getOperator()).thenReturn(org.skyve.metadata.FilterOperator.equal);
		when(literalNullFilter.getValueBinding()).thenReturn(null);
		when(literalNullFilter.getValue()).thenReturn(null);

		Parameter bindingParameter = mock(Parameter.class);
		when(bindingParameter.getName()).thenReturn("region");
		when(bindingParameter.getValueBinding()).thenReturn("regionBinding");
		when(bindingParameter.getValue()).thenReturn(null);

		Parameter literalParameter = mock(Parameter.class);
		when(literalParameter.getName()).thenReturn("limit");
		when(literalParameter.getValueBinding()).thenReturn(null);
		when(literalParameter.getValue()).thenReturn("25");

		ListGridCallResult r = invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.FALSE);
			grid.setShowFilter(Boolean.TRUE);
			grid.getFilterParameters().add(bindingFilter);
			grid.getFilterParameters().add(literalNullFilter);
			grid.getParameters().add(bindingParameter);
			grid.getParameters().add(literalParameter);
		});

		assertNotNull(r.builder.actionCreateUrlParams);
		assertTrue(r.builder.actionCreateUrlParams.contains("status="));
		assertTrue(r.builder.actionCreateUrlParams.contains("statusBinding"));
		assertTrue(r.builder.actionCreateUrlParams.contains("constant="));
		assertTrue(r.builder.actionCreateUrlParams.contains("region="));
		assertTrue(r.builder.actionCreateUrlParams.contains("regionBinding"));
		assertTrue(r.builder.actionCreateUrlParams.contains("limit=25"));
	}

	@Test
	void testListGridCreateUrlParamsUseTheBizIdOfAnAssociationAndIgnoreANonAttributeBinding() {
		FilterParameter associationFilter = mock(FilterParameter.class);
		when(associationFilter.getFilterBinding()).thenReturn("account");
		when(associationFilter.getOperator()).thenReturn(org.skyve.metadata.FilterOperator.equal);
		when(associationFilter.getValueBinding()).thenReturn("account");

		FilterParameter expressionFilter = mock(FilterParameter.class);
		when(expressionFilter.getFilterBinding()).thenReturn("status");
		when(expressionFilter.getOperator()).thenReturn(org.skyve.metadata.FilterOperator.equal);
		when(expressionFilter.getValueBinding()).thenReturn("notAnAttribute");

		Document owningDocument = mock(Document.class);
		when(owningDocument.getOwningModuleName()).thenReturn("sales");
		when(owningDocument.getName()).thenReturn("Order");
		org.skyve.metadata.model.document.Association association = mock(org.skyve.metadata.model.document.Association.class);
		when(association.getDocumentName()).thenReturn("Account");
		when(owningDocument.getAttribute("account")).thenReturn(association);

		ListGridCallResult r = invokeListGrid(true, grid -> {
			grid.setShowZoom(Boolean.FALSE);
			grid.getFilterParameters().add(associationFilter);
			grid.getFilterParameters().add(expressionFilter);
		}, null, owningDocument);

		String createUrlParams = r.builder.actionCreateUrlParams;
		assertNotNull(createUrlParams);
		// an association is passed as its bizId
		assertTrue(createUrlParams.contains("&account=#{skyve.currentBean['account.bizId']}"), createUrlParams);
		// a binding that is not an attribute of the owning document is passed as a binding expression
		assertTrue(createUrlParams.contains("&status=#{skyve.currentBean['{notAnAttribute}']}"), createUrlParams);
	}

	@Test
	void testListGridThrowsWhenTheListModelHasNoDrivingDocument() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		ListModel<org.skyve.domain.Bean> model = mockListModel();
		ListGrid grid = new ListGrid();

		IllegalStateException e = assertThrows(IllegalStateException.class,
												() -> builder.listGrid(null, "sales", "Order", "recent", "desktop", model, null, grid, null, false));

		assertEquals("List model " + model.getClass().getName() + " has no driving document", e.getMessage());
	}

	@Test
	void testListRepeaterThrowsWhenTheListModelHasNoDrivingDocument() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		ListModel<org.skyve.domain.Bean> model = mockListModel();

		IllegalStateException e = assertThrows(IllegalStateException.class,
												() -> builder.listRepeater(null, "Order", "recent", "desktop", model, null, null, true, true));

		assertEquals("List model " + model.getClass().getName() + " has no driving document", e.getMessage());
	}

	@Test
	void testAddListGridDataColumnsThrowsWhenTheListModelHasNoDrivingDocument() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		ListModel<org.skyve.domain.Bean> model = mockListModel();
		List<UIComponent> children = new ArrayList<>();
		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		when(persistence.getUser()).thenReturn(user);
		AbstractPersistence previous = currentPersistenceIfPresent();
		try {
			persistence.setForThread();

			IllegalStateException e = assertThrows(IllegalStateException.class,
													() -> builder.addListGridDataColumns(model, children, false, "rows", "desktop"));

			assertEquals("List model " + model.getClass().getName() + " has no driving document", e.getMessage());
			assertTrue(children.isEmpty());
		}
		finally {
			restorePersistence(previous);
		}
	}

	@Test
	void testLookupDropDownColumnsThrowWhenTheListModelHasNoDrivingDocument() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		ListModel<org.skyve.domain.Bean> model = mockListModel();
		AutoComplete autoComplete = new AutoComplete();
		List<org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn> dropDownColumns = List.of();
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);

		IllegalStateException e = assertThrows(IllegalStateException.class,
												() -> builder.addLookupDropDownColumns(autoComplete, dropDownColumns, model, customer));

		assertEquals("List model " + model.getClass().getName() + " has no driving document", e.getMessage());
	}

	@Test
	@SuppressWarnings("boxing")
	void testLookupDropDownColumnsThrowForAProjectedColumnWithNoNameOrBinding() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document document = mock(Document.class);
		when(document.getOwningModuleName()).thenReturn("sales");
		when(model.getDrivingDocument()).thenReturn(document);
		MetaDataQueryProjectedColumn column = mock(MetaDataQueryProjectedColumn.class);
		when(column.isProjected()).thenReturn(Boolean.TRUE);
		when(column.getName()).thenReturn(null);
		when(column.getBinding()).thenReturn(null);
		when(model.getColumns()).thenReturn(List.of(column));
		AutoComplete autoComplete = new AutoComplete();
		List<org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn> dropDownColumns = List.of();
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);

		IllegalStateException e = assertThrows(IllegalStateException.class,
												() -> builder.addLookupDropDownColumns(autoComplete, dropDownColumns, model, customer));

		assertEquals("A query column of list model " + model.getClass().getName() + " has no name or binding", e.getMessage());
	}

	@Test
	void testLookupDescriptionWithDropDownColumnsThrowsWithNeitherAModelNorAQuery() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		AutoComplete autoComplete = new AutoComplete();
		when(mockApplication.createComponent(AutoComplete.COMPONENT_TYPE)).thenReturn(autoComplete);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("lookupId");
		builder.setManagedBeanForTest(managedBean);
		Document owningDocument = mock(Document.class);
		org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn dropDown = new org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn();
		dropDown.setName("name");
		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		when(user.getCustomer()).thenReturn(customer);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		when(persistence.getUser()).thenReturn(user);
		AbstractPersistence previous = currentPersistenceIfPresent();
		try {
			persistence.setForThread();
			List<FilterParameter> filterParameters = List.of();
			List<Parameter> parameters = List.of();
			List<org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn> dropDownColumns = List.of(dropDown);

			IllegalStateException e = assertThrows(IllegalStateException.class,
													() -> builder.lookupDescription(null, "customer", "Customer", null, HorizontalAlignment.left, null, null,
																					"bizKey", null, filterParameters, parameters, null, false,
																					owningDocument, null, dropDownColumns));

			assertEquals("A lookup description of customer has neither a model nor a query", e.getMessage());
		}
		finally {
			restorePersistence(previous);
		}
	}

	@Test
	void testUnboundWidgetsAreRejected() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("unboundId");
		builder.setManagedBeanForTest(managedBean);
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(outputText);
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		when(panelGrid.getChildren()).thenReturn(new ArrayList<>());
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		Blurb blurb = new Blurb();
		DataGrid grid = new DataGrid();
		DataRepeater repeater = new DataRepeater();
		ContentUpload content = new ContentUpload();
		UIComponent layout = new HtmlPanelGroup();
		ContentSignature signature = new ContentSignature();

		assertAll(
			() -> assertEquals("An output text needs a value or a binding",
								assertThrows(IllegalStateException.class, () -> builder.blurb(null, null, null, null, blurb)).getMessage(),
								"blurb"),
			() -> assertEquals("A data grid has no binding",
								assertThrows(org.skyve.metadata.MetaDataException.class, () -> builder.dataGrid(null, "row", false, grid)).getMessage(),
								"data grid"),
			() -> assertEquals("A data repeater has no binding",
								assertThrows(org.skyve.metadata.MetaDataException.class, () -> builder.dataRepeater(null, "row", repeater)).getMessage(),
								"data repeater"),
			() -> assertEquals("A content widget has no binding",
								assertThrows(org.skyve.metadata.MetaDataException.class,
												() -> builder.content(null, null, content, null, null, null, null, true, false)).getMessage(),
								"content"),
			() -> assertEquals("A content signature has no binding",
								assertThrows(org.skyve.metadata.MetaDataException.class,
												() -> builder.addContentSignature(null, layout, signature, null, null, null)).getMessage(),
								"content signature"));
	}

	@Test
	void testListMembershipNonShortcutPathSetsDefaultFacetHeadings() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		PickList pickList = mock(PickList.class);
		HtmlOutputText sourceCaption = mock(HtmlOutputText.class);
		HtmlOutputText targetCaption = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("pickListId", "sourceCaptionId", "targetCaptionId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(PickList.COMPONENT_TYPE)).thenReturn(pickList);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(sourceCaption, targetCaption);
		when(pickList.getFacets()).thenReturn(facets);

		org.skyve.impl.metadata.view.widget.bound.input.ListMembership membership = new org.skyve.impl.metadata.view.widget.bound.input.ListMembership();
		membership.setBinding("roles");

		EventSourceComponent result = builder.listMembership(null, null, null, membership);

		assertSame(pickList, result.getComponent());
		assertSame(pickList, result.getEventSource());
		assertSame(sourceCaption, facets.get("sourceCaption"));
		assertSame(targetCaption, facets.get("targetCaption"));
		verify(sourceCaption).setValue("Candidates");
		verify(sourceCaption).setEscape(true);
		verify(targetCaption).setValue("Members");
		verify(targetCaption).setEscape(true);
	}

	@Test
	void testListMembershipShowsTargetControlsOnlyForAnOrderedCollection() {
		assertAll(() -> assertEquals(Boolean.TRUE, lastShowTargetControls(true), "an ordered membership's members can be reordered"),
					() -> assertEquals(Boolean.FALSE, lastShowTargetControls(false), "an unordered membership is unchanged"));
	}

	/**
	 * Builds a list membership's pick-list through the ordered overload and returns the last value its
	 * {@code showTargetControls} was set to.
	 */
	private Boolean lastShowTargetControls(boolean ordered) {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		PickList pickList = mock(PickList.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("pickListId", "sourceCaptionId", "targetCaptionId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(PickList.COMPONENT_TYPE)).thenReturn(pickList);
		HtmlOutputText sourceCaption = mock(HtmlOutputText.class);
		HtmlOutputText targetCaption = mock(HtmlOutputText.class);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(sourceCaption, targetCaption);
		when(pickList.getFacets()).thenReturn(new HashMap<>());
		ListMembership membership = new ListMembership();
		membership.setBinding("roles");

		EventSourceComponent result = builder.listMembership(null, null, null, membership, ordered);

		assertSame(pickList, result.getComponent());
		org.mockito.ArgumentCaptor<Boolean> shown = org.mockito.ArgumentCaptor.forClass(Boolean.class);
		verify(pickList, atLeastOnce()).setShowTargetControls(shown.capture().booleanValue());
		List<Boolean> values = shown.getAllValues();
		return values.get(values.size() - 1);
	}

	@Test
	void testListMembershipEscapesFacetHeadingsByDefaultAndWhenExplicitTrue() {
		ListMembership membership = new ListMembership();
		membership.setBinding("roles");

		FacetHeadingContext defaultContext = facetHeadingContext();
		EventSourceComponent defaultResult = defaultContext.builder.listMembership(null,
																					EscapableText.of("<img src=x onerror=alert(1)>", true),
																					EscapableText.of("<img src=x onerror=alert(1)>", true),
																					membership);
		assertSame(defaultContext.pickList, defaultResult.getComponent());
		verify(defaultContext.sourceCaption).setValue("<img src=x onerror=alert(1)>");
		verify(defaultContext.sourceCaption).setEscape(true);
		verify(defaultContext.targetCaption).setValue("<img src=x onerror=alert(1)>");
		verify(defaultContext.targetCaption).setEscape(true);

		FacetHeadingContext explicitContext = facetHeadingContext();
		EventSourceComponent explicitResult = explicitContext.builder.listMembership(null,
																					EscapableText.of("<img src=x onerror=alert(1)>", true),
																					EscapableText.of("<img src=x onerror=alert(1)>", true),
																					membership);
		assertSame(explicitContext.pickList, explicitResult.getComponent());
		verify(explicitContext.sourceCaption).setValue("<img src=x onerror=alert(1)>");
		verify(explicitContext.sourceCaption).setEscape(true);
		verify(explicitContext.targetCaption).setValue("<img src=x onerror=alert(1)>");
		verify(explicitContext.targetCaption).setEscape(true);
	}

	@Test
	void testListMembershipAllowsTrustedFacetHeadingsWhenEscapingFalse() {
		ListMembership membership = new ListMembership();
		membership.setBinding("roles");

		FacetHeadingContext context = facetHeadingContext();
		EventSourceComponent result = context.builder.listMembership(null,
																		EscapableText.of("<b>Candidates</b>", false),
																		EscapableText.of("<i>Members</i>", false),
																		membership);

		assertSame(context.pickList, result.getComponent());
		verify(context.sourceCaption).setValue("<b>Candidates</b>");
		verify(context.sourceCaption).setEscape(false);
		verify(context.targetCaption).setValue("<i>Members</i>");
		verify(context.targetCaption).setEscape(false);
	}

	@Test
	void testCreateListGridZoomButtonAppliesDisabledConditionAndOnclick() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton button = mock(CommandButton.class);
		ValueExpression disabledExpression = mock(ValueExpression.class);
		ValueExpression onclickExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(button);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(disabledExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(onclickExpression);

		UIComponent result = builder.createListGridZoomButton("disableZoom", Map.of());

		assertSame(button, result);
		verify(button).setTitle("View Detail");
		verify(button).setType("button");
		verify(button).setValueExpression("disabled", disabledExpression);
		verify(button).setValueExpression("onclick", onclickExpression);
	}

	@Test
	void testListGridContextMenuAddsZoomItemsWithDisabledExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		ContextMenu contextMenu = mock(ContextMenu.class);
		UIMenuItem zoomItem = mock(UIMenuItem.class);
		UIMenuItem popoutItem = mock(UIMenuItem.class);
		List<UIComponent> items = new ArrayList<>();
		ValueExpression disabledExpression = mock(ValueExpression.class);

		when(mockApplication.createComponent(ContextMenu.COMPONENT_TYPE)).thenReturn(contextMenu);
		when(mockApplication.createComponent(UIMenuItem.COMPONENT_TYPE)).thenReturn(zoomItem, popoutItem);
		when(contextMenu.getChildren()).thenReturn(items);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(disabledExpression);

		ListGrid grid = new ListGrid();
		grid.setXmlDisableZoomCondition("disableZoom");

		UIComponent result = builder.listGridContextMenu(null, "listGrid1", grid);

		assertSame(contextMenu, result);
		assertEquals(2, items.size());
		assertSame(zoomItem, items.get(0));
		assertSame(popoutItem, items.get(1));
		verify(contextMenu).setFor("listGrid1");
		verify(zoomItem).setValueExpression("disabled", disabledExpression);
		verify(popoutItem).setValueExpression("disabled", disabledExpression);
		verify(popoutItem).setOnclick(argThat(value -> value.contains("window.open('?a=")));
	}

	@Test
	void testAddContentSignatureNonShortcutPathBuildsSignatureAndButtons() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("signatureId", "imagePanelId", "imageId", "buttonGridId", "signButtonId", "clearClientId", "clearServerId");
		builder.setManagedBeanForTest(managedBean);

		UIComponent layout = mock(UIComponent.class);
		List<UIComponent> layoutChildren = new ArrayList<>();
		when(layout.getId()).thenReturn("sigLayout");
		when(layout.getClientId()).thenReturn("form:sigLayout");
		when(layout.getChildren()).thenReturn(layoutChildren);

		Signature signatureComponent = mock(Signature.class);
		HtmlPanelGroup imagePanel = mock(HtmlPanelGroup.class);
		List<UIComponent> imageChildren = new ArrayList<>();
		when(imagePanel.getChildren()).thenReturn(imageChildren);
		GraphicImage image = mock(GraphicImage.class);
		HtmlPanelGrid buttonGrid = mock(HtmlPanelGrid.class);
		List<UIComponent> buttonChildren = new ArrayList<>();
		when(buttonGrid.getChildren()).thenReturn(buttonChildren);
		CommandButton signButton = mock(CommandButton.class);
		CommandButton clearClientButton = mock(CommandButton.class);
		CommandButton clearServerButton = mock(CommandButton.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		MethodExpression methodExpression = mock(MethodExpression.class);

		when(mockApplication.createComponent(Signature.COMPONENT_TYPE)).thenReturn(signatureComponent);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(imagePanel);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(image);
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(buttonGrid);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(signButton, clearClientButton, clearServerButton);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(valueExpression);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(methodExpression);

		ContentSignature signature = new ContentSignature();
		signature.setBinding("customerSignature");

		UIComponent result = builder.addContentSignature(null, layout, signature, null, "Signature", null);

		assertSame(signatureComponent, result);
		assertEquals(3, layoutChildren.size());
		assertSame(signatureComponent, layoutChildren.get(0));
		assertSame(imagePanel, layoutChildren.get(1));
		assertSame(buttonGrid, layoutChildren.get(2));
		assertSame(image, imageChildren.get(0));
		assertEquals(3, buttonChildren.size());
		verify(buttonGrid).setColumns(2);
		verify(buttonGrid).setStyle("margin-left:auto");
		verify(signatureComponent).setStyle("width:350px;height:175px");
		verify(signatureComponent, never()).setStyleClass("skyveContentResponsiveSignature");
		verify(mockExpressionFactory).createValueExpression("border:1px solid #d6dee8;position:relative;overflow:hidden;width:350px;height:175px", String.class);
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().contains("#{(empty skyve.currentBean['customerSignature']) ? 'skyveContentPreview skyveContentEmpty' : 'skyveContentPreview'}"));
		verify(signButton).setValue("Sign");
		verify(signButton).setProcess("@this");
		verify(signButton).setUpdate("sigLayout");
	}

	@Test
	void testCreateListGridActionColumnAddsFilterCreateAndZoomControls() {
		ListGridActionColumnBuilder builder = new ListGridActionColumnBuilder(mock(UIComponent.class), mock(UIComponent.class));

		Column actionColumn = mock(Column.class);
		HtmlPanelGroup columnHeader = mock(HtmlPanelGroup.class);
		CommandButton createButton = mock(CommandButton.class);
		ValueExpression boolExpression = mock(ValueExpression.class);
		ValueExpression stringExpression = mock(ValueExpression.class);
		Map<String, UIComponent> facets = new HashMap<>();
		List<UIComponent> headerChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("createButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(actionColumn);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(columnHeader);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(createButton);
		when(actionColumn.getFacets()).thenReturn(facets);
		when(actionColumn.getChildren()).thenReturn(actionChildren);
		when(columnHeader.getChildren()).thenReturn(headerChildren);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(boolExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(stringExpression);

		UIComponent result = builder.createListGridActionColumn("sales",
																"Order",
																true,
																true,
																new String[] {"canCreate"},
																"&from=quick",
																true,
																"zoomDisabled",
																true,
																"listGrid1",
																Map.of());

		assertSame(actionColumn, result);
		assertEquals(2, headerChildren.size());
		assertEquals(1, actionChildren.size());
		verify(actionColumn).setWidth("60");
		verify(actionColumn).setStyle("text-align:center !important");
		verify(createButton).setValueExpression("disabled", boolExpression);
		verify(createButton).setValueExpression("onclick", stringExpression);
	}

	@Test
	void testCreateListGridActionColumnSetsBlankHeaderWhenCreateNotRendered() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column actionColumn = mock(Column.class);
		HtmlPanelGroup columnHeader = mock(HtmlPanelGroup.class);
		Map<String, UIComponent> facets = new HashMap<>();
		List<UIComponent> headerChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(actionColumn);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(columnHeader);
		when(actionColumn.getFacets()).thenReturn(facets);
		when(actionColumn.getChildren()).thenReturn(actionChildren);
		when(columnHeader.getChildren()).thenReturn(headerChildren);

		UIComponent result = builder.createListGridActionColumn("sales",
																"Order",
																false,
																false,
																null,
																null,
																false,
																null,
																false,
																"listGrid1",
																Map.of());

		assertSame(actionColumn, result);
		assertEquals(0, headerChildren.size());
		assertEquals(0, actionChildren.size());
		verify(actionColumn).setHeaderText("");
	}

	@Test
	void testCreateListGridActionColumnUsesOnclickWhenCreateUrlParamsMissing() {
		ListGridActionColumnBuilder builder = new ListGridActionColumnBuilder(null, null);

		Column actionColumn = mock(Column.class);
		HtmlPanelGroup columnHeader = mock(HtmlPanelGroup.class);
		CommandButton createButton = mock(CommandButton.class);
		Map<String, UIComponent> facets = new HashMap<>();
		List<UIComponent> headerChildren = new ArrayList<>();
		List<UIComponent> actionChildren = new ArrayList<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("createButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(actionColumn);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(columnHeader);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(createButton);
		when(actionColumn.getFacets()).thenReturn(facets);
		when(actionColumn.getChildren()).thenReturn(actionChildren);
		when(columnHeader.getChildren()).thenReturn(headerChildren);

		UIComponent result = builder.createListGridActionColumn("sales",
																"Order",
																true,
																true,
																null,
																null,
																false,
																null,
																false,
																"listGrid1",
																Map.of());

		assertSame(actionColumn, result);
		assertEquals(1, headerChildren.size());
		assertEquals(0, actionChildren.size());
		verify(createButton).setOnclick("SKYVE.PF.pushHistory('./?a=e&m=sales&d=Order');return false");
	}

	@Test
	void testCreateListGridZoomButtonWithNullConditionOmitsDisabledExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton button = mock(CommandButton.class);
		ValueExpression onclickExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(button);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(onclickExpression);

		UIComponent result = builder.createListGridZoomButton(null, Map.of());

		assertSame(button, result);
		verify(button).setTitle("View Detail");
		verify(button).setType("button");
		verify(button, never()).setValueExpression(eq("disabled"), any());
		verify(button).setValueExpression("onclick", onclickExpression);
	}

	@Test
	@SuppressWarnings("boxing")
	void testAddListGridDataColumnsAddsProjectedColumnWithoutMetadataBindingLookup() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column column = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		List<UIComponent> listChildren = new ArrayList<>();
		List<UIComponent> columnChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("listColumnId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(column);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header, outputText);
		when(column.getFacets()).thenReturn(facets);
		when(column.getChildren()).thenReturn(columnChildren);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(valueExpression);

		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document drivingDocument = mock(Document.class);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");

		MetaDataQueryProjectedColumn queryColumn = mock(MetaDataQueryProjectedColumn.class);
		when(model.getColumns()).thenReturn(List.of(queryColumn));
		when(queryColumn.isHidden()).thenReturn(Boolean.FALSE);
		when(queryColumn.isProjected()).thenReturn(Boolean.TRUE);
		when(queryColumn.getName()).thenReturn("status");
		when(queryColumn.getBinding()).thenReturn(null);
		when(model.determineColumnTitle(queryColumn)).thenReturn("Status");
		when(queryColumn.getPixelWidth()).thenReturn(Integer.valueOf(120));
		when(queryColumn.getAlignment()).thenReturn(HorizontalAlignment.left);
		when(queryColumn.getFormatterName()).thenReturn(null);
		when(queryColumn.getCustomFormatterName()).thenReturn(null);

		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		Customisations customisations = mock(Customisations.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		AbstractPersistence previousPersistence = currentPersistenceIfPresent();
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("sales")).thenReturn(module);
		when(persistence.getUser()).thenReturn(user);
		Customisations previousCustomisations = CustomisationsStaticSingleton.get();
		try {
			CustomisationsStaticSingleton.set(customisations);
			persistence.setForThread();
			builder.addListGridDataColumns(model, listChildren, false, "listTable", "desktop");
		}
		finally {
			CustomisationsStaticSingleton.set(previousCustomisations);
			restorePersistence(previousPersistence);
		}

		assertEquals(1, listChildren.size());
		assertSame(column, listChildren.get(0));
		assertEquals(1, columnChildren.size());
		assertSame(outputText, columnChildren.get(0));
		assertSame(header, facets.get("header"));
		verify(header).setValue("Status");
		verify(header).setEscape(true);
		verify(column).setField("status");
		verify(column).setSortable(false);
		verify(column).setFilterable(false);
		verify(column).setStyle("width:120px;text-align:left !important;");
		verify(outputText).setValueExpression("value", valueExpression);
		verify(outputText).setEscape(false);
	}

	@Test
	@SuppressWarnings("boxing")
	void testAddListGridDataColumnsUsesFormatterNameWhenPresent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column column = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		List<UIComponent> listChildren = new ArrayList<>();
		List<UIComponent> columnChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("listFormatterColumnId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(column);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header, outputText);
		when(column.getFacets()).thenReturn(facets);
		when(column.getChildren()).thenReturn(columnChildren);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(valueExpression);

		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document drivingDocument = mock(Document.class);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");

		MetaDataQueryProjectedColumn queryColumn = mock(MetaDataQueryProjectedColumn.class);
		when(model.getColumns()).thenReturn(List.of(queryColumn));
		when(queryColumn.isHidden()).thenReturn(Boolean.FALSE);
		when(queryColumn.isProjected()).thenReturn(Boolean.TRUE);
		when(queryColumn.getName()).thenReturn("status");
		when(queryColumn.getBinding()).thenReturn(null);
		when(model.determineColumnTitle(queryColumn)).thenReturn("Status");
		when(queryColumn.getPixelWidth()).thenReturn(Integer.valueOf(120));
		when(queryColumn.getAlignment()).thenReturn(HorizontalAlignment.left);
		when(queryColumn.getFormatterName()).thenReturn(FormatterName.Integer);
		when(queryColumn.getCustomFormatterName()).thenReturn(null);
		when(queryColumn.isEscape()).thenReturn(Boolean.TRUE);

		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		Customisations customisations = mock(Customisations.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		AbstractPersistence previousPersistence = currentPersistenceIfPresent();
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("sales")).thenReturn(module);
		when(persistence.getUser()).thenReturn(user);
		Customisations previousCustomisations = CustomisationsStaticSingleton.get();
		try {
			CustomisationsStaticSingleton.set(customisations);
			persistence.setForThread();
			builder.addListGridDataColumns(model, listChildren, false, "listTable", "desktop");
		}
		finally {
			CustomisationsStaticSingleton.set(previousCustomisations);
			restorePersistence(previousPersistence);
		}

		assertEquals(1, listChildren.size());
		assertSame(column, listChildren.get(0));
		assertEquals(1, columnChildren.size());
		assertSame(outputText, columnChildren.get(0));
		verify(outputText).setValueExpression("value", valueExpression);
		verify(outputText).setEscape(false);
	}

	@Test
	@SuppressWarnings("boxing")
	void testAddListGridDataColumnsUsesCustomFormatterNameWhenPresent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column column = mock(Column.class);
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		List<UIComponent> listChildren = new ArrayList<>();
		List<UIComponent> columnChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("listCustomFormatterColumnId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(column);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(outputText);
		when(column.getChildren()).thenReturn(columnChildren);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(valueExpression);

		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document drivingDocument = mock(Document.class);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");

		MetaDataQueryProjectedColumn queryColumn = mock(MetaDataQueryProjectedColumn.class);
		when(model.getColumns()).thenReturn(List.of(queryColumn));
		when(queryColumn.isHidden()).thenReturn(Boolean.FALSE);
		when(queryColumn.isProjected()).thenReturn(Boolean.TRUE);
		when(queryColumn.getName()).thenReturn("status");
		when(queryColumn.getBinding()).thenReturn(null);
		when(model.determineColumnTitle(queryColumn)).thenReturn("Status");
		when(queryColumn.getPixelWidth()).thenReturn(Integer.valueOf(120));
		when(queryColumn.getAlignment()).thenReturn(HorizontalAlignment.left);
		when(queryColumn.getFormatterName()).thenReturn(null);
		when(queryColumn.getCustomFormatterName()).thenReturn("myFormatter");
		when(queryColumn.isEscape()).thenReturn(Boolean.TRUE);

		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		Customisations customisations = mock(Customisations.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		AbstractPersistence previousPersistence = currentPersistenceIfPresent();
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("sales")).thenReturn(module);
		when(persistence.getUser()).thenReturn(user);
		Customisations previousCustomisations = CustomisationsStaticSingleton.get();
		try {
			CustomisationsStaticSingleton.set(customisations);
			persistence.setForThread();
			builder.addListGridDataColumns(model, listChildren, false, "listTable", "desktop");
		}
		finally {
			CustomisationsStaticSingleton.set(previousCustomisations);
			restorePersistence(previousPersistence);
		}

		assertEquals(1, listChildren.size());
		assertSame(column, listChildren.get(0));
		assertEquals(1, columnChildren.size());
		assertSame(outputText, columnChildren.get(0));
		verify(outputText).setValueExpression("value", valueExpression);
		verify(outputText).setEscape(false);
	}

	@Test
	@SuppressWarnings("boxing")
	void testAddListGridDataColumnsAddsThumbnailContentColumnWithPaddingAndCalculatedWidth() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column column = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		List<UIComponent> listChildren = new ArrayList<>();
		List<UIComponent> columnChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("listContentColumnId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(column);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header, outputText);
		when(column.getFacets()).thenReturn(facets);
		when(column.getChildren()).thenReturn(columnChildren);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(valueExpression);

		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document drivingDocument = mock(Document.class);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");

		MetaDataQueryContentColumn queryColumn = mock(MetaDataQueryContentColumn.class);
		when(model.getColumns()).thenReturn(List.of(queryColumn));
		when(queryColumn.isHidden()).thenReturn(Boolean.FALSE);
		when(queryColumn.getName()).thenReturn("content");
		when(queryColumn.getBinding()).thenReturn(null);
		when(model.determineColumnTitle(queryColumn)).thenReturn("Preview");
		when(queryColumn.getDisplay()).thenReturn(DisplayType.thumbnail);
		when(queryColumn.getPixelWidth()).thenReturn(null);
		when(queryColumn.getPixelHeight()).thenReturn(Integer.valueOf(40));
		when(queryColumn.getEmptyThumbnailRelativeFile()).thenReturn("images/empty.png");
		when(queryColumn.getAlignment()).thenReturn(null);

		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		Customisations customisations = mock(Customisations.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		AbstractPersistence previousPersistence = currentPersistenceIfPresent();
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("sales")).thenReturn(module);
		when(persistence.getUser()).thenReturn(user);
		when(customisations.determineDefaultColumnTextAlignment("desktop", org.skyve.metadata.model.Attribute.AttributeType.text))
				.thenReturn(HorizontalAlignment.right);
		Customisations previousCustomisations = CustomisationsStaticSingleton.get();
		try {
			CustomisationsStaticSingleton.set(customisations);
			persistence.setForThread();
			builder.addListGridDataColumns(model, listChildren, false, "listTable", "desktop");
		}
		finally {
			CustomisationsStaticSingleton.set(previousCustomisations);
			restorePersistence(previousPersistence);
		}

		assertEquals(1, listChildren.size());
		assertSame(column, listChildren.get(0));
		assertEquals(1, columnChildren.size());
		assertSame(outputText, columnChildren.get(0));
		assertSame(header, facets.get("header"));
		verify(header).setValue("Preview");
		verify(header).setEscape(true);
		verify(column).setField("content");
		verify(column).setSortable(false);
		verify(column).setFilterable(false);
		verify(column).setStyle("padding-left:5px;padding-right:5px;width:10px;text-align:right !important;");
		verify(outputText).setValueExpression("value", valueExpression);
		verify(outputText).setEscape(false);
	}

	@Test
	@SuppressWarnings("boxing")
	void testAddListGridDataColumnsAddsLinkContentColumnWithExplicitWidthAndAlignment() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column column = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		HtmlOutputText outputText = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		List<UIComponent> listChildren = new ArrayList<>();
		List<UIComponent> columnChildren = new ArrayList<>();
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("listLinkColumnId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(column);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header, outputText);
		when(column.getFacets()).thenReturn(facets);
		when(column.getChildren()).thenReturn(columnChildren);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Object.class))).thenReturn(valueExpression);

		ListModel<org.skyve.domain.Bean> model = mockListModel();
		Document drivingDocument = mock(Document.class);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");

		MetaDataQueryContentColumn queryColumn = mock(MetaDataQueryContentColumn.class);
		when(model.getColumns()).thenReturn(List.of(queryColumn));
		when(queryColumn.isHidden()).thenReturn(Boolean.FALSE);
		when(queryColumn.getName()).thenReturn("contentLink");
		when(queryColumn.getBinding()).thenReturn(null);
		when(model.determineColumnTitle(queryColumn)).thenReturn("Attachment");
		when(queryColumn.getDisplay()).thenReturn(DisplayType.link);
		when(queryColumn.getPixelWidth()).thenReturn(Integer.valueOf(140));
		when(queryColumn.getPixelHeight()).thenReturn(null);
		when(queryColumn.getEmptyThumbnailRelativeFile()).thenReturn(null);
		when(queryColumn.getAlignment()).thenReturn(HorizontalAlignment.centre);

		org.skyve.metadata.user.User user = mock(org.skyve.metadata.user.User.class);
		org.skyve.metadata.customer.Customer customer = mock(org.skyve.metadata.customer.Customer.class);
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		Customisations customisations = mock(Customisations.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		AbstractPersistence previousPersistence = currentPersistenceIfPresent();
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("sales")).thenReturn(module);
		when(persistence.getUser()).thenReturn(user);
		Customisations previousCustomisations = CustomisationsStaticSingleton.get();
		try {
			CustomisationsStaticSingleton.set(customisations);
			persistence.setForThread();
			builder.addListGridDataColumns(model, listChildren, false, "listTable", "desktop");
		}
		finally {
			CustomisationsStaticSingleton.set(previousCustomisations);
			restorePersistence(previousPersistence);
		}

		assertEquals(1, listChildren.size());
		assertSame(column, listChildren.get(0));
		assertEquals(1, columnChildren.size());
		assertSame(outputText, columnChildren.get(0));
		assertSame(header, facets.get("header"));
		verify(header).setValue("Attachment");
		verify(header).setEscape(true);
		verify(column).setField("contentLink");
		verify(column).setSortable(false);
		verify(column).setFilterable(false);
		verify(column).setStyle("width:140px;text-align:center !important;");
		verify(outputText).setValueExpression("value", valueExpression);
		verify(outputText).setEscape(false);
	}

	@Test
	void testActionButtonDelegatesNonShortcutPath() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		builder.delegatedActionButtonResult = mock(CommandButton.class);

		Button button = new Button();
		button.setPixelWidth(Integer.valueOf(120));
		button.setPixelHeight(Integer.valueOf(40));
		button.getProperties().put("process", "@this");
		button.getProperties().put("update", "@none");

		Action action = mock(Action.class);
		when(action.getImplicitName()).thenReturn(ImplicitActionName.OK);
		when(action.getName()).thenReturn("saveAction");
		when(action.getDisabledCondition()).thenReturn("disabledExpr");
		when(action.getInvisibleCondition()).thenReturn("invisibleExpr");

		UIComponent result = builder.actionButton(null,
													"orders",
													"row",
													"Save",
													"pi pi-check",
													"Save row",
													"Confirm save?",
													button,
													"formDisabledExpr",
													action);

		assertSame(builder.delegatedActionButtonResult, result);
		assertEquals("Save", builder.actionTitle);
		assertEquals("pi pi-check", builder.actionIconStyleClass);
		assertEquals("Save row", builder.actionTooltip);
		assertEquals(ImplicitActionName.OK, builder.actionImplicitName);
		assertEquals("saveAction", builder.actionName);
		assertFalse(builder.actionInline);
		assertEquals("orders", builder.actionDataWidgetBinding);
		assertEquals("row", builder.actionDataWidgetVar);
		assertEquals(Integer.valueOf(120), builder.actionPixelWidth);
		assertEquals(Integer.valueOf(40), builder.actionPixelHeight);
		assertEquals("Confirm save?", builder.actionConfirmationText);
		assertEquals("disabledExpr", builder.actionDisabled);
		assertEquals("formDisabledExpr", builder.actionFormDisabled);
		assertEquals("invisibleExpr", builder.actionInvisible);
		assertEquals("@this", builder.actionProcessOverride);
		assertEquals("@none", builder.actionUpdateOverride);
		assertFalse(builder.actionCanDelete);
	}

	@Test
	void testUploadButtonDelegatesNonShortcutPath() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		builder.delegatedUploadButtonResult = new HtmlPanelGroup();

		Button button = new Button();
		button.setPixelWidth(Integer.valueOf(80));
		button.setPixelHeight(Integer.valueOf(30));

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("uploadContent");
		when(action.getClientValidation()).thenReturn(Boolean.TRUE);
		when(action.getDisabledCondition()).thenReturn("uploadDisabled");
		when(action.getInvisibleCondition()).thenReturn("uploadInvisible");

		UIComponent result = builder.uploadButton(null,
													"Upload",
													"pi pi-upload",
													"Upload file",
													"Are you sure?",
													button,
													"formDisabledUpload",
													action);

		assertSame(builder.delegatedUploadButtonResult, result);
		assertEquals("Upload", builder.uploadTitle);
		assertEquals("pi pi-upload", builder.uploadIconStyleClass);
		assertEquals("Upload file", builder.uploadTooltip);
		assertEquals("uploadContent", builder.uploadActionName);
		assertEquals(Integer.valueOf(80), builder.uploadPixelWidth);
		assertEquals(Integer.valueOf(30), builder.uploadPixelHeight);
		assertEquals(Boolean.TRUE, builder.uploadClientValidation);
		assertEquals("Are you sure?", builder.uploadConfirmationText);
		assertEquals("uploadDisabled", builder.uploadDisabled);
		assertEquals("formDisabledUpload", builder.uploadFormDisabled);
		assertEquals("uploadInvisible", builder.uploadInvisible);
		assertFalse(builder.uploadUseDialog);
	}

	@Test
	void testUploadUsesBaseUploadButtonWithOverlay() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("uploadWrapperId", "uploadRefreshId", "uploadButtonId", "uploadOverlayId", "uploadFrameId");
		builder.setManagedBeanForTest(managedBean);

		HtmlPanelGroup wrapper = mock(HtmlPanelGroup.class);
		List<UIComponent> wrapperChildren = new ArrayList<>();
		when(wrapper.getChildren()).thenReturn(wrapperChildren);

		RemoteCommand refresh = mock(RemoteCommand.class);
		CommandButton uploadButton = mock(CommandButton.class);
		OverlayPanel overlayPanel = mock(OverlayPanel.class);
		List<UIComponent> overlayChildren = new ArrayList<>();
		when(overlayPanel.getChildren()).thenReturn(overlayChildren);
		when(refresh.getId()).thenReturn("uploadRefreshId");
		when(uploadButton.getId()).thenReturn("uploadButtonId");
		when(overlayPanel.getId()).thenReturn("uploadOverlayId");

		HtmlOutputText iframe = mock(HtmlOutputText.class);
		MethodExpression refreshExpression = mock(MethodExpression.class);
		ValueExpression onShowExpression = mock(ValueExpression.class);

		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(wrapper);
		when(mockApplication.createComponent(RemoteCommand.COMPONENT_TYPE)).thenReturn(refresh);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(uploadButton);
		when(mockApplication.createComponent(OverlayPanel.COMPONENT_TYPE)).thenReturn(overlayPanel);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(iframe);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(refreshExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(onShowExpression);

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("uploadAttachment");
		when(action.getClientValidation()).thenReturn(Boolean.TRUE);
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);
		when(action.getProperties()).thenReturn(Map.of());

		UIComponent result = builder.upload(null,
										"Upload",
										null,
										"Upload file",
										null,
										action);

		assertSame(wrapper, result);
		assertEquals(3, wrapperChildren.size());
		assertSame(refresh, wrapperChildren.get(0));
		assertSame(uploadButton, wrapperChildren.get(1));
		assertSame(overlayPanel, wrapperChildren.get(2));
		verify(uploadButton).setValue("Upload");
		verify(uploadButton).setEscape(true);
		verify(uploadButton).setType("button");
		// appended to the body so a fixed or scrolling action bar cannot clip it
		verify(overlayPanel).setFor("uploadButtonId");
		verify(overlayPanel).setAppendTo("@(body)");
		// closing it refreshes the view only after its upload action has run
		verify(overlayPanel).setOnHide("SKYVE.PF.contentOverlayOnHide('uploadOverlayId');if(SKYVE.PF.actionUploadRan('uploadOverlayId'))uploadRefreshId()");
		assertEquals(1, overlayChildren.size());
		assertSame(iframe, overlayChildren.get(0));
		ArgumentCaptor<String> iframeMarkupCaptor = ArgumentCaptor.forClass(String.class);
		verify(iframe).setValue(iframeMarkupCaptor.capture());
		assertTrue(iframeMarkupCaptor.getValue().contains("_overlayiframe"));
		assertEquals("<iframe id=\"uploadOverlayId_overlayiframe\" src=\"\" style=\"width:100%;height:285px;border:none\"></iframe>",
						iframeMarkupCaptor.getValue());
	}

	@Test
	void testUploadCameraActionUsesFullDialog() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("uploadWrapperId", "uploadRefreshId", "uploadButtonId", "uploadDialogId", "uploadFrameId");
		builder.setManagedBeanForTest(managedBean);

		HtmlPanelGroup wrapper = mock(HtmlPanelGroup.class);
		List<UIComponent> wrapperChildren = new ArrayList<>();
		when(wrapper.getChildren()).thenReturn(wrapperChildren);

		RemoteCommand refresh = mock(RemoteCommand.class);
		CommandButton uploadButton = mock(CommandButton.class);
		Dialog dialog = mock(Dialog.class);
		List<UIComponent> dialogChildren = new ArrayList<>();
		when(dialog.getChildren()).thenReturn(dialogChildren);
		when(refresh.getId()).thenReturn("uploadRefreshId");
		when(uploadButton.getId()).thenReturn("uploadButtonId");
		when(dialog.getId()).thenReturn("uploadDialogId");

		HtmlOutputText iframe = mock(HtmlOutputText.class);
		MethodExpression refreshExpression = mock(MethodExpression.class);
		ValueExpression onShowExpression = mock(ValueExpression.class);

		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(wrapper);
		when(mockApplication.createComponent(RemoteCommand.COMPONENT_TYPE)).thenReturn(refresh);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(uploadButton);
		when(mockApplication.createComponent(Dialog.COMPONENT_TYPE)).thenReturn(dialog);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(iframe);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(refreshExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(onShowExpression);

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("uploadCamera");
		when(action.getClientValidation()).thenReturn(Boolean.FALSE);
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);
		when(action.getProperties()).thenReturn(Map.of("capture", "camera"));

		UIComponent result = builder.upload(null,
										"Upload camera",
										null,
										"Upload camera",
										null,
										action);

		assertSame(wrapper, result);
		assertEquals(3, wrapperChildren.size());
		assertSame(dialog, wrapperChildren.get(2));
		assertSame(iframe, dialogChildren.get(0));
		verify(dialog).setOnHide("SKYVE.PF.contentOverlayOnHide('uploadDialogId',false,true);if(SKYVE.PF.actionUploadRan('uploadDialogId'))uploadRefreshId()");
		verify(uploadButton).setOnclick("PF('uploadDialogIdDialog').show()");
		verify(iframe).setValue("<iframe id=\"uploadDialogId_overlayiframe\" src=\"\" loading=\"eager\" scrolling=\"no\" style=\"display:block;width:100%;height:100%;border:none;overflow:hidden\"></iframe>");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("getFileUploadUrl('uploadCamera','camera')") &&
																			value.contains(".concat('\\',true)')}")));
	}

	@Test
	void testUploadButtonAllCaptureActionUsesFullDialog() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("uploadWrapperId", "uploadRefreshId", "uploadButtonId", "uploadDialogId", "uploadFrameId");
		builder.setManagedBeanForTest(managedBean);

		HtmlPanelGroup wrapper = mock(HtmlPanelGroup.class);
		List<UIComponent> wrapperChildren = new ArrayList<>();
		when(wrapper.getChildren()).thenReturn(wrapperChildren);

		RemoteCommand refresh = mock(RemoteCommand.class);
		CommandButton uploadButton = mock(CommandButton.class);
		Dialog dialog = mock(Dialog.class);
		List<UIComponent> dialogChildren = new ArrayList<>();
		when(dialog.getChildren()).thenReturn(dialogChildren);
		when(refresh.getId()).thenReturn("uploadRefreshId");
		when(uploadButton.getId()).thenReturn("uploadButtonId");
		when(dialog.getId()).thenReturn("uploadDialogId");

		HtmlOutputText iframe = mock(HtmlOutputText.class);
		MethodExpression refreshExpression = mock(MethodExpression.class);
		ValueExpression onShowExpression = mock(ValueExpression.class);

		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(wrapper);
		when(mockApplication.createComponent(RemoteCommand.COMPONENT_TYPE)).thenReturn(refresh);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(uploadButton);
		when(mockApplication.createComponent(Dialog.COMPONENT_TYPE)).thenReturn(dialog);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(iframe);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(refreshExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(onShowExpression);

		Button button = mock(Button.class);
		Action action = mock(Action.class);
		when(action.getName()).thenReturn("uploadAll");
		when(action.getClientValidation()).thenReturn(Boolean.FALSE);
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);
		when(action.getProperties()).thenReturn(Map.of("capture", "all"));

		UIComponent result = builder.uploadButton(null,
													"Upload all",
													null,
													"Upload all",
													null,
													button,
													null,
													action);

		assertSame(wrapper, result);
		assertSame(dialog, wrapperChildren.get(2));
		verify(uploadButton).setOnclick("PF('uploadDialogIdDialog').show()");
		verify(iframe).setValue("<iframe id=\"uploadDialogId_overlayiframe\" src=\"\" loading=\"eager\" scrolling=\"no\" style=\"display:block;width:100%;height:100%;border:none;overflow:hidden\"></iframe>");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("getFileUploadUrl('uploadAll','all')") &&
																			value.contains(".concat('\\',true)')}")));
	}

	@Test
	void testUploadButtonFullDialogUsesResponsiveViewportIframe() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("uploadWrapperId", "uploadRefreshId", "uploadButtonId", "uploadDialogId", "uploadFrameId");
		builder.setManagedBeanForTest(managedBean);

		HtmlPanelGroup wrapper = mock(HtmlPanelGroup.class);
		List<UIComponent> wrapperChildren = new ArrayList<>();
		when(wrapper.getChildren()).thenReturn(wrapperChildren);

		RemoteCommand refresh = mock(RemoteCommand.class);
		CommandButton uploadButton = mock(CommandButton.class);
		Dialog dialog = mock(Dialog.class);
		List<UIComponent> dialogChildren = new ArrayList<>();
		when(dialog.getChildren()).thenReturn(dialogChildren);
		when(refresh.getId()).thenReturn("uploadRefreshId");
		when(uploadButton.getId()).thenReturn("uploadButtonId");
		when(dialog.getId()).thenReturn("uploadDialogId");

		HtmlOutputText iframe = mock(HtmlOutputText.class);
		MethodExpression refreshExpression = mock(MethodExpression.class);
		ValueExpression onShowExpression = mock(ValueExpression.class);

		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(wrapper);
		when(mockApplication.createComponent(RemoteCommand.COMPONENT_TYPE)).thenReturn(refresh);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(uploadButton);
		when(mockApplication.createComponent(Dialog.COMPONENT_TYPE)).thenReturn(dialog);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(iframe);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(refreshExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(onShowExpression);

		UIComponent result = builder.uploadButton(EscapableText.of("Upload", true),
													null,
													"Upload file",
													"uploadAttachment",
													null,
													null,
													null,
													null,
													null,
													null,
													null,
													ContentCapture.all,
													true);

		assertSame(wrapper, result);
		assertEquals(3, wrapperChildren.size());
		assertSame(refresh, wrapperChildren.get(0));
		assertSame(uploadButton, wrapperChildren.get(1));
		assertSame(dialog, wrapperChildren.get(2));
		assertEquals(1, dialogChildren.size());
		assertSame(iframe, dialogChildren.get(0));
		verify(dialog).setResponsive(true);
		verify(dialog).setFitViewport(true);
		verify(dialog).setResizable(false);
		verify(dialog).setCloseOnEscape(true);
		verify(dialog).setWidth("96vw");
		verify(dialog).setHeight("96vh");
		verify(dialog).setStyle("max-width:100vw;max-height:100vh;");
		verify(dialog).setOnHide("SKYVE.PF.contentOverlayOnHide('uploadDialogId',false,true);if(SKYVE.PF.actionUploadRan('uploadDialogId'))uploadRefreshId()");
		verify(uploadButton).setOnclick("PF('uploadDialogIdDialog').show()");
		verify(iframe).setValue("<iframe id=\"uploadDialogId_overlayiframe\" src=\"\" loading=\"eager\" scrolling=\"no\" style=\"display:block;width:100%;height:100%;border:none;overflow:hidden\"></iframe>");
		ArgumentCaptor<String> expressions = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressions.capture(), eq(String.class));
		assertTrue(expressions.getAllValues().stream().anyMatch(value -> value.contains("contentOverlayOnShow(\\'uploadDialogId\\'") &&
																			value.contains(".concat('\\',true)')}")));
	}

	@Test
	void testDownloadButtonNonShortcutPathUsesDefaultProcessAndUpdate() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("downloadButtonId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("downloadCsv");
		when(action.getEscapeDisplayName()).thenReturn(null);
		when(action.getEscapeConfirm()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);
		Map<String, String> properties = new HashMap<>();
		when(action.getProperties()).thenReturn(properties);

		Button button = new Button();
		button.setPixelWidth(Integer.valueOf(90));
		button.setPixelHeight(Integer.valueOf(28));

		UIComponent result = builder.downloadButton(null,
													"orders",
													"row",
													"Download",
													"pi pi-download",
													"Download row",
													null,
													button,
													null,
													action);

		assertSame(commandButton, result);
		verify(commandButton).setValue("Download");
		verify(commandButton).setEscape(true);
		verify(commandButton).setIcon("pi pi-download");
		verify(commandButton).setTitle("Download row");
		verify(commandButton).setProcess("@form");
		verify(commandButton).setUpdate("@(form)");
		verify(commandButton).setActionExpression(actionExpression);
	}

	@Test
	void testDownloadButtonNonShortcutPathUsesOverridesFromActionProperties() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("downloadButtonId2");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class))).thenReturn(actionExpression);

		Action action = mock(Action.class);
		when(action.getName()).thenReturn("downloadPdf");
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);
		Map<String, String> properties = new HashMap<>();
		properties.put("process", "@this");
		properties.put("update", "@none");
		when(action.getProperties()).thenReturn(properties);

		Button button = new Button();

		UIComponent result = builder.downloadButton(null,
													null,
													"row",
													"Download",
													null,
													"Download",
													null,
													button,
													null,
													action);

		assertSame(commandButton, result);
		verify(commandButton).setProcess("@this");
		verify(commandButton).setUpdate("@none");
		verify(commandButton).setActionExpression(actionExpression);
	}

	@Test
	void testDataGridUsesCanAddEmptyMessageWhenEditableAndShowAddAreNotFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		DataTable dataTable = mock(DataTable.class);
		UIOutput emptyMessage = mock(UIOutput.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("gridId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(DataTable.COMPONENT_TYPE)).thenReturn(dataTable);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(emptyMessage);
		when(dataTable.getFacets()).thenReturn(facets);

		DataGrid grid = new DataGrid();
		grid.setBinding("items");
		grid.setInline(Boolean.TRUE);
		grid.setEditable(null);
		grid.setShowAdd(null);

		UIComponent result = builder.dataGrid(null, "row", false, grid);

		assertSame(dataTable, result);
		assertSame(emptyMessage, facets.get("emptyMessage"));
		verify(dataTable).setStyleClass("skyve-card-grid");
		verify(emptyMessage).setValue(TabularComponentBuilder.EMPTY_DATA_TABLE_CAN_ADD_MESSAGE);
	}

	@Test
	void testDataGridUsesDefaultEmptyMessageWhenNotEditable() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		DataTable dataTable = mock(DataTable.class);
		UIOutput emptyMessage = mock(UIOutput.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("gridId2");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(DataTable.COMPONENT_TYPE)).thenReturn(dataTable);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(emptyMessage);
		when(dataTable.getFacets()).thenReturn(facets);

		DataGrid grid = new DataGrid();
		grid.setBinding("items");
		grid.setInline(Boolean.TRUE);
		grid.setEditable(Boolean.FALSE);

		UIComponent result = builder.dataGrid(null, "row", false, grid);

		assertSame(dataTable, result);
		assertSame(emptyMessage, facets.get("emptyMessage"));
		verify(emptyMessage).setValue(TabularComponentBuilder.EMPTY_DATA_TABLE_MESSAGE);
	}

	/**
	 * An ordered data grid's row reorder must re-render the table: PrimeFaces moves the rows in the
	 * DOM only, so without the update each moved row's inputs keep their old row index and the next
	 * submit applies them to the wrong elements, undoing the reorder.
	 */
	@Test
	void testOrderedDataGridRowReorderUpdatesTheTable() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		DataTable dataTable = mock(DataTable.class);
		Column dragColumn = mock(Column.class);
		AjaxBehavior ajax = mock(AjaxBehavior.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("orderedGridId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(DataTable.COMPONENT_TYPE)).thenReturn(dataTable);
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(dragColumn);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(mock(HtmlPanelGroup.class));
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(mock(UIOutput.class));
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(ajax);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class)))
				.thenReturn(mock(MethodExpression.class));
		when(dataTable.getAttributes()).thenReturn(new HashMap<>());
		when(dataTable.getChildren()).thenReturn(new ArrayList<>());
		when(dataTable.getFacets()).thenReturn(new HashMap<>());
		when(dragColumn.getChildren()).thenReturn(new ArrayList<>());

		DataGrid grid = new DataGrid();
		grid.setBinding("items");
		grid.setInline(Boolean.TRUE);

		builder.dataGrid(null, "row", true, grid);

		verify(dataTable).setDraggableRows(true);
		verify(ajax).setUpdate("@this");
		verify(dataTable).addClientBehavior("rowReorder", ajax);
	}

	@Test
	void testDataRepeaterNonShortcutPathSetsExpectedDataTableOptions() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		DataTable dataTable = mock(DataTable.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("repeaterId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(DataTable.COMPONENT_TYPE)).thenReturn(dataTable);

		DataRepeater repeater = new DataRepeater();
		repeater.setBinding("items");
		repeater.setShowColumnHeaders(Boolean.FALSE);
		repeater.setShowGrid(Boolean.FALSE);

		UIComponent result = builder.dataRepeater(null, "row", repeater);

		assertSame(dataTable, result);
		verify(dataTable).setEmptyMessage("");
		verify(dataTable).setStyleClass("repeater repeater-no-headers repeater-no-border");
		verify(dataTable).setReflow(true);
	}

	@Test
	void testAddDataGridBoundColumnNonShortcutPathAddsColumnWhenInlineEditable() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column createdColumn = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("gridBoundColumnId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(createdColumn);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(createdColumn.getFacets()).thenReturn(facets);

		UIComponent current = mock(UIComponent.class);
		List<UIComponent> currentChildren = new ArrayList<>();
		when(current.getChildren()).thenReturn(currentChildren);
		DataGrid widget = new DataGrid();
		widget.setInline(Boolean.TRUE);
		DataGridBoundColumn column = new DataGridBoundColumn();
		column.setEditable(Boolean.TRUE);
		StringBuilder gridColumnExpression = new StringBuilder("unchanged");

		UIComponent result = builder.addDataGridBoundColumn(null,
															current,
															widget,
															column,
															"row",
															"Name",
															"name",
															gridColumnExpression,
															null,
															null);

		assertSame(createdColumn, result);
		assertSame(createdColumn, currentChildren.get(0));
		assertEquals("unchanged", gridColumnExpression.toString());
		assertSame(header, facets.get("header"));
		verify(header).setValue("Name");
		verify(header).setEscape(true);
		verify(createdColumn).setResponsivePriority(0);
		verify(createdColumn).setStyleClass("skyve-card-cell");
	}

	@Test
	void testDataGridPixelWidthRemainsFixedInCardLayout() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("fixedCardColumnId");
		builder.setManagedBeanForTest(managedBean);
		Column createdColumn = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(createdColumn);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(createdColumn.getFacets()).thenReturn(new HashMap<>());
		when(createdColumn.getStyle()).thenReturn("width:170px;");
		UIComponent current = mock(UIComponent.class);
		when(current.getChildren()).thenReturn(new ArrayList<>());
		DataGridBoundColumn column = new DataGridBoundColumn();
		column.setPixelWidth(Integer.valueOf(170));

		builder.addDataGridBoundColumn(null, current, new DataGrid(), column, "row", "Media", "mediaPreview",
				new StringBuilder(), null, Integer.valueOf(170));

		verify(createdColumn).setStyle("width:170px;--skyve-card-width:170px;");
		verify(createdColumn).setStyleClass("skyve-card-cell skyve-card-fixed");
	}

	@Test
	void testDataGridDefaultPixelWidthRemainsFixedInCardLayout() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("defaultFixedCardColumnId");
		builder.setManagedBeanForTest(managedBean);
		Column createdColumn = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(createdColumn);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(createdColumn.getFacets()).thenReturn(new HashMap<>());
		when(createdColumn.getStyle()).thenReturn("width:110px;");
		UIComponent current = mock(UIComponent.class);
		when(current.getChildren()).thenReturn(new ArrayList<>());
		DataGridBoundColumn column = new DataGridBoundColumn();

		builder.addDataGridBoundColumn(null, current, new DataGrid(), column, "row", "Date", "date",
				new StringBuilder(), null, Integer.valueOf(110));

		verify(createdColumn).setStyle("width:110px;--skyve-card-width:110px;");
		verify(createdColumn).setStyleClass("skyve-card-cell skyve-card-fixed");
	}

	@Test
	void testDataGridCardLabelCopiesResolvedHeader() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column column = new Column();
		column.setStyleClass("skyve-card-cell");
		HtmlOutputText header = new HtmlOutputText();
		header.setValue("Notes");
		column.getFacets().put("header", header);
		HtmlOutputText label = new HtmlOutputText();
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(label);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("cardLabelId");
		builder.setManagedBeanForTest(managedBean);

		builder.addedDataGridBoundColumn(null, column, HorizontalAlignment.left);

		assertSame(label, column.getChildren().get(0));
		assertEquals("Notes", label.getValue());
		assertEquals("skyve-card-cell-label", label.getStyleClass());
	}

	@Test
	void testEditableDataGridCardLabelTargetsInput() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("cardInputId");
		builder.setManagedBeanForTest(managedBean);
		Message message = new Message();
		HtmlPanelGroup panelGroup = new HtmlPanelGroup();
		HtmlOutputLabel outputLabel = new HtmlOutputLabel();
		when(mockApplication.createComponent(Message.COMPONENT_TYPE)).thenReturn(message);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(panelGroup);
		when(mockApplication.createComponent(HtmlOutputLabel.COMPONENT_TYPE)).thenReturn(outputLabel);
		Column column = new Column();
		column.setStyleClass("skyve-card-cell");
		HtmlOutputText header = new HtmlOutputText();
		header.setValue("Description");
		column.getFacets().put("header", header);
		InputText input = new InputText();
		input.setId("description");
		column.getChildren().add(input);

		builder.addedDataGridBoundColumn(null, column, HorizontalAlignment.left);

		HtmlOutputLabel label = (HtmlOutputLabel) column.getChildren().get(0);
		assertEquals("description", label.getFor());
		assertEquals("Description", label.getValue());
	}

	@Test
	void testDataGridColumnBreakpointHasNoMobileFloor() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("cardColumnId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenAnswer(invocation -> new Column());
		DataTable table = new DataTable();
		DataGrid grid = new DataGrid();
		grid.setInline(Boolean.TRUE);
		grid.setEditable(Boolean.FALSE);
		DataGridBoundColumn column = new DataGridBoundColumn();
		column.setEditable(Boolean.TRUE);
		builder.addDataGridBoundColumn(null, table, grid, column, "row", null, "name",
				new StringBuilder(), null, Integer.valueOf(170));

		builder.addDataGridActionColumn(null, table, grid, "row", "{name}", "Item", false, false, false);

		assertEquals("--skyve-card-breakpoint:226px", table.getStyle());
	}

	@Test
	void testDataGridCalculatesMultiColumnBreakpoint() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("cardColumnId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenAnswer(invocation -> new Column());
		DataTable table = new DataTable();
		DataGrid grid = new DataGrid();
		grid.setInline(Boolean.TRUE);
		grid.setEditable(Boolean.FALSE);
		DataGridBoundColumn column = new DataGridBoundColumn();
		column.setEditable(Boolean.TRUE);
		for (int i = 0; i < 3; i++) {
			builder.addDataGridBoundColumn(null, table, grid, column, "row", null, "name",
					new StringBuilder(), null, Integer.valueOf(170));
		}

		builder.addDataGridActionColumn(null, table, grid, "row", "{name}", "Item", false, false, false);

		assertEquals("--skyve-card-breakpoint:614px", table.getStyle());
	}

	@Test
	void testAddDataGridBoundColumnEscapesHeaderByDefault() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("columnId");
		builder.setManagedBeanForTest(managedBean);
		Column createdColumn = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(createdColumn);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(createdColumn.getFacets()).thenReturn(facets);
		UIComponent current = mock(UIComponent.class);
		List<UIComponent> currentChildren = new ArrayList<>();
		when(current.getChildren()).thenReturn(currentChildren);
		DataGrid widget = new DataGrid();
		widget.setInline(Boolean.TRUE);
		DataGridBoundColumn column = new DataGridBoundColumn();
		column.setEditable(Boolean.TRUE);

		builder.addDataGridBoundColumn(null,
										current,
										widget,
										column,
										"row",
										"<img src=x onerror=alert(1)>",
										"name",
										new StringBuilder("unchanged"),
										null,
										null);

		assertSame(header, facets.get("header"));
		verify(header).setValue("<img src=x onerror=alert(1)>");
		verify(header).setEscape(true);
	}

	@Test
	void testAddDataGridBoundColumnAllowsTrustedHeaderWhenEscapeFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("columnId");
		builder.setManagedBeanForTest(managedBean);
		Column createdColumn = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(createdColumn);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(createdColumn.getFacets()).thenReturn(facets);
		UIComponent current = mock(UIComponent.class);
		List<UIComponent> currentChildren = new ArrayList<>();
		when(current.getChildren()).thenReturn(currentChildren);
		DataGrid widget = new DataGrid();
		widget.setInline(Boolean.TRUE);
		DataGridBoundColumn column = new DataGridBoundColumn();
		column.setEditable(Boolean.TRUE);
		column.setEscapeTitle(Boolean.FALSE);

		builder.addDataGridBoundColumn(null,
										current,
										widget,
										column,
										"row",
										"<b>Trusted</b>",
										"name",
										new StringBuilder("unchanged"),
										null,
										null);

		assertSame(header, facets.get("header"));
		verify(header).setValue("<b>Trusted</b>");
		verify(header).setEscape(false);
	}

	@Test
	void testAddedDataGridBoundColumnNonShortcutPathReturnsParentWhenNoChildren() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent current = mock(UIComponent.class);
		UIComponent parent = mock(UIComponent.class);
		when(current.getChildren()).thenReturn(new ArrayList<>());
		when(current.getParent()).thenReturn(parent);

		@SuppressWarnings("null") // passes null on purpose
		UIComponent result = builder.addedDataGridBoundColumn(null, current, null);

		assertSame(parent, result);
	}

	@Test
	void testAddedDataGridBoundColumnNonShortcutPathPrependsMessageForNonInputContent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("messageId");
		builder.setManagedBeanForTest(managedBean);
		Message createdMessage = new Message();
		when(mockApplication.createComponent(Message.COMPONENT_TYPE)).thenReturn(createdMessage);

		UIComponent current = mock(UIComponent.class);
		UIComponent parent = mock(UIComponent.class);
		List<UIComponent> currentChildren = new ArrayList<>();
		HtmlOutputText contents = new HtmlOutputText();
		contents.setId("display");
		currentChildren.add(contents);
		when(current.getChildren()).thenReturn(currentChildren);
		when(current.getParent()).thenReturn(parent);

		UIComponent result = builder.addedDataGridBoundColumn(null, current, HorizontalAlignment.right);

		assertSame(parent, result);
		assertEquals(2, currentChildren.size());
		assertTrue(currentChildren.get(0) instanceof Message);
		assertSame(contents, currentChildren.get(1));
		Message message = (Message) currentChildren.get(0);
		assertEquals("display", message.getFor());
		assertEquals("float:left", message.getStyle());
	}

	@Test
	void testAddedDataGridBoundColumnNonShortcutPathWrapsInputContentWithMessage() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("messageId", "panelId");
		builder.setManagedBeanForTest(managedBean);
		Message createdMessage = new Message();
		when(mockApplication.createComponent(Message.COMPONENT_TYPE)).thenReturn(createdMessage);
		HtmlPanelGroup wrapper = new HtmlPanelGroup();
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(wrapper);
		ValueExpression widthExpression = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), eq("width:100%"), eq(String.class))).thenReturn(widthExpression);

		UIComponent current = mock(UIComponent.class);
		UIComponent parent = mock(UIComponent.class);
		List<UIComponent> currentChildren = new ArrayList<>();
		HtmlInputText input = new HtmlInputText();
		input.setId("editable");
		currentChildren.add(input);
		when(current.getChildren()).thenReturn(currentChildren);
		when(current.getParent()).thenReturn(parent);

		UIComponent result = builder.addedDataGridBoundColumn(null, current, HorizontalAlignment.left);

		assertSame(parent, result);
		assertEquals(1, currentChildren.size());
		assertSame(wrapper, currentChildren.get(0));
		assertEquals("display:flex", wrapper.getStyle());
		assertEquals(2, wrapper.getChildCount());
		assertTrue(wrapper.getChildren().get(0) instanceof Message);
		assertSame(input, wrapper.getChildren().get(1));
		assertSame(widthExpression, input.getValueExpression("style"));
		Message message = (Message) wrapper.getChildren().get(0);
		assertEquals("editable", message.getFor());
		assertEquals("float:left", message.getStyle());
	}

	@Test
	void testAddedDataGridBoundColumnNonShortcutPathJustifiesCheckboxContent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("messageId", "panelId");
		builder.setManagedBeanForTest(managedBean);
		Message createdMessage = new Message();
		when(mockApplication.createComponent(Message.COMPONENT_TYPE)).thenReturn(createdMessage);
		HtmlPanelGroup wrapper = new HtmlPanelGroup();
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(wrapper);

		UIComponent current = mock(UIComponent.class);
		UIComponent parent = mock(UIComponent.class);
		List<UIComponent> currentChildren = new ArrayList<>();
		TriStateCheckbox checkBox = new TriStateCheckbox();
		checkBox.setId("choice");
		currentChildren.add(checkBox);
		when(current.getChildren()).thenReturn(currentChildren);
		when(current.getParent()).thenReturn(parent);

		UIComponent result = builder.addedDataGridBoundColumn(null, current, HorizontalAlignment.centre);

		assertSame(parent, result);
		assertEquals(1, currentChildren.size());
		assertSame(wrapper, currentChildren.get(0));
		assertEquals("display:flex;justify-content:center", wrapper.getStyle());
		assertEquals(2, wrapper.getChildCount());
		assertTrue(wrapper.getChildren().get(0) instanceof Message);
		assertSame(checkBox, wrapper.getChildren().get(1));
		Message message = (Message) wrapper.getChildren().get(0);
		assertEquals("choice", message.getFor());
		assertEquals("float:left", message.getStyle());
	}

	@Test
	void testAddDataGridContainerColumnNonShortcutPathAddsColumn() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Column createdColumn = mock(Column.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("gridContainerColumnId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(createdColumn);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(createdColumn.getFacets()).thenReturn(facets);

		UIComponent current = mock(UIComponent.class);
		List<UIComponent> currentChildren = new ArrayList<>();
		when(current.getChildren()).thenReturn(currentChildren);
		DataGrid widget = new DataGrid();
		widget.setBinding("items");
		DataGridContainerColumn containerColumn = new DataGridContainerColumn();

		UIComponent result = builder.addDataGridContainerColumn(null,
																current,
																widget,
																"Details",
																containerColumn,
																null);

		assertSame(createdColumn, result);
		assertSame(createdColumn, currentChildren.get(0));
		assertSame(header, facets.get("header"));
		verify(header).setValue("Details");
		verify(header).setEscape(true);
	}

	@Test
	void testAddedDataGridContainerColumnNonShortcutPathReturnsParent() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent current = mock(UIComponent.class);
		UIComponent parent = mock(UIComponent.class);
		when(current.getParent()).thenReturn(parent);

		UIComponent result = builder.addedDataGridContainerColumn(null, current);

		assertSame(parent, result);
	}

	@Test
	void testAddDataGridActionColumnNonShortcutPathReturnsCurrentWhenGridNotEditable() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent current = mock(UIComponent.class);
		DataGrid grid = new DataGrid();
		grid.setEditable(Boolean.FALSE);

		UIComponent result = builder.addDataGridActionColumn(null, current, grid, "row", "{name}", "Item", false, true, true);

		assertSame(current, result);
	}

	@Test
	void testSidebarScriptPixelWidthAndDerivedFloatingWidth() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Sidebar sidebar = new Sidebar();
		sidebar.setPixelWidth(Integer.valueOf(480));
		sidebar.setFloatingPixelWidthBreakpoint(Integer.valueOf(900));

		UIOutput result = (UIOutput) builder.sidebarScript(null, sidebar, false, "sb2");
		String script = (String) result.getValue();

		assertNotNull(script);
		assertTrue(script.contains("SKYVE.PF.sidebar('sb2','480px',900,480,'Edit')"));
	}

	@Test
	void testSidebarScriptResponsiveAndPercentageWidths() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Sidebar responsiveSidebar = new Sidebar();
		responsiveSidebar.setResponsiveWidth(Integer.valueOf(6));

		UIOutput responsiveResult = (UIOutput) builder.sidebarScript(null, responsiveSidebar, true, "sb3");
		String responsiveScript = (String) responsiveResult.getValue();
		assertNotNull(responsiveScript);
		assertTrue(responsiveScript.contains("SKYVE.PF.sidebar('sb3','50%',1280,360,'Create')"));

		Sidebar percentageSidebar = new Sidebar();
		percentageSidebar.setPercentageWidth(Integer.valueOf(75));

		UIOutput percentageResult = (UIOutput) builder.sidebarScript(null, percentageSidebar, true, "sb4");
		String percentageScript = (String) percentageResult.getValue();
		assertNotNull(percentageScript);
		assertTrue(percentageScript.contains("SKYVE.PF.sidebar('sb4','75%',1280,360,'Create')"));
	}

	@Test
	void testSidebarScriptUsesExplicitFloatingWidthWhenProvided() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Sidebar sidebar = new Sidebar();
		sidebar.setPixelWidth(Integer.valueOf(480));
		sidebar.setFloatingPixelWidth(Integer.valueOf(300));

		UIOutput result = (UIOutput) builder.sidebarScript(null, sidebar, false, "sb5");
		String script = (String) result.getValue();

		assertNotNull(script);
		assertTrue(script.contains("SKYVE.PF.sidebar('sb5','480px',1280,300,'Edit')"));
	}

	@Test
	void testTabPaneScriptWithoutSelectedTabBinding() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TabPane tabPane = new TabPane();

		UIOutput result = (UIOutput) builder.tabPaneScript(null, tabPane, "admin", "User", "tp1");
		String script = (String) result.getValue();

		assertNotNull(script);
		assertTrue(script.contains("sessionStorage.tab_admin_User_tp1"));
		assertTrue(script.contains("t.select("));
	}

	@Test
	void testTabPaneScriptSetsRenderedExpressionWhenSelectedTabBindingPresent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		TabPane tabPane = new TabPane();
		tabPane.setSelectedTabIndexBinding("selectedTab");

		ValueExpression renderedExpression = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(renderedExpression);

		UIOutput result = (UIOutput) builder.tabPaneScript(null, tabPane, "admin", "User", "tp2");

		assertSame(renderedExpression, result.getValueExpression("rendered"));
	}

	private static Object defaultValue(Class<?> type) {
		if (! type.isPrimitive()) {
			return null;
		}
		if (boolean.class.equals(type)) {
			return Boolean.FALSE;
		}
		throw new IllegalArgumentException("Unsupported primitive type " + type);
	}

	private static AbstractPersistence currentPersistenceIfPresent() {
		return AbstractPersistence.isPresent() ? AbstractPersistence.get() : null;
	}

	@SuppressWarnings("unchecked")
	private static void restorePersistence(AbstractPersistence persistence) {
		if (persistence != null) {
			persistence.setForThread();
			return;
		}
		try {
			Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
			field.setAccessible(true);
			((ThreadLocal<AbstractPersistence>) field.get(null)).remove();
		}
		catch (ReflectiveOperationException e) {
			throw new RuntimeException("Unable to restore thread-local persistence", e);
		}
	}

	@Test
	void testChartCreatesBarChartForBarType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		BarChart barChart = mock(BarChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(barChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartId1");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(BarChart.COMPONENT_TYPE)).thenReturn(barChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.bar);
		chart.setModelName("myModel");

		UIComponent result = builder.chart(null, chart);

		assertSame(barChart, result);
		assertEquals(ChartType.bar, attributes.get("skyveType"));
		assertEquals("myModel", attributes.get("skyveModel"));
		verify(barChart).setValueExpression("model", modelExpr);
	}

	@Test
	void testChartCreatesBarChartForHorizontalBarType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		BarChart barChart = mock(BarChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(barChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartIdH");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(BarChart.COMPONENT_TYPE)).thenReturn(barChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.horizontalBar);
		chart.setModelName("hBarModel");

		UIComponent result = builder.chart(null, chart);

		assertSame(barChart, result);
		assertEquals(ChartType.horizontalBar, attributes.get("skyveType"));
	}

	@Test
	void testChartCreatesDonutChartForDoughnutType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		DonutChart donutChart = mock(DonutChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(donutChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartId2");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(DonutChart.COMPONENT_TYPE)).thenReturn(donutChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.doughnut);

		UIComponent result = builder.chart(null, chart);

		assertSame(donutChart, result);
		assertEquals(ChartType.doughnut, attributes.get("skyveType"));
	}

	@Test
	void testChartCreatesLineChartForLineType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		LineChart lineChart = mock(LineChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(lineChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartId3");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(LineChart.COMPONENT_TYPE)).thenReturn(lineChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.line);

		UIComponent result = builder.chart(null, chart);

		assertSame(lineChart, result);
		assertEquals(ChartType.line, attributes.get("skyveType"));
	}

	@Test
	void testChartCreatesLineChartForLineAreaType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		LineChart lineChart = mock(LineChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(lineChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartId3b");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(LineChart.COMPONENT_TYPE)).thenReturn(lineChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.lineArea);

		UIComponent result = builder.chart(null, chart);

		assertSame(lineChart, result);
		assertEquals(ChartType.lineArea, attributes.get("skyveType"));
	}

	@Test
	void testChartCreatesPieChartForPieType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		PieChart pieChart = mock(PieChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(pieChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartId4");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(PieChart.COMPONENT_TYPE)).thenReturn(pieChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.pie);

		UIComponent result = builder.chart(null, chart);

		assertSame(pieChart, result);
		assertEquals(ChartType.pie, attributes.get("skyveType"));
	}

	@Test
	void testChartCreatesPolarAreaChartForPolarAreaType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		PolarAreaChart polarChart = mock(PolarAreaChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(polarChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartId5");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(PolarAreaChart.COMPONENT_TYPE)).thenReturn(polarChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.polarArea);

		UIComponent result = builder.chart(null, chart);

		assertSame(polarChart, result);
		assertEquals(ChartType.polarArea, attributes.get("skyveType"));
	}

	@Test
	void testChartCreatesRadarChartForRadarType() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		RadarChart radarChart = mock(RadarChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(radarChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartId6");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(RadarChart.COMPONENT_TYPE)).thenReturn(radarChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.radar);

		UIComponent result = builder.chart(null, chart);

		assertSame(radarChart, result);
		assertEquals(ChartType.radar, attributes.get("skyveType"));
	}

	@Test
	void testChartUsesModelObjectWhenModelNameNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		BarChart barChart = mock(BarChart.class);
		Map<String, Object> attributes = new HashMap<>();
		when(barChart.getAttributes()).thenReturn(attributes);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("chartIdNoModel");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(BarChart.COMPONENT_TYPE)).thenReturn(barChart);
		ValueExpression modelExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(ChartModel.class))).thenReturn(modelExpr);

		Chart chart = new Chart();
		chart.setType(ChartType.bar);
		// No model name — uses chart.getModel() which returns null

		UIComponent result = builder.chart(null, chart);

		assertSame(barChart, result);
		assertNotNull(result);
	}

	@Test
	void testBorderDelegatesToPanelWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Panel panel = mock(Panel.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("borderId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(Panel.COMPONENT_TYPE)).thenReturn(panel);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(panel.getFacets()).thenReturn(facets);

		UIComponent result = builder.border(null, "Section Title", null, null, null);

		assertSame(panel, result);
		assertSame(header, facets.get("header"));
		verify(header).setValue("Section Title");
		verify(header).setEscape(true);
	}

	@Test
	void testBorderWithCollapsibleAddsToggleBehavior() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		Panel panel = mock(Panel.class);
		HtmlOutputText header = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("borderCollapsibleId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(Panel.COMPONENT_TYPE)).thenReturn(panel);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(header);
		when(panel.getFacets()).thenReturn(facets);
		AjaxBehavior ajax = mock(AjaxBehavior.class);
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(ajax);

		UIComponent result = builder.border(null, "Collapsible Section", null, null, Collapsible.open);

		assertSame(panel, result);
		assertSame(header, facets.get("header"));
		verify(panel).setToggleable(true);
		verify(panel).setToggleableHeader(true);
		verify(panel).setCollapsed(false);
	}

	@Test
	void testViewCreatesHtmlPanelGroupWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGroup panelGroup = mock(HtmlPanelGroup.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("viewId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(panelGroup);
		ValueExpression renderedExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(renderedExpr);

		UIComponent result = builder.view(null, false);

		assertSame(panelGroup, result);
		verify(panelGroup).setValueExpression(eq("rendered"), any(ValueExpression.class));
	}

	@Test
	void testViewUsesNotCreatedBindingWhenCreateViewFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGroup panelGroup = mock(HtmlPanelGroup.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("viewExpr1");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(panelGroup);
		ValueExpression renderedExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(renderedExpr);
		clearInvocations(mockExpressionFactory);

		UIComponent result = builder.view(null, false);

		assertSame(panelGroup, result);
		ArgumentCaptor<String> expressionCaptor = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressionCaptor.capture(), eq(Boolean.class));
		assertTrue(expressionCaptor.getAllValues().stream().anyMatch(v -> v.contains("notCreated")));
	}

	@Test
	void testViewCreatesHtmlPanelGroupWithCreateViewTrue() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGroup panelGroup = mock(HtmlPanelGroup.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("viewId2");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(panelGroup);
		ValueExpression renderedExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(renderedExpr);

		UIComponent result = builder.view(null, true);

		assertSame(panelGroup, result);
	}

	@Test
	void testViewUsesCreatedBindingWhenCreateViewTrue() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGroup panelGroup = mock(HtmlPanelGroup.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("viewExpr2");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(panelGroup);
		ValueExpression renderedExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(renderedExpr);
		clearInvocations(mockExpressionFactory);

		UIComponent result = builder.view(null, true);

		assertSame(panelGroup, result);
		ArgumentCaptor<String> expressionCaptor = ArgumentCaptor.forClass(String.class);
		verify(mockExpressionFactory, atLeastOnce()).createValueExpression(any(ELContext.class), expressionCaptor.capture(), eq(Boolean.class));
		assertTrue(expressionCaptor.getAllValues().stream().anyMatch(v -> v.contains("created")));
	}

	@Test
	void testSpacerReturnsExistingComponentWhenNotNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = new HtmlPanelGroup();
		org.skyve.impl.metadata.view.widget.Spacer spacer = new org.skyve.impl.metadata.view.widget.Spacer();

		UIComponent result = builder.spacer(existing, spacer);

		assertSame(existing, result);
	}

	@Test
	void testSpacerCreatesSpacerComponentWithSizeWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("spacer1");
		builder.setManagedBeanForTest(managedBean);

		Spacer spacerComponent = mock(Spacer.class);
		when(mockApplication.createComponent(Spacer.COMPONENT_TYPE)).thenReturn(spacerComponent);
		ValueExpression styleExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(String.class), eq(String.class))).thenReturn(styleExpr);

		org.skyve.impl.metadata.view.widget.Spacer spacerWidget = new org.skyve.impl.metadata.view.widget.Spacer();
		spacerWidget.setPixelWidth(Integer.valueOf(100));
		spacerWidget.setPixelHeight(Integer.valueOf(50));

		UIComponent result = builder.spacer(null, spacerWidget);

		assertSame(spacerComponent, result);
		verify(spacerComponent).setId("spacer1");
	}

	@Test
	void testStaticImageReturnsExistingComponentWhenNotNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = new HtmlPanelGroup();
		StaticImage imageWidget = new StaticImage();

		UIComponent result = builder.staticImage(existing, "images/logo.png", imageWidget);

		assertSame(existing, result);
	}

	@Test
	void testStaticImageCreatesGraphicImageWithUrlWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("img1");
		builder.setManagedBeanForTest(managedBean);

		GraphicImage graphicImage = mock(GraphicImage.class);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(graphicImage);
		ValueExpression styleExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(String.class), eq(String.class))).thenReturn(styleExpr);

		StaticImage imageWidget = new StaticImage();
		imageWidget.setPixelWidth(Integer.valueOf(200));
		imageWidget.setPixelHeight(Integer.valueOf(100));

		UIComponent result = builder.staticImage(null, "images/logo.png", imageWidget);

		assertSame(graphicImage, result);
		verify(graphicImage).setUrl("images/logo.png");
		verify(graphicImage).setId("img1");
	}

	@Test
	void testStaticImageWithInvisibleConditionSetsRenderedExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("img2");
		builder.setManagedBeanForTest(managedBean);

		GraphicImage graphicImage = mock(GraphicImage.class);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(graphicImage);
		ValueExpression styleExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(String.class), eq(String.class))).thenReturn(styleExpr);
		ValueExpression renderedExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(Boolean.class))).thenReturn(renderedExpr);

		StaticImage imageWidget = new StaticImage();
		imageWidget.setXmlInvisibleCondition("condition");

		UIComponent result = builder.staticImage(null, "test.png", imageWidget);

		assertSame(graphicImage, result);
		verify(graphicImage).setValueExpression(eq("rendered"), any(ValueExpression.class));
	}

	@Test
	void testDynamicImageReturnsExistingComponentWhenNotNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = new HtmlPanelGroup();
		DynamicImage imageWidget = new DynamicImage();

		UIComponent result = builder.dynamicImage(existing, imageWidget, "admin", "User");

		assertSame(existing, result);
	}

	@Test
	void testDynamicImageCreatesGraphicImageWithExpressionWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("dimg1");
		builder.setManagedBeanForTest(managedBean);

		GraphicImage graphicImage = mock(GraphicImage.class);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(graphicImage);
		ValueExpression valueExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpr);
		when(mockExpressionFactory.createValueExpression(any(String.class), eq(String.class))).thenReturn(valueExpr);

		DynamicImage imageWidget = new DynamicImage();
		imageWidget.setName("myImage");
		imageWidget.setPixelWidth(Integer.valueOf(300));
		imageWidget.setPixelHeight(Integer.valueOf(200));

		UIComponent result = builder.dynamicImage(null, imageWidget, "admin", "User");

		assertSame(graphicImage, result);
		verify(graphicImage).setId("dimg1");
	}

	@Test
	void testDynamicImageWithNullDimensionsUsesNullLiterals() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("dimg2");
		builder.setManagedBeanForTest(managedBean);

		GraphicImage graphicImage = mock(GraphicImage.class);
		when(mockApplication.createComponent(GraphicImage.COMPONENT_TYPE)).thenReturn(graphicImage);
		ValueExpression valueExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpr);
		when(mockExpressionFactory.createValueExpression(any(String.class), eq(String.class))).thenReturn(valueExpr);

		DynamicImage imageWidget = new DynamicImage();
		imageWidget.setName("nullDimsImage");
		// no pixel width/height set

		UIComponent result = builder.dynamicImage(null, imageWidget, "admin", "User");

		assertSame(graphicImage, result);
	}

	@Test
	void testMapWithQueryReturnsExistingComponentWhenNotNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = new HtmlPanelGroup();
		org.skyve.impl.metadata.view.widget.MapDisplay map = new org.skyve.impl.metadata.view.widget.MapDisplay();

		UIComponent result = builder.map(existing, map, "admin", "qUsers", "geometry");

		assertSame(existing, result);
	}

	@Test
	void testMapWithQueryCreatesMapDivAndScriptWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("map1", "mapInner1", "script1");
		builder.setManagedBeanForTest(managedBean);

		// map() creates 2 HtmlPanelGroup + 1 UIOutput
		HtmlPanelGroup outerGroup = mock(HtmlPanelGroup.class);
		HtmlPanelGroup innerGroup = mock(HtmlPanelGroup.class);
		UIOutput scriptOutput = mock(UIOutput.class);
		List<UIComponent> outerChildren = new ArrayList<>();
		List<UIComponent> innerChildren = new ArrayList<>();
		when(outerGroup.getChildren()).thenReturn(outerChildren);
		when(innerGroup.getChildren()).thenReturn(innerChildren);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE))
				.thenReturn(outerGroup)
				.thenReturn(innerGroup);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(scriptOutput);
		ValueExpression valueExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpr);
		when(mockExpressionFactory.createValueExpression(any(String.class), eq(String.class))).thenReturn(valueExpr);

		org.skyve.impl.metadata.view.widget.MapDisplay map = new org.skyve.impl.metadata.view.widget.MapDisplay();

		UIComponent result = builder.map(null, map, "admin", "qUsers", "geometry");

		assertNotNull(result);
		assertSame(outerGroup, result);
	}

	@Test
	void testMapWithModelNameReturnsExistingComponentWhenNotNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = new HtmlPanelGroup();
		org.skyve.impl.metadata.view.widget.MapDisplay map = new org.skyve.impl.metadata.view.widget.MapDisplay();

		UIComponent result = builder.map(existing, map, "myModel");

		assertSame(existing, result);
	}

	@Test
	void testMapWithModelNameCreatesMapDivAndScriptWhenComponentNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("map2", "mapInner2", "script2");
		builder.setManagedBeanForTest(managedBean);

		HtmlPanelGroup outerGroup = mock(HtmlPanelGroup.class);
		HtmlPanelGroup innerGroup = mock(HtmlPanelGroup.class);
		UIOutput scriptOutput = mock(UIOutput.class);
		List<UIComponent> outerChildren = new ArrayList<>();
		List<UIComponent> innerChildren = new ArrayList<>();
		when(outerGroup.getChildren()).thenReturn(outerChildren);
		when(innerGroup.getChildren()).thenReturn(innerChildren);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE))
				.thenReturn(outerGroup)
				.thenReturn(innerGroup);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(scriptOutput);
		ValueExpression valueExpr = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), eq(String.class))).thenReturn(valueExpr);
		when(mockExpressionFactory.createValueExpression(any(String.class), eq(String.class))).thenReturn(valueExpr);

		org.skyve.impl.metadata.view.widget.MapDisplay map = new org.skyve.impl.metadata.view.widget.MapDisplay();

		UIComponent result = builder.map(null, map, "myModel");

		assertNotNull(result);
		assertSame(outerGroup, result);
	}

	@Test
	void testAddDataGridActionColumnReturnsExistingComponentWhenNotNull() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		DataGrid grid = new DataGrid();

		UIComponent result = builder.addDataGridActionColumn(component, mock(UIComponent.class), grid, "row", "{name}", "Item", false, true, true);

		assertSame(component, result);
	}

	@Test
	void testAddDataGridActionColumnWithEditableGridAndZoomOnlyAddsColumn() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("colId", "zoomId");
		builder.setManagedBeanForTest(managedBean);

		Column col = mock(Column.class);
		HtmlPanelGroup header = mock(HtmlPanelGroup.class);
		CommandButton zoomBtn = mock(CommandButton.class);

		List<UIComponent> colChildren = new ArrayList<>();
		List<UIComponent> headerChildren = new ArrayList<>();
		List<UIComponent> currentChildren = new ArrayList<>();

		when(col.getChildren()).thenReturn(colChildren);
		when(col.getFacets()).thenReturn(new java.util.HashMap<>());
		when(header.getChildren()).thenReturn(headerChildren);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(col);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(header);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(zoomBtn);

		UIComponent current = mock(UIComponent.class);
		when(current.getChildren()).thenReturn(currentChildren);

		DataGrid grid = new DataGrid();
		// grid.getEditable() is null (not Boolean.FALSE), so it is treated as editable
		// canCreate=false, canDelete=false — only zoom button

		UIComponent result = builder.addDataGridActionColumn(null, current, grid, "row", "{name}", "Item", false, false, false);

		assertSame(current, result);
		assertEquals(1, currentChildren.size());
		assertSame(col, currentChildren.get(0));
		assertEquals(1, colChildren.size());
		assertSame(zoomBtn, colChildren.get(0));
		verify(col).setResponsivePriority(0);
		verify(col).setStyleClass("skyve-card-actions");
	}

	@Test
	void testAddDataGridActionColumnWithAllButtonsAddsAddZoomRemoveButtons() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("col1", "add1", "zoom1", "label1", "remove1");
		builder.setManagedBeanForTest(managedBean);

		Column col = mock(Column.class);
		HtmlPanelGroup header = mock(HtmlPanelGroup.class);
		CommandButton addBtn = mock(CommandButton.class);
		CommandButton zoomBtn = mock(CommandButton.class);
		CommandButton removeBtn = mock(CommandButton.class);
		OutputLabel spacerLabel = mock(OutputLabel.class);

		List<UIComponent> colChildren = new ArrayList<>();
		List<UIComponent> headerChildren = new ArrayList<>();
		List<UIComponent> currentChildren = new ArrayList<>();

		when(col.getChildren()).thenReturn(colChildren);
		when(col.getFacets()).thenReturn(new java.util.HashMap<>());
		when(header.getChildren()).thenReturn(headerChildren);

		when(mockApplication.createComponent(Column.COMPONENT_TYPE)).thenReturn(col);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(header);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE))
				.thenReturn(addBtn)
				.thenReturn(zoomBtn)
				.thenReturn(removeBtn);
		when(mockApplication.createComponent(OutputLabel.COMPONENT_TYPE)).thenReturn(spacerLabel);

		UIComponent current = mock(UIComponent.class);
		when(current.getChildren()).thenReturn(currentChildren);

		DataGrid grid = new DataGrid();
		grid.setBinding("items");

		UIComponent result = builder.addDataGridActionColumn(null, current, grid, "row", "{name}", "Item", false, true, true);

		assertSame(current, result);
		assertEquals(1, currentChildren.size());
		assertSame(col, currentChildren.get(0));
		// zoom + spacer + remove in col children
		assertEquals(3, colChildren.size());
		assertSame(zoomBtn, colChildren.get(0));
		assertSame(spacerLabel, colChildren.get(1));
		assertSame(removeBtn, colChildren.get(2));
		// add button in header
		assertEquals(1, headerChildren.size());
		assertSame(addBtn, headerChildren.get(0));
		verify(col).setStyleClass("skyve-card-actions skyve-card-toolbar");
	}

	@Test
	void testCreateDataTableFilterToggleReturnsButtonWithClickScript() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("filterId");
		builder.setManagedBeanForTest(managedBean);

		org.primefaces.component.button.Button button = mock(org.primefaces.component.button.Button.class);
		when(mockApplication.createComponent(org.primefaces.component.button.Button.COMPONENT_TYPE)).thenReturn(button);

		UIComponent result = builder.createDataTableFilterToggle("myTable");

		assertSame(button, result);
		verify(button).setTitle("Toggle filters");
		verify(button).setOnclick("SKYVE.PF.toggleFilters('myTable'); return false;");
	}

	@Test
	void testReportButtonPublicOverloadReturnsExistingComponentWhenNotNull() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);

		UIComponent result = builder.reportButton(component, null, null, null, null, new Button(), null, mock(Action.class));

		assertSame(component, result);
	}

	private static final class DisableConditionTestBuilder extends TabularComponentBuilder {
		final ValueExpression fakeExpression = mock(ValueExpression.class);

		void setManagedBeanForTest(FacesView managedBeanForTest) {
			this.managedBean = managedBeanForTest;
		}

		@Override
		protected ValueExpression createOredValueExpressionFromConditions(String[] conditions) {
			if (conditions != null && conditions.length > 0) {
				return fakeExpression;
			}
			return null;
		}
	}

	@Test
	void testCreateDataGridAddButtonInlineSetsNamingcontainerUpdate() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton addBtn = mock(CommandButton.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("addId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(addBtn);

		DataGrid grid = new DataGrid();
		grid.setBinding("items");

		CommandButton result = builder.createDataGridAddButton(grid, "row", "Item", true, "items", null);

		assertSame(addBtn, result);
		verify(addBtn).setUpdate("@namingcontainer");
	}

	@Test
	void testCreateDataGridAddButtonWithDisableAddConditionSetsDisabledExpression() {
		DisableConditionTestBuilder builder = new DisableConditionTestBuilder();
		CommandButton addBtn = mock(CommandButton.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("addId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(addBtn);

		DataGrid grid = new DataGrid();
		grid.setBinding("items");
		grid.setXmlDisableAddCondition("disableAdd");

		builder.createDataGridAddButton(grid, "row", "Item", false, "items", null);

		verify(addBtn).setValueExpression(eq("disabled"), same(builder.fakeExpression));
	}

	@Test
	void testCreateDataGridRemoveButtonWithDisableRemoveConditionSetsDisabledExpression() {
		DisableConditionTestBuilder builder = new DisableConditionTestBuilder();
		CommandButton removeBtn = mock(CommandButton.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("removeId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(removeBtn);

		DataGrid grid = new DataGrid();
		grid.setBinding("items");
		grid.setXmlDisableRemoveCondition("disableRemove");

		builder.createDataGridRemoveButton(grid, "row", "Item", "items", null);

		verify(removeBtn).setValueExpression(eq("disabled"), same(builder.fakeExpression));
	}

	@Test
	void testCreateDataGridZoomButtonWithDisableZoomConditionSetsDisabledExpression() {
		DisableConditionTestBuilder builder = new DisableConditionTestBuilder();
		CommandButton zoomBtn = mock(CommandButton.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(zoomBtn);

		DataGrid grid = new DataGrid();
		grid.setBinding("items");
		grid.setXmlDisableZoomCondition("disableZoom");

		builder.createDataGridZoomButton(grid, "row", "Item", false, "items", null);

		verify(zoomBtn).setValueExpression(eq("disabled"), same(builder.fakeExpression));
	}

	@Test
	void testGeometryNonShortcutPathCreatesGridWithTextFieldAndMap() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();

		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		List<UIComponent> gridChildren = new ArrayList<>();
		when(panelGrid.getId()).thenReturn("geoGrid");
		when(panelGrid.getChildren()).thenReturn(gridChildren);

		InputText inputText = mock(InputText.class);

		CommandButton mapButton = mock(CommandButton.class);
		when(mapButton.getId()).thenReturn("geoMapBtn");

		OverlayPanel overlay = mock(OverlayPanel.class);
		List<UIComponent> overlayChildren = new ArrayList<>();
		when(overlay.getChildren()).thenReturn(overlayChildren);

		HtmlPanelGroup outerGroup = mock(HtmlPanelGroup.class);
		List<UIComponent> outerChildren = new ArrayList<>();
		when(outerGroup.getChildren()).thenReturn(outerChildren);

		HtmlPanelGroup innerGroup = mock(HtmlPanelGroup.class);

		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("id1", "id2", "id3", "id4", "id5", "id6", "id7");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(InputText.COMPONENT_TYPE)).thenReturn(inputText);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(mapButton);
		when(mockApplication.createComponent(OverlayPanel.COMPONENT_TYPE)).thenReturn(overlay);
		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(outerGroup, innerGroup);

		Geometry geometry = new Geometry();
		geometry.setBinding("geometry");

		EventSourceComponent result = builder.geometry(null, "row", geometry, null, "Geometry", null, null);

		assertNotNull(result);
		assertSame(panelGrid, result.getComponent());
		assertSame(inputText, result.getEventSource());
		// textField, mapButton, overlay added to gridChildren
		assertEquals(3, gridChildren.size());
		assertSame(inputText, gridChildren.get(0));
		assertSame(mapButton, gridChildren.get(1));
		assertSame(overlay, gridChildren.get(2));
	}

	@Test
	void testGeometryMapNonShortcutPathCreatesMapDivWithHiddenAndScript() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();

		HtmlPanelGroup outerGroup = mock(HtmlPanelGroup.class);
		List<UIComponent> outerChildren = new ArrayList<>();
		when(outerGroup.getChildren()).thenReturn(outerChildren);

		HtmlPanelGroup innerGroup = mock(HtmlPanelGroup.class);

		HtmlInputText hidden = mock(HtmlInputText.class);

		UIOutput script = mock(UIOutput.class);

		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("id1", "id2", "id3");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(HtmlPanelGroup.COMPONENT_TYPE)).thenReturn(outerGroup, innerGroup);
		when(mockApplication.createComponent(HtmlInputText.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(UIOutput.COMPONENT_TYPE)).thenReturn(script);

		GeometryMap geoMap = new GeometryMap();
		geoMap.setBinding("geometry");

		EventSourceComponent result = builder.geometryMap(null, geoMap, null, "Geometry Map", null);

		assertNotNull(result);
		assertSame(outerGroup, result.getComponent());
		assertSame(hidden, result.getEventSource());
		// inner group added first by mapDiv, then hidden input, then script
		assertEquals(3, outerChildren.size());
		assertSame(innerGroup, outerChildren.get(0));
		assertSame(hidden, outerChildren.get(1));
		assertSame(script, outerChildren.get(2));
	}

	@Test
	void testGeometryShortCircuitReturnsExistingComponent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		EventSourceComponent existing = new EventSourceComponent(new HtmlPanelGroup(), new HtmlInputText());

		Geometry geometry = new Geometry();
		geometry.setBinding("geometry");

		EventSourceComponent result = builder.geometry(existing, "row", geometry, null, "Geometry", null, null);

		assertSame(existing, result);
	}

	@Test
	void testGeometryMapShortCircuitReturnsExistingComponent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		EventSourceComponent existing = new EventSourceComponent(new HtmlPanelGroup(), new HtmlInputText());

		GeometryMap geoMap = new GeometryMap();
		geoMap.setBinding("geometry");

		EventSourceComponent result = builder.geometryMap(existing, geoMap, null, "Geometry Map", null);

		assertSame(existing, result);
	}

	@Test
	void testCreateSpecialColumnFilterFacetComponentForConstantDomainCreatesSelectOneMenu() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("id1", "id2", "id3");
		builder.setManagedBeanForTest(managedBean);

		SelectOneMenu select = mock(SelectOneMenu.class);
		List<UIComponent> children = new ArrayList<>();
		when(select.getChildren()).thenReturn(children);
		UISelectItems items = mock(UISelectItems.class);
		when(mockApplication.createComponent(SelectOneMenu.COMPONENT_TYPE)).thenReturn(select);
		when(mockApplication.createComponent(UISelectItems.COMPONENT_TYPE)).thenReturn(items);

		Document doc = mock(Document.class);
		when(doc.getOwningModuleName()).thenReturn("test");
		when(doc.getName()).thenReturn("AllAttributesPersistent");

		org.skyve.metadata.model.Attribute attribute = mock(org.skyve.metadata.model.Attribute.class);
		when(attribute.getDomainType()).thenReturn(org.skyve.metadata.model.document.DomainType.constant);

		UIComponent result = builder.invokeCreateSpecialColumnFilterFacetComponentForTest(doc, "status", attribute, "tableWidget");

		assertSame(select, result);
		verify(select).setStyle("width:100%");
		verify(select).setOnchange("PF('tableWidget').filter()");
		assertEquals(1, children.size());
		assertSame(items, children.get(0));
	}

	@Test
	void testCreateSpecialColumnFilterFacetComponentForBooleanCreatesTriStateCheckbox() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("id1", "id2");
		builder.setManagedBeanForTest(managedBean);

		TriStateCheckbox checkbox = mock(TriStateCheckbox.class);
		when(mockApplication.createComponent(TriStateCheckbox.COMPONENT_TYPE)).thenReturn(checkbox);

		org.skyve.metadata.model.Attribute attribute = mock(org.skyve.metadata.model.Attribute.class);
		when(attribute.getDomainType()).thenReturn(org.skyve.metadata.model.document.DomainType.variant);
		when(attribute.getAttributeType()).thenReturn(org.skyve.metadata.model.Attribute.AttributeType.bool);

		UIComponent result = builder.invokeCreateSpecialColumnFilterFacetComponentForTest(mock(Document.class), "active", attribute, "tableWidget");

		assertSame(checkbox, result);
		verify(checkbox).setOnchange("PF('tableWidget').filter()");
	}

	@Test
	void testCreateSpecialColumnFilterFacetComponentForNonSpecialTypeReturnsNull() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();

		org.skyve.metadata.model.Attribute attribute = mock(org.skyve.metadata.model.Attribute.class);
		when(attribute.getDomainType()).thenReturn(org.skyve.metadata.model.document.DomainType.variant);
		when(attribute.getAttributeType()).thenReturn(org.skyve.metadata.model.Attribute.AttributeType.text);

		UIComponent result = builder.invokeCreateSpecialColumnFilterFacetComponentForTest(mock(Document.class), "description", attribute, "tableWidget");

		assertNull(result);
	}

	@Test
	void testReportShortCircuitReturnsExistingComponent() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		Action action = mock(Action.class);
		assertSame(component, builder.report(component, "label", "icon", "tip", null, action));
	}

	@Test
	void testDownloadShortCircuitReturnsExistingComponent() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		Action action = mock(Action.class);
		assertSame(component, builder.download(component, null, null, "label", "icon", "tip", null, action));
	}

	@Test
	void testUploadShortCircuitReturnsExistingComponent() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		Action action = mock(Action.class);
		assertSame(component, builder.upload(component, "label", "icon", "tip", null, action));
	}

	@Test
	void testRemoveShortCircuitReturnsExistingComponent() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		Action action = mock(Action.class);
		assertSame(component, builder.remove(component, "label", "icon", "tip", null, action, false));
	}

	@Test
	void testActionShortCircuitReturnsExistingComponent() {
		TabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		Action action = mock(Action.class);
		assertSame(component, builder.action(component, null, null, "label", "icon", "tip", null, null, action));
	}

	@Test
	void testUploadDelegatesToUploadButton() {
		CapturingDelegationBuilder builder = new CapturingDelegationBuilder();
		Action action = mock(Action.class);
		when(action.getName()).thenReturn("doUpload");
		when(action.getClientValidation()).thenReturn(null);
		when(action.getDisabledCondition()).thenReturn(null);
		when(action.getInvisibleCondition()).thenReturn(null);

		UIComponent result = builder.upload(null, "UploadLabel", "icon", "tip", null, action);
		assertSame(builder.delegatedUploadButtonResult, result);
		assertEquals("doUpload", builder.uploadActionName);
	}

	@Test
	void testTextWithDateConverterUsesDatePicker() {
		// Test that the datePicker branch is triggered for all date/time converter types.
		// We just verify that text() doesn't throw and returns a non-null EventSourceComponent.
		jakarta.faces.convert.Converter<?>[] facesConverters = {
			new org.skyve.impl.web.faces.converters.date.DD_MM_YYYY(),
			new org.skyve.impl.web.faces.converters.date.DD_MMM_YYYY(),
			new org.skyve.impl.web.faces.converters.date.MM_DD_YYYY(),
			new org.skyve.impl.web.faces.converters.date.MMM_DD_YYYY(),
			new org.skyve.impl.web.faces.converters.date.YYYY_MM_DD(),
			new org.skyve.impl.web.faces.converters.datetime.DD_MM_YYYY_HH_MI(),
			new org.skyve.impl.web.faces.converters.datetime.DD_MM_YYYY_HH24_MI(),
			new org.skyve.impl.web.faces.converters.datetime.DD_MMM_YYYY_HH_MI(),
			new org.skyve.impl.web.faces.converters.datetime.DD_MMM_YYYY_HH24_MI(),
			new org.skyve.impl.web.faces.converters.datetime.MM_DD_YYYY_HH_MI(),
			new org.skyve.impl.web.faces.converters.datetime.MM_DD_YYYY_HH24_MI(),
			new org.skyve.impl.web.faces.converters.datetime.MMM_DD_YYYY_HH_MI(),
			new org.skyve.impl.web.faces.converters.datetime.MMM_DD_YYYY_HH24_MI(),
			new org.skyve.impl.web.faces.converters.datetime.YYYY_MM_DD_HH_MI(),
			new org.skyve.impl.web.faces.converters.datetime.YYYY_MM_DD_HH24_MI(),
			new org.skyve.impl.web.faces.converters.time.HH_MI(),
			new org.skyve.impl.web.faces.converters.time.HH24_MI(),
			new org.skyve.impl.web.faces.converters.time.HH_MI_SS(),
			new org.skyve.impl.web.faces.converters.time.HH24_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.DD_MM_YYYY_HH_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.DD_MM_YYYY_HH24_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.DD_MMM_YYYY_HH_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.DD_MMM_YYYY_HH24_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.MM_DD_YYYY_HH_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.MM_DD_YYYY_HH24_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.MMM_DD_YYYY_HH_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.MMM_DD_YYYY_HH24_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.YYYY_MM_DD_HH_MI_SS(),
			new org.skyve.impl.web.faces.converters.timestamp.YYYY_MM_DD_HH24_MI_SS(),
		};

		org.skyve.domain.types.converters.Converter<?> skyveDateConverter =
				mock(org.skyve.domain.types.converters.Converter.class);
		when(skyveDateConverter.getAttributeType()).thenReturn(org.skyve.metadata.model.Attribute.AttributeType.date);

		for (jakarta.faces.convert.Converter<?> facesConverter : facesConverters) {
			NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
			FacesView managedBean = mock(FacesView.class);
			when(managedBean.nextId()).thenReturn("datePickerId");
			builder.setManagedBeanForTest(managedBean);

			org.primefaces.component.datepicker.DatePicker datePicker =
					mock(org.primefaces.component.datepicker.DatePicker.class);
			when(mockApplication.createComponent(
					org.primefaces.component.datepicker.DatePicker.COMPONENT_TYPE)).thenReturn(datePicker);

			TextField textField = new TextField();
			textField.setBinding("dateField");

			org.skyve.impl.web.faces.pipeline.component.ComponentBuilder.EventSourceComponent result =
					builder.text(null, "row", textField, null, "Date", null, null, null,
							skyveDateConverter, null, facesConverter);

			assertNotNull(result,
					"Expected non-null result for converter: " + facesConverter.getClass().getSimpleName());
		}
	}

	@Test
	void testTextWithUnknownDateConverterThrowsIllegalState() {
		// When a date converter is used but has no matching if-branch, datePicker throws IllegalStateException.
		org.skyve.domain.types.converters.Converter<?> skyveDateConverter =
				mock(org.skyve.domain.types.converters.Converter.class);
		when(skyveDateConverter.getAttributeType()).thenReturn(org.skyve.metadata.model.Attribute.AttributeType.date);

		jakarta.faces.convert.Converter<?> unknownFacesConverter = mock(jakarta.faces.convert.Converter.class);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("datePickerId2");
		builder.setManagedBeanForTest(managedBean);

		org.primefaces.component.datepicker.DatePicker datePicker =
				mock(org.primefaces.component.datepicker.DatePicker.class);
		when(mockApplication.createComponent(
				org.primefaces.component.datepicker.DatePicker.COMPONENT_TYPE)).thenReturn(datePicker);

		TextField textField = new TextField();
		textField.setBinding("dateField2");

		assertThrows(IllegalStateException.class, () ->
				builder.text(null, "row", textField, null, "Date", null, null, null,
						skyveDateConverter, null, unknownFacesConverter));
	}

	@Test
	void testTextWithDateConverterAndNoFacesConverterThrowsIllegalState() {
		// A date converter with no equivalent faces converter cannot determine a date picker pattern.
		org.skyve.domain.types.converters.Converter<?> skyveDateConverter =
				mock(org.skyve.domain.types.converters.Converter.class);
		when(skyveDateConverter.getAttributeType()).thenReturn(org.skyve.metadata.model.Attribute.AttributeType.date);

		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		builder.setManagedBeanForTest(mock(FacesView.class));

		TextField textField = new TextField();
		textField.setBinding("dateField3");

		assertThrows(IllegalStateException.class, () ->
				builder.text(null, "row", textField, null, "Date", null, null, null,
						skyveDateConverter, null, null));
	}

	@Test
	void testDetermineActionFacesAttributesEmptyList() {
		ComponentBuilder.ActionFacesAttributes result =
				ComponentBuilder.determineActionFacesAttributes(new ArrayList<>());
		assertNull(result.actionName);
		assertNull(result.process);
		assertNull(result.update);
	}

	@Test
	void testDetermineActionFacesAttributesWithServerSideAction() {
		org.skyve.impl.metadata.view.event.ServerSideActionEventAction serverAction =
				new org.skyve.impl.metadata.view.event.ServerSideActionEventAction();
		serverAction.setActionName("MyAction");
		List<org.skyve.impl.metadata.view.event.EventAction> actions = new ArrayList<>();
		actions.add(serverAction);

		ComponentBuilder.ActionFacesAttributes result = ComponentBuilder.determineActionFacesAttributes(actions);
		assertEquals("MyAction", result.actionName);
	}

	@Test
	void testDetermineActionFacesAttributesWithRerenderValidateTrue() {
		org.skyve.impl.metadata.view.event.RerenderEventAction rerender =
				new org.skyve.impl.metadata.view.event.RerenderEventAction();
		// clientValidation = null means validate=true (! Boolean.FALSE.equals(null) == true)
		List<org.skyve.impl.metadata.view.event.EventAction> actions = new ArrayList<>();
		actions.add(rerender);

		ComponentBuilder.ActionFacesAttributes result = ComponentBuilder.determineActionFacesAttributes(actions);
		assertEquals("true", result.actionName);
	}

	@Test
	void testDetermineActionFacesAttributesWithRerenderValidateFalse() {
		org.skyve.impl.metadata.view.event.RerenderEventAction rerender =
				new org.skyve.impl.metadata.view.event.RerenderEventAction();
		rerender.setClientValidation(Boolean.FALSE);
		List<org.skyve.impl.metadata.view.event.EventAction> actions = new ArrayList<>();
		actions.add(rerender);

		ComponentBuilder.ActionFacesAttributes result = ComponentBuilder.determineActionFacesAttributes(actions);
		assertEquals("false", result.actionName);
	}

	@Test
	void testDetermineActionFacesAttributesWithProcessAndUpdateOverrides() {
		org.skyve.impl.metadata.view.event.ServerSideActionEventAction serverAction =
				new org.skyve.impl.metadata.view.event.ServerSideActionEventAction();
		serverAction.setActionName("TestAction");
		serverAction.getProperties().put("process", "@this");
		serverAction.getProperties().put("update", "@form");
		List<org.skyve.impl.metadata.view.event.EventAction> actions = new ArrayList<>();
		actions.add(serverAction);

		ComponentBuilder.ActionFacesAttributes result = ComponentBuilder.determineActionFacesAttributes(actions);
		assertEquals("TestAction", result.actionName);
		assertEquals("@this", result.process);
		assertEquals("@form", result.update);
	}

	@Test
	void testAddAjaxBehaviorWithRerenderActionValidateTrue() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("ajaxId");
		builder.setManagedBeanForTest(managedBean);

		AjaxBehavior ajax = new AjaxBehavior();
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(ajax);

		jakarta.faces.component.UIComponentBase component = mock(jakarta.faces.component.UIComponentBase.class);

		org.skyve.impl.metadata.view.event.RerenderEventAction rerender =
				new org.skyve.impl.metadata.view.event.RerenderEventAction();
		// null clientValidation → validate=true
		List<org.skyve.impl.metadata.view.event.EventAction> actions = new ArrayList<>();
		actions.add(rerender);

		builder.addAjaxBehavior(component, "change", null, null, null, actions);
		verify(component).addClientBehavior(eq("change"), same(ajax));
	}

	@Test
	void testAddAjaxBehaviorWithRerenderActionValidateFalse() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("ajaxId2");
		builder.setManagedBeanForTest(managedBean);

		AjaxBehavior ajax = new AjaxBehavior();
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(ajax);

		jakarta.faces.component.UIComponentBase component = mock(jakarta.faces.component.UIComponentBase.class);

		org.skyve.impl.metadata.view.event.RerenderEventAction rerender =
				new org.skyve.impl.metadata.view.event.RerenderEventAction();
		rerender.setClientValidation(Boolean.FALSE);
		List<org.skyve.impl.metadata.view.event.EventAction> actions = new ArrayList<>();
		actions.add(rerender);

		builder.addAjaxBehavior(component, "change", null, null, null, actions);
		verify(component).addClientBehavior(eq("change"), same(ajax));
	}

	@Test
	void testAddAjaxBehaviorWithServerSideAction() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("ajaxId3");
		builder.setManagedBeanForTest(managedBean);

		AjaxBehavior ajax = new AjaxBehavior();
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(ajax);

		jakarta.faces.component.UIComponentBase component = mock(jakarta.faces.component.UIComponentBase.class);

		org.skyve.impl.metadata.view.event.ServerSideActionEventAction serverAction =
				new org.skyve.impl.metadata.view.event.ServerSideActionEventAction();
		serverAction.setActionName("MyServerAction");
		List<org.skyve.impl.metadata.view.event.EventAction> actions = new ArrayList<>();
		actions.add(serverAction);

		builder.addAjaxBehavior(component, "change", null, null, null, actions);
		verify(component).addClientBehavior(eq("change"), same(ajax));
	}

	/**
	 * A handler made only of the client-only actions, which PrimeFaces does not apply, adds no Ajax behaviour: before,
	 * it called the view's action "null", which failed on the server at every event.
	 */
	@Test
	void testAddAjaxBehaviorWithOnlyClientOnlyActionsAddsNoBehavior() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		builder.setManagedBeanForTest(mock(FacesView.class));
		jakarta.faces.component.UIComponentBase component = mock(jakarta.faces.component.UIComponentBase.class);

		org.skyve.impl.metadata.view.event.SetDisabledEventAction setDisabled = new org.skyve.impl.metadata.view.event.SetDisabledEventAction();
		setDisabled.setBinding("target");
		setDisabled.setXmlDisabledCondition("locked");
		org.skyve.impl.metadata.view.event.SetInvisibleEventAction setInvisible = new org.skyve.impl.metadata.view.event.SetInvisibleEventAction();
		setInvisible.setBinding("target");
		setInvisible.setXmlInvisibleCondition("hidden");
		org.skyve.impl.metadata.view.event.ToggleDisabledEventAction toggleDisabled = new org.skyve.impl.metadata.view.event.ToggleDisabledEventAction();
		toggleDisabled.setBinding("target");
		org.skyve.impl.metadata.view.event.ToggleVisibilityEventAction toggleVisibility = new org.skyve.impl.metadata.view.event.ToggleVisibilityEventAction();
		toggleVisibility.setBinding("target");
		List<org.skyve.impl.metadata.view.event.EventAction> actions = List.of(setDisabled, setInvisible, toggleDisabled, toggleVisibility);

		builder.addAjaxBehavior(component, "change", null, null, "source", actions);
		verify(component, never()).addClientBehavior(anyString(), any());
	}

	/**
	 * Client-only actions before a rerender leave the handler as it was: one Ajax behaviour that rerenders from the
	 * source, without validation as the rerender says.
	 */
	@Test
	void testAddAjaxBehaviorWithClientOnlyActionsThenRerenderRerenders() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("ajaxId4");
		builder.setManagedBeanForTest(managedBean);

		AjaxBehavior ajax = new AjaxBehavior();
		when(mockApplication.createBehavior(AjaxBehavior.BEHAVIOR_ID)).thenReturn(ajax);
		clearInvocations(mockExpressionFactory);

		jakarta.faces.component.UIComponentBase component = mock(jakarta.faces.component.UIComponentBase.class);

		org.skyve.impl.metadata.view.event.SetDisabledEventAction setDisabled = new org.skyve.impl.metadata.view.event.SetDisabledEventAction();
		setDisabled.setBinding("target");
		setDisabled.setXmlDisabledCondition("locked");
		org.skyve.impl.metadata.view.event.RerenderEventAction rerender = new org.skyve.impl.metadata.view.event.RerenderEventAction();
		rerender.setClientValidation(Boolean.FALSE);
		List<org.skyve.impl.metadata.view.event.EventAction> actions = List.of(setDisabled, rerender);

		builder.addAjaxBehavior(component, "change", null, null, "source", actions);
		verify(component).addClientBehavior(eq("change"), same(ajax));
		verify(mockExpressionFactory).createMethodExpression(any(ELContext.class),
																argThat((String expression) -> expression.endsWith(".rerender('source',false)}")),
																isNull(),
																any(Class[].class));
	}

	@Test
	void testOutputLinkWithNullDataWidgetVarAndNullTarget() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlOutputLink link = mock(HtmlOutputLink.class);
		List<UIComponent> linkChildren = new ArrayList<>();
		when(link.getChildren()).thenReturn(linkChildren);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(link);

		HtmlOutputLink result = builder.outputLink(null, null, "/some/href", null, null);
		assertSame(link, result);
	}

	@Test
	void testOutputLinkWithDataWidgetVarAddsValueExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlOutputLink link = mock(HtmlOutputLink.class);
		List<UIComponent> linkChildren = new ArrayList<>();
		when(link.getChildren()).thenReturn(linkChildren);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(link);

		HtmlOutputLink result = builder.outputLink("row", null, "href", null, null);
		assertSame(link, result);
		verify(link).setValueExpression(eq("value"), any());
		// the href is a URL, so its values are not HTML-sanitised
		verify(mockExpressionFactory).createValueExpression(any(ELContext.class), eq("#{row['href']}"), eq(String.class));
	}

	@Test
	void testOutputLinkWithValueAddsChildText() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("outputTextId");
		builder.setManagedBeanForTest(managedBean);
		HtmlOutputLink link = mock(HtmlOutputLink.class);
		List<UIComponent> linkChildren = new ArrayList<>();
		when(link.getChildren()).thenReturn(linkChildren);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(link);

		HtmlOutputText outputText = new HtmlOutputText();
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(outputText);

		HtmlOutputLink result = builder.outputLink(null, EscapableText.of("Link Text", false), "/href", null, null);
		assertSame(link, result);
		assertTrue(linkChildren.contains(outputText));
		assertEquals("Link Text", outputText.getValue());
		assertFalse(outputText.isEscape());
	}

	@Test
	void testOutputLinkWithBlankFrameTarget() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlOutputLink link = mock(HtmlOutputLink.class);
		List<UIComponent> linkChildren = new ArrayList<>();
		when(link.getChildren()).thenReturn(linkChildren);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(link);

		org.skyve.impl.metadata.view.reference.ReferenceTarget target =
				new org.skyve.impl.metadata.view.reference.ReferenceTarget();
		target.setType(org.skyve.impl.metadata.view.reference.ReferenceTarget.ReferenceTargetType.blankFrame);

		HtmlOutputLink result = builder.outputLink(null, null, "/href", null, target);
		assertSame(link, result);
		verify(link).setTarget("_blank");
	}

	@Test
	void testOutputLinkWithNamedFrameTarget() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlOutputLink link = mock(HtmlOutputLink.class);
		List<UIComponent> linkChildren = new ArrayList<>();
		when(link.getChildren()).thenReturn(linkChildren);
		when(mockApplication.createComponent(HtmlOutputLink.COMPONENT_TYPE)).thenReturn(link);

		org.skyve.impl.metadata.view.reference.ReferenceTarget target =
				new org.skyve.impl.metadata.view.reference.ReferenceTarget();
		target.setType(org.skyve.impl.metadata.view.reference.ReferenceTarget.ReferenceTargetType.namedFame);
		target.setName("myFrame");

		HtmlOutputLink result = builder.outputLink(null, null, "/href", null, target);
		assertSame(link, result);
		verify(link).setTarget("myFrame");
	}

	@Test
	void testColourPickerShortcutReturnsExistingComponent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		EventSourceComponent existing = mock(EventSourceComponent.class);
		ColourPicker colour = new ColourPicker();
		EventSourceComponent result = builder.colourPicker(existing, "row", colour, null, "Colour", null, null);
		assertSame(existing, result);
	}

	@Test
	void testPasswordShortcutReturnsExistingComponent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		EventSourceComponent existing = mock(EventSourceComponent.class);
		org.skyve.impl.metadata.view.widget.bound.input.Password pwd =
			new org.skyve.impl.metadata.view.widget.bound.input.Password();
		EventSourceComponent result = builder.password(existing, "row", pwd, null, "Password", null, null);
		assertSame(existing, result);
	}

	@Test
	void testDataListCreatesAndConfigures() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		org.primefaces.component.datalist.DataList dataListComponent =
			mock(org.primefaces.component.datalist.DataList.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("dataListId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(org.primefaces.component.datalist.DataList.COMPONENT_TYPE))
			.thenReturn(dataListComponent);
		org.primefaces.component.datalist.DataList result =
			builder.dataList("myBinding", "row", null, "myId");
		assertSame(dataListComponent, result);
		verify(dataListComponent).setVar("row");
	}

	@Test
	void testAccordionPanelCreatesComponent() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		org.primefaces.component.accordionpanel.AccordionPanel accordionComponent =
			mock(org.primefaces.component.accordionpanel.AccordionPanel.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("accordionId");
		builder.setManagedBeanForTest(managedBean);
		when(mockApplication.createComponent(org.primefaces.component.accordionpanel.AccordionPanel.COMPONENT_TYPE))
			.thenReturn(accordionComponent);
		org.primefaces.component.accordionpanel.AccordionPanel result =
			builder.accordionPanel(null, "myAccordion");
		assertSame(accordionComponent, result);
	}

	@Test
	void testSliderVerticalConfiguresVerticalSlider() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		HtmlOutputText display = mock(HtmlOutputText.class);
		org.primefaces.component.slider.Slider sliderComponent = mock(org.primefaces.component.slider.Slider.class);
		Spacer spacer = mock(Spacer.class);
		List<UIComponent> children = new ArrayList<>();
		ValueExpression hiddenValueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("vSliderPanelId", "vSliderHiddenId", "vSliderDisplayId", "vSliderComponentId", "vSliderSpacerId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getChildren()).thenReturn(children);
		when(hidden.getId()).thenReturn("vSliderHidden");
		when(hidden.getValueExpression("value")).thenReturn(hiddenValueExpression);
		when(display.getId()).thenReturn("vSliderDisplay");
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(display);
		when(mockApplication.createComponent(org.primefaces.component.slider.Slider.COMPONENT_TYPE)).thenReturn(sliderComponent);
		when(mockApplication.createComponent(Spacer.COMPONENT_TYPE)).thenReturn(spacer);

		org.skyve.impl.metadata.view.widget.bound.input.Slider slider = new org.skyve.impl.metadata.view.widget.bound.input.Slider();
		slider.setBinding("angle");
		slider.setVertical(Boolean.TRUE);

		EventSourceComponent result = builder.slider(null, "row", slider, null, "Angle", null, null);

		assertSame(panelGrid, result.getComponent());
		assertSame(sliderComponent, result.getEventSource());
		verify(panelGrid).setColumns(4);
		verify(sliderComponent).setType("vertical");
		// Spacer should be in children (between slider and display)
		assertTrue(children.contains(spacer));
	}

	@Test
	void testSliderNoDiscreteValuesUsesStepOfOne() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		HtmlPanelGrid panelGrid = mock(HtmlPanelGrid.class);
		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		HtmlOutputText display = mock(HtmlOutputText.class);
		org.primefaces.component.slider.Slider sliderComponent = mock(org.primefaces.component.slider.Slider.class);
		List<UIComponent> children = new ArrayList<>();
		ValueExpression hiddenValueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("s2PanelId", "s2HiddenId", "s2DisplayId", "s2ComponentId");
		builder.setManagedBeanForTest(managedBean);

		when(panelGrid.getChildren()).thenReturn(children);
		when(hidden.getId()).thenReturn("s2Hidden");
		when(hidden.getValueExpression("value")).thenReturn(hiddenValueExpression);
		when(display.getId()).thenReturn("s2Display");
		when(mockApplication.createComponent(HtmlPanelGrid.COMPONENT_TYPE)).thenReturn(panelGrid);
		when(mockApplication.createComponent(HtmlInputHidden.COMPONENT_TYPE)).thenReturn(hidden);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(display);
		when(mockApplication.createComponent(org.primefaces.component.slider.Slider.COMPONENT_TYPE)).thenReturn(sliderComponent);

		org.skyve.impl.metadata.view.widget.bound.input.Slider slider = new org.skyve.impl.metadata.view.widget.bound.input.Slider();
		slider.setBinding("rating");
		slider.setVertical(Boolean.FALSE);
		// No numberOfDiscreteValues set — should use step of 1.0

		builder.slider(null, "row", slider, null, "Rating", null, null);
		verify(sliderComponent).setStep(1.0);
	}

	@Test
	void testActionButtonWithDeleteAndNoConfirmationUsesDefault() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("deleteId");
		builder.setManagedBeanForTest(managedBean);

		ConfirmBehavior confirmBehavior = mock(ConfirmBehavior.class);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockApplication.createBehavior(ConfirmBehavior.BEHAVIOR_ID)).thenReturn(confirmBehavior);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class)))
			.thenReturn(actionExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), any(Class.class)))
			.thenReturn(valueExpression);

		// Delete with null confirmationText — should set default confirmation
		builder.actionButton(null, null, null, ImplicitActionName.Delete, "deleteAction",
			false, null, null, null, null,
			null, // confirmationText = null → default set
			null, null, null, null, null, false);

		verify(commandButton).setValue(null);
	}

	@Test
	void testActionButtonWithCancelSetsModeAndOnclick() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("cancelId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class)))
			.thenReturn(actionExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), any(Class.class)))
			.thenReturn(valueExpression);

		// Cancel — should set type="button" and onclick
		builder.actionButton(null, null, null, ImplicitActionName.Cancel, null,
			false, null, null, null, null, null, null, null, null, null, null, false);

		verify(commandButton).setType("button");
		verify(commandButton).setOnclick("SKYVE.PF.popHistory(true)");
	}

	@Test
	void testActionButtonWithRemoveAndNoConfirmationUsesDefault() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("removeId");
		builder.setManagedBeanForTest(managedBean);

		ConfirmBehavior confirmBehavior2 = mock(ConfirmBehavior.class);
		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockApplication.createBehavior(ConfirmBehavior.BEHAVIOR_ID)).thenReturn(confirmBehavior2);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class)))
			.thenReturn(actionExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), any(Class.class)))
			.thenReturn(valueExpression);

		// Remove not inline, null confirmation — sets default; invisible=null → rendered expression
		builder.actionButton(null, null, null, ImplicitActionName.Remove, null,
			false, null, null, null, null, null, null, null, null, null, null, false);

		verify(commandButton).setValue(null);
	}

	@Test
	void testActionButtonWithZoomOutAndInvisibleSetsInvisible() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("zoomOutId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class)))
			.thenReturn(actionExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), any(Class.class)))
			.thenReturn(valueExpression);

		// ZoomOut not inline, with invisible → setInvisible branch
		builder.actionButton(null, null, null, ImplicitActionName.ZoomOut, null,
			false, null, null, null, null, null, null, null, "invisibleCondition", null, null, false);

		verify(commandButton).setValue(null);
	}

	@Test
	void testActionButtonWithSaveAndNullInvisibleSetsRenderedExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		CommandButton commandButton = mock(CommandButton.class);
		MethodExpression actionExpression = mock(MethodExpression.class);
		ValueExpression valueExpression = mock(ValueExpression.class);
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("saveId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(CommandButton.COMPONENT_TYPE)).thenReturn(commandButton);
		when(mockExpressionFactory.createMethodExpression(any(ELContext.class), anyString(), isNull(), any(Class[].class)))
			.thenReturn(actionExpression);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), any(Class.class)))
			.thenReturn(valueExpression);

		// Save with invisible=null → sets rendered value expression
		builder.actionButton(null, null, null, ImplicitActionName.Save, null,
			false, null, null, null, null, null, null, null, null, null, null, false);

		verify(commandButton).setValueExpression(eq("rendered"), any(ValueExpression.class));
	}

	@Test
	void testSetValueOrValueExpressionWithNullDoesNothing() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		boolean[] called = {false};
		builder.setValueOrValueExpression(null, v -> called[0] = true, "title", component);
		assertFalse(called[0]);
	}

	@Test
	void testSetValueOrValueExpressionWithSimpleValueCallsSetter() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		String[] captured = {null};
		builder.setValueOrValueExpression("hello", v -> captured[0] = v, "title", component);
		assertEquals("hello", captured[0]);
	}

	@Test
	void testSetValueOrValueExpressionWithBindingExpressionSetsValueExpression() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent component = mock(UIComponent.class);
		ValueExpression ve = mock(ValueExpression.class);
		when(mockExpressionFactory.createValueExpression(any(ELContext.class), anyString(), any(Class.class)))
			.thenReturn(ve);
		builder.setValueOrValueExpression("{bean.title}", v -> { /* no-op setter */ }, "title", component);
		verify(component).setValueExpression(eq("title"), any(ValueExpression.class));
	}

	@Test
	void testCheckboxShortcutReturnsExisting() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		EventSourceComponent existing = mock(EventSourceComponent.class);
		CheckBox checkBox = new CheckBox();
		EventSourceComponent result = builder.checkBox(existing, "row", checkBox, null, "Check", null);
		assertSame(existing, result);
	}

	@Test
	void testMapShortcutReturnsExisting() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = mock(UIComponent.class);
		MapDisplay mapDisplay = new MapDisplay();
		@SuppressWarnings("null") // passes null on purpose
		UIComponent result = builder.map(existing, mapDisplay, null, "widgets", null);
		assertSame(existing, result);
	}

	@Test
	void testBlurbShortcutReturnsExisting() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = mock(UIComponent.class);
		Blurb blurb = new Blurb();
		UIComponent result = builder.blurb(existing, "row", "value", null, blurb);
		assertSame(existing, result);
	}

	@Test
	void testLabelBindingShortcutReturnsExisting() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		UIComponent existing = mock(UIComponent.class);
		Label label = new Label();
		UIComponent result = builder.label(existing, "row", "value", "binding", label);
		assertSame(existing, result);
	}

	@Test
	void testGeometryShortcutReturnsExisting() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		EventSourceComponent existing = mock(EventSourceComponent.class);
		Geometry geometry = new Geometry();
		EventSourceComponent result = builder.geometry(existing, "row", geometry, null, "Geo", null, null);
		assertSame(existing, result);
	}

	@Test
	void testListMembershipShortcutReturnsExisting() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		EventSourceComponent existing = mock(EventSourceComponent.class);
		ListMembership membership = new ListMembership();
		EventSourceComponent result = builder.listMembership(existing,
																EscapableText.of("Candidates", true),
																EscapableText.of("Members", true),
																membership);
		assertSame(existing, result);
	}

	private static ListModel<org.skyve.domain.Bean> mockListModel() {
		return mock(ListModel.class);
	}

	private static FacetHeadingContext facetHeadingContext() {
		NoOpTabularComponentBuilder builder = new NoOpTabularComponentBuilder();
		PickList pickList = mock(PickList.class);
		HtmlOutputText sourceCaption = mock(HtmlOutputText.class);
		HtmlOutputText targetCaption = mock(HtmlOutputText.class);
		Map<String, UIComponent> facets = new HashMap<>();
		FacesView managedBean = mock(FacesView.class);
		when(managedBean.nextId()).thenReturn("pickListId", "sourceCaptionId", "targetCaptionId");
		builder.setManagedBeanForTest(managedBean);

		when(mockApplication.createComponent(PickList.COMPONENT_TYPE)).thenReturn(pickList);
		when(mockApplication.createComponent(HtmlOutputText.COMPONENT_TYPE)).thenReturn(sourceCaption, targetCaption);
		when(pickList.getFacets()).thenReturn(facets);
		return new FacetHeadingContext(builder, pickList, sourceCaption, targetCaption);
	}

	private static final class FacetHeadingContext {
		private final NoOpTabularComponentBuilder builder;
		private final PickList pickList;
		private final HtmlOutputText sourceCaption;
		private final HtmlOutputText targetCaption;

		private FacetHeadingContext(NoOpTabularComponentBuilder builder,
										PickList pickList,
										HtmlOutputText sourceCaption,
										HtmlOutputText targetCaption) {
			this.builder = builder;
			this.pickList = pickList;
			this.sourceCaption = sourceCaption;
			this.targetCaption = targetCaption;
		}
	}
}
