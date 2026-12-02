package org.skyve.impl.web.service.smartclient;

import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.function.UnaryOperator;

import org.owasp.encoder.Encode;
import org.skyve.EXT;
import org.skyve.content.AttachmentContent;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.generate.ViewRenderer;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.InverseOne;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.impl.metadata.view.HorizontalAlignment;
import org.skyve.impl.metadata.view.Inject;
import org.skyve.impl.metadata.view.InjectBinding;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.ViewVisitor;
import org.skyve.impl.metadata.view.WidgetReference;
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
import org.skyve.impl.metadata.view.reference.ReferenceTarget.ReferenceTargetType;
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
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractDataWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.TabularColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.TreeGrid;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.DynamicImageServlet;
import org.skyve.impl.web.WebUtil;
import org.skyve.impl.web.content.ContentMediaClassifier;
import org.skyve.impl.web.content.ContentMediaClassifier.ContentMediaKind;
import org.skyve.metadata.FormatterName;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.Disableable;
import org.skyve.metadata.view.Invisible;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.comparison.ComparisonComposite;
import org.skyve.metadata.view.model.comparison.ComparisonModel;
import org.skyve.metadata.view.model.comparison.ComparisonProperty;
import org.skyve.metadata.view.widget.FilterParameter;
import org.skyve.metadata.view.widget.bound.Parameter;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.monitoring.Monitoring;
import org.skyve.util.monitoring.RequestKey;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

// Note: We cannot cache the bindings required for each view as it may be different 
// depending on the security principal
/**
 * Collects SmartClient view bindings and shapes JSON payloads for edit/create
 * view rendering and apply operations.
 *
 * <p>Instances are request scoped. They keep per-request state such as generated
 * format fields, child binding trees, and managed-content media-kind lookup
 * cache, so they are not thread-safe and must not be shared between requests.
 */
@SuppressWarnings("java:S1192") // Repeated literals are deliberate SmartClient view JSON/markup fragments.
public class ViewJSONManipulator extends ViewVisitor {
	// Generate href expressions for references for smart client
	private class HrefProcessor extends ReferenceProcessor {
		@Override
		public void processActionReference(@Nonnull ActionReference reference) {
			// Send the action's class name, client validation and confirm as an action button does
			String actionName = reference.getActionName();
			boolean clientValidation = false;
			String confirmationText = null;
			Action action = obtainAction(actionName);
			if (action != null) {
				actionName = action.getResourceName();
				clientValidation = (! Boolean.FALSE.equals(action.getClientValidation()));
				confirmationText = action.getLocalisedConfirmationText();
				if ((confirmationText != null) && ViewRenderer.shouldEscape(action.getEscapeConfirm())) {
					confirmationText = OWASP.escapeHtml(confirmationText);
				}
			}

			htmlGuts.append("javascript:");
			if (confirmationText != null) {
				// NB braces are escaped as htmlGuts is formatted for {binding} expressions
				htmlGuts.append("isc.ask('").append(escapeConfirmationText(confirmationText));
				htmlGuts.append("',function(b)\\{if(b)\\{");
			}
			htmlGuts.append(generateWidgetId());
			htmlGuts.append("._view.doAction('").append(actionName).append("',").append(clientValidation).append(",'");
			htmlGuts.append(currentBindings.getBindingPrefix());
			htmlGuts.append("','{bizModule}','{bizDocument}','{bizId}')");
			if (confirmationText != null) {
				htmlGuts.append("\\}\\},\\{title:isc.i18nMessages.editView_Confirm\\})");
			}
		}

		/**
		 * Escapes confirmation text for a JavaScript string in a double-quoted href attribute, as the href
		 * becomes a format. The attribute encoding keeps quotes and ampersands from ending or changing the
		 * attribute, and the escaped braces stop the format reading the text as {binding} expressions.
		 */
		private @Nonnull String escapeConfirmationText(@Nonnull String confirmationText) {
			return Encode.forJavaScriptAttribute(confirmationText).replace("{", "\\{").replace("}", "\\}");
		}

		@Override
		public void processContentReference(@Nonnull ContentReference reference) {
			String binding = reference.getBinding();
			
			htmlGuts.append("content?").append(AbstractWebContext.REPORT_NAME).append("={").append(binding);
			htmlGuts.append("}&").append(AbstractWebContext.DOCUMENT_NAME).append("={bizModule}.{bizDocument}&");
			htmlGuts.append(AbstractWebContext.BINDING_NAME).append('=').append(binding);
		}

		@Override
		public void processDefaultListViewReference(@Nonnull DefaultListViewReference reference) {
			// TODO implement this sometime
		}

		@Override
		public void processEditViewReference(@Nonnull EditViewReference reference) {
			String binding = reference.getBinding();
			htmlGuts.append(org.skyve.util.Util.getDocumentUrl(reference.getModuleName(),
																reference.getDocumentName(),
																(binding == null) ? 
																	null : 
																	new StringBuilder(64).append('{').append(binding).append('}').toString()));
		}

		@Override
		public void processExternalReference(@Nonnull ExternalReference reference) {
			htmlGuts.append(reference.getHref());
		}

		@Override
		public void processImplicitActionReference(@Nonnull ImplicitActionReference reference) {
			ImplicitActionName implicitAction = reference.getImplicitActionName();

			if (processingDataWidget) {
				if (ImplicitActionName.Remove.equals(implicitAction)) {
					htmlGuts.append("javascript:").append(generateWidgetId());
					htmlGuts.append(".remove('{bizId}')");
				}
			}
		}

		@Override
		public void processQueryListViewReference(@Nonnull QueryListViewReference reference) {
			// TODO implement this sometime
		}

		@Override
		public void processReportReference(@Nonnull ReportReference reference) {
			htmlGuts.append("report.rpt?_format=").append(reference.getFormat()).append("&_id={bizId}");
			htmlGuts.append("&_n=").append(reference.getReportName());
			htmlGuts.append("&_doc=").append(reference.getModuleName()).append('.').append(reference.getDocumentName());
			for (Parameter parameter : reference.getParameters()) {
				htmlGuts.append('&').append(parameter.getName()).append('=');
				String stuff = parameter.getValueBinding();
				if (stuff != null) {
					htmlGuts.append('{').append(stuff).append('}');
				}
				else {
					stuff = parameter.getValue();
					if (stuff != null) {
						htmlGuts.append(stuff);
					}
				}
			}
		}

		@Override
		public void processResourceReference(@Nonnull ResourceReference reference) {
			htmlGuts.append("resources?").append(AbstractWebContext.DOCUMENT_NAME).append("={bizModule}.{bizDocument}&");
			htmlGuts.append(AbstractWebContext.REPORT_NAME).append('=').append(reference.getRelativeFile());
		}
		
		@SuppressWarnings("synthetic-access")
		private @Nonnull String generateWidgetId() {
			StringBuilder id = new StringBuilder(64);

			String name = view.getName();
			id.append(module.getName()).append('_');
			id.append(document.getName()).append('_');
			id.append(name).append('_');
			if (ViewType.create.toString().equals(name)) {
				id.append(createIdCounter);
			}
			else {
				id.append(editIdCounter);
			}
			
			return id.toString();
		}
	}
	
	private User user;
	protected Bean bean;
	// we are applying values, so don't include bindings for
	// disabled widgets or lookup description bindings
	private boolean forApply;
	
	// The bindings required to be resolved to display this view 
	// for the document in its current state for the current user
	// This a composite tree where the root node represents top level bindings,
	// The sub-nodes are either associations or collections that must be processed recursively.
	private ViewBindings bindingTree = new ViewBindings(document);

	// The current binding getting processed at present
	// NB This is initially set to the root node until we traverse down through a data grid or comparison.
	private ViewBindings currentBindings = bindingTree;

	// inline condition expression -> the condition as referenced by the view in each sense
	// [0] is the expression itself, [1] is its inverse; an element is null when that sense is not referenced
	private Map<String, String[]> inlineConditions = new TreeMap<>();
	
	// This is the value maps required for variant and dynamic domain values
	private Map<String, LinkedHashMap<String, String>> valueMaps = new TreeMap<>();
	
	// These are format strings keyed by the binding prefix
	// binding prefix ("" if no prefix - see bindings above), and then a map of 
	// form/grid column item names -> format expression objects
	private Map<String, Map<String, ViewFormat>> formats = new TreeMap<>();

	// There is no binding prefixes for comparisons - too hard
	// The map is for comparison bindings -> comparison JSON tree required to populate the widget
	private Map<String, Iterable<Map<String, Object>>> comparisons = new TreeMap<>();
	
	// This is used to assign names to boilerplate values which have binding expressions in them, such as links.
	// These values are evaluated server side and stashed in the JSON response under a bogus binding.
	private int formatCounter = 0;
	
	// This is used to generate smart client widget IDs that correspond to what is generated,
	// so that code generated server-side can look up the appropriate controls
	private int editIdCounter = 0;
	private int createIdCounter = 0;

	// The action is declared on the row document's edit or create view in a data widget,
	// as ReferenceProcessor.obtainActionForActionReference() finds it for faces
	private @Nullable Action obtainAction(@Nonnull String actionName) {
		Action result = null;
		if (dataWidgetDocument == null) {
			result = view.getAction(actionName);
		}
		else {
			for (ViewType viewType : new ViewType[] {ViewType.edit, ViewType.create}) {
				try {
					result = dataWidgetDocument.getView(currentUxUi, customer, viewType.name()).getAction(actionName);
				}
				catch (@SuppressWarnings("unused") MetaDataException e) {
					// No view of this type, try the next
				}
				if (result != null) {
					break;
				}
			}
		}
		return result;
	}

	// HrefProcessor - takes a Reference and appends a suitable href in htmlGuts
	HrefProcessor hrefProcessor = new HrefProcessor();
	private StringBuilder htmlGuts = new StringBuilder(64);

	/**
	 * Delimits an invisible condition embedded in data widget markup until it is resolved for each row.
	 * A control character cannot occur in view metadata, so it cannot be mistaken for authored markup.
	 */
	private static final char ROW_CONDITION_DELIMITER = '\u0001';

	/**
	 * Request-local media-kind cache keyed by managed content id.
	 *
	 * <p>This avoids repeated content-manager metadata lookups when the same content
	 * id appears in multiple auto content bindings during one SmartClient payload
	 * render.
	 */
	private Map<String, ContentMediaKind> contentMediaKindCache = new TreeMap<>();

	// selected tab index binding -> the most tabs of the tab panes it selects, for the bindings the client may set
	private Map<String, Integer> tabCounts = new TreeMap<>();
	// the mutable bindings of the view's widgets, other than tab panes' selected tab index bindings
	private Set<String> widgetWriters = new TreeSet<>();

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	protected ViewJSONManipulator(@Nonnull User user,
									@Nonnull Module module, 
									@Nonnull Document document, 
									@Nonnull View view,
									@Nonnull String uxui,
									@Nonnull Bean bean,
									int editIdCounter, // the base number which is incremented for view component IDs for uniqueness
									int createIdCounter, // the base number which is incremented for view component IDs for uniqueness
									boolean forApply) {
		super((CustomerImpl) user.getCustomer(),
				(ModuleImpl) module,
				(DocumentImpl) document,
				(ViewImpl) view,
				uxui);
		this.user = user;
		this.bean = bean;
		this.editIdCounter = editIdCounter;
		this.createIdCounter = createIdCounter;
		this.forApply = forApply;
	}
	
	protected @Nonnull String toJSON(@Nonnull AbstractWebContext webContextToReference,
										@Nullable String redirectUrl) // to redirect the browser location when the response is processed
	throws Exception {
		Map<String, Object> result = new TreeMap<>();

		// Put the redirecturl in if required
		if (redirectUrl != null) {
			result.put("_redirectUrl", redirectUrl);
		}
		
		// Encode the context bean
		String webId = webContextToReference.getWebId();
		result.put(AbstractWebContext.CONTEXT_NAME, webId);
		
		// put the view title in
		String title = BindUtil.formatMessage(view.getLocalisedTitle(), bean);
		if (ViewRenderer.shouldEscape(view.getEscapeTitle())) {
			title = OWASP.escapeHtml(title);
		}
		result.put("_title", title);

		// the bean's business key, for the cockpit's context, only for a user who can use the cockpit.
		// It is text, not markup: JSON string escaping is its encoding, and the client must show it as text.
		// The cockpit can do without it, so a key that cannot be worked out leaves it out rather than fail the view.
		if (user.canUseCockpit()) {
			try {
				result.put("_bizKey", bean.getBizKey());
			}
			catch (Exception e) {
				LOGGER.debug("No _bizKey for the cockpit as {}.{} {} could not give its business key",
								bean.getBizModule(), bean.getBizDocument(), bean.getBizId(), e);
			}
		}

		// put the view changed/dirty flag in
		Bean currentBean = webContextToReference.getNullableCurrentBean();
		Boolean changed = (currentBean == null) ? Boolean.FALSE : Boolean.valueOf(currentBean.hasChanged());
		result.put("_changed", changed);

		// put web context growls and messages in
		List<Map<String, String>> messages = webContextToReference.getGrowls();
		if (messages != null) {
			result.put("_growls", messages);
		}
		messages = webContextToReference.getMessages();
		if (messages != null) {
			result.put("_messages", messages);
		}
		
		constructJSONObjectFromBinding(bindingTree, result, webId);
		
		if (! valueMaps.isEmpty()) {
			result.put("_valueMaps", valueMaps);
		}
		
		for (String binding : comparisons.keySet()) {
			result.put(binding, comparisons.get(binding));
		}
		
		return JSON.marshall(user.getCustomer(), result);
	}
	
	protected void constructJSONObjectFromBinding(@Nonnull ViewBindings bindings,
													@Nonnull Map<String, Object> json,
													@Nonnull String webId)
	throws Exception {
		String bindingPrefix = bindings.getBindingPrefix();
		if (bindingPrefix == null) { // root node (top level)
			addBindingsAndFormatValues(bindings, bean, json, webId);
			addInlineConditionValues(json);
		}
		else { // reference bindings (sub-bindings)
			Object value = BindUtil.get(bean, bindingPrefix);
			if (value instanceof List<?>) {
				@SuppressWarnings("unchecked")
				List<Bean> list = (List<Bean>) value;
				List<Map<String, Object>> values = new ArrayList<>(list.size());
				for (Bean element : list) {
					Map<String, Object> elementValues = new TreeMap<>();
					addBindingsAndFormatValues(bindings, element, elementValues, webId);
					values.add(elementValues);
				}
				json.put(BindUtil.sanitiseBinding(bindingPrefix), values);
			}
			else {
				if (value == null) {
					LOGGER.warn("Careful - the value of binding {} for {} yields null",
															bindingPrefix, 
															bean);
				}
				else {
					Bean currentBean = (Bean) value;
					Map<String, Object> beanValues = new TreeMap<>();
					addBindingsAndFormatValues(bindings, currentBean, beanValues, webId);
					json.put(BindUtil.sanitiseBinding(bindingPrefix), beanValues);
				}
			}
		}
	}
	
	@SuppressWarnings({"java:S3776", "java:S6541"}) // Complexity OK
	protected void addBindingsAndFormatValues(@Nonnull ViewBindings bindings,
												@Nonnull Bean aBean,
												@Nonnull Map<String, Object> toAddTo,
												@Nonnull String webId)
	throws Exception {
		// Add bindings
		for (String binding : bindings.getBindings()) {
			ViewBinding viewBinding = Objects.requireNonNull(bindings.getBinding(binding));
			Object value = BindUtil.get(aBean, binding);
			if ((value == null) && viewBinding.isInstantiate()) {
				Module m = customer.getModule(aBean.getBizModule());
				Document d = m.getDocument(customer, aBean.getBizDocument());
				value = BindUtil.instantiateAndGet(user, m, d, aBean, binding);
			}
			boolean escape = viewBinding.isEscape();
			Sanitisation sanitise = viewBinding.getSanitise();
			// escape and sanitise string values if needed
			if ((escape || ((sanitise != null) && (! Sanitisation.none.equals(sanitise)))) && (value instanceof String string)) {
				string = OWASP.sanitise(sanitise, string);
				if (escape) {
					string = OWASP.escapeHtml(string);
				}
				else if (! viewBinding.isMarkup()) { // the client shows it as text, so it needs the text
					string = OWASP.unescapeHtmlChars(string);
				}
				value = string;
			}
			else if (value instanceof Bean b) {
				value = b.getBizId();
			}
			// Coerce boolean and numbers into strings if they have a domain defined
			// because SmartClient needs strings in its FormItem "valueMap" property 
			// and the item value has to match for a domain value to be selected.
			else if ((value instanceof Boolean) || (value instanceof Number)) {
				Attribute attribute = null;
				try {
					TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
					attribute = target.getAttribute();
				}
				catch (@SuppressWarnings("unused") MetaDataException e) {
					// not an attribute
				}
				if ((attribute != null) && (attribute.getDomainType() != null)) {
					String newValue = value.toString();
					value = newValue;
				}
			}
			toAddTo.put(BindUtil.sanitiseBinding(binding), value);
		}

		// Add media kinds
		addAutoContentMediaKinds(bindings, aBean, toAddTo);
		
		// Add formats
		String bindingKey = bindings.getBindingPrefix();
		if (bindingKey == null) {
			bindingKey = "";
		}
		Map<String, ViewFormat> formatMap = formats.get(bindingKey);
		if (formatMap != null) {
			for (String name : formatMap.keySet()) {
				ViewFormat viewFormat = formatMap.get(name);
				String format = viewFormat.getFormat();
				// replace the "{CONTEXT}" placeholder with the current webId
				format = format.replace("{CONTEXT}", webId);
				// resolve any invisible conditions in data widget markup against this bean
				format = resolveRowInvisibleConditions(format, aBean);
				// now format the message
				Sanitisation sanitisation = viewFormat.getSanitise();
				if (viewFormat.isEscape()) {
					format = BindUtil.formatMessage(format,
											(UnaryOperator<String>) displayValue -> OWASP.sanitiseAndEscapeHtml(sanitisation, displayValue),
											aBean);
				}
				else if (viewFormat.isMarkup()) {
					format = BindUtil.formatMessage(format,
											(UnaryOperator<String>) displayValue -> OWASP.sanitise(sanitisation, displayValue),
											aBean);
				}
				else { // the client shows it as text, so it needs the text
					format = BindUtil.formatMessage(format,
											(UnaryOperator<String>) displayValue -> OWASP.sanitiseToText(sanitisation, displayValue),
											aBean);
				}
				// change any null valued image urls to point to blank
				format = format.replaceAll("src=\\\"content\\?_n=&_doc=.*?\\\"", "src=\"images/blank.gif\"");
				toAddTo.put(name, format);
			}
		}
		
		for (String childBinding : bindings.getChildren()) {
			constructJSONObjectFromBinding(bindings.putOrGetChild(childBinding, null), toAddTo, webId);
		}
	}

	/**
	 * For any auto content bindings in the given bindings, adds companion media kind entries to the given map.
	 *
	 * <p>For each auto content binding, if the binding value is a non-blank string, it is treated as a content id
	 * and looked up in the content manager to determine the media kind. A companion entry is then added to the
	 * map with a key of "_" + the sanitised binding and a value of the media kind name.
	 *
	 * @param bindings the view bindings to check for auto content bindings
	 * @param aBean the bean to evaluate the binding values against
	 * @param toAddTo the map to add media kind entries to
	 */
	private void addAutoContentMediaKinds(@Nonnull ViewBindings bindings,
											@Nonnull Bean aBean,
											@Nonnull Map<String, Object> toAddTo) {
		for (String binding : bindings.getAutoContentBindings()) {
			Object value = BindUtil.get(aBean, binding);
			if (value instanceof String contentId) {
				String trimmed = contentId.trim();
				if (! trimmed.isEmpty()) {
					ContentMediaKind mediaKind = resolveContentMediaKind(trimmed);
					toAddTo.put(companionFieldName(binding), mediaKind.name());
				}
			}
		}
	}

	/**
	 * For a given auto content binding, returns the name of the companion media kind entry.
	 *
	 * <p>The companion media kind entry is used to store the media kind for an auto content binding in the JSON
	 * payload. The key is generated by prefixing the sanitised binding with an underscore.
	 *
	 * @param binding the auto content binding to generate the companion field name for
	 * @return the name of the companion media kind entry for the given binding
	 * 
	 */
	static @Nonnull String companionFieldName(@Nonnull String binding) {
		return '_' + BindUtil.sanitiseBinding(binding);
	}

	/**
	 * Resolves the media kind for a given content id, using a request-local cache to avoid repeated lookups.
	 *
	 * <p>If the media kind for the given content id is not already in the cache, it is loaded using
	 * {@link #loadContentMediaKind(String)} and then stored in the cache before being returned.
	 *
	 * @param contentId the content id to resolve the media kind for
	 * @return the resolved media kind for the given content id
	 */
	protected @Nonnull ContentMediaKind resolveContentMediaKind(@Nonnull String contentId) {
		ContentMediaKind result = contentMediaKindCache.get(contentId);
		if (result == null) {
			result = loadContentMediaKind(contentId);
			contentMediaKindCache.put(contentId, result);
		}
		return result;
	}

	/**
	 * Loads the media kind for a given content id from the content manager.
	 *
	 * <p>This method is called by {@link #resolveContentMediaKind(String)} when the media kind for a content id is
	 * not already in the cache. It attempts to load the content using the content manager and classify its media
	 * kind based on its content type and file name. If the content cannot be loaded for any reason, it defaults
	 * to {@link ContentMediaKind#link}.
	 *
	 * @param contentId the content id to load the media kind for
	 * @return the loaded media kind for the given content id, or {@link ContentMediaKind#link} if it cannot be loaded
	 */
	@SuppressWarnings("static-method")
	protected @Nonnull ContentMediaKind loadContentMediaKind(@Nonnull String contentId) {
		// Instance seam lets tests prove request caching without a live content store.
		try (org.skyve.content.ContentManager cm = EXT.newContentManager()) {
			AttachmentContent content = cm.getAttachment(contentId);
			return (content == null) ?
						ContentMediaKind.link :
						ContentMediaClassifier.classify(content.getContentType(), content.getFileName());
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return ContentMediaKind.link;
		}
	}
	
/*	
	private static void displayViewBindings(ViewBindings bindings) {
		for (String binding : bindings.getBindings()) {
			UtilImpl.LOGGER.info("{} - {} : {}", bindings.getFullyQualifiedBindingPrefix(), bindings.getBindingPrefix(), binding);
		}
		
		for (String binding : bindings.getChildren()) {
			ViewBindings childViewBindings = bindings.putOrGetChild(binding, null);
			displayViewBindings(childViewBindings);
		}
	}
*/	
	protected void applyJSON(@Nonnull String json, @Nonnull AbstractPersistence persistence, @Nonnull WebContext webContext) throws Exception {
		@SuppressWarnings("unchecked")
		Map<String, Object> values = (Map<String, Object>) JSON.unmarshall(user, json);
		if (values == null) { // the JSON "null"
			throw new IllegalArgumentException("There are no values to apply");
		}

//		displayViewBindings(bindingTree);
		applyJSON(bindingTree, document, values, bean, persistence, webContext);
	}

	@SuppressWarnings({"unchecked", "java:S3776"}) // Complexity OK
	protected void applyJSON(@Nonnull ViewBindings bindings,
								@Nonnull Document appliedToDoc,
								@Nonnull Map<String, Object> values,
								@Nonnull Bean appliedTo,
								@Nonnull AbstractPersistence persistence,
								@Nonnull WebContext webContext)
	throws Exception {
//UtilImpl.LOGGER.info("FQ BINDING PREFIX = {}", bindings.getFullyQualifiedBindingPrefix());

		applyJSONProperties(bindings, appliedToDoc, values, appliedTo, persistence, webContext);

		for (String childBindingPrefix : bindings.getChildren()) {
			ViewBindings childBindings = bindings.putOrGetChild(childBindingPrefix, null);
			String unsanitisedChildBindingPrefix = BindUtil.unsanitiseBinding(childBindingPrefix);
			if (unsanitisedChildBindingPrefix == null) {
				continue;
			}
			// Get the reference target metadata
			TargetMetaData target = BindUtil.getMetaDataForBinding(customer, 
																	module, 
																	appliedToDoc, 
																	childBindingPrefix);
			Relation relation = (Relation) target.getAttribute();
		    if (relation == null) { // should never happen
		    	throw new MetaDataException("No target relation for binding " + childBindingPrefix);
		    }
			Document relatedDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), relation);
			if (List.class.equals(relation.getImplementingType())) { // relation is a collection (or many to many inverse)
				// We get the JSON list and apply all elements to the existing elements
				// in the persisted list.
				//*Any persisted elements that are not present in the JSON list are removed
				//*Any JSON elements that are not present in the persisted elements are 
				// added to the persisted list
				
				// The list of values from the JSON post
				// If the rows are references (membership widgets),
				// the rows should exist this will be a List of bizId Strings.
				// If the rows are aggregated/composed (grid widget),
				// then each row property is updated to add or modify the rows.
				List<Object> requestList = (List<Object>) BindUtil.get(values, unsanitisedChildBindingPrefix);
				// If the requestList is null then it was not sent from the client - it is irrelevant.
				// A data grid binding can be struck out of the request when a zoom out occurs.
				// This ensures that old values are not updated when the view is refreshed - see EditView.js where action == 'ZoomOut'
				if (requestList == null) {
					continue;
				}

				// sort requestList by bizOrdinal if appropriate
//				if (! requestList.isEmpty()) {
//					Object first = requestList.get(0);
//					if (first instanceof Map map) {
//						if (map.containsKey(ChildBean.ORDINAL_KEY)) {
//							BindUtil.sortCollectionByOrdering(requestList, CORE.newOrdering(ChildBean.ORDINAL_KEY, SortDirection.ascending));
//						}
//					}
//				}
				
				// Get the existing beans in the list
				List<Bean> beanList = (List<Bean>) BindUtil.get(appliedTo, childBindingPrefix);
				// beanList could be null if we have a datagrid that is bound to a compound binding...
				// eg <dataGrid binding="foo.bars" />
				// Now, if foo is made null by another control - maybe a combo empty value is chosen then
				// 1) foo is null
				// 2) foo.bars yields null and we don't need to apply any processing
				if (beanList != null) {
					// process the existing beans applying the changes from the requestList.
					// An ordered collection takes the requestList's order, which is the order its grid shows (a user may
					// have dragged its rows). An unordered collection keeps its own order: the requestList's order is only
					// how its grid was sorted for display, and moving its beans would make Hibernate rewrite the
					// collection. So its existing beans stay where they are, and its new beans go on the end.
					boolean ordered = (relation instanceof Collection collection) && Boolean.TRUE.equals(collection.getOrdered());
					Set<Bean> requested = ordered ? null : Collections.newSetFromMap(new IdentityHashMap<>());
					int newIndex = 0;
					for (Object requestListItem : requestList) {
						String thisBizId = null;
						Map<String, Object> thisMap = null;
						if (requestListItem instanceof String bizId) { // reference
							thisBizId = bizId;
						}
						else {
							thisMap = (Map<String, Object>) requestListItem;
							thisBizId = (String) thisMap.get(Bean.DOCUMENT_ID);
						}
						Bean thisBean = null;
						if (thisBizId != null) {
							thisBean = BindUtil.getElementInCollection(beanList, thisBizId);
						}
	
						if (thisBean == null) { // DNE in beanList
							if (thisMap == null) { // reference
								if (thisBizId == null) {
									throw new MetaDataException("Missing bizId for child binding " + childBindingPrefix);
								}
								thisBean = WebUtil.findReferencedBean(relatedDocument, thisBizId, persistence, bean, webContext);
							}
							else {
								// create a new one with new Instance
								thisBean = relatedDocument.newInstance(user);
								applyJSON(childBindings,
											relatedDocument,
											thisMap,
											thisBean,
											persistence,
											webContext);
							}
							BindUtil.addElementToCollection(appliedTo, childBindingPrefix, ordered ? newIndex : beanList.size(), thisBean);
						}
						else { // found
							// Only move the bean in the collection if required
							// NB We do this conditionally so we don't upset hibernate collection dirtiness
							if (ordered && (beanList.indexOf(thisBean) != newIndex)) {
								beanList.remove(thisBean);
								beanList.add(newIndex, thisBean);
							}
	
							// apply the properties from the JSON to the bean element, if its not a reference
							if (thisMap != null) {
								applyJSON(childBindings,
											relatedDocument,
											thisMap,
											thisBean,
											persistence,
											webContext);
							}
						}
						if (requested != null) {
							requested.add(thisBean);
						}
						newIndex++;
					}
	
					// delete any left over beans in the list as these were not present in the requestList
					if (requested == null) { // ordered: the requested beans are first, in order
						while (beanList.size() > newIndex) {
							BindUtil.removeElementFromCollection(appliedTo, childBindingPrefix, newIndex);
						}
					}
					else {
						for (int i = beanList.size() - 1; i >= 0; i--) {
							if (! requested.contains(beanList.get(i))) {
								BindUtil.removeElementFromCollection(appliedTo, childBindingPrefix, i);
							}
						}
					}
					
					BindUtil.orderByMetaData(appliedTo, childBindingPrefix);
				}
			}
			else { // relation is an association (or one to one / one to many inverse)
				// Get the existing bean referenced
				Bean referencedBean = (Bean) BindUtil.get(appliedTo, childBindingPrefix);
				Object requestObject = BindUtil.get(values, unsanitisedChildBindingPrefix);
				if (requestObject == null) {
					if (referencedBean != null) {
						BindUtil.setAssociation(appliedTo, childBindingPrefix, null);
					}
				}
				else {
					if (requestObject instanceof String requestBizId) { // a bizId
						// find the existing bean with retrieve if not the same as in the request
						if ((referencedBean == null) || (! referencedBean.getBizId().equals(requestBizId))) {
							referencedBean = WebUtil.findReferencedBean(relatedDocument, requestBizId, persistence, bean, webContext);
							BindUtil.setAssociation(appliedTo, childBindingPrefix, referencedBean);
						}
					}
					else { // a JSON object
						Map<String, Object> referencedMap = (Map<String, Object>) requestObject;
						
						// create a new one if required
						if (referencedBean == null) {
							referencedBean = relatedDocument.newInstance(user);
						}
						applyJSON(childBindings, relatedDocument, referencedMap, referencedBean, persistence, webContext);
					}
				}
			}
		}
	}

	protected void applyJSONProperties(@Nonnull ViewBindings bindings,
										@Nonnull Document documentToApply,
										@Nonnull Map<String, Object> valuesToApply,
										@Nonnull Bean beanToApplyTo,
										@Nonnull AbstractPersistence persistence,
										@Nonnull WebContext webContext)
	throws Exception {
		for (String binding : bindings.getBindings()) {
//UtilImpl.LOGGER.info("{} : {}", currentBindings.getFullyQualifiedBindingPrefix(), binding);
			ViewBinding vb = bindings.getBinding(binding);
			if ((vb != null) && vb.isMutable()) {
				applyJSONProperty(documentToApply, binding, valuesToApply, beanToApplyTo, persistence, webContext);
			}
		}
	}
	
	/**
	 * Indicates whether a value sent for a selected tab index binding is the index of one of its tab pane's tabs: a whole
	 * number, or the text of one, from 0 to one less than the number of tabs.
	 *
	 * @param value	the value sent
	 * @param tabCount	the number of tabs in the tab pane
	 * @return whether the value is a tab index
	 */
	private static boolean isTabIndex(@Nullable Object value, int tabCount) {
		int index;
		if (value instanceof Number number) {
			double d = number.doubleValue();
			if ((d != Math.rint(d)) || (d < 0) || (d >= tabCount)) {
				return false;
			}
			index = (int) d;
		}
		else if (value instanceof String string) {
			try {
				index = Integer.parseInt(string.trim());
			}
			catch (@SuppressWarnings("unused") NumberFormatException e) {
				return false;
			}
		}
		else {
			return false;
		}
		return (index >= 0) && (index < tabCount);
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	protected void applyJSONProperty(@Nonnull Document startingDocument,
										@Nonnull String binding, 
										@Nonnull Map<String, Object> values, 
										@Nonnull Bean targetBean,
										@Nonnull AbstractPersistence persistence,
										@Nonnull WebContext webContext) 
	throws Exception {
		String valueKey = BindUtil.sanitiseBinding(binding);
		if (! values.containsKey(valueKey)) {
			return;
		}
		// a value for a binding only tab panes set must be a tab index; another widget bound to it sets any value it holds
		Integer tabCount = tabCounts.get(binding);
		if ((tabCount != null) && (! widgetWriters.contains(binding)) && (! isTabIndex(values.get(valueKey), tabCount.intValue()))) {
			if (LOGGER.isWarnEnabled()) {
				LOGGER.warn("Ignored the selected tab index {} for binding {}: not a tab of its tab pane",
								OWASP.sanitiseLog(String.valueOf(values.get(valueKey))),
								OWASP.sanitiseLog(binding));
			}
			return;
		}
		
		try {
			TargetMetaData target = BindUtil.getMetaDataForBinding(customer, 
																	module, 
																	startingDocument, 
																	binding);
			Attribute attribute = target.getAttribute();
			if ((attribute instanceof Association) || (attribute instanceof InverseOne)) {
				Document relatedDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), (Relation) attribute);

				Bean oldRelatedBean = (Bean) BindUtil.get(targetBean, binding);
				Bean newRelatedBean = null;
				boolean dirty = false;
				
				// put the new related bean (or null) into the values
				Object relatedValue = values.get(valueKey);
				if (relatedValue == null) {
					dirty = (oldRelatedBean != null);
				}
				// Don't try to traverse an embedded association or inverseOne object here recursively.
				// The correct bindings are created when visiting the view during the apply.
				// So here we only need to effect the replacement of bizId Strings with retrieved objects
				else if (relatedValue instanceof String relatedId) { // a bizId (not a JSON object)
					// old value id and new value id are different
					if ((oldRelatedBean == null) || (! oldRelatedBean.getBizId().equals(relatedId))) {
						newRelatedBean = WebUtil.findReferencedBean(relatedDocument, relatedId, persistence, bean, webContext);
						dirty = true;
					}
				}
				
				if (dirty) {
					BindUtil.populateProperty(user, targetBean, binding, newRelatedBean, true);
				}
			}
			// We have a binding to a document attribute OR
			// we have a binding to an implicit property that is mutable.
			else if ((attribute != null) ||
					binding.endsWith(PersistentBean.FLAG_COMMENT_NAME) ||
					binding.endsWith(Bean.ORDINAL_NAME)) {
//UtilImpl.LOGGER.info("SET {}.{} = {}", targetBean, binding, values.get(valueKey));
				Object value = values.get(valueKey);
				if (value instanceof String string) {
					value = OWASP.unescapeHtmlChars(string);
				}
				BindUtil.populateProperty(user, targetBean, binding, value, true);
			}
		}
		catch (MetaDataException e) {
			// do nothing useful as the binding isn't an attribute
			LOGGER.warn(e.toString());
		}
	}
	
	protected void addBinding(@Nullable String binding, boolean mutable, boolean escape, @Nullable Sanitisation sanitise) {
		addBinding(binding, mutable, escape, sanitise, false, false, false);
	}

	/**
	 * Registers a binding whose value the view includes in its instance data.
	 *
	 * @param binding the binding, or {@code null} for none
	 * @param mutable whether the client can write the value
	 * @param escape whether the server escapes the value for HTML
	 * @param sanitise the sanitisation policy, or {@code null} for relaxed
	 * @param instantiate whether a missing value is instantiated
	 * @param noPrefix whether the binding is registered at the top level rather than under the current prefix
	 * @param markup whether the client shows the value as markup rather than as text
	 */
	@SuppressWarnings("java:S107") // one flag per binding property, as ViewBindings.putBinding takes them
	private void addBinding(@Nullable String binding,
								boolean mutable,
								boolean escape,
								@Nullable Sanitisation sanitise,
								boolean instantiate,
								boolean noPrefix,
								boolean markup) {
		if (binding != null) {
		    ViewBindings bindings = (noPrefix ? bindingTree : currentBindings);
			bindings.putBinding(binding, mutable, escape, (sanitise == null) ? Sanitisation.relaxed : sanitise, instantiate, markup);
			if (mutable) {
				widgetWriters.add(binding);
			}
		}
	}

	protected void addAnonymousFormat(@Nullable String valueTemplate, boolean escape, @Nullable Sanitisation sanitise) {
		addNamedFormat("_" + formatCounter++, valueTemplate, escape, sanitise, true);
	}
	
	/**
	 * Registers a named value template whose formatted value the view includes in its instance data.
	 *
	 * @param name the name of the formatted value
	 * @param valueTemplate the value template, or {@code null} for none
	 * @param escape whether the server escapes the substituted values for HTML
	 * @param sanitise the sanitisation policy for the substituted values, or {@code null} for relaxed
	 * @param markup whether the client shows the formatted value as markup rather than as text
	 */
	protected void addNamedFormat(@Nonnull String name,
									@Nullable String valueTemplate,
									boolean escape,
									@Nullable Sanitisation sanitise,
									boolean markup) {
		if (valueTemplate != null) {
			String currentBindingPrefix = currentBindings.getBindingPrefix();
			String formatKey = (currentBindingPrefix == null) ? "" : currentBindingPrefix;
			Map<String, ViewFormat> formatMap = formats.get(formatKey);
			if (formatMap == null) {
				formatMap = new TreeMap<>();
				formats.put(formatKey, formatMap);
			}
			// relaxed by default, as for bindings and in PrimeFaces, so an unescaped format never writes a raw value
			formatMap.put(name, new ViewFormat(valueTemplate, escape, (sanitise == null) ? Sanitisation.relaxed : sanitise, markup));
		}
	}

	/**
	 * Registers a condition the view refers to so that its value is included in the instance data.
	 *
	 * <p>A condition name is registered as a top level binding. An inline condition expression, or the
	 * inverse of one, is recorded for {@link #addInlineConditionValues(Map)}. Boolean literals and
	 * {@code null} need no value and are ignored.
	 *
	 * @param condition	The derived condition of a widget, may be {@code null}.
	 */
	protected void addCondition(@Nullable String condition) {
		if ((condition != null) && (! condition.equals("true")) && (! condition.equals("false"))) {
			boolean negatedExpression = BindUtil.isNegatedSkyveExpression(condition);
			if (negatedExpression || BindUtil.isSkyveExpression(condition)) {
				// An inline condition expression is not a binding.
				// Record which senses of it the view references so it can be evaluated once.
				String expression = negatedExpression ? condition.substring(3) : condition;
				String[] senses = inlineConditions.computeIfAbsent(expression, k -> new String[2]);
				senses[negatedExpression ? 1 : 0] = condition;
			}
			else {
				addBinding(condition, false, false, Sanitisation.none, false, true, false);
			}
		}
	}

	/**
	 * Evaluates each inline condition expression referenced by the view once against the view's bean
	 * and adds its value, and/or the complement for the opposite sense, under the identifiers
	 * that the generated view definition refers to them by.
	 *
	 * @param toAddTo	The top level values to add to.
	 */
	private void addInlineConditionValues(@Nonnull Map<String, Object> toAddTo) {
		for (Map.Entry<String, String[]> entry : inlineConditions.entrySet()) {
			boolean value = BindUtil.evaluateCondition(bean, entry.getKey());
			String[] senses = entry.getValue();
			String condition = senses[0];
			if (condition != null) {
				toAddTo.put(BindUtil.conditionIdentifier(condition), Boolean.valueOf(value));
			}
			condition = senses[1];
			if (condition != null) {
				toAddTo.put(BindUtil.conditionIdentifier(condition), Boolean.valueOf(! value));
			}
		}
	}
	
	/**
	 * Put variant and dynamic domain values in the valueMaps variable
	 * (if not there already) for inclusion in the instance.
	 * 
	 * @param binding	The binding for the domain values lookup.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void putVariantAndDynamicDomainValuesInValueMaps(@Nonnull String binding) {
		String safeBinding = BindUtil.sanitiseBinding(binding);
		if (! valueMaps.containsKey(safeBinding)) {
            TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
            Attribute attribute = target.getAttribute();
            DomainType domainType = (attribute == null) ? null : attribute.getDomainType();

            // Keep the domain values ordered with a LinkedHashMap
            LinkedHashMap<String, String> values = new LinkedHashMap<>();

            // domainType is only set when there is an attribute
            if ((attribute != null) && DomainType.variant.equals(domainType)) {
            	DocumentImpl targetDocument = (DocumentImpl) target.getDocument();
                for (DomainValue domainValue : targetDocument.getDomainValues(customer, 
    																			domainType, 
    																			attribute, 
    																			null,
    																			true)) {
                    values.put(domainValue.getCode(), domainValue.getLocalisedDescription());
                }
                valueMaps.put(safeBinding, values);
            }
            else if ((attribute != null) && DomainType.dynamic.equals(domainType)) {
            	List<DomainValue> domainValues = null;
            	
            	int lastDotIndex = binding.lastIndexOf('.');
				if (lastDotIndex >= 0) {
					Bean owningBean = null;
					try {
						// This could be a collection!!!
						// for example in a view with <datagrid binding="collectionName"><column binding="dynamic"/></dataGrid>
						// the binding is "collectionName.dynamic".
						Object owner = BindUtil.get(bean, binding.substring(0, lastDotIndex));
						if (owner instanceof Bean b) {
							owningBean = b;
						}
					}
					catch (Exception e) {
						throw new MetaDataException("Could not get owning bean to create dynamic values", e);
					}
					if (owningBean != null) {
		            	DocumentImpl targetDocument = (DocumentImpl) target.getDocument();
						domainValues = targetDocument.getDomainValues(customer,
																		domainType,
																		attribute,
																		owningBean,
																		true);
					}
				}
				else {
					domainValues = document.getDomainValues(customer, domainType, attribute, bean, true);						
				}
                
				if (domainValues != null) {
					for (DomainValue domainValue : domainValues) {
	                    values.put(domainValue.getCode(), domainValue.getLocalisedDescription());
					}
	                valueMaps.put(safeBinding, values);
				}
            }
        }
	}
	
	@Override
	protected boolean visible(@Nonnull Invisible invisible) {
		return evaluateConditionInOppositeSense(invisible.getInvisibleCondition());
	}

	@Override
	protected boolean enabled(@Nonnull Disableable disableable) {
		return evaluateConditionInOppositeSense(disableable.getDisabledCondition());
	}
	
	private boolean evaluateConditionInOppositeSense(@Nullable String condition) {
		boolean result = true;

		if (condition != null) {
			result = ! bean.evaluateCondition(condition);
		}
		
		return result;
	}

	@Override
	public void visitView() {
		addCondition(Bean.PERSISTED_KEY); // for inplicit actions in toolbar
		addCondition(Bean.CREATED_KEY); // for create/edit view to operate
		addCondition(Bean.NOT_CREATED_KEY); // for create/edit view to operate
	}

	@Override
	public void visitTabPane(@Nonnull TabPane tabPane,
								boolean parentVisible,
								boolean parentEnabled) {
		addCondition(tabPane.getInvisibleCondition());
		addCondition(tabPane.getDisabledCondition());
		String selectedTabIndexBinding = tabPane.getSelectedTabIndexBinding();
		if (selectedTabIndexBinding != null) {
			// Mutable when it is a document attribute, which can be set: the client sends the tab the user selected, so that
			// a later response does not select the old one again. PrimeFaces likewise writes its tab
			// view's activeIndex unless the binding is read only. A binding to anything else is only read.
			boolean attribute = false;
			try {
				attribute = (BindUtil.getMetaDataForBinding(customer, module, document, selectedTabIndexBinding).getAttribute() != null);
			}
			catch (@SuppressWarnings("unused") MetaDataException e) {
				// not an attribute
			}
			// not through addBinding(), which notes the writers of other widgets
			currentBindings.putBinding(selectedTabIndexBinding, attribute, false, Sanitisation.text, false, false);
			if (attribute) {
				tabCounts.merge(selectedTabIndexBinding, Integer.valueOf(tabPane.getTabs().size()), (a, b) -> (a.intValue() >= b.intValue()) ? a : b);
			}
		}
	}

	@Override
	public void visitedTabPane(@Nonnull TabPane tabPane,
								boolean parentVisible,
								boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitTab(@Nonnull Tab tab,
							boolean parentVisible,
							boolean parentEnabled) {
		addCondition(tab.getInvisibleCondition());
		addCondition(tab.getDisabledCondition());
	}

	@Override
	public void visitedTab(@Nonnull Tab tab,
							boolean parentVisible,
							boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitVBox(@Nonnull VBox vbox,
							boolean parentVisible,
							boolean parentEnabled) {
		addCondition(vbox.getInvisibleCondition());
	}

	@Override
	public void visitHBox(@Nonnull HBox hbox,
							boolean parentVisible,
							boolean parentEnabled) {
		addCondition(hbox.getInvisibleCondition());
	}

	@Override
	public void visitForm(@Nonnull Form form,
							boolean parentVisible,
							boolean parentEnabled) {
		addCondition(form.getDisabledCondition());
		addCondition(form.getInvisibleCondition());
	}

	@Override
	public void visitedForm(@Nonnull Form form,
								boolean parentVisible,
								boolean parentEnabled) {
		// keep this in sync with the generated edit views
		if (ViewType.create.toString().equals(view.getName())) {
			createIdCounter++;
		}
		else {
			editIdCounter++;
		}
	}

	@Override
	public void visitFormColumn(@Nonnull FormColumn column,
									boolean parentVisible,
									boolean parentEnabled) {
		// not bound
	}

	@Override
	public void visitFormRow(@Nonnull FormRow row,
								boolean parentVisible,
								boolean parentEnabled) {
		// not bound
	}

	@Override
	public void visitFormItem(@Nonnull FormItem item, boolean parentVisible, boolean parentEnabled) {
		// not bound
	}

	@Override
	public void visitedFormItem(@Nonnull FormItem item,
								boolean parentVisible,
								boolean parentEnabled) {
		// not bound
	}

	@Override
	public void visitedFormRow(@Nonnull FormRow row,
								boolean parentVisible,
								boolean parentEnabled) {
		// not bound
	}

	@Override
	public void visitButton(@Nonnull Button button,
								boolean parentVisible,
								boolean parentEnabled) {
		String actionName = button.getActionName();
		Action action = view.getAction(actionName);
		if (action == null) { // a button's action is validated against the view's actions at load
			throw new MetaDataException("Button action " + actionName + " is not defined in view " + view.getName());
		}
		addCondition(action.getInvisibleCondition());
		addCondition(action.getDisabledCondition());
	}

	@Override
	public void visitZoomIn(@Nonnull ZoomIn zoomIn,
								boolean parentVisible,
								boolean parentEnabled) {
		if (parentVisible && visible(zoomIn)) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				String binding = zoomIn.getBinding();
				addBinding(binding, false, false, Sanitisation.text, true, false, false);
				// Add polymorphic data for opening the view
				addBinding(Binder.createCompoundBinding(binding, Bean.MODULE_KEY), false, false, Sanitisation.none);
				addBinding(Binder.createCompoundBinding(binding, Bean.DOCUMENT_KEY), false, false, Sanitisation.none);
			}
		}
		addCondition(zoomIn.getInvisibleCondition());
		addCondition(zoomIn.getDisabledCondition());
	}

	@Override
	public void visitGeometry(@Nonnull Geometry geometry,
								boolean parentVisible,
								boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}
		
		if (parentVisible && visible(geometry)) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				addBinding(geometry.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(geometry.getInvisibleCondition());
		addCondition(geometry.getDisabledCondition());
	}

	@Override
	public void visitedGeometry(@Nonnull Geometry geometry,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}
	
	@Override
	public void visitGeometryMap(@Nonnull GeometryMap geometry,
									boolean parentVisible,
									boolean parentEnabled) {
		if (parentVisible && visible(geometry)) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				addBinding(geometry.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(geometry.getInvisibleCondition());
		addCondition(geometry.getDisabledCondition());
	}

	@Override
	public void visitedGeometryMap(@Nonnull GeometryMap geometry,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}
	
	@Override
	public void visitMap(@Nonnull MapDisplay map,
							boolean parentVisible,
							boolean parentEnabled) {
		addCondition(map.getInvisibleCondition());
	}

	@Override
	public void visitChart(@Nonnull Chart chart,
							boolean parentVisible,
							boolean parentEnabled) {
		addCondition(chart.getInvisibleCondition());
	}

	@Override
	public void visitDialogButton(@Nonnull DialogButton button,
									boolean parentVisible,
									boolean parentEnabled) {
		addCondition(button.getInvisibleCondition());
		addCondition(button.getDisabledCondition());
	}

	@Override
	public void visitDynamicImage(@Nonnull DynamicImage image,
									boolean parentVisible,
									boolean parentEnabled) {
		if (visitingDataWidget) {
			if (processingDataWidget) {
				if (! htmlGuts.isEmpty()) {
					htmlGuts.append("&nbsp;");
				}
				// TODO - should make the URL dependent on the image format
				htmlGuts.append("<img src=\"dynamic.png?_n=").append(image.getName());
				htmlGuts.append("&_doc={bizModule}.{bizDocument}");
				
				Integer pixelWidth = image.getPixelWidth();
				Integer pixelHeight = image.getPixelHeight();
				Integer initialPixelWidth = image.getImageInitialPixelWidth();
				Integer initialPixelHeight = image.getImageInitialPixelHeight();
				if (pixelWidth != null) {
					htmlGuts.append('&').append(DynamicImageServlet.IMAGE_WIDTH_NAME).append('=').append(pixelWidth);
				}
				else {
					htmlGuts.append('&').append(DynamicImageServlet.IMAGE_WIDTH_NAME).append('=').append(initialPixelWidth);
				}
				if (pixelHeight != null) {
					htmlGuts.append('&').append(DynamicImageServlet.IMAGE_HEIGHT_NAME).append('=').append(pixelHeight);
				}
				else {
					htmlGuts.append('&').append(DynamicImageServlet.IMAGE_HEIGHT_NAME).append('=').append(initialPixelHeight);
				}
				htmlGuts.append('&').append(DynamicImageServlet.IMAGE_WIDTH_ZOOM_NAME).append("=100&");
				htmlGuts.append(DynamicImageServlet.IMAGE_HEIGHT_ZOOM_NAME).append("=100&");
	
				htmlGuts.append(AbstractWebContext.CONTEXT_NAME).append("={CONTEXT}&");
				htmlGuts.append(Bean.DOCUMENT_ID).append("={bizId}");
				appendHtmlGutsStyle(image.getPixelWidth(), image.getPixelHeight(), null, image.getInvisibleCondition());
				htmlGuts.append("/>");
			}
		}
		else {
			addCondition(image.getInvisibleCondition());
		}
	}

	@Override
	public void visitSpacer(@Nonnull Spacer spacer) {
		// nothing to do here
	}

	@Override
	public void visitStaticImage(@Nonnull StaticImage image,
									boolean parentVisible,
									boolean parentEnabled) {
		if (visitingDataWidget) {
			if (processingDataWidget) {
				if (! htmlGuts.isEmpty()) {
					htmlGuts.append("&nbsp;");
				}
				htmlGuts.append("<img src=\"resources?_n=").append(image.getRelativeFile());
				htmlGuts.append("&_doc={bizModule}.{bizDocument}&_b=null\"");
				appendHtmlGutsStyle(image.getPixelWidth(), image.getPixelHeight(), null, image.getInvisibleCondition());
				htmlGuts.append("/>");
			}
		}
		else {
			addCondition(image.getInvisibleCondition());
		}
	}


	@Override
	public void visitContentSignature(@Nonnull ContentSignature signature,
										boolean parentVisible, 
										boolean parentEnabled) {
		// TODO not implemented for SC yet - use the content-image SmartClient item
		if (parentVisible && visible(signature)) {
			if ((! forApply) || (forApply && parentEnabled)) {
				addBinding(signature.getBinding(), true, false, Sanitisation.text);
			}
		}
		addCondition(signature.getInvisibleCondition());
		addCondition(signature.getDisabledCondition());
		addBinding(Bean.MODULE_KEY, false, false, Sanitisation.text);
		addBinding(Bean.DOCUMENT_KEY, false, false, Sanitisation.text);
		addBinding(Bean.DATA_GROUP_ID, false, false, Sanitisation.text);
		addBinding(Bean.USER_ID, false, false, Sanitisation.text);
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitBlurb(@Nonnull Blurb blurb,
							boolean parentVisible,
							boolean parentEnabled) {
		if (visitingDataWidget) {
			if (processingDataWidget) {
				if (! htmlGuts.isEmpty()) {
					htmlGuts.append("&nbsp;");
				}
				htmlGuts.append("<div");
				appendHtmlGutsStyle(blurb.getPixelWidth(),
										blurb.getPixelHeight(),
										blurb.getTextAlignment(),
										blurb.getInvisibleCondition());
				htmlGuts.append('>').append(blurb.getLocalisedMarkup()).append("</div>");
			}
		}
		else {
			String markup = blurb.getLocalisedMarkup();
			if ((markup != null) && BindUtil.containsSkyveExpressions(markup)) { // has a binding expression
				if (parentVisible && visible(blurb)) {
					if ((! forApply) || 
							(forApply && parentEnabled)) {
						addAnonymousFormat(markup, ! Boolean.FALSE.equals(blurb.getEscape()), blurb.getSanitise());
					}
					else {
						// ensure the format counter is incremented to stay in sync with the generated edit view
						formatCounter++;
					}
				}
				else {
					// ensure the format counter is incremented to stay in sync with the generated edit view
					formatCounter++;
				}
			}
			addCondition(blurb.getInvisibleCondition());
		}
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitLabel(@Nonnull Label label,
							boolean parentVisible,
							boolean parentEnabled) {
		if (visitingDataWidget) {
			if (processingDataWidget) {
				if (! htmlGuts.isEmpty()) {
					htmlGuts.append("&nbsp;");
				}
				htmlGuts.append("<span");
				appendHtmlGutsStyle(label.getPixelWidth(),
										label.getPixelHeight(),
										label.getTextAlignment(),
										label.getInvisibleCondition());
				htmlGuts.append('>');
				String binding = label.getBinding();
				if (binding != null) {
					htmlGuts.append('{').append(binding).append('}');
				}
				else {
					String value = label.getLocalisedValue();
					if (value != null) {
						htmlGuts.append(value);
					}
					else {
						htmlGuts.append(label.getFor());
					}
				}
				htmlGuts.append("</span>");
			}
		}
		else {
			String value = label.getLocalisedValue();
			boolean boundValue = (value != null) && BindUtil.containsSkyveExpressions(value);
			if (boundValue) { // has a binding expression
				if (parentVisible && visible(label)) {
					if ((! forApply) || 
							(forApply && parentEnabled)) {
						addAnonymousFormat(value, ! Boolean.FALSE.equals(label.getEscape()), label.getSanitise());
					}
					else {
						// ensure the format counter is incremented to stay in sync with the generated edit view
						formatCounter++;
					}
				}
				else {
					// ensure the format counter is incremented to stay in sync with the generated edit view
					formatCounter++;
				}
			}
			else {
				if (parentVisible && visible(label)) {
					if ((! forApply) || 
							(forApply && parentEnabled)) {
						boolean escape = ! Boolean.FALSE.equals(label.getEscape());
						addBinding(label.getBinding(), false, escape, label.getSanitise(), false, false, ! escape);
					}
				}
			}
			addCondition(label.getInvisibleCondition());
		}
	}

	@Override
	public void visitLink(@Nonnull Link link,
							boolean parentVisible,
							boolean parentEnabled) {
		if (processingDataWidget) {
			if (! htmlGuts.isEmpty()) {
				htmlGuts.append("&nbsp;");
			}
		}
		
		htmlGuts.append("<a href=\"");
		hrefProcessor.process(link.getReference());
		htmlGuts.append('"');
		if (processingDataWidget) {
			appendHtmlGutsStyle(link.getPixelWidth(), null,  null, link.getInvisibleCondition());
		}
		
		ReferenceTarget target = link.getTarget();
		if (target != null) {
			ReferenceTargetType type = target.getType();
			if (ReferenceTargetType.blankFrame.equals(type)) {
				htmlGuts.append(" target=\"_blank\"");
			}
			else if (ReferenceTargetType.namedFame.equals(type)) {
				htmlGuts.append(" target=\"").append(target.getName()).append('"');
			}
		}
			
		String value = link.getLocalisedValue();
		if (value != null) {
			htmlGuts.append('>');
			htmlGuts.append(Boolean.FALSE.equals(link.getEscapeValue()) ? value : OWASP.escapeHtml(value));
			htmlGuts.append("</a>");
		}
		else {
			htmlGuts.append("/>");
		}
		
		if (! visitingDataWidget) {
			addAnonymousFormat(htmlGuts.toString(), false, Sanitisation.none);
			htmlGuts.setLength(0);
			
			addCondition(link.getInvisibleCondition());
		}
	}
	
	private void appendHtmlGutsStyle(@Nullable Integer pixelWidth,
										@Nullable Integer pixelHeight,
										@Nullable HorizontalAlignment textAlignment,
										@Nullable String invisibleCondition) {
		if ((pixelWidth != null) || (pixelHeight != null) || (invisibleCondition != null)) {
			htmlGuts.append(" style=\"");
			if (pixelWidth != null) {
				htmlGuts.append("width:").append(pixelWidth).append("px;");
			}
			if (pixelHeight != null) {
				htmlGuts.append("height:").append(pixelHeight).append("px;");
			}
			if (textAlignment != null) {
				htmlGuts.append("text-align:").append(textAlignment.toTextAlignmentString()).append(';');
			}
			if (invisibleCondition != null) {
				if ("true".equals(invisibleCondition)) {
					htmlGuts.append("display:none;");
				}
				else if (! "false".equals(invisibleCondition)) {
					// NB - resolved for each row in addBindingsAndFormatValues()
					htmlGuts.append(ROW_CONDITION_DELIMITER).append(invisibleCondition).append(ROW_CONDITION_DELIMITER);
				}
			}
			htmlGuts.append('"');
		}
	}

	/**
	 * Replaces each invisible condition that {@link #appendHtmlGutsStyle} embedded in data widget
	 * markup with {@code display:none;} when the condition is true for the row, or nothing when it is not.
	 *
	 * <p>The condition is evaluated rather than formatted as a message expression,
	 * because a formatted boolean is its display value, not a style.
	 *
	 * @param format	The row markup, before its message expressions are formatted.
	 * @param row	The bean of the row the markup is for.
	 * @return	The markup with its invisible conditions resolved.
	 * @throws MetaDataException	When a condition does not exist or cannot be evaluated for the row.
	 */
	private static @Nonnull String resolveRowInvisibleConditions(@Nonnull String format, @Nonnull Bean row) {
		int start = format.indexOf(ROW_CONDITION_DELIMITER);
		if (start < 0) {
			return format;
		}

		StringBuilder result = new StringBuilder(format.length());
		int copied = 0;
		while (start >= 0) {
			int end = format.indexOf(ROW_CONDITION_DELIMITER, start + 1);
			result.append(format, copied, start);
			if (row.evaluateCondition(format.substring(start + 1, end))) {
				result.append("display:none;");
			}
			copied = end + 1;
			start = format.indexOf(ROW_CONDITION_DELIMITER, copied);
		}
		return result.append(format, copied, format.length()).toString();
	}

	/**
	 * Registers SmartClient bindings and conditions referenced by a managed-content
	 * upload widget.
	 *
	 * <p>For {@code display="auto"}, this also registers the content binding for
	 * media-kind companion enrichment when the current render/apply state allows
	 * the widget binding to participate in the payload.
	 *
	 * @param content the content upload being visited; must not be {@code null}
	 * @param parentVisible whether ancestor metadata is visible
	 * @param parentEnabled whether ancestor metadata is enabled
	 */
	@Override
	public void visitContent(@Nonnull ContentUpload content,
								boolean parentVisible,
								boolean parentEnabled) {
		if (parentVisible && visible(content) && 
				((! forApply) || 
					(forApply && parentEnabled && (! Boolean.FALSE.equals(content.getEditable()))))) {
				addBinding(content.getBinding(), true, false, Sanitisation.text);
				if (ContentDisplay.auto.equals(content.getResolvedDisplay())) {
					currentBindings.putAutoContentBinding(content.getBinding());
				}
			}
		
		addCondition(content.getInvisibleCondition());
		addCondition(content.getDisabledCondition());
		addBinding(Bean.MODULE_KEY, false, false, Sanitisation.text);
		addBinding(Bean.DOCUMENT_KEY, false, false, Sanitisation.text);
		addBinding(Bean.DATA_GROUP_ID, false, false, Sanitisation.text);
		addBinding(Bean.USER_ID, false, false, Sanitisation.text);
	}


	@Override
	public void visitParameter(@Nonnull Parameter parameter,
								boolean parentVisible,
								boolean parentEnabled) {
		if (parentVisible) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				addBinding(parameter.getValueBinding(), false, true, Sanitisation.none);
			}
		}
	}

	@Override
	public void visitFilterParameter(@Nonnull FilterParameter parameter,
										boolean parentVisible,
										boolean parentEnabled) {
		if (parentVisible) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				addBinding(parameter.getValueBinding(), false, true, Sanitisation.none);
			}
		}
	}

	@Override
	public void visitProgressBar(@Nonnull ProgressBar progressBar,
									boolean parentVisible,
									boolean parentEnabled) {
		if (parentVisible && visible(progressBar)) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				// escaped as the value is displayed as HTML
				addBinding(progressBar.getBinding(), false, true, Sanitisation.none);
			}
		}
		addCondition(progressBar.getInvisibleCondition());
	}

	@Override
	public void visitListGrid(@Nonnull ListGrid grid,
								boolean parentVisible,
								boolean parentEnabled) {
		addCondition(grid.getDisabledCondition());
		addCondition(grid.getInvisibleCondition());
		if (parentVisible && visible(grid)) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				addCondition(grid.getDisableAddCondition());
				addCondition(grid.getDisableEditCondition());
				addCondition(grid.getDisableZoomCondition());
				addCondition(grid.getDisableRemoveCondition());
				addCondition(grid.getPostRefreshCondition());
				addBinding(grid.getSelectedIdBinding(), true, false, Sanitisation.text);
			}
		}
	}

	@Override
	public void visitListRepeater(@Nonnull ListRepeater repeater,
									boolean parentVisible,
									boolean parentEnabled) {
		addCondition(repeater.getInvisibleCondition());
		if (parentVisible && visible(repeater)) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				addCondition(repeater.getPostRefreshCondition());
			}
		}
	}

	@Override
	public void visitTreeGrid(@Nonnull TreeGrid grid,
								boolean parentVisible,
								boolean parentEnabled) {
		addCondition(grid.getDisabledCondition());
		addCondition(grid.getInvisibleCondition());
		if (parentVisible && visible(grid)) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				addCondition(grid.getDisableAddCondition());
				addCondition(grid.getDisableEditCondition());
				addCondition(grid.getDisableZoomCondition());
				addCondition(grid.getDisableRemoveCondition());
				addCondition(grid.getPostRefreshCondition());
				addBinding(grid.getSelectedIdBinding(), true, false, Sanitisation.text);
				addBinding(grid.getRootIdBinding(), false, false, Sanitisation.text);
			}
		}
	}

	private boolean visitingDataWidget = false;
	private boolean processingDataWidget = false;
	private Document dataWidgetDocument = null; // the row document of the data widget being processed
	private boolean visitedDataWidgetHasEditableColumns = false;

	@Override
	public void visitDataGrid(@Nonnull DataGrid grid,
								boolean parentVisible,
								boolean parentEnabled) {
		// The grid columns are editable if the grid is editable, and either the edit function is enabled or 
		// the add function is enabled for an inline grid
		// NB The zoom operation can be disabled and not affect whether the columns are editable because 
		// the changed values are posted in the zoomed-in page, not from the grid.
		boolean dataWidgetHasEditableColumns = (! Boolean.FALSE.equals(grid.getEditable())) &&
												(evaluateConditionInOppositeSense(grid.getDisableEditCondition()) ||
													(Boolean.TRUE.equals(grid.getInline()) && 
														evaluateConditionInOppositeSense(grid.getDisableAddCondition())));

		visitDataWidget(grid, 
							parentVisible,
							parentEnabled,
							enabled(grid),
							dataWidgetHasEditableColumns,
							grid.getDisableAddCondition(),
							grid.getDisableZoomCondition(),
							grid.getDisableEditCondition(),
							grid.getDisableRemoveCondition(),
							grid.getSelectedIdBinding());
		addCondition(grid.getDisabledCondition());
	}
	
	@Override
	public void visitDataRepeater(@Nonnull DataRepeater repeater,
									boolean parentVisible,
									boolean parentEnabled) {
		visitDataWidget(repeater, parentVisible, parentEnabled, true, true, null, null, null, null, null);
	}
	
	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
	private void visitDataWidget(@Nonnull AbstractDataWidget widget,
									boolean parentVisible,
									boolean parentEnabled,
									boolean enabled,
									boolean dataWidgetHasEditableColumns,
									@Nullable String disableAddCondition,
									@Nullable String disableZoomCondition,
									@Nullable String disableEditCondition,
									@Nullable String disableRemoveCondition,
									@Nullable String selectedIdBinding) {	
		visitingDataWidget = true;
		htmlGuts.setLength(0);

		addCondition(widget.getInvisibleCondition());

		// NB Allow bindings in a grid with getEditable() false through as there could be 
		// links with actions that mutate the grid data client-side ie remove implicit action
		if (parentVisible && visible(widget)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled)) {
				processingDataWidget = true;
				visitedDataWidgetHasEditableColumns = dataWidgetHasEditableColumns;
				
				addCondition(disableAddCondition);
				addCondition(disableZoomCondition);
				addCondition(disableEditCondition);
				addCondition(disableRemoveCondition);
				addBinding(selectedIdBinding, true, false, Sanitisation.text, false, true, false);
				
				String gridBinding = widget.getBinding();
				if (gridBinding == null) { // a data grid/repeater binding is required
					throw new MetaDataException("A data grid/repeater in view " + view.getName() + " has no binding");
				}
			    TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, gridBinding);
			    Relation targetRelation = (Relation) target.getAttribute();
			    if (targetRelation == null) { // should never happen
			    	throw new MetaDataException("No target relation for data grid/repeater binding " + gridBinding);
			    }
			    Document relatedDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), targetRelation);
		        currentBindings = currentBindings.putOrGetChild(gridBinding, relatedDocument);
		        dataWidgetDocument = relatedDocument;

		        // Add these for polymorphic zooming on data grids
		        addBinding(Bean.MODULE_KEY, false, false, Sanitisation.text);
		        addBinding(Bean.DOCUMENT_KEY, false, false, Sanitisation.text);
		        
		        if (targetRelation instanceof Collection collection) {
			        // Only child collections have the bizOrdinal property exposed
			        if (Boolean.TRUE.equals(collection.getOrdered()) && CollectionType.child.equals(collection.getType())) {
						addBinding(Bean.ORDINAL_NAME, true, false, Sanitisation.text);
					}
		        }
		        
				// Cater for the case where this is a grid with a lookup description representing the entire row
				List<? extends TabularColumn> gridColumns = widget.getColumns();
				if (gridColumns.size() == 1) {
					TabularColumn gridColumn = gridColumns.get(0);
					if (gridColumn instanceof DataGridBoundColumn boundGridColumn) {
						if (boundGridColumn.getBinding() == null) {
							addBinding(Bean.DOCUMENT_ID, true, false, Sanitisation.text);
							WidgetReference ref = boundGridColumn.getInputWidget();
							if (ref != null) {
								InputWidget inputWidget = ref.getWidget();
								if (inputWidget instanceof LookupDescription lookup) {
									addBinding(lookup.getDescriptionBinding(), false, false, Sanitisation.relaxed);
								}
							}
						}
					}
				}
			}
			else {
				// grid is disabled
				visitedDataWidgetHasEditableColumns = false;
			}
		}
		else {
			// grid is invisible
			visitedDataWidgetHasEditableColumns = false;
		}
	}
	
	@Override
	public void visitedListGrid(@Nonnull ListGrid grid,
									boolean parentVisible,
									boolean parentEnabled) {
		incrementCounter();
	}

	@Override
	public void visitedListRepeater(@Nonnull ListRepeater repeater,
										boolean parentVisible,
										boolean parentEnabled) {
		incrementCounter();
	}

	@Override
	public void visitedTreeGrid(@Nonnull TreeGrid grid,
									boolean parentVisible,
									boolean parentEnabled) {
		incrementCounter();
	}

	@Override
	public void visitedDataGrid(@Nonnull DataGrid grid,
									boolean parentVisible,
									boolean parentEnabled) {
		incrementCounter();
		visitedDataWidget();
	}

	@Override
	public void visitedDataRepeater(@Nonnull DataRepeater repeater,
										boolean parentVisible,
										boolean parentEnabled) {
		incrementCounter();
		visitedDataWidget();
	}

	// keep this in sync with the generated edit views
	private void incrementCounter() {
		if (ViewType.create.toString().equals(view.getName())) {
			createIdCounter++;
		}
		else {
			editIdCounter++;
		}
	}
	
	private void visitedDataWidget() {
		if (processingDataWidget) {
		    currentBindings = currentBindings.getParent();
		}
		processingDataWidget = false;
		visitingDataWidget = false;
		dataWidgetDocument = null;
		htmlGuts.setLength(0);
	}
	
	@Override
	public void visitDataGridBoundColumn(@Nonnull DataGridBoundColumn column,
											boolean parentVisible,
											boolean parentEnabled) {
		if (parentVisible) {
			if ((! forApply) || 
					(forApply && 
						parentEnabled && 
						visitedDataWidgetHasEditableColumns && 
						(! Boolean.FALSE.equals(column.getEditable())))) {
				// Note that HTML escaping is taken care by SC client-side for data grid columns
				String binding = column.getBinding();
				String formatter = null;
				FormatterName formatterName = column.getFormatterName();
				if (formatterName != null) {
					formatter = formatterName.name();
				}
				else {
					formatter = column.getCustomFormatterName();
				}
				Sanitisation sanitise = column.getSanitise();
				// the client escapes the column unless it is escape="false", when it shows the value as markup
				boolean markup = Boolean.FALSE.equals(column.getEscape());
				if (formatter != null) {
					StringBuilder expression = new StringBuilder(64).append('{').append(binding).append('|').append(formatter).append('}');
					addNamedFormat("_display_" + BindUtil.sanitiseBinding(binding), expression.toString(), false, sanitise, markup);
				}
				addBinding(binding, true, false, sanitise, false, false, markup);
			}
		}
	}

	@Override
	public void visitedDataGridBoundColumn(@Nonnull DataGridBoundColumn column,
											boolean parentVisible,
											boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitDataGridContainerColumn(@Nonnull DataGridContainerColumn column,
												boolean parentVisible,
												boolean parentEnabled) {
		htmlGuts.setLength(0);
	}

	@Override
	public void visitedDataGridContainerColumn(@Nonnull DataGridContainerColumn column,
												boolean parentVisible,
												boolean parentEnabled) {
		addAnonymousFormat(UtilImpl.processStringValue(htmlGuts.toString()), false, Sanitisation.none);
	}

	@Override
	public void visitCheckBox(@Nonnull CheckBox checkBox,
								boolean parentVisible,
								boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(checkBox)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(checkBox))) {
				addBinding(checkBox.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(checkBox.getDisabledCondition());
		addCondition(checkBox.getInvisibleCondition());
	}

	@Override
	public void visitedCheckBox(@Nonnull CheckBox checkBox,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitCheckMembership(@Nonnull CheckMembership membership,
										boolean parentVisible,
										boolean parentEnabled) {
		addCondition(membership.getDisabledCondition());
		addCondition(membership.getInvisibleCondition());

		if (parentVisible && visible(membership)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(membership))) {
				String binding = membership.getBinding();
				if (binding != null) {
				    TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
				    Reference reference = (Reference) target.getAttribute();
				    if (reference == null) { // should never happen
				    	throw new MetaDataException("No target reference for checkMembership binding " + binding);
				    }
				    Document referenceDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), reference);
				    currentBindings = currentBindings.putOrGetChild(binding, referenceDocument);
				}
	
				addBinding(Bean.DOCUMENT_ID, true, false, Sanitisation.text);
				addBinding(Bean.BIZ_KEY, false, false, Sanitisation.relaxed);

				if (binding != null) {
					currentBindings = currentBindings.getParent();
				}
			}
		}
	}

	@Override
	public void visitedCheckMembership(@Nonnull CheckMembership membership,
										boolean parentVisible,
										boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitColourPicker(@Nonnull ColourPicker colour,
									boolean parentVisible,
									boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(colour)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(colour))) {
				addBinding(colour.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(colour.getDisabledCondition());
		addCondition(colour.getInvisibleCondition());
	}

	@Override
	public void visitedColourPicker(@Nonnull ColourPicker colour,
										boolean parentVisible,
										boolean parentEnabled) {
		// do nothing
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitCombo(@Nonnull Combo combo,
							boolean parentVisible,
							boolean parentEnabled) {
		if (visitingDataWidget) {
			if (processingDataWidget) {
				if (parentVisible) {
					if ((! forApply) || 
						(forApply && parentEnabled)) {
						    StringBuilder fullBinding = new StringBuilder(64);
						    fullBinding.append(currentBindings.getBindingPrefix()).append('.').append(combo.getBinding());
						    putVariantAndDynamicDomainValuesInValueMaps(fullBinding.toString());
					}
				}
			}
			return;
		}

		if (parentVisible && visible(combo)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(combo))) {
				String binding = combo.getBinding();
				addBinding(binding, true, false, Sanitisation.relaxed);
				
				// As for addBinding(), there is nothing to add without a binding
				if (binding != null) {
					putVariantAndDynamicDomainValuesInValueMaps(binding);
				}
			}
		}
		addCondition(combo.getDisabledCondition());
		addCondition(combo.getInvisibleCondition());
	}

	@Override
	public void visitedCombo(@Nonnull Combo combo,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitRichText(@Nonnull RichText text,
							boolean parentVisible,
							boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(text)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(text))) {
				addBinding(text.getBinding(), true, false, text.getSanitise(), false, false, true);
			}
		}
		addCondition(text.getDisabledCondition());
		addCondition(text.getInvisibleCondition());
	}

	@Override
	public void visitedRichText(@Nonnull RichText richText,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitHTML(@Nonnull HTML html,
							boolean parentVisible,
							boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}
		if (parentVisible && visible(html)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(html))) {
				addBinding(html.getBinding(), true, false, html.getSanitise(), false, false, true);
			}
		}
		addCondition(html.getDisabledCondition());
		addCondition(html.getInvisibleCondition());
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitListMembership(@Nonnull ListMembership membership,
										boolean parentVisible,
										boolean parentEnabled) {
		addCondition(membership.getDisabledCondition());
		addCondition(membership.getInvisibleCondition());

		if (parentVisible && visible(membership)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(membership))) {
				String binding = membership.getBinding();
				if (binding != null) {
				    TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
				    Relation relation = (Relation) target.getAttribute();
				    if (relation == null) { // should never happen
				    	throw new MetaDataException("No target relation for listMembership binding " + binding);
				    }
				    Document referenceDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), relation);
				    currentBindings = currentBindings.putOrGetChild(binding, referenceDocument);
				}
	
				addBinding(Bean.DOCUMENT_ID, true, false, Sanitisation.text);
				addBinding(Bean.BIZ_KEY, false, false, Sanitisation.relaxed);

				if (binding != null) {
					putVariantAndDynamicDomainValuesInValueMaps(binding);
					currentBindings = currentBindings.getParent();
				}
			}
		}
	}

	@Override
	public void visitedListMembership(@Nonnull ListMembership membership,
										boolean parentVisible,
										boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitComparison(@Nonnull Comparison comparison,
									boolean parentVisible,
									boolean parentEnabled) {
		addCondition(comparison.getDisabledCondition());
		addCondition(comparison.getInvisibleCondition());

		if (parentVisible && visible(comparison)) {
			String referenceName = comparison.getBinding();
			if (referenceName == null) { // a comparison binding is required
				throw new MetaDataException("A comparison in view " + view.getName() + " has no binding");
			}
			Reference reference = document.getNullSafeReferenceByName(referenceName);
			Document referenceDocument = module.getDocument(customer, reference.getDocumentName());

			try {
				String modelName = comparison.getModelName();
				if (modelName == null) { // a comparison model name is required
					throw new MetaDataException("The comparison [" + referenceName + "] has no model name");
				}
				RequestKey key = RequestKey.model(document, modelName);
				ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
				ComparisonModel<Bean, Bean> model = repository.getComparisonModel(customer, document, modelName, true);
				if (model == null) {
					throw new MetaDataException("Could not resolve comparison model [" + modelName + "]");
				}
				model.setBean(bean);
				ComparisonComposite root = model.getComparisonComposite((Bean) BindUtil.get(bean, referenceName));
				if (root == null) {
					throw new MetaDataException("Comparison model [" + modelName + "] produced no comparison");
				}
				if (! forApply) {
					comparisons.put(referenceName, 
										new ComparisonJSONManipulator(user, customer, root).toJSONStructure());
				}
				else if (forApply && 
							(! Boolean.FALSE.equals(comparison.getEditable())) && 
							parentEnabled && 
							enabled(comparison)) {
			        currentBindings = currentBindings.putOrGetChild(referenceName, referenceDocument);
			        addComparisonBindingsForApply(root, referenceDocument);
			        currentBindings = currentBindings.getParent();
				}
				Monitoring.measure(key);
			}
			catch (Exception e) {
				throw new MetaDataException("Could not populate the comparison editor [" + referenceName + ']', e);
			}
		}
	}
	
	/**
	 * Adds the bindings of a comparison node, and of its children, to the bindings to apply, each child of the document that
	 * its relation names in the module of the document that declares it.
	 *
	 * @param node	The comparison node.
	 * @param nodeDocument	The document of the node.
	 * @throws MetaDataException	if a child has no reference name, or its binding resolves to no attribute.
	 */
	private void addComparisonBindingsForApply(@Nonnull ComparisonComposite node, @Nonnull Document nodeDocument) {
        String nodeReferenceName = node.getReferenceName();
        if (nodeReferenceName != null) {
            currentBindings = currentBindings.putOrGetChild(nodeReferenceName, nodeDocument);
        }

        for (ComparisonProperty property : node.getProperties()) {
        	// A property without a name is not a real property, so there is nothing to bind (see ComparisonJSONManipulator)
        	String propertyName = property.getName();
        	if (propertyName != null) {
        		currentBindings.putBinding(propertyName, true, true, Sanitisation.none, false, false);
        	}
        }
        
        for (ComparisonComposite child : node.getChildren()) {
        	String childReferenceName = child.getReferenceName();
        	if (childReferenceName == null) { // a child is always reached through a relation
        		throw new MetaDataException("A comparison child of document " + nodeDocument.getName() + " has no reference name");
        	}
        	TargetMetaData target = Binder.getMetaDataForBinding(customer, module, nodeDocument, childReferenceName);
        	Relation childRelation = (Relation) target.getAttribute();
		    if (childRelation == null) { // should never happen
		    	throw new MetaDataException("No target relation for comparison binding " + childReferenceName);
		    }
            Document childDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), childRelation);
            addComparisonBindingsForApply(child, childDocument);
        }
        
        if (nodeReferenceName != null) {
            currentBindings = currentBindings.getParent();
        }
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitLookupDescription(@Nonnull LookupDescription lookup,
										boolean parentVisible,
										boolean parentEnabled) {
		if (visitingDataWidget) {
			if (processingDataWidget) {
				// Can be no lookup binding if the lookup is in a data grid and represents the entire data grid row
				String lookupBinding = lookup.getBinding();
				if ((! forApply) && (lookupBinding != null)) {
					StringBuilder bindingBuilder = new StringBuilder(64);
					bindingBuilder.append(lookupBinding).append('.').append(lookup.getDescriptionBinding());
					addBinding(bindingBuilder.toString(), true, false, Sanitisation.relaxed);
				}
			}
			return;
		}

		if (parentVisible && visible(lookup)) {
			if ((! forApply) || 
					// Although LookupDescription implements Editable,
					// editable here means there is no split button displayed;
					// the combo still auto-completes and so the data still needs to be applied.
					(forApply && parentEnabled && enabled(lookup))) {
				// LookupDescription binding can be null when the lookup is in a 
				// data grid and the lookup selects the entire row
				String binding = lookup.getBinding();
				if (binding == null) { 
					addBinding(lookup.getDescriptionBinding(), false, false, Sanitisation.relaxed);
				}
				else { // not in a data grid
					addBinding(binding, true, false, Sanitisation.relaxed);
					
					// only include the description binding if we are fetching
					if (! forApply) {
						StringBuilder bindingBuilder = new StringBuilder(64);
						bindingBuilder.append(binding).append('.').append(lookup.getDescriptionBinding());
						addBinding(bindingBuilder.toString(), false, false, Sanitisation.relaxed);
					}
				}
			}
		}
		
		addCondition(lookup.getDisabledCondition());
		addCondition(lookup.getInvisibleCondition());
		addCondition(lookup.getDisablePickCondition());
		addCondition(lookup.getDisableEditCondition());
		addCondition(lookup.getDisableAddCondition());
		addCondition(lookup.getDisableClearCondition());
	}
	
	@Override
	public void visitedLookupDescription(@Nonnull LookupDescription lookup,
											boolean parentVisible,
											boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitPassword(@Nonnull Password password, 
								boolean parentVisible,
								boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(password)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(password))) {
				addBinding(password.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(password.getDisabledCondition());
		addCondition(password.getInvisibleCondition());
	}

	@Override
	public void visitedPassword(@Nonnull Password password,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitRadio(@Nonnull Radio radio,
							boolean parentVisible,
							boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}
		if (parentVisible && visible(radio)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(radio))) {
				addBinding(radio.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(radio.getDisabledCondition());
		addCondition(radio.getInvisibleCondition());
	}

	@Override
	public void visitedRadio(@Nonnull Radio radio,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitSlider(@Nonnull Slider slider, 
								boolean parentVisible,
								boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(slider)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(slider))) {
				addBinding(slider.getBinding(), true, false, Sanitisation.text);
			}
		}
		addCondition(slider.getDisabledCondition());
		addCondition(slider.getInvisibleCondition());
	}

	@Override
	public void visitedSlider(@Nonnull Slider slider,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitSpinner(@Nonnull Spinner spinner,
								boolean parentVisible,
								boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(spinner)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(spinner))) {
				addBinding(spinner.getBinding(), true, false, Sanitisation.text);
			}
		}
		addCondition(spinner.getDisabledCondition());
		addCondition(spinner.getInvisibleCondition());
	}

	@Override
	public void visitedSpinner(@Nonnull Spinner spinner,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitTextArea(@Nonnull TextArea text,
								boolean parentVisible,
								boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(text)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(text) && (! Boolean.FALSE.equals(text.getEditable())))) {
				addBinding(text.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(text.getDisabledCondition());
		addCondition(text.getInvisibleCondition());
	}

	@Override
	public void visitedTextArea(@Nonnull TextArea text,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitTextField(@Nonnull TextField text,
								boolean parentVisible,
								boolean parentEnabled) {
		if (visitingDataWidget) {
			return;
		}

		if (parentVisible && visible(text)) {
			if ((! forApply) || 
					(forApply && parentEnabled && enabled(text) && (! Boolean.FALSE.equals(text.getEditable())))) {
				addBinding(text.getBinding(), true, false, Sanitisation.none);
			}
		}
		addCondition(text.getDisabledCondition());
		addCondition(text.getInvisibleCondition());
	}

	@Override
	public void visitedTextField(@Nonnull TextField text,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitInject(@Nonnull Inject inject, boolean parentVisible, boolean parentEnabled) {
		if (parentVisible) {
			if ((! forApply) || 
					(forApply && parentEnabled)) {
				for (InjectBinding binding : inject.getBindings()) {
					addBinding(binding.getBinding(), Boolean.FALSE.equals(binding.getReadOnly()), false, Sanitisation.none);
				}
			}
		}
	}

	@Override
	public void visitedView() {
		// do nothing
	}

	@Override
	public void visitedVBox(@Nonnull VBox vbox,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitedHBox(@Nonnull HBox hbox,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	private void visitActionInternal(@Nonnull Action action) {
		addCondition(action.getDisabledCondition());
		addCondition(action.getInvisibleCondition());
	}
	
	@Override
	public void visitCustomAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitAddAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitRemoveAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitZoomOutAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitNavigateAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitOKAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitSaveAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitCancelAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitDeleteAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitReportAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitBizExportAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitBizImportAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitDownloadAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitUploadAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitNewAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitEditAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitPrintAction(@Nonnull ActionImpl action) {
		visitActionInternal(action);
	}

	@Override
	public void visitOnChangedEventHandler(@Nonnull Changeable changeable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnChangedEventHandler(@Nonnull Changeable changeable,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnFocusEventHandler(@Nonnull Focusable blurable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnFocusEventHandler(@Nonnull Focusable blurable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnBlurEventHandler(@Nonnull Focusable blurable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnBlurEventHandler(@Nonnull Focusable blurable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnAddedEventHandler(@Nonnull Addable addable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnAddedEventHandler(@Nonnull Addable addable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnEditedEventHandler(@Nonnull Editable editable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnEditedEventHandler(@Nonnull Editable editable,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnRemovedEventHandler(@Nonnull Removable removable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnRemovedEventHandler(@Nonnull Removable removable,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnSelectedEventHandler(@Nonnull Selectable editable,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnSelectedEventHandler(@Nonnull Selectable editable,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnPickedEventHandler(@Nonnull LookupDescription lookup,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnPickedEventHandler(@Nonnull LookupDescription lookup,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnClearedEventHandler(@Nonnull LookupDescription lookup,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedOnClearedEventHandler(@Nonnull LookupDescription lookup,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitRerenderEventAction(@Nonnull RerenderEventAction rerender,
											@Nonnull EventSource source,
											boolean parentVisible,
											boolean parentEnabled) {
		// no properties here
	}

	@Override
	public void visitServerSideActionEventAction(@Nonnull ServerSideActionEventAction server,
													boolean parentVisible,
													boolean parentEnabled) {
		// no properties here
	}

	@Override
	public void visitSetDisabledEventAction(@Nonnull SetDisabledEventAction setDisabled,
												boolean parentVisible,
												boolean parentEnabled) {
		addCondition(setDisabled.getDisabledCondition());
		// we add this binding as the widget could be enabled client-side and we'd need to let the value through
		// NB escape and sanitisation already set from visiting the widget
		addBinding(setDisabled.getBinding(), true, false, Sanitisation.none);
	}

	@Override
	public void visitToggleDisabledEventAction(@Nonnull ToggleDisabledEventAction toggleDisabled,
												boolean parentVisible,
												boolean parentEnabled) {
		// we add this binding as the widget could be enabled client-side and we'd need to let the value through
		// NB escape and sanitisation already set from visiting the widget
		addBinding(toggleDisabled.getBinding(), true, false, Sanitisation.none);
	}

	@Override
	public void visitToggleVisibilityEventAction(@Nonnull ToggleVisibilityEventAction toggleVisibility,
													boolean parentVisible,
													boolean parentEnabled) {
		// we add this binding as the widget could be visible client-side and we'd need to let the value through
		// NB escape and sanitisation already set from visiting the widget
		addBinding(toggleVisibility.getBinding(), true, false, Sanitisation.none);
	}


	@Override
	public void visitSetInvisibleEventAction(@Nonnull SetInvisibleEventAction setInvisible,
												boolean parentVisible,
												boolean parentEnabled) {
		addCondition(setInvisible.getInvisibleCondition());
		// we add this binding as the widget could be visible client-side and we'd need to let the value through
		// NB escape and sanitisation already set from visiting the widget
		addBinding(setInvisible.getBinding(), true, false, Sanitisation.none);
	}

	@Override
	public void visitSidebar(@Nonnull Sidebar sidebar, boolean parentVisible, boolean parentEnabled) {
		addCondition(sidebar.getInvisibleCondition());
	}

	@Override
	public void visitedSidebar(@Nonnull Sidebar sidebar, boolean parentVisible, boolean parentEnabled) {
		// do nothing
	}
}
