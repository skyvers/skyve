package org.skyve.impl.generate;

import java.io.File;
import java.io.IOException;
import java.io.PrintWriter;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.InverseOne;
import org.skyve.impl.metadata.model.document.field.Content;
import org.skyve.impl.metadata.model.document.field.Geometry;
import org.skyve.impl.metadata.repository.LocalDesignRepository;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.metadata.repository.view.Actions;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.WidgetReference;
import org.skyve.impl.metadata.view.container.Tab;
import org.skyve.impl.metadata.view.container.TabPane;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormColumn;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormLabelLayout;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.metadata.view.widget.bound.input.DefaultWidget;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractDataWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SerializableMetaData;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Inverse;
import org.skyve.metadata.model.document.Inverse.InverseCardinality;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Generates server-side view helper classes from view metadata descriptors.
 *
 * <p>Traverses view definitions and emits strongly typed references for
 * generated code consumers.
 */
@SuppressWarnings("java:S1192") // Repeated literals are deliberate fragments of generated view-source output.
public class ViewGenerator {

    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(ViewGenerator.class);

// Revert the responsive gutter centred layout
//	private static final Integer ONE = Integer.valueOf(1);
//	private static final Integer TWO = Integer.valueOf(2);
//	private static final Integer THREE = Integer.valueOf(3);
	private static final Integer FOUR = Integer.valueOf(4);
//	private static final Integer SIX = Integer.valueOf(6);
//	private static final Integer EIGHT = Integer.valueOf(8);
	private static final Integer TWELVE = Integer.valueOf(12);
	private static final Integer SIXTY = Integer.valueOf(60);
	
	private ProvidedRepository repository;
	
	public ViewGenerator(@Nonnull ProvidedRepository repository) {
		this.repository = repository;
	}

	public @Nonnull ViewImpl generate(@Nonnull Customer customer, @Nonnull Document document, @Nonnull String viewName) {
		ViewImpl result = null;

		Module module = customer.getModule(document.getOwningModuleName());

		if (ViewType.list.toString().equals(viewName)) {
			QueryDefinition defaultQuery = module.getDocumentDefaultQuery(customer, document.getName());
			result = generateListView(customer, document, defaultQuery, null);
		}
		else if (ViewType.edit.toString().equals(viewName)) {
			// NB Default to side layout
			result = generateEditView(customer, module, document, module.getFormLabelLayout() != FormLabelLayout.top);
		}
		else {
			throw new IllegalArgumentException("ViewGenerator : Cannot generate a view of type " + viewName);
		}

		return result;
	}

	@SuppressWarnings("unused")
	public static @Nonnull ViewImpl generateListView(@Nullable Customer customer, @Nonnull Document document, @Nullable QueryDefinition query, @Nullable String description) {
		ViewImpl result = new ViewImpl();
		result.setName(ViewType.list.toString());
		StringBuilder title = new StringBuilder(64);
		String finalDescription = description;
		if (finalDescription == null) {
			finalDescription = document.getLocalisedDescription();
		}
		if (finalDescription == null) {
			finalDescription = document.getLocalisedPluralAlias();
		}
		title.append(finalDescription);
		result.setTitle(title.toString());

		ActionImpl action = new ActionImpl();
		action.setImplicitName(ImplicitActionName.DEFAULTS);
		result.putAction(action);

		return result;
	}

	private static class Detail {
		String title;
		SerializableMetaData widget;
	}
	
	@SuppressWarnings("java:S3776") // Complexity OK
	private @Nonnull ViewImpl generateEditView(@Nonnull Customer customer, @Nonnull Module module, @Nonnull Document document, boolean formLabelSideLayout) {
		ViewImpl result = new ViewImpl();
		result.setName(ViewType.edit.toString());

		result.setTitle(document.getLocalisedSingularAlias());

		ActionImpl action = new ActionImpl();
		action.setImplicitName(ImplicitActionName.DEFAULTS);
		result.putAction(action);

		// Add any actions that have privileges
		for (String actionName : ((DocumentImpl) document).getDefinedActionNames()) {
			action = new ActionImpl();
			try {
				repository.getServerSideAction(customer, document, actionName, false);
			}
			catch (@SuppressWarnings("unused") Exception e) {
				try {
					repository.getMetaDataAction(customer, document, actionName);
				}
				catch (@SuppressWarnings("unused") Exception e1) {
					try {
						repository.getUploadAction(customer, document, actionName, false);
						action.setImplicitName(ImplicitActionName.Upload);
					}
					catch (@SuppressWarnings("unused") Exception e2) {
						try {
							repository.getDownloadAction(customer, document, actionName, false);
							action.setImplicitName(ImplicitActionName.Download);
						}
						catch (@SuppressWarnings("unused") Exception e3) {
							try {
								repository.getBizExportAction(customer, document, actionName, false);
								action.setImplicitName(ImplicitActionName.BizExport);
							}
							catch (@SuppressWarnings("unused") Exception e4) {
								try {
									repository.getBizImportAction(customer, document, actionName, false);
									action.setImplicitName(ImplicitActionName.BizImport);
								}
								catch (@SuppressWarnings("unused") Exception e5) {
									throw new MetaDataException(actionName + " cannot be found");
								}
							}
						}
					}
				}
			}

			action.setResourceName(actionName);
			action.setDisplayName(actionName);
			result.putAction(action);
		}

		// <hbox shrinkWrap="height">
// Revert the responsive gutter centred layout
//		HBox hbox = new HBox();
//		hbox.setShrinkWrap(ShrinkWrap.height);
//		List<MetaData> hboxGuts = hbox.getContained();
//		hboxGuts.add(responsiveGutter());
		
		// <form border="true" responsiveWidth="8" sm="12" lg="6" xl="4">
		Form form = new Form();
		form.setBorder(Boolean.TRUE);
// Revert the responsive gutter centred layout
		form.setPercentageWidth(SIXTY);
		form.setResponsiveWidth(TWELVE);
//		form.setResponsiveWidth(EIGHT);
//		form.setSm(TWELVE);
//		form.setLg(SIX);
//		form.setXl(FOUR);
		if (formLabelSideLayout) {
			FormColumn column = new FormColumn();
			column.setResponsiveWidth(FOUR);
			form.getColumns().add(column);
		}
		form.getColumns().add(new FormColumn());
		
		List<Detail> details = new ArrayList<>();

		processAttributes(customer, module, document, form, details, null);

// Revert the responsive gutter centred layout
//		hboxGuts.add(form);
//		hboxGuts.add(responsiveGutter());

		// make a tabbed view if more than 1 detail widget or there is 1 detail widget and more than 5 form fields
		int numberOfDetailWidgets = details.size();
		if ((numberOfDetailWidgets > 1) || 
				((numberOfDetailWidgets == 1) && (form.getRows().size() > 5))) {
			TabPane tabPane = new TabPane();
			Tab tab = null;
			if (! form.getRows().isEmpty()) {
				tab = new Tab();
				tab.setTitle("General");
// Revert the responsive gutter centred layout
				tab.getContained().add(form);
//				tab.getContained().add(hbox);
				tabPane.getTabs().add(tab);
			}
			
			for (Detail detail : details) {
				tab = new Tab();
				tab.setTitle(detail.title);
				SerializableMetaData detailWidget = detail.widget;
				if (detailWidget instanceof AbstractDataWidget adw) {
					adw.setTitle(null);
				}
				tab.getContained().add(detailWidget);
				tabPane.getTabs().add(tab);
			}
			result.getContained().add(tabPane);
		}
		else {
			if (! form.getRows().isEmpty()) {
// Revert the responsive gutter centred layout
				result.getContained().add(form);
//				result.getContained().add(hbox);
			}

			for (Detail detail : details) {
				result.getContained().add(detail.widget);
			}
		}

		return result;
	}

/* Revert the responsive gutter centred layout
	// <vbox responsiveWidth="2" sm="12" lg="3" xl="4" pixelHeight="1" />
	private static VBox responsiveGutter() {
		VBox result = new VBox();
		result.setResponsiveWidth(TWO);
		result.setSm(TWELVE);
		result.setLg(THREE);
		result.setXl(FOUR);
		result.setPixelHeight(ONE);
		return result;
	}
*/
	/**
	 * Adds the attributes of a document and of those up its hierarchy to a view, the top one's first.
	 *
	 * @param customer	The customer to do this for.
	 * @param module	The module of the document at the bottom of the hierarchy, which determines whether this is a prototype.
	 * @param document	The document; the documents it names are found in its own module.
	 * @param form	The form to add to.
	 * @param details	The details to add to.
	 * @param bindingPrefix	The prefix of the bindings of an embedded document's attributes, or {@code null}.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void processAttributes(@Nonnull Customer customer, 
									@Nonnull Module module, 
									@Nonnull Document document,
									@Nonnull Form form,
									@Nonnull List<Detail> details,
									@Nullable String bindingPrefix) {
		String moduleName = document.getOwningModuleName();
		Module owningModule = customer.getModule(moduleName);
		Extends inherits = document.getExtends();
		if (inherits != null) {
			Document baseDocument = owningModule.getDocument(customer, inherits.getDocumentName());
			processAttributes(customer, module, baseDocument, form, details, bindingPrefix);
		}

		Bizlet<Bean> bizlet = null;
		String documentName = document.getName();
		
		for (Attribute attribute : document.getAttributes()) {
			if (! attribute.isDeprecated()) {
				String binding = (bindingPrefix == null) ?
									attribute.getName() :
									bindingPrefix + attribute.getName();

				DomainType domainType = attribute.getDomainType();
				if (module.isPrototype() &&
						attribute.isRequired() &&
						(DomainType.constant.equals(domainType) ||
						AttributeType.enumeration.equals(attribute.getAttributeType()))) {
					List<DomainValue> domainValues = null;
					try {
						if (bizlet == null) {
							// Note - Can't call document.getBizlet() here as we need to use the ViewGenerator's repository
							bizlet = repository.getBizlet(customer, document, false);
							BizletMetaData metaDataBizlet = repository.getMetaDataBizlet(customer, document);
							if (bizlet != null) {
								bizlet.setMetaDataBizlet(metaDataBizlet);
							}
							else if (metaDataBizlet != null) {
								bizlet = new Bizlet<>();
								bizlet.setMetaDataBizlet(metaDataBizlet);
							}
						}
						domainValues = customer.getConstantDomainValues(bizlet, moduleName, documentName, attribute);
					}
					catch (@SuppressWarnings("unused") Exception e) {
						// nothing to do here - who cares
					}
					MetaData widget = null;
					if ((domainValues != null) && (domainValues.size() <= 3)) {
						Radio radio = new Radio();
						radio.setBinding(binding);
						widget = radio;
					}
					else {
						DefaultWidget defaultWidget = new DefaultWidget();
						defaultWidget.setBinding(binding);
						widget = defaultWidget;
					}

					FormItem item = new FormItem();
					item.setWidget(widget);
					FormRow row = new FormRow();
					row.getItems().add(item);
					form.getRows().add(row);
				}
				else if (attribute instanceof Collection collection) {
					Document detailDocument = owningModule.getDocument(customer, collection.getDocumentName());
	
					List<String> propertyNames = new ArrayList<>();
					populatePropertyNames(customer, detailDocument, propertyNames);
					
					if (collection.getDomainType() == null) {
						Detail detail = new Detail();
						detail.title = attribute.getLocalisedDisplayName();
						detail.widget = generateDataGrid(collection.getType(), 
															customer,
															module,
															detailDocument, 
															binding, 
															propertyNames);
						details.add(detail);
					}
					else {
						Detail detail = new Detail();
						detail.title = attribute.getLocalisedDisplayName();
						ListMembership membership = new ListMembership();
						membership.setBinding(binding);
						membership.setCandidatesHeading("Candidates");
						membership.setMembersHeading("Members");
						detail.widget = membership;
						details.add(detail);
					}
				}
				else if ((attribute instanceof Inverse inverse) && 
							InverseCardinality.many.equals(inverse.getCardinality())) {
					Document detailDocument = owningModule.getDocument(customer, inverse.getDocumentName());
	
					List<String> propertyNames = new ArrayList<>();
					populatePropertyNames(customer, detailDocument, propertyNames);
					
					Detail detail = new Detail();
					detail.title = attribute.getLocalisedDisplayName();
					detail.widget = generateDataGrid(CollectionType.composition,
														customer,
														module,
														detailDocument, 
														binding, 
														propertyNames);
					details.add(detail);
				}
				else if (attribute instanceof Association association) {
					Document associationDocument = owningModule.getDocument(customer, association.getDocumentName());
					if (AssociationType.embedded.equals(association.getType())) {
						Module associationModule = customer.getModule(associationDocument.getOwningModuleName());
						processAttributes(customer, associationModule, associationDocument, form, details, binding + '.');
					}
					else {
						MetaData metaData = null;
						// Use a bizKey text field when there is no domain values defined and the association document is not persistent
						if ((domainType == null) && (! associationDocument.isPersistable())) {
							TextField widget = new TextField();
							widget.setBinding(Binder.createCompoundBinding(binding, Bean.BIZ_KEY));
							metaData = widget;
						}
						else {
							DefaultWidget widget = new DefaultWidget();
							widget.setBinding(binding);
							metaData = widget;
						}
						FormItem item = new FormItem();
						item.setWidget(metaData);
						FormRow row = new FormRow();
						row.getItems().add(item);
						form.getRows().add(row);
					}
				}
				else if (module.isPrototype() && (attribute instanceof Geometry)) {
					FormItem item = new FormItem();
					GeometryMap widget = new GeometryMap();
					widget.setBinding(binding);
					item.setWidget(widget);
					FormRow row = new FormRow();
					row.getItems().add(item);
					form.getRows().add(row);
				}
				else if (attribute instanceof Content) {
					FormItem item = new FormItem();
					ContentUpload widget = new ContentUpload();
					widget.setBinding(binding);
					item.setWidget(widget);
					FormRow row = new FormRow();
					row.getItems().add(item);
					form.getRows().add(row);
				}
				else { // field or inverseOne
					FormItem item = new FormItem();
					DefaultWidget widget = new DefaultWidget();
					widget.setBinding(binding);
					item.setWidget(widget);
					FormRow row = new FormRow();
					row.getItems().add(item);
					form.getRows().add(row);
				}
			}
		}
	}
	
	/**
	 * Adds the names of the scalar attributes of a document and of those up its hierarchy, the top one's first.
	 *
	 * @param customer	The customer to do this for.
	 * @param document	The document.
	 * @param propertyNames	The names to add to.
	 */
	private static void populatePropertyNames(@Nonnull Customer customer,
												@Nonnull Document document,
												@Nonnull List<String> propertyNames) {
		Extends inherits = document.getExtends();
		if (inherits != null) {
			String inheritedDocumentName = inherits.getDocumentName();
			Module module = customer.getModule(document.getOwningModuleName());
			Document inheritedDocument = module.getDocument(customer, inheritedDocumentName);
			populatePropertyNames(customer, inheritedDocument, propertyNames);
		}
		for (Attribute detailAttribute : document.getAttributes()) {
			if ((! (detailAttribute instanceof Collection)) && (! (detailAttribute instanceof Inverse)) && // only scalars
					(! detailAttribute.getName().equals(Bean.BIZ_KEY))) {
				propertyNames.add(detailAttribute.getName());
			}
		}
	}

	/**
	 * Generates a data grid of a document: a lookup column for an aggregation, or a column of each property otherwise. The
	 * column of an association is not editable if the document that it names, in the module of the document that declares it,
	 * cannot be queried.
	 *
	 * @param collectionType	The type of the grid's collection, or composition for an inverse.
	 * @param customer	The customer to do this for.
	 * @param module	The module of the view.
	 * @param document	The document of the grid's rows.
	 * @param dataGridBinding	The grid's binding, or {@code null}.
	 * @param propertyNames	The names of the document's properties to make columns of.
	 * @return	The grid.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static @Nonnull DataGrid generateDataGrid(@Nonnull CollectionType collectionType,
														@Nonnull Customer customer,
														@Nonnull Module module,
														@Nonnull Document document,
														@Nullable String dataGridBinding,
														@Nonnull List<String> propertyNames) {
		DataGrid result = new DataGrid();
		if (dataGridBinding != null) {
			result.setBinding(dataGridBinding);
			result.setTitle(document.getLocalisedPluralAlias());
		}

		if (CollectionType.aggregation.equals(collectionType)) {
			DataGridBoundColumn column = new DataGridBoundColumn();
			column.setBinding(null); // no column binding

			LookupDescription lookup = new LookupDescription();
			lookup.setDescriptionBinding(Bean.BIZ_KEY);
			WidgetReference lookupRef = new WidgetReference();
			lookupRef.setWidget(lookup);
			column.setInputWidget(lookupRef);

			result.getColumns().add(column);
		}
		else {
			for (String propertyName : propertyNames) {
				TargetMetaData target = Binder.getMetaDataForBinding(customer, module, document, propertyName);
				Attribute attribute = target.getAttribute();
				// Should never happen as property names comes straight from the bound Document.
				if (attribute == null) {
					throw new MetaDataException(propertyName + " is not an attribute on document " + document.getName());
				}
				DataGridBoundColumn column = new DataGridBoundColumn();

				DomainType domainType = attribute.getDomainType();
				// Set this field as non-editable coz the default widget (lookup description) 
				// cannot work with dynamic domain values in a list
				if (DomainType.dynamic.equals(domainType)) {
					column.setEditable(Boolean.FALSE);
					if ((attribute instanceof Association) || (attribute instanceof InverseOne)) {
						column.setBinding(Binder.createCompoundBinding(propertyName, Bean.BIZ_KEY));
					}
				}
				// Set this field as non-editable coz the default widget (lookup description) 
				// cannot query the document as its either an embedded association or not persistent
				else if (attribute instanceof Association association) {
					Document associationDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), association);
					if (AssociationType.embedded.equals(association.getType()) || // embedded
							(! associationDocument.isPersistable())) { // not persistent document
						column.setBinding(Binder.createCompoundBinding(propertyName, Bean.BIZ_KEY));
						column.setEditable(Boolean.FALSE);
					}
					else {
						column.setBinding(propertyName);
					}
				}
				else {
					column.setBinding(propertyName);
				}

				result.getColumns().add(column);
			}
		}
		
		if (result.getColumns().isEmpty()) {
			DataGridBoundColumn column = new DataGridBoundColumn();
			column.setBinding(Bean.BIZ_KEY);
			column.setEditable(Boolean.FALSE);
			result.getColumns().add(column);
		}

		return result;
	}
	
	public @Nonnull ViewMetaData generateEditView(@Nonnull Customer customer, @Nonnull Document document) {
		ViewImpl view = generate(customer, document, ViewType.edit.toString());
		
		ViewMetaData result = new ViewMetaData();
		result.setName(ViewType.edit.toString());
		result.setTitle(view.getTitle());

		result.getContained().addAll(view.getContained());
		Actions actions = new Actions();
		for (Action action : view.getActions()) {
			actions.getActions().add(((ActionImpl) action).toRepositoryAction());
		}
		result.setActions(actions);
		
		return result;
	}	

	public @Nonnull String generateEditViewXML(@Nonnull Customer customer,
												@Nonnull Document document,
												boolean customerOverridden,
												boolean uxuiOverridden) {
		return XMLMetaData.marshalView(generateEditView(customer, document), customerOverridden, uxuiOverridden);
	}

	private void writeEditView(@Nonnull String srcPath,
								@Nonnull Module module,
								@Nonnull Document document,
								@Nonnull Customer customer,
								boolean customerOverridden,
								@Nullable String uxui)
	throws IOException {
		StringBuilder filePath = new StringBuilder(64);
		filePath.append(srcPath);
		if (customerOverridden) {
			filePath.append("customers/").append(customer.getName()).append("/modules/");
		}
		else {
			filePath.append("modules/");
		}
		filePath.append(module.getName()).append('/').append(document.getName()).append("/views/");
		if (uxui != null) {
			filePath.append(uxui).append('/');
		}
		File file = new File(filePath.toString());
		file.mkdirs();
		filePath.append("generatedEdit.xml");
		file = new File(filePath.toString());
		LOGGER.info("Output is written to {}", file.getCanonicalPath());
		try (PrintWriter out = new PrintWriter(file)) {
			out.println(generateEditViewXML(customer, document, customerOverridden, uxui != null));
			out.flush();
		}
		LOGGER.info("Remember to rename this to 'edit.xml' to make this view active.");
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	public static void main(@Nonnull String[] args) throws Exception {
		String srcPath = null;
		String customerName = null;
		String moduleName = null;
		String documentName = null;
		String uxui = null;
		boolean customerOverridden = false;
		boolean validArgs = true;

		if (args.length >= 5) {
			srcPath = args[0];
			customerName = args[1];
			moduleName = UtilImpl.processStringValue(args[2]);
			documentName = UtilImpl.processStringValue(args[3]);
			customerOverridden = Boolean.parseBoolean(args[4]);
			if (args.length == 6) {
				uxui = args[5];
			}
			if (args.length > 6) {
				validArgs = false;
			}
		}
		else {
			validArgs = false;
		}
		if (! validArgs) {
			System.err.println("Usage: org.skyve.impl.generate.ViewGenerator sourcePath (usually \"src/skyve/\") customerName moduleName documentName customerOverridden (boolean) uxui (optional)");
			System.exit(1);
		}
		if ((srcPath == null) || (customerName == null)) {
			throw new MetaDataException("sourcePath and customerName are required");
		}

		ProvidedRepository repository = new LocalDesignRepository();
		Customer customer = repository.getCustomer(customerName);
		if (customer == null) {
			throw new MetaDataException("Customer " + customerName + " does not exist.");
		}

		// If the module and/or document was not specified, we will just generate all edit views.
		if ((moduleName == null) || (documentName == null)) {
			for (Module module : customer.getModules()) {
				for (Map.Entry<String, Module.DocumentRef> entry : module.getDocumentRefs().entrySet()) {
					Module.DocumentRef documentRef = entry.getValue();
					if (documentRef.getOwningModuleName().equals(module.getName())) {
						Document document = module.getDocument(customer, entry.getKey());
						try {
							new ViewGenerator(repository).writeEditView(srcPath, module, document, customer, customerOverridden, uxui);
						}
						catch (Exception e) {
							LOGGER.warn("Failed to generate edit view for {}.{}, {}.",
									module.getName(), document.getName(), e.getMessage());
						}
					}
				}
			}
		}
		else {
			Module module = repository.getModule(customer, moduleName);
			if (module == null) {
				throw new MetaDataException("Module " + moduleName + " does not exist.");
			}
			Document document = repository.getDocument(customer, module, documentName);
			if (document == null) {
				throw new MetaDataException("Document " + moduleName + '.' + documentName + " does not exist.");
			}
			new ViewGenerator(repository).writeEditView(srcPath, module, document, customer, customerOverridden, uxui);
		}
	}
}
