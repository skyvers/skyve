package org.skyve.impl.metadata.repository;

import java.awt.Color;
import java.util.Iterator;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;

import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.types.formatters.Formatter;
import org.skyve.domain.types.formatters.Formatters;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.view.AbsoluteSize;
import org.skyve.impl.metadata.view.AbsoluteWidth;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.impl.metadata.view.Inject;
import org.skyve.impl.metadata.view.RelativeSize;
import org.skyve.impl.metadata.view.RelativeWidth;
import org.skyve.impl.metadata.view.ResponsiveWidth;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.ViewVisitor;
import org.skyve.impl.metadata.view.container.Box;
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
import org.skyve.impl.metadata.view.model.chart.ChartBuilderMetaData;
import org.skyve.impl.metadata.view.model.chart.ChartBuilderOrderMetaData;
import org.skyve.impl.metadata.view.model.chart.ChartBuilderTopMetaData;
import org.skyve.impl.metadata.view.model.chart.TemporalBucketMetaData;
import org.skyve.impl.metadata.view.reference.ActionReference;
import org.skyve.impl.metadata.view.reference.ContentReference;
import org.skyve.impl.metadata.view.reference.DefaultListViewReference;
import org.skyve.impl.metadata.view.reference.EditViewReference;
import org.skyve.impl.metadata.view.reference.ExternalReference;
import org.skyve.impl.metadata.view.reference.ImplicitActionReference;
import org.skyve.impl.metadata.view.reference.QueryListViewReference;
import org.skyve.impl.metadata.view.reference.ReferenceProcessor;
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
import org.skyve.impl.metadata.view.widget.bound.ParameterImpl;
import org.skyve.impl.metadata.view.widget.bound.ProgressBar;
import org.skyve.impl.metadata.view.widget.bound.ZoomIn;
import org.skyve.impl.metadata.view.widget.bound.input.CheckBox;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.ColourPicker;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.ContentCapture;
import org.skyve.impl.metadata.view.widget.bound.input.ContentDisplay;
import org.skyve.impl.metadata.view.widget.bound.input.Comparison;
import org.skyve.impl.metadata.view.widget.bound.input.ContentSignature;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.metadata.view.widget.bound.input.Geometry;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.HTML;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn;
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
import org.skyve.impl.metadata.view.widget.bound.tabular.TreeGrid;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.metadata.FilterOperator;
import org.skyve.metadata.FormatterName;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.Action.ActionShow;
import org.skyve.metadata.view.View.ViewParameter;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.widget.FilterParameter;
import org.skyve.metadata.view.widget.bound.Bound;
import org.skyve.metadata.view.widget.bound.Parameter;
import org.skyve.persistence.DocumentQuery.AggregateFunction;
import org.skyve.report.ReportFormat;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

// TODO check suggestion attributes on text fields etc
/**
 * Validates view metadata for a given customer, module, and document after
 * the repository has loaded the descriptor.
 *
 * <p>Visits every node in the view tree and checks that widget bindings
 * resolve to valid document attributes, that referenced actions exist on the
 * document, and that display names and other string properties are non-empty
 * where required.  Collected problems are reported as
 * {@link org.skyve.domain.messages.ValidationException} entries.
 *
 * <p>Threading: not thread-safe.  A fresh instance must be created per
 * validation run.
 */
class ViewValidator extends ViewVisitor {
	private static final String DNE = " DNE";
	private static final String EDIT_VIEW_DESCRIPTION = "an edit view";
	private static final String HAS = " has ";
	private static final String IN = " in ";
	private static final String IN_VIEW = " in view ";
	private static final String OF = " of ";
	private static final String BORDER_TITLE = "borderTitle";
	private static final String HAS_VALUE_FOR = " has a value for ";
	private static final String PARAMETER_PREFIX = "Parameter ";
	private static final String REPORT_ACTION_FOR_REPORT = "Report Action for report ";
	private static final String UNKNOWN_WIDGET = "Unknown widget";

	private ProvidedRepository repository;

	private String viewIdentifier;

	/** Where the view is, without its UX/UI, for the EL gate's warnings, which are reported once for every UX/UI. */
	private String viewWhere;

	// These 2 variables are used when validating the contents of a data grid / data repeater
	private String dataWidgetIdentifier;
	private String dataWidgetBinding;

	ViewValidator(@Nonnull ViewImpl view,
					@Nonnull ProvidedRepository repository,
					@Nonnull CustomerImpl customer,
					@Nonnull DocumentImpl document,
					@Nonnull String uxui) {
		super(customer, (ModuleImpl) Objects.requireNonNull(repository.getModule(customer, document.getOwningModuleName())), document, view, uxui);
		this.repository = repository;
		String viewName = view.getName();
		String documentName = module.getName() + '.' + document.getName();
		viewIdentifier = viewName + " view for UX/UI " + uxui + " for document " + documentName;
		viewWhere = "document " + documentName + ", view " + viewName;
	}

	/**
	 * Returns the owning module of a document resolved by this validator, which must exist for the customer.
	 *
	 * @param owned the document whose owning module is required
	 * @return the owning module; never {@code null}
	 * @throws MetaDataException when the repository cannot resolve the owning module
	 */
	private @Nonnull Module getOwningModule(@Nonnull Document owned) {
		String owningModuleName = owned.getOwningModuleName();
		Module result = repository.getModule(customer, owningModuleName);
		if (result == null) {
			throw new MetaDataException("Module " + owningModuleName + " of document " + owned.getName() +
											IN + viewIdentifier + " does not exist for customer " + customer.getName());
		}
		return result;
	}

	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private @Nullable Class<?> validateBinding(@Nullable String bindingPrefix,
													@Nullable String binding,
													boolean bindingRequired,
													boolean compoundBindingInvalid,
													boolean domainValuesRequired,
													boolean scalarBindingOnly,
													@Nonnull String widgetIdentifier,
													@Nullable AttributeType... assertTypes) {
		return validateBinding(module,
								document,
								bindingPrefix,
								binding,
								bindingRequired,
								compoundBindingInvalid,
								domainValuesRequired,
								scalarBindingOnly,
								widgetIdentifier,
								assertTypes);
	}

	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
	private @Nullable Class<?> validateBinding(@Nonnull Module contextModule,
													@Nonnull Document contextDocument,
													@Nullable String bindingPrefix,
													@Nullable String binding,
													boolean bindingRequired,
													boolean compoundBindingInvalid,
													boolean domainValuesRequired,
													boolean scalarBindingOnly,
													@Nonnull String widgetIdentifier,
													@Nullable AttributeType... assertTypes) {
		if (bindingRequired && (binding == null)) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " - binding is required.");
		}
		if (binding == null) {
			return null;
		}

		if (compoundBindingInvalid) {
			if (binding.indexOf('.') >= 0) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " - Compound binding is not allowed here");
			}
		}
		String bindingToTest = binding;
		if (bindingPrefix != null) {
			bindingToTest = new StringBuilder(64).append(bindingPrefix).append('.').append(binding).toString();
		}

		TargetMetaData target = null;
		try {
			target = BindUtil.validateBinding(customer, contextModule, contextDocument, bindingToTest);
		}
		catch (MetaDataException e) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " has an invalid binding of " + binding, e);
		}
		Attribute attribute = target.getAttribute();
		AttributeType attributeType = (attribute == null) ? null : attribute.getAttributeType();
		Class<?> result = target.getType();

		if (domainValuesRequired) {
			if (attribute == null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
												" - Binding points to an implicit attribute or a condition that cannot have domain values defined.");
			}
			if (attribute.getDomainType() == null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
												" - Binding points to an attribute that does not have domain values defined.");
			}
		}

		if ((assertTypes != null) && (assertTypes.length > 0)) {
			// If we have a parent binding it had better be used where an association binding can be used (and not require domain values)
			if (ChildBean.PARENT_NAME.equals(binding) || binding.endsWith(ChildBean.CHILD_PARENT_NAME_SUFFIX)) {
				boolean typeMatch = false;
				for (AttributeType assertType : assertTypes) {
					if (assertType.equals(AttributeType.association)) {
						typeMatch = true;
						break;
					}
				}
				if (! typeMatch) {
					throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
							" - Parent binding used where an association is not valid.");
				}
			}
			else {
				if (attribute == null) {
					throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
													" - Binding points to an implicit attribute or a condition.");
				}

				boolean typeMatch = false;
				for (AttributeType assertType : assertTypes) {
					if (assertType.equals(attributeType)) {
						typeMatch = true;
						break;
					}
				}
				if (! typeMatch) {
					StringBuilder msg = new StringBuilder(128);
					msg.append(widgetIdentifier).append(IN).append(viewIdentifier);
					msg.append(" - Binding points to an attribute of type ").append(attributeType).append(", not one of ");
					for (AttributeType assertType : assertTypes) {
						msg.append(assertType).append(", ");
					}
					msg.setLength(msg.length() - 2); // remove last comma
					msg.append('.');
					throw new MetaDataException(msg.toString());
				}
			}
		}

		// Can only check this if the attribute is defined.
		// Bindings to implicit attributes are always scalar.
		// NB check assert type in outer if coz we don't need to do the test if we are asserting a type
		if (scalarBindingOnly && ((assertTypes == null) || (assertTypes.length == 0)) && (attribute != null)) {
			if (AttributeType.association.equals(attributeType) ||
					AttributeType.collection.equals(attributeType) ||
					AttributeType.inverseMany.equals(attributeType) ||
					AttributeType.inverseOne.equals(attributeType)) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
												" - Binding points to an attribute that is not scalar (pointing to an association or collection or inverse)");
			}
		}

		return result;
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	private void validateCondition(@Nullable String condition, @Nonnull String widgetIdentifier) {
		// ignore true and false when checking the condition exists
		if ((condition != null) && (! "true".equals(condition)) && (! "false".equals(condition))) {
			// an inline condition expression (or its inverse) must evaluate to a boolean
			boolean negatedExpression = BindUtil.isNegatedSkyveExpression(condition);
			if (negatedExpression || BindUtil.isSkyveExpression(condition)) {
				String expression = negatedExpression ? condition.substring(3) : condition;
				String error = MetadataExpressionWarnings.advise(ExpressionEvaluator.validate(expression, Boolean.class, customer, module, document),
																	expression,
																	customer,
																	document,
																	Boolean.class);
				if (error != null) {
					throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
													" has an inline condition " + expression + " with an error : " + error);
				}
				MetadataExpressionWarnings.checkExpression(where(widgetIdentifier), expression, customer, document, GateType.BOOLEAN);
				return;
			}

			// reverse the sense of the condition if it starts with "not"
			String testConditionName = condition;
			if (testConditionName.startsWith("not")) {
				if (! Character.isUpperCase(testConditionName.charAt(3))) {
					throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
													"references condition " + condition + " which is not correctly camel cased (eg notTrue)");
				}
				testConditionName = Character.toLowerCase(testConditionName.charAt(3)) + testConditionName.substring(4);
			}

			// ignore implicit conditions when checking the condition exists
			if ((! Bean.PERSISTED_KEY.equals(testConditionName)) &&
					(! Bean.CREATED_KEY.equals(testConditionName)) &&
					(! Bean.CHANGED_KEY.equals(testConditionName))) {
				validateConditionExists(module, document, testConditionName, widgetIdentifier);
			}
		}
	}

	private void validateConditionExists(@Nonnull ModuleImpl currentModule,
											@Nonnull DocumentImpl currentDocument,
											@Nonnull String testConditionName,
											@Nonnull String widgetIdentifier) {
		if (! currentDocument.getConditionNames().contains(testConditionName)) {
			Extends extension = currentDocument.getExtends();
			if (extension == null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
												" references condition " + testConditionName + " which does not exist");
			}

			DocumentImpl baseDocument = (DocumentImpl) currentModule.getDocument(customer, extension.getDocumentName());
			ModuleImpl baseModule = (ModuleImpl) getOwningModule(baseDocument);
			validateConditionExists(baseModule, baseDocument, testConditionName, widgetIdentifier);
		}
	}

	private void validateParameterBindings(@Nullable List<Parameter> parameters, @Nonnull String parentWidgetIdentifier) {
		if (parameters != null) {
			for (Parameter parameter : parameters) {
				validateBinding(null,
									parameter.getValueBinding(),
									false,
									false,
									false,
									false,
									PARAMETER_PREFIX + parameter.getName() + IN + parentWidgetIdentifier);
			}
		}
	}

	private void validateFilterParameterBindings(@Nullable List<FilterParameter> parameters,
													@Nonnull String parentWidgetIdentifier,
													@Nullable Document drivingDocument) {
		if (parameters != null) {
			Module drivingModule = (drivingDocument == null) ? null : getOwningModule(drivingDocument);

			for (FilterParameter parameter : parameters) {
				String filterBinding = parameter.getFilterBinding();
				String widgetIdentifier = new StringBuilder(128).append("Filter Parameter ").append(filterBinding).append(IN).append(parentWidgetIdentifier).toString();
				validateBinding(null,
									parameter.getValueBinding(),
									false,
									false,
									false,
									false,
									widgetIdentifier);
				if ((drivingModule != null) && (drivingDocument != null)) {
					validateBinding(drivingModule,
										drivingDocument,
										null,
										filterBinding,
										false,
										false,
										false,
										false,
										widgetIdentifier);
				}
			}
		}
	}

	/**
	 * Validates the binding expressions in a message against the view's document, or, in a data widget, against the document
	 * that its relation names in the module of the document that declares it.
	 *
	 * @param message	The message, or {@code null}.
	 * @param widgetIdentifier	The widget, for the exception.
	 * @param description	What the message is, for the exception.
	 * @throws MetaDataException	if an expression is malformed.
	 */
	private void validateMessageExpressions(@Nullable String message,
												@Nonnull String widgetIdentifier,
												@Nonnull String description) {
		if (message != null) {
			Document testDocument = document;
			if (dataWidgetBinding != null) {
				TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, dataWidgetBinding);
				Attribute targetAttribute = target.getAttribute();
				// Collection and Inverse are appropriate here...
				if (targetAttribute instanceof Relation relation) {
					testDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), relation);
				}
			}
			String error = MetadataExpressionWarnings.adviseMessage(BindUtil.validateMessageExpressions(message, customer, testDocument),
																		message,
																		customer,
																		testDocument);
			if (error != null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
												HAS + description + " containing malformed binding expressions: " + error);
			}
			MetadataExpressionWarnings.checkMessage(where(widgetIdentifier) + " (" + description + ')', message, customer, testDocument);
		}
	}

	/**
	 * Says where a widget's expression is, for the EL gate's warnings: the view without its UX/UI, and the widget unless
	 * it is the view itself.
	 *
	 * @param widgetIdentifier	The widget, as the validation's exceptions name it.
	 * @return	Where the widget is.
	 */
	private @Nonnull String where(@Nonnull String widgetIdentifier) {
		return viewIdentifier.equals(widgetIdentifier) ? viewWhere : (viewWhere + ", " + widgetIdentifier);
	}

	private void validateNoColonInParameter(@Nullable List<Parameter> parameters, @Nonnull String widgetIdentifier) {
		if (parameters != null) {
			for (Parameter parameter : parameters) {
				if (parameter.getName().indexOf(':') >= 0) {
					throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " has a parameter named " + parameter.getName() +
													" which contains a colon (:). Use a parameter to bind a value to a named parameter in a query");
				}
			}
		}
	}

	private void validateNoColonInFilterParameter(@Nullable List<FilterParameter> parameters, @Nonnull String widgetIdentifier) {
		if (parameters != null) {
			for (FilterParameter parameter : parameters) {
				if (parameter.getFilterBinding().indexOf(':') >= 0) {
					throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " has a parameter with filterBinding " + parameter.getFilterBinding() +
													" which contains a colon (:). Use a parameter to bind a value to a named parameter in a query");
				}
			}
		}
	}

	private @Nullable Document validateQueryOrModel(@Nullable String queryName, @Nullable String modelName, @Nonnull String widgetIdentifier) {
		Document result = null;
		if (queryName != null) {
			if (modelName != null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " has a query and a model name.");
			}
			result = validateQueryName(queryName, widgetIdentifier);
		}
		else if (modelName != null) {
			result = validateListModelName(modelName, widgetIdentifier);
		}
		else {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " requires a query name or a model name.");
		}
		return result;
	}

	private @Nullable Document validateQueryName(@Nullable String queryName, @Nonnull String widgetIdentifier) {
		Document result = null;
		if (queryName != null) {
			MetaDataQueryDefinition query = module.getMetaDataQuery(queryName);
			if (query == null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " does not reference a valid query of " + queryName);
			}
			Module m = query.getDocumentModule(customer);
			result = m.getDocument(customer, query.getDocumentName());
		}
		return result;
 	}

	private @Nullable Document validateListModelName(@Nullable String modelName, @Nonnull String widgetIdentifier) {
		Document result = null;
		if (modelName != null) {
			ListModel<Bean> model = null;
			try {
				model = repository.getListModel(customer, document, modelName, false);
				if (model != null) {
					// Check driving document can be obtained to ensure bindings and accesses can be calculated
					result = model.getDrivingDocument();
				}
			}
			catch (Exception e) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " does not reference a valid list model of " + modelName, e);
			}
			if (model == null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " does not reference a list model called " + modelName);
			}
		}
		return result;
	}

	private void validateMapModelName(@Nullable String modelName, @Nonnull String widgetIdentifier) {
		if (modelName != null) {
			try {
				repository.getMapModel(customer, document, modelName, false);
			}
			catch (Exception e) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " does not reference a valid map model of " + modelName, e);
			}
		}
	}

	private void validateChartModelName(@Nullable String modelName, @Nonnull String widgetIdentifier) {
		if (modelName != null) {
			try {
				repository.getChartModel(customer, document, modelName, false);
			}
			catch (Exception e) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " does not reference a valid chart model of " + modelName, e);
			}
		}
	}

	private void validateComparisonModelName(@Nullable String modelName, @Nonnull String widgetIdentifier) {
		if (modelName != null) {
			try {
				repository.getComparisonModel(customer, document, modelName, false);
			}
			catch (Exception e) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " does not reference a valid comparison model of " + modelName, e);
			}
		}
	}

	private void validateActionName(@Nullable String actionName, @Nonnull String widgetIdentifier) {
		if ((actionName != null) && (view.getAction(actionName) == null)) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " references a non-existent action " + actionName);
		}
	}

	private void validateSize(@Nonnull AbsoluteWidth sizable, @Nonnull String widgetIdentifier) {
		validatePositive(sizable.getPixelWidth(), widgetIdentifier, "pixelWidth");
		if (sizable instanceof AbsoluteSize absolute) {
			validatePositive(absolute.getPixelHeight(), widgetIdentifier, "pixelHeight");
			if (sizable instanceof RelativeWidth width) {
				validatePercentage(width.getPercentageWidth(), widgetIdentifier, "percentageWidth");
				validateResponsive(width.getResponsiveWidth(), widgetIdentifier, "responsiveWidth");
				if (sizable instanceof ResponsiveWidth responsive) {
					validateResponsive(responsive.getSm(), widgetIdentifier, "sm");
					validateResponsive(responsive.getMd(), widgetIdentifier, "md");
					validateResponsive(responsive.getLg(), widgetIdentifier, "lg");
					validateResponsive(responsive.getXl(), widgetIdentifier, "xl");
					if (sizable instanceof RelativeSize relative) {
						validatePositive(relative.getMinPixelWidth(), widgetIdentifier, "minPixelWidth");
						validatePositive(relative.getMaxPixelWidth(), widgetIdentifier, "maxPixelWidth");
						validatePositive(relative.getMinPixelHeight(), widgetIdentifier, "minPixelHeight");
						validatePositive(relative.getMaxPixelHeight(), widgetIdentifier, "maxPixelHeight");
						validatePercentage(relative.getPercentageHeight(), widgetIdentifier, "percentageHeight");
						if (sizable instanceof Box box) {
							validatePositive(box.getPixelPadding(), widgetIdentifier, "pixelPadding");
							validatePositive(box.getPixelMemberPadding(), widgetIdentifier, "pixelPadding");
						}
					}
				}
			}
		}
	}

	private void validatePositive(@Nullable Integer size, @Nonnull String widgetIdentifier, @Nonnull String sizeAttributeName) {
		if ((size != null) && (size.intValue() <= 0)) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + HAS_VALUE_FOR + sizeAttributeName + OF + size + " that is not positive");
		}
	}

	private void validatePercentage(@Nullable Integer size, @Nonnull String widgetIdentifier, @Nonnull String sizeAttributeName) {
		if (size != null) {
			int value = size.intValue();
			if ((value <= 0) || (value > 100)) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + HAS_VALUE_FOR + sizeAttributeName + OF + size + " that is not between 1 and 100");
			}
		}
	}

	private void validateResponsive(@Nullable Integer size, @Nonnull String widgetIdentifier, @Nonnull String sizeAttributeName) {
		if (size != null) {
			int value = size.intValue();
			if ((value <= 0) || (value > 12)) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + HAS_VALUE_FOR + sizeAttributeName + OF + size + " that is not between 1 and 12");
			}
		}
	}

	private void validateCollapsible(@Nullable Collapsible collapsible,
										@Nullable String borderTitle,
										@Nullable Integer pixelHeight,
										@Nullable Integer percentageHeight,
										@Nonnull String widgetIdentifier) {
		if (collapsible != null) {
			if (borderTitle == null) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
												" must have a border title if the collapsible attribute is present");
			}
			if ((pixelHeight == null) && (percentageHeight == null)) {
				throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
												" must have a pixel or percentage height defined for some renderers (eg desktop).");
			}
		}
	}

	@Override
	public void visitButton(@Nonnull Button button, boolean parentVisible, boolean parentEnabled) {
		String actionName = button.getActionName();
		String buttonIdentifier = "A button " + button.getActionName();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean actionNameMissing = (actionName == null);
		if (actionNameMissing) {
			throw new MetaDataException(buttonIdentifier + IN + viewIdentifier + " - action is required.");
		}
		validateActionName(actionName, buttonIdentifier);
		validateSize(button, buttonIdentifier);

		ActionShow show = button.getShow();
		if (ActionShow.icon == show) {
			Action action = view.getAction(actionName); // validated to exist above
			if (action == null) {
				throw new IllegalStateException(buttonIdentifier + IN + viewIdentifier + " references a non-existent action " + actionName);
			}
			if ((action.getIconStyleClass() == null) && (action.getRelativeIconFileName() == null)) {
				throw new MetaDataException(buttonIdentifier + IN + viewIdentifier + " is set to [show] an icon but " + actionName + " has no [iconStyleClass] or [relativeIconFileName] defined.");
			}
		}
	}

	@Override
	public void visitZoomIn(@Nonnull ZoomIn zoomIn, boolean parentVisible, boolean parentEnabled) {
		String binding = zoomIn.getBinding();
		String zoomInIdentifier = "ZoomIn " + binding;
		validateBinding(null,
							binding,
							true,
							false,
							false,
							false,
							zoomInIdentifier,
							AttributeType.association,
							AttributeType.inverseOne);
		validateCondition(zoomIn.getDisabledCondition(), zoomInIdentifier);
		validateCondition(zoomIn.getInvisibleCondition(), zoomInIdentifier);
		validateSize(zoomIn, zoomInIdentifier);

		if ((ActionShow.icon == zoomIn.getShow()) &&
				(zoomIn.getIconStyleClass() == null) &&
				(zoomIn.getRelativeIconFileName() == null)) {
			throw new MetaDataException(zoomInIdentifier + IN + viewIdentifier + " is set to [show] an icon but has no [iconStyleClass] or [relativeIconFileName] defined.");
		}
	}

	@Override
	public void visitDynamicImage(@Nonnull DynamicImage image, boolean parentVisible, boolean parentEnabled) {
		String imageIdentifier = "Dynamic Image " + image.getName();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean nameMissing = (image.getName() == null);
		if (nameMissing) {
			throw new MetaDataException(imageIdentifier + IN + viewIdentifier + " - name is required.");
		}
		validateCondition(image.getInvisibleCondition(), imageIdentifier);
		validateParameterBindings(image.getParameters(), imageIdentifier);
		validateSize(image, imageIdentifier);
	}

	@Override
	public void visitCheckBox(@Nonnull CheckBox checkBox, boolean parentVisible, boolean parentEnabled) {
		String binding = checkBox.getBinding();
		String checkBoxIdentifier = "CheckBox " + binding;
		if (dataWidgetBinding != null) {
			checkBoxIdentifier += IN + dataWidgetIdentifier;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							checkBoxIdentifier,
							AttributeType.bool);
		validateCondition(checkBox.getDisabledCondition(), checkBoxIdentifier);
		validateCondition(checkBox.getInvisibleCondition(), checkBoxIdentifier);
		validateSize(checkBox, checkBoxIdentifier);
	}

	@Override
	public void visitedCheckBox(@Nonnull CheckBox checkBox,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitCheckMembership(@Nonnull CheckMembership membership, boolean parentVisible, boolean parentEnabled) {
		String membershipIdentifier = "CheckBox " + membership.getBinding();
		validateBinding(null,
							membership.getBinding(),
							true,
							false,
							true,
							false,
							membershipIdentifier,
							AttributeType.collection);
		validateCondition(membership.getDisabledCondition(), membershipIdentifier);
		validateCondition(membership.getInvisibleCondition(), membershipIdentifier);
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
		String binding = colour.getBinding();
		String colourIdentifier = "Colour " + binding;
		if (dataWidgetBinding != null) {
			colourIdentifier += IN + dataWidgetIdentifier;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							colourIdentifier,
							AttributeType.colour);
		validateCondition(colour.getDisabledCondition(), colourIdentifier);
		validateCondition(colour.getInvisibleCondition(), colourIdentifier);
		validateSize(colour, colourIdentifier);
	}

	@Override
	public void visitedColourPicker(@Nonnull ColourPicker colour,
										boolean parentVisible,
										boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitCombo(@Nonnull Combo combo, boolean parentVisible, boolean parentEnabled) {
		String binding = combo.getBinding();
		String comboIdentifier = "Combo " + binding;
		if (dataWidgetBinding != null) {
			comboIdentifier += IN + dataWidgetIdentifier;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							true,
							false,
							comboIdentifier,
							AttributeType.enumeration,
							AttributeType.text,
							AttributeType.association,
							AttributeType.inverseOne,
							AttributeType.bool,
							AttributeType.integer,
							AttributeType.longInteger);
		validateCondition(combo.getDisabledCondition(), comboIdentifier);
		validateCondition(combo.getInvisibleCondition(), comboIdentifier);
		validateSize(combo, comboIdentifier);
	}

	@Override
	public void visitedCombo(@Nonnull Combo combo, boolean parentVisible, boolean parentEnabled) {
		// do nothing
	}

	/**
	 * Validates the metadata contract for a managed-content upload.
	 *
	 * <p>Side effects: records validation failures by throwing
	 * {@link MetaDataException}; otherwise leaves the metadata unchanged.
	 *
	 * @param content the content upload being visited; must not be {@code null}
	 * @param parentVisible whether ancestor metadata is visible
	 * @param parentEnabled whether ancestor metadata is enabled
	 */
	@Override
	public void visitContent(@Nonnull ContentUpload content, boolean parentVisible, boolean parentEnabled) {
		String binding = content.getBinding();
		String contentIdentifier = "Content " + binding;
		if (dataWidgetBinding != null) {
			contentIdentifier += IN + dataWidgetIdentifier;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							contentIdentifier,
							AttributeType.content,
							AttributeType.image);
		validateContentDisplayCapture(content, contentIdentifier);
		validateCondition(content.getDisabledCondition(), contentIdentifier);
		validateCondition(content.getInvisibleCondition(), contentIdentifier);
		validateSize(content, contentIdentifier);
	}

	/**
	 * Validates display, capture, and markup combinations for a content upload.
	 *
	 * @param content the content upload being validated; must not be {@code null}
	 * @param widgetIdentifier human-readable identifier used in validation messages
	 * @throws MetaDataException if the content metadata combination is invalid
	 */
	private void validateContentDisplayCapture(@Nonnull ContentUpload content, @Nonnull String widgetIdentifier) {
		ContentDisplay display = content.getResolvedDisplay();
		ContentCapture capture = content.getResolvedCapture();

		if ((display == ContentDisplay.image) && (capture == ContentCapture.video)) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " cannot use capture video with display image.");
		}
		if ((display == ContentDisplay.video) && (capture == ContentCapture.camera)) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " cannot use capture camera with display video.");
		}
		if (Boolean.TRUE.equals(content.getShowMarkup()) &&
				((display == ContentDisplay.link) || (display == ContentDisplay.video))) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " cannot use showMarkup with display " + display + '.');
		}
		if (display == ContentDisplay.video) {
			validateBinding(dataWidgetBinding,
								content.getBinding(),
								true,
								false,
								false,
								true,
								widgetIdentifier,
								AttributeType.content);
		}
	}

	@Override
	public void visitContentSignature(@Nonnull ContentSignature signature, boolean parentVisible, boolean parentEnabled) {
		String binding = signature.getBinding();
		String signatureIdentifier = "ContentSignature " + binding;
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							signatureIdentifier,
							AttributeType.content,
							AttributeType.image);
		validateCondition(signature.getDisabledCondition(), signatureIdentifier);
		validateCondition(signature.getInvisibleCondition(), signatureIdentifier);
		validateSize(signature, signatureIdentifier);

		String colour = signature.getRgbHexBackgroundColour();
		if (colour != null) {
			try {
				Color.decode(colour);
			}
			catch (@SuppressWarnings("unused") NumberFormatException e) {
				throw new MetaDataException(signatureIdentifier + IN + viewIdentifier + " has an invalid value for rgbHexBackgroundColour of " + colour + " (Should be formatted as #RRGGBB)");
			}
		}
		colour = signature.getRgbHexForegroundColour();
		if (colour != null) {
			try {
				Color.decode(colour);
			}
			catch (@SuppressWarnings("unused") NumberFormatException e) {
				throw new MetaDataException(signatureIdentifier + IN + viewIdentifier + " has an invalid value for rgbHexForegroundColour of " + colour + " (Should be formatted as #RRGGBB)");
			}
		}
	}

	@Override
	public void visitDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		visitDataWidget(grid, "DataGrid");
		validateBinding(null, grid.getSelectedIdBinding(), false, false, false, true, dataWidgetIdentifier, AttributeType.id);
		validateCondition(grid.getDisabledCondition(), dataWidgetIdentifier);
		validateCondition(grid.getDisableAddCondition(), dataWidgetIdentifier);
		validateCondition(grid.getDisableEditCondition(), dataWidgetIdentifier);
		validateCondition(grid.getDisableRemoveCondition(), dataWidgetIdentifier);
		validateCondition(grid.getDisableZoomCondition(), dataWidgetIdentifier);
	}

	@Override
	public void visitDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		visitDataWidget(repeater, "DataRepeater");
	}

	private void visitDataWidget(@Nonnull AbstractDataWidget widget, @Nonnull String widgetDescription) {
		String title = widget.getTitle();
		dataWidgetBinding = widget.getBinding();
		StringBuilder sb = new StringBuilder(64);
		sb.append(widgetDescription);
		String widgetId = widget.getWidgetId();
		if (widgetId != null) {
			sb.append(" with id ").append(widgetId);
		}
		if (title != null) {
			sb.append((sb.length() > 12) ? " and " : " with ").append("title ").append(title);
		}
		sb.append((sb.length() > 12) ? " and " : " with ").append("binding ").append(dataWidgetBinding);
		dataWidgetIdentifier = sb.toString();
		validateBinding(null,
							dataWidgetBinding,
							true,
							false,
							false,
							false,
							dataWidgetIdentifier,
							AttributeType.collection,
							AttributeType.inverseMany);
		validateCondition(widget.getInvisibleCondition(), dataWidgetIdentifier);
		validateSize(widget, dataWidgetIdentifier);
	}

	@Override
	public void visitDataGridBoundColumn(@Nonnull DataGridBoundColumn column,
											boolean parentVisible,
											boolean parentEnabled) {
		String columnIdentifier = "Column " + column.getTitle() + OF + dataWidgetIdentifier;
		Class<?> columnType = validateBinding(dataWidgetBinding,
												column.getBinding(),
												false,
												false,
												false,
												false,
												columnIdentifier);
		FormatterName formatterName = column.getFormatterName();
		String customFormatterName = column.getCustomFormatterName();
		if ((formatterName != null) && (customFormatterName != null)) {
			throw new MetaDataException(columnIdentifier + IN + viewIdentifier + " cannot have a both a formatter and a customFormatter defined.");
		}
		else if (formatterName != null) {
			if (columnType != null) {
				if (! formatterName.getFormatter().getValueType().isAssignableFrom(columnType)) {
					throw new MetaDataException(columnIdentifier + IN + viewIdentifier +
												" has formatter " + formatterName.name() +
												" for type " + formatterName.getFormatter().getValueType() +
												" but the column binding of type " + columnType + " is incompatible");

				}
			}
		}
		else if (customFormatterName != null) {
			Formatter<?> customFormatter = Formatters.get(customFormatterName);
			if (customFormatter == null) {
				throw new MetaDataException(columnIdentifier + IN + viewIdentifier + " has a customFormatter of " + customFormatterName + " that is not defined");
			}
			if (! customFormatter.getValueType().isAssignableFrom(columnType)) {
				throw new MetaDataException(columnIdentifier + IN + viewIdentifier +
											" has customFormatter " + customFormatterName +
											" for type " + customFormatter.getValueType() +
											" but the column binding of type " + columnType + " is incompatible");

			}
		}
	}

	@Override
	public void visitedDataGridBoundColumn(@Nonnull DataGridBoundColumn column,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do
	}

	@Override
	public void visitDataGridContainerColumn(@Nonnull DataGridContainerColumn column,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do
	}

	@Override
	public void visitedDataGridContainerColumn(@Nonnull DataGridContainerColumn column,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do
	}

	@Override
	public void visitDialogButton(@Nonnull DialogButton button, boolean parentVisible, boolean parentEnabled) {
		String buttonIdentifier = "A Dialog Button" + button.getDialogName();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean displayNameMissing = (button.getDisplayName() == null);
		if (displayNameMissing) {
			throw new MetaDataException(buttonIdentifier + IN + viewIdentifier + " - displayName is required.");
		}
		validateCondition(button.getDisabledCondition(), buttonIdentifier);
		validateCondition(button.getInvisibleCondition(), buttonIdentifier);
		validateParameterBindings(button.getParameters(), buttonIdentifier);
	}

	@Override
	public void visitForm(@Nonnull Form form, boolean parentVisible, boolean parentEnabled) {
		String formIdentifier = form.getWidgetId();
		if (formIdentifier == null) {
			formIdentifier = "A Form";
		}
		else {
			formIdentifier = "Form " + formIdentifier;
		}
		validateCondition(form.getDisabledCondition(), formIdentifier);
		validateCondition(form.getInvisibleCondition(), formIdentifier);
		validateSize(form, formIdentifier);
		validateMessageExpressions(form.getLocalisedBorderTitle(), formIdentifier, BORDER_TITLE);
		validateCollapsible(form.getCollapsible(),
								form.getBorderTitle(),
								form.getPixelHeight(),
								form.getPercentageHeight(),
								formIdentifier);
	}

	@Override
	public void visitFormColumn(@Nonnull FormColumn column, boolean parentVisible, boolean parentEnabled) {
		String columnIdentifer = "A form column";
		validatePositive(column.getPixelWidth(), columnIdentifer, "pixelWidth");
		validatePercentage(column.getPercentageWidth(), columnIdentifer, "percentageWidth");
		validateResponsive(column.getResponsiveWidth(), columnIdentifer, "responsiveWidth");
		validateResponsive(column.getSm(), columnIdentifer, "sm");
		validateResponsive(column.getMd(), columnIdentifer, "md");
		validateResponsive(column.getLg(), columnIdentifer, "lg");
		validateResponsive(column.getXl(), columnIdentifer, "xl");
	}

	@Override
	public void visitFormRow(@Nonnull FormRow row, boolean parentVisible, boolean parentEnabled) {
		if (row.getItems().isEmpty()) {
			throw new MetaDataException("A form row in " + viewIdentifier + " is empty (has not items declared).");
		}
	}

	@Override
	public void visitFormItem(@Nonnull FormItem item, boolean parentVisible, boolean parentEnabled) {
		// TODO Implement FormItem validation
	}

	@Override
	public void visitGeometry(@Nonnull Geometry geometry, boolean parentVisible, boolean parentEnabled) {
		String geometryIdentifier = "Geometry " + geometry.getBinding();
		validateBinding(dataWidgetBinding,
							geometry.getBinding(),
							true,
							false,
							false,
							true,
							geometryIdentifier,
							AttributeType.geometry);
		validateCondition(geometry.getDisabledCondition(), geometryIdentifier);
		validateCondition(geometry.getInvisibleCondition(), geometryIdentifier);
		validateSize(geometry, geometryIdentifier);
	}

	@Override
	public void visitedGeometry(@Nonnull Geometry geometry, boolean parentVisible, boolean parentEnabled) {
		// nothing to validate
	}

	@Override
	public void visitGeometryMap(@Nonnull GeometryMap geometry, boolean parentVisible, boolean parentEnabled) {
		String geometryIdentifier = "GeometryMap " + geometry.getBinding();
		validateBinding(null,
							geometry.getBinding(),
							true,
							false,
							false,
							true,
							geometryIdentifier,
							AttributeType.geometry);
		validateCondition(geometry.getDisabledCondition(), geometryIdentifier);
		validateCondition(geometry.getInvisibleCondition(), geometryIdentifier);
		validateSize(geometry, geometryIdentifier);
	}

	@Override
	public void visitedGeometryMap(@Nonnull GeometryMap geometry, boolean parentVisible, boolean parentEnabled) {
		// nothing to validate
	}

	@Override
	public void visitMap(@Nonnull MapDisplay map, boolean parentVisible, boolean parentEnabled) {
		String geometryIdentifier = "Map with model " + map.getModelName();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean modelNameMissing = (map.getModelName() == null);
		if (modelNameMissing) {
			throw new MetaDataException(geometryIdentifier + IN + viewIdentifier + " - modelName is required.");
		}
		validateSize(map, geometryIdentifier);
		validateCondition(map.getInvisibleCondition(), geometryIdentifier);
		validateMapModelName(map.getModelName(), geometryIdentifier);
	}

	@Override
	public void visitChart(@Nonnull Chart chart, boolean parentVisible, boolean parentEnabled) {
		String modelName = chart.getModelName();
		ChartBuilderMetaData model = chart.getModel();
		String chartIdentifier = "Chart" + ((model == null) ? ((modelName == null) ? " with no model" : " with model named " + modelName) : " with model label " + model.getLabel());
		if (((modelName == null) && (model == null)) ||
				((modelName != null) && (model != null))) {
			throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " requires a modelName or a model but not both.");
		}
		validateSize(chart, chartIdentifier);
		validateCondition(chart.getInvisibleCondition(), chartIdentifier);
		if (modelName != null) {
			validateChartModelName(chart.getModelName(), chartIdentifier);
		}
		else if (model != null) { // either the modelName or the model is defined (validated above)
			validateChartModel(model, chartIdentifier);
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean typeMissing = (chart.getType() == null);
		if (typeMissing) {
			throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " - type is required.");
		}
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	private void validateChartModel(@Nonnull ChartBuilderMetaData model, @Nonnull String chartIdentifier) {
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean labelMissing = (model.getLabel() == null);
		if (labelMissing) {
			throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " - label is required.");
		}
		Module contextModule = null;
		try {
			contextModule = repository.getModule(customer, model.getModuleName());
		}
		catch (Exception e) {
			throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " has an invalid moduleName of " + model.getModuleName(), e);
		}
		if (contextModule == null) {
			throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " has an invalid moduleName of " + model.getModuleName());
		}

		String documentName = model.getDocumentName();
		String queryName = model.getQueryName();

		Document contextDocument = null;
		if (documentName != null) {
			try {
				contextDocument = contextModule.getDocument(customer, documentName);
			}
			catch (Exception e) {
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " has an invalid documentName of " + documentName, e);
			}
		}
		else if (queryName != null) {
			MetaDataQueryDefinition query = contextModule.getMetaDataQuery(queryName);
			if (query == null) {
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " has an invalid queryName of " + queryName);
			}
			Module queryDocumentModule = query.getDocumentModule(customer);
			contextDocument = queryDocumentModule.getDocument(customer, query.getDocumentName());
		}
		else {
			throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " needs either a documentName or queryName");
		}

		String categoryBinding = model.getCategoryBinding();
		validateBinding(contextModule,
							contextDocument,
							null,
							categoryBinding,
							true,
							false,
							false,
							true,
							"The category binding of " + chartIdentifier);

		String valueBinding = model.getValueBinding();
		Class<?> type = validateBinding(contextModule,
											contextDocument,
											null,
											valueBinding,
											true,
											false,
											false,
											true,
											"The value binding of " + chartIdentifier);

		AggregateFunction function = model.getValueFunction();
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, contextModule, contextDocument, valueBinding);
		Attribute attribute = target.getAttribute();

		// check for numeric value if no value function is defined
		if (function == null) { // we need a number here
			if (attribute == null) { // implicit attribute
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier +
												" has an invalid value binding of " + valueBinding +
												" to an implicit attribute");
			}
			else if (! Number.class.isAssignableFrom(type)) {
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier +
						" has an invalid value binding of " + valueBinding +
						" to a non-numeric attribute");

			}
		}
		// check that aggregate function can be numeric, otherwise must be count
		else {
			if (! AggregateFunction.Count.equals(function)) {
				String invalidFunctionType = null;
				if (attribute == null) { // implicit attribute
					invalidFunctionType = "an implicit attribute";
				}
				else {
					if (! Number.class.isAssignableFrom(type)) {
						invalidFunctionType = "a non-numeric type of " + type;
					}
				}
				if (invalidFunctionType != null) {
					throw new MetaDataException(chartIdentifier + IN + viewIdentifier +
													" has an invalid valueFunction of " + function +
													" for a value binding which is to " + invalidFunctionType);
				}
			}
		}

		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean temporalBucketTypeMissing = (model.getCategoryBucket() instanceof TemporalBucketMetaData temporalBucket) &&
												(temporalBucket.getType() == null);
		if (temporalBucketTypeMissing) {
			throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " - type is required for temporalBucket.");
		}
		ChartBuilderTopMetaData top = model.getTop();
		if (top != null) {
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean byMissing = (top.getBy() == null);
			if (byMissing) {
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " - by is required for top.");
			}
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean sortMissing = (top.getSort() == null);
			if (sortMissing) {
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " - sort is required for top.");
			}
		}
		ChartBuilderOrderMetaData order = model.getOrder();
		if (order != null) {
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean byMissing = (order.getBy() == null);
			if (byMissing) {
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " - by is required for order.");
			}
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean sortMissing = (order.getSort() == null);
			if (sortMissing) {
				throw new MetaDataException(chartIdentifier + IN + viewIdentifier + " - sort is required for order.");
			}
		}
	}

	@Override
	public void visitHBox(@Nonnull HBox hbox, boolean parentVisible, boolean parentEnabled) {
		String borderTitle = hbox.getBorderTitle();
		String id = hbox.getWidgetId();
		String boxIdentifier = ((id == null) ? "A HBox" : "HBox " + id) + ((borderTitle == null) ? "" : " titled " + borderTitle);
		validateSize(hbox, boxIdentifier);
		validateCondition(hbox.getInvisibleCondition(), boxIdentifier);
		validateMessageExpressions(hbox.getLocalisedBorderTitle(), boxIdentifier, BORDER_TITLE);
		validateCollapsible(hbox.getCollapsible(),
								hbox.getBorderTitle(),
								hbox.getPixelHeight(),
								hbox.getPercentageHeight(),
								boxIdentifier);
	}

	@Override
	public void visitHTML(@Nonnull HTML html, boolean parentVisible, boolean parentEnabled) {
		String binding = html.getBinding();
		String htmlIdentifier = "HTML " + html.getBinding();
		if (dataWidgetBinding != null) {
			htmlIdentifier += IN + dataWidgetIdentifier;
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean pixelWidthMissing = (html.getPixelWidth() == null);
		if (pixelWidthMissing) {
			throw new MetaDataException(htmlIdentifier + IN + viewIdentifier + " - pixelWidth is required.");
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean pixelHeightMissing = (html.getPixelHeight() == null);
		if (pixelHeightMissing) {
			throw new MetaDataException(htmlIdentifier + IN + viewIdentifier + " - pixelHeight is required.");
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							htmlIdentifier,
							AttributeType.markup);
		validateCondition(html.getDisabledCondition(), htmlIdentifier);
		validateCondition(html.getInvisibleCondition(), htmlIdentifier);
		validateSize(html, htmlIdentifier);
	}

	@Override
	public void visitBlurb(@Nonnull Blurb blurb,
							boolean parentVisible,
							boolean parentEnabled) {
		String blurbIdentifier = "A Blurb";
		if (dataWidgetBinding != null) {
			blurbIdentifier += IN + dataWidgetIdentifier;
		}
		String markup = blurb.getMarkup();
		if (markup == null) {
			throw new MetaDataException(blurbIdentifier + IN + viewIdentifier + " has no markup specified.");
		}
		validateMessageExpressions(blurb.getLocalisedMarkup(), blurbIdentifier, "markup");
		validateCondition(blurb.getInvisibleCondition(), blurbIdentifier);
		validateSize(blurb, blurbIdentifier);
	}

	@Override
	public void visitLabel(@Nonnull Label label, boolean parentVisible, boolean parentEnabled) {
		String labelIdentifier = "A Label";
		if (dataWidgetBinding != null) {
			labelIdentifier += IN + dataWidgetIdentifier;
		}

		validateBinding(dataWidgetBinding,
							label.getBinding(),
							false,
							false,
							false,
							true,
							labelIdentifier);
		validateBinding(dataWidgetBinding,
							label.getFor(),
							false,
							false,
							false,
							false,
							labelIdentifier);
		validateMessageExpressions(label.getLocalisedValue(), labelIdentifier, "a value");
		validateCondition(label.getInvisibleCondition(), labelIdentifier);
		validateSize(label, labelIdentifier);
	}

	@Override
	public void visitListGrid(@Nonnull ListGrid grid, boolean parentVisible, boolean parentEnabled) {
		String queryName = grid.getQueryName();
		String modelName = grid.getModelName();
		String listGridIdentifier = "ListGrid " + ((modelName != null) ? modelName : queryName);
		validateSize(grid, listGridIdentifier);
		validateCondition(grid.getDisabledCondition(), listGridIdentifier);
		validateCondition(grid.getInvisibleCondition(), listGridIdentifier);
		validateCondition(grid.getDisableAddCondition(), listGridIdentifier);
		validateCondition(grid.getDisableEditCondition(), listGridIdentifier);
		validateCondition(grid.getDisableZoomCondition(), listGridIdentifier);
		validateCondition(grid.getDisableRemoveCondition(), listGridIdentifier);
		validateCondition(grid.getPostRefreshCondition(), listGridIdentifier);
		validateBinding(null, grid.getSelectedIdBinding(), false, false, false, true, listGridIdentifier, AttributeType.id);
		Document drivingDocument = validateQueryOrModel(queryName, modelName, listGridIdentifier);
		validateFilterParameterBindings(grid.getFilterParameters(), listGridIdentifier, drivingDocument);
		validateParameterBindings(grid.getParameters(), listGridIdentifier);
		validateNoColonInFilterParameter(grid.getFilterParameters(), listGridIdentifier);
		validateNoColonInParameter(grid.getParameters(), listGridIdentifier);
	}

	@Override
	public void visitListRepeater(@Nonnull ListRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		String queryName = repeater.getQueryName();
		String modelName = repeater.getModelName();
		String listRepeaterIdentifier = "ListRepeater " + ((modelName != null) ? modelName : queryName);
		validateSize(repeater, listRepeaterIdentifier);
		validateCondition(repeater.getInvisibleCondition(), listRepeaterIdentifier);
		validateCondition(repeater.getPostRefreshCondition(), listRepeaterIdentifier);
		Document drivingDocument = validateQueryOrModel(queryName, modelName, listRepeaterIdentifier);
		validateFilterParameterBindings(repeater.getFilterParameters(), listRepeaterIdentifier, drivingDocument);
		validateParameterBindings(repeater.getParameters(), listRepeaterIdentifier);
		validateNoColonInFilterParameter(repeater.getFilterParameters(), listRepeaterIdentifier);
		validateNoColonInParameter(repeater.getParameters(), listRepeaterIdentifier);
	}

	@Override
	public void visitTreeGrid(@Nonnull TreeGrid grid, boolean parentVisible, boolean parentEnabled) {
		String queryName = grid.getQueryName();
		String modelName = grid.getModelName();
		String treeGridIdentifier = "TreeGrid " + ((modelName != null) ? modelName : queryName);
		validateSize(grid, treeGridIdentifier);
		validateCondition(grid.getDisabledCondition(), treeGridIdentifier);
		validateCondition(grid.getInvisibleCondition(), treeGridIdentifier);
		validateCondition(grid.getDisableAddCondition(), treeGridIdentifier);
		validateCondition(grid.getDisableEditCondition(), treeGridIdentifier);
		validateCondition(grid.getDisableZoomCondition(), treeGridIdentifier);
		validateCondition(grid.getDisableRemoveCondition(), treeGridIdentifier);
		validateCondition(grid.getPostRefreshCondition(), treeGridIdentifier);
		validateBinding(null, grid.getSelectedIdBinding(), false, false, false, true, treeGridIdentifier, AttributeType.id);
		validateBinding(null, grid.getRootIdBinding(), false, false, false, true, treeGridIdentifier);
		Document drivingDocument = validateQueryOrModel(queryName, modelName, treeGridIdentifier);
		validateFilterParameterBindings(grid.getFilterParameters(), treeGridIdentifier, drivingDocument);
		validateParameterBindings(grid.getParameters(), treeGridIdentifier);
		validateNoColonInFilterParameter(grid.getFilterParameters(), treeGridIdentifier);
		validateNoColonInParameter(grid.getParameters(), treeGridIdentifier);
	}

	@Override
	public void visitListMembership(@Nonnull ListMembership membership, boolean parentVisible, boolean parentEnabled) {
		String membershipIdentifier = "ListMembership " + membership.getBinding();
		validateBinding(null,
							membership.getBinding(),
							true,
							false,
							true,
							false,
							membershipIdentifier,
							AttributeType.collection,
							AttributeType.inverseMany);
		validateCondition(membership.getDisabledCondition(), membershipIdentifier);
		validateCondition(membership.getInvisibleCondition(), membershipIdentifier);
		validateSize(membership, membershipIdentifier);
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
		String comparisonIdentifier = "Comparison " + comparison.getBinding();
		validateBinding(null,
							comparison.getBinding(),
							true,
							true,
							false,
							false,
							comparisonIdentifier,
							AttributeType.association);
		validateCondition(comparison.getDisabledCondition(), comparisonIdentifier);
		validateCondition(comparison.getInvisibleCondition(), comparisonIdentifier);
		validateComparisonModelName(comparison.getModelName(), comparisonIdentifier);
		validateSize(comparison, comparisonIdentifier);
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitLookupDescription(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		String binding = lookup.getBinding();
		String descriptionBinding = lookup.getDescriptionBinding();
		String lookupIdentifier = "LookupDescription " + binding;
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean descriptionBindingMissing = (descriptionBinding == null);
		if (descriptionBindingMissing) {
			throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " - descriptionBinding is required.");
		}
		validateSize(lookup, lookupIdentifier);
		// A lookupDescription in a data grid bound to an aggregated collection
		// doesn't have to have a binding
		validateBinding(dataWidgetBinding,
							binding,
							(dataWidgetBinding == null),
							false,
							false,
							false,
							lookupIdentifier,
							AttributeType.association,
							AttributeType.inverseOne);
		validateBinding(dataWidgetBinding,
							// binding can be null if dataGridBinding is set and this
							// is a lookup to the elements in the collection
							(binding == null) ? descriptionBinding : BindUtil.createCompoundBinding(binding, descriptionBinding),
							true,
							false,
							false,
							true,
							lookupIdentifier);
		validateCondition(lookup.getDisabledCondition(), lookupIdentifier);
		validateCondition(lookup.getInvisibleCondition(), lookupIdentifier);
		validateCondition(lookup.getDisablePickCondition(), lookupIdentifier);
		validateCondition(lookup.getDisableEditCondition(), lookupIdentifier);
		validateCondition(lookup.getDisableAddCondition(), lookupIdentifier);
		validateCondition(lookup.getDisableClearCondition(), lookupIdentifier);
		String modelName = lookup.getModelName();
		String queryName = lookup.getQuery();
		Document drivingDocument = (modelName == null) ?
				validateQueryName(queryName, lookupIdentifier) :
				validateQueryOrModel(queryName, modelName, lookupIdentifier);
		validateFilterParameterBindings(lookup.getFilterParameters(), lookupIdentifier, drivingDocument);
		validateParameterBindings(lookup.getParameters(), lookupIdentifier);
		validateNoColonInFilterParameter(lookup.getFilterParameters(), lookupIdentifier);
		validateNoColonInParameter(lookup.getParameters(), lookupIdentifier);

		// determine the columns that will be used
		List<MetaDataQueryColumn> columns;
		if (modelName != null) {
			if (drivingDocument == null) {
				throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " requires a model with a driving document.");
			}
			String fullBinding = binding;
			if (dataWidgetBinding != null) {
				if (binding == null) {
					fullBinding = dataWidgetBinding;
				}
				else {
					fullBinding = BindUtil.createCompoundBinding(dataWidgetBinding, binding);
				}
			}
			if (fullBinding == null) {
				throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " - binding is required.");
			}
			TargetMetaData target = Binder.getMetaDataForBinding(customer, module, document, fullBinding);
			Relation relation = (Relation) Objects.requireNonNull(target.getAttribute());
			Document targetDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), relation);
			if ((! targetDocument.getName().equals(drivingDocument.getName())) ||
					(! targetDocument.getOwningModuleName().equals(drivingDocument.getOwningModuleName()))) {
				throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " model must drive the lookup target document.");
			}
			columns = Objects.requireNonNull(repository.getListModel(customer, document, modelName, false)).getColumns();
		}
		else {
			MetaDataQueryDefinition query = null;
			if (queryName != null) {
				query = module.getNullSafeMetaDataQuery(queryName);
			}
			else {
				// NB Use getMetaDataForBinding() to ensure we find attributes from base documents inherited
				String fullBinding = binding;
				if (dataWidgetBinding != null) {
					if (binding == null) {
						fullBinding = dataWidgetBinding;
					}
					else {
						fullBinding = BindUtil.createCompoundBinding(dataWidgetBinding, binding);
					}
				}
				if (fullBinding == null) {
					throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " - binding is required.");
				}
				TargetMetaData target = Binder.getMetaDataForBinding(customer, module, document, fullBinding);
				Relation relation = (Relation) target.getAttribute();
				// This should never happen as shit was validated above
				if (relation == null) {
					throw new MetaDataException(fullBinding + " doesn't point to an attribute from document " + document.getName());
				}
				Module lookupModule = BindUtil.getLookupModule(customer, module, target.getDocument(), relation);
				queryName = (relation instanceof Reference reference) ? reference.getQueryName() : null;
				if (queryName != null) {
					query = lookupModule.getNullSafeMetaDataQuery(queryName);
				}
				else {
					query = lookupModule.getDocumentDefaultQuery(customer, relation.getDocumentName());
				}
			}

			columns = query.getColumns();
		}

		// validate drop down columns and description binding
		List<LookupDescriptionColumn> dropDownColumns = lookup.getDropDownColumns();
		LinkedHashSet<String> testColumns = new LinkedHashSet<>(dropDownColumns.size());
		for (LookupDescriptionColumn dropDownColumn : dropDownColumns) {
			String dropDownColumnName = dropDownColumn.getName();
			if (! Bean.BIZ_KEY.equals(dropDownColumnName)) {
				testColumns.add(dropDownColumnName);
			}
		}
		boolean foundLookupDescription = Bean.BIZ_KEY.equals(descriptionBinding);

		for (MetaDataQueryColumn column : columns) {
			String alias = column.getName();
			if (alias == null) {
				alias = column.getBinding();
			}
			MetaDataQueryProjectedColumn projectedColumn = (column instanceof MetaDataQueryProjectedColumn projected) ?
																projected :
																null;
			if (testColumns.contains(alias)) {
				if ((projectedColumn != null) && (! projectedColumn.isProjected())) {
					throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " has a drop down column of " + alias + " which is not projected in the query or model.");
				}
				testColumns.remove(alias);
			}
			if ((! foundLookupDescription) && descriptionBinding.equals(alias)) {
				if ((projectedColumn != null) && (! projectedColumn.isProjected())) {
					throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " has a description binding of " + alias + " which is not projected in the query or model.");
				}
				foundLookupDescription = true;
			}
		}

		if (! foundLookupDescription) {
			throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " has a description binding of " + descriptionBinding + " which is not defined in the query or model.");
		}
		if (! testColumns.isEmpty()) {
			throw new MetaDataException(lookupIdentifier + IN + viewIdentifier + " has a drop down column of " + testColumns.iterator().next() + " which is not defined in the query or model.");
		}
	}

	@Override
	public void visitedLookupDescription(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitParameter(@Nonnull Parameter parameter, boolean parentVisible, boolean parentEnabled) {
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean nameMissing = (parameter.getName() == null);
		if (nameMissing) {
			throw new MetaDataException(PARAMETER_PREFIX + parameter.getName() + IN + viewIdentifier + " - name is required.");
		}
		// Check that value or valueBinding is populated
		if ((parameter.getValue() == null) && (parameter.getValueBinding() == null)) {
			throw new MetaDataException(PARAMETER_PREFIX + parameter.getName() + " requires either a value or a valueBinding.");
		}
	}

	@Override
	public void visitFilterParameter(@Nonnull FilterParameter parameter, boolean parentVisible, boolean parentEnabled) {
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean filterBindingMissing = (parameter.getFilterBinding() == null);
		if (filterBindingMissing) {
			throw new MetaDataException("Filter Parameter " + parameter.getFilterBinding() + IN + viewIdentifier + " - filterBinding is required.");
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean operatorMissing = (parameter.getOperator() == null);
		if (operatorMissing) {
			throw new MetaDataException("Filter Parameter " + parameter.getFilterBinding() + IN + viewIdentifier + " - operator is required.");
		}
		// Check that value or valueBinding is populated for pertinent operators
		FilterOperator operator = parameter.getOperator();
		if ((! FilterOperator.isNull.equals(operator)) &&
				(! FilterOperator.notNull.equals(operator)) &&
				(parameter.getValue() == null) &&
				(parameter.getValueBinding() == null)) {
			throw new MetaDataException("Filter Parameter " + parameter.getFilterBinding() + " requires either a value or a valueBinding for operator " + parameter.getOperator());
		}
	}

	@Override
	public void visitPassword(@Nonnull Password password, boolean parentVisible, boolean parentEnabled) {
		String binding = password.getBinding();
		String passwordIdentifier = "Password " + binding;
		if (dataWidgetBinding != null) {
			passwordIdentifier += IN + dataWidgetIdentifier;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							passwordIdentifier,
							AttributeType.text);
		validateCondition(password.getDisabledCondition(), passwordIdentifier);
		validateCondition(password.getInvisibleCondition(), passwordIdentifier);
		validateSize(password, passwordIdentifier);
	}

	@Override
	public void visitedPassword(@Nonnull Password password,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitProgressBar(@Nonnull ProgressBar progressBar, boolean parentVisible, boolean parentEnabled) {
		String progressBarIdentifier = "ProgressBar " + progressBar.getBinding();
		validateBinding(null,
							progressBar.getBinding(),
							true,
							false,
							false,
							true,
							progressBarIdentifier);
		validateCondition(progressBar.getInvisibleCondition(), progressBarIdentifier);
		validateSize(progressBar, progressBarIdentifier);
	}

	@Override
	public void visitRadio(@Nonnull Radio radio, boolean parentVisible, boolean parentEnabled) {
		String binding = radio.getBinding();
		String radioIdentifier = "Radio " + binding;
		if (dataWidgetBinding != null) {
			radioIdentifier += IN + dataWidgetIdentifier;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							true,
							false,
							radioIdentifier,
							AttributeType.enumeration,
							AttributeType.text,
							AttributeType.association,
							AttributeType.inverseOne,
							AttributeType.bool,
							AttributeType.integer,
							AttributeType.longInteger);
		validateCondition(radio.getDisabledCondition(), radioIdentifier);
		validateCondition(radio.getInvisibleCondition(), radioIdentifier);
		validateSize(radio, radioIdentifier);
	}

	@Override
	public void visitedRadio(@Nonnull Radio radio,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitRichText(@Nonnull RichText richText, boolean parentVisible, boolean parentEnabled) {
		String binding = richText.getBinding();
		String richTextIdentifier = "RichText " + binding;
		if (dataWidgetBinding != null) {
			richTextIdentifier += IN + dataWidgetIdentifier;
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean pixelWidthMissing = (richText.getPixelWidth() == null);
		if (pixelWidthMissing) {
			throw new MetaDataException(richTextIdentifier + IN + viewIdentifier + " - pixelWidth is required.");
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean pixelHeightMissing = (richText.getPixelHeight() == null);
		if (pixelHeightMissing) {
			throw new MetaDataException(richTextIdentifier + IN + viewIdentifier + " - pixelHeight is required.");
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean minPixelHeightMissing = (richText.getMinPixelHeight() == null);
		if (minPixelHeightMissing) {
			throw new MetaDataException(richTextIdentifier + IN + viewIdentifier + " - minPixelHeight is required.");
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean maxPixelHeightMissing = (richText.getMaxPixelHeight() == null);
		if (maxPixelHeightMissing) {
			throw new MetaDataException(richTextIdentifier + IN + viewIdentifier + " - maxPixelHeight is required.");
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							richTextIdentifier,
							AttributeType.memo,
							AttributeType.markup);
		validateCondition(richText.getDisabledCondition(), richTextIdentifier);
		validateCondition(richText.getInvisibleCondition(), richTextIdentifier);
		validateSize(richText, richTextIdentifier);
	}

	@Override
	public void visitedRichText(@Nonnull RichText richText,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitSlider(@Nonnull Slider slider, boolean parentVisible, boolean parentEnabled) {
		String binding = slider.getBinding();
		String sliderIdentifier = "Slider " + binding;
		if (dataWidgetBinding != null) {
			sliderIdentifier += IN + dataWidgetBinding;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							sliderIdentifier);
		validateCondition(slider.getDisabledCondition(), sliderIdentifier);
		validateCondition(slider.getInvisibleCondition(), sliderIdentifier);
		validateSize(slider, sliderIdentifier);
	}

	@Override
	public void visitedSlider(@Nonnull Slider slider,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitSpacer(@Nonnull Spacer spacer) {
		String spacerIdentifier = "A Spacer";
		validateCondition(spacer.getInvisibleCondition(), spacerIdentifier);
		validateSize(spacer, spacerIdentifier);
	}

	@Override
	public void visitSpinner(@Nonnull Spinner spinner, boolean parentVisible, boolean parentEnabled) {
		String binding = spinner.getBinding();
		String spinnerIdentifier = "Spinner " + binding;
		if (dataWidgetBinding != null) {
			spinnerIdentifier += IN + dataWidgetBinding;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							spinnerIdentifier);
		validateCondition(spinner.getDisabledCondition(), spinnerIdentifier);
		validateCondition(spinner.getInvisibleCondition(), spinnerIdentifier);
		validateSize(spinner, spinnerIdentifier);
	}

	@Override
	public void visitedSpinner(@Nonnull Spinner spinner,
								boolean parentVisible,
								boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitStaticImage(@Nonnull StaticImage image, boolean parentVisible, boolean parentEnabled) {
		String imageIdentifier = "StaticImage " + image.getRelativeFile();
		validateCondition(image.getInvisibleCondition(), imageIdentifier);
		validateSize(image, imageIdentifier);
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitLink(@Nonnull Link link, boolean parentVisible, boolean parentEnabled) {
		final String linkIdentifier = "Link " + link.getValue();
		validateCondition(link.getInvisibleCondition(), linkIdentifier);
		validateSize(link, linkIdentifier);

		new ReferenceProcessor() {
			@SuppressWarnings("synthetic-access")
			private @Nullable ModuleImpl validateReferenceModuleName(@Nonnull String referenceModuleName,
																		@Nonnull String referenceDescription) {
				ModuleImpl result = null;

				if (referenceModuleName.indexOf('{') < 0) {
					try {
						result = (ModuleImpl) repository.getModule(customer, referenceModuleName);
						if (result == null) {
							throw new MetaDataException("Module " + referenceModuleName + DNE);
						}
					}
					catch (Exception e) {
						throw new MetaDataException(linkIdentifier + IN +
														viewIdentifier + HAS +
														referenceDescription + " reference with an invalid module of " +
														referenceModuleName, e);
					}
				}

				return result;
			}

			@SuppressWarnings("synthetic-access")
			private @Nullable DocumentImpl validateReferenceDocumentName(@Nonnull ModuleImpl referenceModule,
																		@Nonnull String referenceDocumentName,
																		@Nonnull String referenceDescription) {
				DocumentImpl result = null;

				if (referenceDocumentName.indexOf('{') < 0) {
					try {
						result = (DocumentImpl) referenceModule.getDocument(customer, referenceDocumentName);
					}
					catch (Exception e) {
						throw new MetaDataException(linkIdentifier + IN +
														viewIdentifier + HAS +
														referenceDescription + " reference with an invalid document of " +
														referenceModule.getName() + '.' + referenceDocumentName, e);
					}
				}

				return result;
			}

			@SuppressWarnings("synthetic-access")
			private @Nullable TargetMetaData validateReferenceBinding(@Nullable String referenceBinding,
																			@Nonnull String referenceDescription) {
				String bindingToTest = referenceBinding;
				if (dataWidgetBinding != null) {
					if (referenceBinding == null) {
						bindingToTest = dataWidgetBinding;
					}
					else {
						bindingToTest = BindUtil.createCompoundBinding(dataWidgetBinding, referenceBinding);
					}
				}

				TargetMetaData result = null;
				// NB bindingToTest can be null when a link to an edit view for a new document instance
				// and the link is NOT in a grid container column
				if (bindingToTest != null) {
					try {
						result = BindUtil.getMetaDataForBinding(customer, module, document, bindingToTest);
					}
					catch (MetaDataException e) {
						throw new MetaDataException(linkIdentifier + IN + viewIdentifier +
														HAS + referenceDescription +
														" reference with an invalid binding of " + referenceBinding, e);
					}
				}

				return result;
			}

			@Override
			public void processResourceReference(@Nonnull ResourceReference reference) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean relativeFileMissing = (reference.getRelativeFile() == null);
				if (relativeFileMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - relativeFile is required for a resource reference.");
				}
			}

			@Override
			@SuppressWarnings("synthetic-access")
			public void processReportReference(@Nonnull ReportReference reference) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean moduleNameMissing = (reference.getModuleName() == null);
				if (moduleNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - moduleName is required for a report reference.");
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean documentNameMissing = (reference.getDocumentName() == null);
				if (documentNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - documentName is required for a report reference.");
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean reportNameMissing = (reference.getReportName() == null);
				if (reportNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - reportName is required for a report reference.");
				}
				ModuleImpl reportModule = validateReferenceModuleName(reference.getModuleName(),
																	"a report");
				if (reportModule != null) { // valid module name with no '{'
					DocumentImpl reportDocument = validateReferenceDocumentName(reportModule,
																				reference.getDocumentName(),
																				"a report");
					if (reportDocument != null) { // valid module name with no '{'
						try {
							if (repository.getReportFileName(customer, reportDocument, reference.getReportName()) == null) {
								throw new IllegalStateException("Report DNE");
							}
						}
						catch (Exception e) { // could be NPE or IllegalArgument etc etc
							throw new MetaDataException(linkIdentifier + IN + viewIdentifier +
															" has a report reference with an invalid report name of " +
															reportModule.getName() + '.' +
															reportDocument.getName() + '.' +
															reference.getReportName(), e);
						}
					}
				}
				validateParameterBindings(reference.getParameters(), linkIdentifier);
			}

			@Override
			@SuppressWarnings("synthetic-access")
			public void processQueryListViewReference(@Nonnull QueryListViewReference reference) {
				try {
					if (module.getMetaDataQuery(reference.getQueryName()) == null) {
						throw new IllegalStateException("No such query");
					}
				}
				catch (Exception e) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier +
													" has a query list view reference with an invalid query name of " +
													reference.getQueryName(), e);
				}
			}

			@Override
			public void processImplicitActionReference(@Nonnull ImplicitActionReference reference) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean implicitActionNameMissing = (reference.getImplicitActionName() == null);
				if (implicitActionNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - implicitActionName is required for an implicit action reference.");
				}
			}

			@Override
			public void processExternalReference(@Nonnull ExternalReference reference) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean hrefMissing = (reference.getHref() == null);
				if (hrefMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - href is required for an external reference.");
				}
			}

			@Override
			public void processEditViewReference(@Nonnull EditViewReference reference) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean moduleNameMissing = (reference.getModuleName() == null);
				if (moduleNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - moduleName is required for an edit view reference.");
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean documentNameMissing = (reference.getDocumentName() == null);
				if (documentNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - documentName is required for an edit view reference.");
				}
				ModuleImpl viewModule = validateReferenceModuleName(reference.getModuleName(), EDIT_VIEW_DESCRIPTION);
				if (viewModule != null) { // valid module name with no '{'
					validateReferenceDocumentName(viewModule,
													reference.getDocumentName(),
													EDIT_VIEW_DESCRIPTION);
				}
				validateReferenceBinding(reference.getBinding(), EDIT_VIEW_DESCRIPTION);
			}

			@Override
			public void processDefaultListViewReference(@Nonnull DefaultListViewReference reference) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean moduleNameMissing = (reference.getModuleName() == null);
				if (moduleNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - moduleName is required for a default list view reference.");
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean documentNameMissing = (reference.getDocumentName() == null);
				if (documentNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - documentName is required for a default list view reference.");
				}
				ModuleImpl viewModule = validateReferenceModuleName(reference.getModuleName(), EDIT_VIEW_DESCRIPTION);
				if (viewModule != null) { // valid module name with no '{'
					validateReferenceDocumentName(viewModule,
													reference.getDocumentName(),
													EDIT_VIEW_DESCRIPTION);
				}
			}

			@Override
			public void processContentReference(@Nonnull ContentReference reference) {
				String widgetidentifier = linkIdentifier + " with a content reference";
				if (dataWidgetBinding != null) {
					widgetidentifier += IN + dataWidgetIdentifier;
				}
				validateBinding(dataWidgetBinding,
									reference.getBinding(),
									true,
									false,
									false,
									true,
									widgetidentifier,
									AttributeType.content);
			}

			@Override
			@SuppressWarnings("synthetic-access")
			public void processActionReference(@Nonnull ActionReference reference) {
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean actionNameMissing = (reference.getActionName() == null);
				if (actionNameMissing) {
					throw new MetaDataException(linkIdentifier + IN + viewIdentifier + " - action is required for an action reference.");
				}
				String widgetIdentifier = linkIdentifier + " with an action reference";
				if (dataWidgetBinding != null) { // in a repeater or grid
					widgetIdentifier += IN + dataWidgetBinding;
					String actionName = reference.getActionName();
					try {
						TargetMetaData target = validateReferenceBinding(null, "an action reference");
						if (target == null) {
							throw new MetaDataException("Target metadata for " + dataWidgetBinding + DNE);
						}
						Reference targetReference = (Reference) target.getAttribute();
						if (targetReference == null) {
							throw new MetaDataException("Target Reference " + dataWidgetBinding + DNE);
						}
						DocumentImpl targetDocument = (DocumentImpl) BindUtil.getRelatedDocument(customer, module, target.getDocument(), targetReference);

						// This is a container column of an existing row in a table/grid - so get the edit view
						ViewImpl targetView = (ViewImpl) targetDocument.getView(currentUxUi, customer, ViewType.edit.toString());
						if (targetView.getAction(actionName) == null) {
							throw new MetaDataException(actionName + DNE);
						}
					}
					catch (Exception e) {
						throw new MetaDataException(widgetIdentifier + IN + viewIdentifier + " references a non-existent action " + actionName, e);
					}
				}
				else {
					validateActionName(reference.getActionName(), widgetIdentifier);
				}
			}
		}.process(link.getReference());
	}

	@Override
	public void visitTab(@Nonnull Tab tab, boolean parentVisible, boolean parentEnabled) {
		String tabIdentifier = "Tab " + tab.getTitle();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean titleMissing = (tab.getTitle() == null);
		if (titleMissing) {
			throw new MetaDataException(tabIdentifier + IN + viewIdentifier + " - title is required.");
		}
		validateCondition(tab.getDisabledCondition(), tabIdentifier);
		validateCondition(tab.getInvisibleCondition(), tabIdentifier);
		validateMessageExpressions(tab.getLocalisedTitle(), tabIdentifier, "title");
	}

	@Override
	public void visitTabPane(@Nonnull TabPane tabPane, boolean parentVisible, boolean parentEnabled) {
		String tabPaneIdentifier = tabPane.getWidgetId();
		if (tabPaneIdentifier != null) {
			tabPaneIdentifier = "TabPane " + tabPaneIdentifier;
		}
		else {
			tabPaneIdentifier = "A TabPane";
		}
		validateSize(tabPane, tabPaneIdentifier);
		validateCondition(tabPane.getDisabledCondition(), tabPaneIdentifier);
		validateCondition(tabPane.getInvisibleCondition(), tabPaneIdentifier);
		validateBinding(null,
							tabPane.getSelectedTabIndexBinding(),
							false,
							false,
							false,
							true,
							"The [selectedTabIndexBinding] of " + tabPaneIdentifier,
							AttributeType.integer,
							AttributeType.longInteger);
	}

	@Override
	public void visitTextArea(@Nonnull TextArea text, boolean parentVisible, boolean parentEnabled) {
		String binding = text.getBinding();
		String textIdentifier = "TextArea " + binding;
		if (dataWidgetBinding != null) {
			textIdentifier += IN + dataWidgetBinding;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							textIdentifier);
		validateCondition(text.getDisabledCondition(), textIdentifier);
		validateCondition(text.getInvisibleCondition(), textIdentifier);
		validateSize(text, textIdentifier);
	}

	@Override
	public void visitedTextArea(@Nonnull TextArea text,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}

	@Override
	public void visitTextField(@Nonnull TextField text, boolean parentVisible, boolean parentEnabled) {
		String binding = text.getBinding();
		String textIdentifier = "Text " + binding;
		if (dataWidgetBinding != null) {
			textIdentifier += IN + dataWidgetBinding;
		}
		validateBinding(dataWidgetBinding,
							binding,
							true,
							false,
							false,
							true,
							textIdentifier);
		validateCondition(text.getDisabledCondition(), textIdentifier);
		validateCondition(text.getInvisibleCondition(), textIdentifier);
		validateSize(text, textIdentifier);
	}

	@Override
	public void visitedTextField(@Nonnull TextField text,
									boolean parentVisible,
									boolean parentEnabled) {
		// do nothing
	}


	@Override
	public void visitInject(@Nonnull Inject inject,
								boolean parentVisible,
								boolean parentEnabled) {
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean scriptMissing = (inject.getScript() == null);
		if (scriptMissing) {
			throw new MetaDataException("Inject" + IN + viewIdentifier + " - script is required.");
		}
	}

	@Override
	public void visitVBox(@Nonnull VBox vbox, boolean parentVisible, boolean parentEnabled) {
		String borderTitle = vbox.getBorderTitle();
		String id = vbox.getWidgetId();
		String boxIdentifier = ((id == null) ? "A VBox" : "VBox " + id) + ((borderTitle == null) ? "" : " titled " + borderTitle);
		validateSize(vbox, boxIdentifier);
		validateCondition(vbox.getInvisibleCondition(), boxIdentifier);
		validateMessageExpressions(vbox.getLocalisedBorderTitle(), boxIdentifier, BORDER_TITLE);
		validateCollapsible(vbox.getCollapsible(),
								vbox.getBorderTitle(),
								vbox.getPixelHeight(),
								vbox.getPercentageHeight(),
								boxIdentifier);
	}

	@Override
	public void visitView() {
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean titleMissing = (view.getTitle() == null);
		if (titleMissing) {
			throw new MetaDataException("The " + viewIdentifier + " - title is required.");
		}
		validateMessageExpressions(view.getLocalisedTitle(), viewIdentifier, "a title");

		List<ViewParameter> parameters = view.getParameters();
		for (ViewParameter parameter : parameters) {
			validateBinding(null,
								parameter.getBoundTo(),
								false,
								false,
								false,
								false,
								PARAMETER_PREFIX + parameter.getFromBinding() + IN + viewIdentifier);
		}

		validateActionName(view.getRefreshActionName(), viewIdentifier);
		validateCondition(view.getRefreshIfCondition(), viewIdentifier);
		if ((view.getHelpURL() != null) && (view.getHelpRelativeFileName() != null)) {
			throw new MetaDataException(viewIdentifier + " should define one of helpURL or helpRelativeFileName but not both");
		}
	}

	@Override
	public void visitedDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		dataWidgetBinding = null;
		dataWidgetIdentifier = null;
	}

	@Override
	public void visitedDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		dataWidgetBinding = null;
		dataWidgetIdentifier = null;
	}

	@Override
	public void visitedForm(@Nonnull Form form, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedFormItem(@Nonnull FormItem item, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedFormRow(@Nonnull FormRow row, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedHBox(@Nonnull HBox hbox, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedListGrid(@Nonnull ListGrid grid, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedListRepeater(@Nonnull ListRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedTreeGrid(@Nonnull TreeGrid grid, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedTab(@Nonnull Tab tab, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedTabPane(@Nonnull TabPane tabPane, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedVBox(@Nonnull VBox vbox, boolean parentVisible, boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitedView() {
		// nothing to do here
	}

	private void validateAction(@Nonnull ActionImpl action) {
		String actionIdentifier = "Action " + action.getName();

		validateCondition(action.getDisabledCondition(), actionIdentifier);
		validateCondition(action.getInvisibleCondition(), actionIdentifier);
		validateParameterBindings(action.getParameters(), actionIdentifier);

		if ((ActionShow.icon == action.getShow()) &&
				(action.getIconStyleClass() == null) &&
				(action.getRelativeIconFileName() == null)) {
			throw new MetaDataException(actionIdentifier + IN + viewIdentifier + " is set to [show] an icon but has no [iconStyleClass] or [relativeIconFileName] defined.");
		}
	}

	// validate the resource name which represents the class to load for ClassActions
	private void validateClassAction(@Nullable String resourceName) {
		if (ImplicitActionName.Print.toString().equals(resourceName)) {
			throw new MetaDataException("Name clash: Action " + resourceName + " is an implicit action name and cannot be used.");
		}
		StringBuilder key = new StringBuilder(128);
		key.append(ProvidedRepository.MODULES_NAMESPACE).append(document.getOwningModuleName()).append('/');
		key.append(document.getName()).append('/');
		key.append(ProvidedRepository.ACTIONS_NAMESPACE).append(resourceName);
		if (repository.getJavaClass(customer, key.toString()) == null) {
			throw new MetaDataException(key + " not found.");
		}
	}

	@Override
	public void visitCustomAction(@Nonnull ActionImpl action) {
		String resourceName = action.getResourceName();
		if (resourceName == null) {
			throw new MetaDataException("Custom action " + action.getName() + IN + viewIdentifier + " - className is required.");
		}
		ActionMetaData metaDataAction = repository.getMetaDataAction(customer, document, resourceName);
		if (metaDataAction == null) {
			validateClassAction(resourceName);
		}
		validateAction(action);
	}

	@Override
	public void visitAddAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitBizExportAction(@Nonnull ActionImpl action) {
		validateClassAction(action.getResourceName());
		validateAction(action);
	}

	@Override
	public void visitBizImportAction(@Nonnull ActionImpl action) {
		validateClassAction(action.getResourceName());
		validateAction(action);
	}

	@Override
	public void visitDownloadAction(@Nonnull ActionImpl action) {
		validateClassAction(action.getResourceName());
		validateAction(action);
	}

	@Override
	public void visitUploadAction(@Nonnull ActionImpl action) {
		validateClassAction(action.getResourceName());
		validateAction(action);
	}

	@Override
	public void visitCancelAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitDeleteAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitEditAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitNavigateAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitNewAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitOKAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitRemoveAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void visitReportAction(@Nonnull ActionImpl action) {
		validateAction(action);

		List<Parameter> reportParameters = action.getParameters();

		// Find the moduleName, documentName and reportFormat parameter values
		String moduleName = null;
		String documentName = null;
		String reportFormat = null;
		ParameterImpl reportEngineParameter = null;

		for (Parameter reportParameter : reportParameters) {
			String name = reportParameter.getName();
			if (AbstractWebContext.REPORT_FORMAT.equals(name)) {
				reportFormat = reportParameter.getValue();
			}
			else if (AbstractWebContext.MODULE_NAME.equals(name)) {
				moduleName = reportParameter.getValue();
			}
			else if (AbstractWebContext.DOCUMENT_NAME.equals(name)) {
				documentName = reportParameter.getValue();
			}
			else if (AbstractWebContext.REPORT_ENGINE.equals(name)) {
				reportEngineParameter = (ParameterImpl) reportParameter;
			}
		}

		Document reportDocument = null;
		if ((moduleName == null) || (documentName == null)) {
			throw new MetaDataException(REPORT_ACTION_FOR_REPORT + action.getResourceName() +
											IN_VIEW + viewIdentifier +
											" is missing moduleName and/or documentName parameters");
		}
		try {
			reportDocument = customer.getModule(moduleName).getDocument(customer, documentName);
		}
		catch (Exception e) {
			throw new MetaDataException(REPORT_ACTION_FOR_REPORT + action.getResourceName() +
											IN_VIEW + viewIdentifier +
											" does not reference a valid document of " +
											moduleName + "." + documentName,
											e);
		}

		String reportName = action.getResourceName();
		if (reportName == null) {
			throw new MetaDataException("A Report Action" + IN_VIEW + viewIdentifier + " is missing the reportName");
		}
		String fileName = repository.getReportFileName(customer, reportDocument, reportName);
		if (fileName == null) {
			throw new MetaDataException(REPORT_ACTION_FOR_REPORT + action.getResourceName() +
											IN_VIEW + viewIdentifier +
											" does not reference a Jasper or Freemarker resource");
		}

		if (reportEngineParameter == null) {
			reportEngineParameter = new ParameterImpl();
			reportEngineParameter.setName(AbstractWebContext.REPORT_ENGINE);
			reportParameters.add(reportEngineParameter);
		}
		if (fileName.endsWith(".jasper")) {
			reportEngineParameter.setValue(ProvidedRepository.JASPER_SUFFIX);
		}
		else if (fileName.endsWith(".flth")) {
			reportEngineParameter.setValue(ProvidedRepository.FREEMARKER_SUFFIX);

			// Report format can on be PDF or CSV for freemarker
			if (reportFormat != null) {
				if (! (ReportFormat.pdf.toString().equals(reportFormat) || ReportFormat.csv.toString().equals(reportFormat))) {
					throw new MetaDataException(REPORT_ACTION_FOR_REPORT + action.getResourceName() +
													IN_VIEW + viewIdentifier +
													" has a format of " + reportFormat +
													" but must be PDF or CSV for a freemarker report");
				}
			}
		}
		else {
			throw new MetaDataException("Report action for report " + action.getResourceName() +
											IN_VIEW + viewIdentifier +
											" does not reference a Jasper or Freemarker resource");
		}
	}

	@Override
	public void visitSaveAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	@Override
	public void visitZoomOutAction(@Nonnull ActionImpl action) {
		validateAction(action);
	}

	private static void validateEventHandlerSequence(@Nullable List<EventAction> actions, @Nonnull String widgetIdentifier) {
		if (actions != null) {
			Iterator<EventAction> i = actions.iterator();
			while (i.hasNext()) {
				EventAction action = i.next();
				if (i.hasNext()) {
					if (action instanceof RerenderEventAction) {
						throw new MetaDataException("[rerender] event action in " +  widgetIdentifier +
														" has to be the last action as it is a server-side action.");
					}
					else if (action instanceof ServerSideActionEventAction server) {
						throw new MetaDataException("[server] event action to action " +
														server.getActionName() +
														IN +  widgetIdentifier +
														" has to be the last action as it is a server-side action.");
					}
				}
			}
		}
	}

	@Override
	public void visitOnChangedEventHandler(@Nonnull Changeable changeable,
											boolean parentVisible,
											boolean parentEnabled) {
		validateEventHandlerSequence(changeable.getChangedActions(),
										"[onChanged] event handler for widget with binding " +
											changeable.getBinding());
	}

	@Override
	public void visitedOnChangedEventHandler(@Nonnull Changeable changeable,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnFocusEventHandler(@Nonnull Focusable focusable,
											boolean parentVisible,
											boolean parentEnabled) {
		String binding = (focusable instanceof Bound bound) ? bound.getBinding() : "unknown";
		validateEventHandlerSequence(focusable.getFocusActions(),
				"[onFocus] event handler for widget with binding " + binding);
	}

	@Override
	public void visitedOnFocusEventHandler(@Nonnull Focusable blurable,
											boolean parentVisible,
											boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnBlurEventHandler(@Nonnull Focusable focusable,
											boolean parentVisible,
											boolean parentEnabled) {
		String binding = (focusable instanceof Bound bound) ? bound.getBinding() : "unknown";
		validateEventHandlerSequence(focusable.getBlurActions(),
				"[onBlur] event handler for widget with binding " + binding);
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
		String widgetIdentifier = UNKNOWN_WIDGET;
		if (addable instanceof Bound bound) {
			widgetIdentifier = "[onAdded] event handler for widget with binding " + bound.getBinding();
		}
		else if (addable instanceof ListGrid grid) {
			widgetIdentifier = "[onAdded] event handler for list grid with query " + grid.getQueryName();
		}
		validateEventHandlerSequence(addable.getAddedActions(), widgetIdentifier);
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
		String widgetIdentifier = UNKNOWN_WIDGET;
		if (editable instanceof Bound bound) {
			widgetIdentifier = "[onEdited] event handler for widget with binding " + bound.getBinding();
		}
		else if (editable instanceof ListGrid grid) {
			widgetIdentifier = "[onEdited] event handler for list grid with query " + grid.getQueryName();
		}
		validateEventHandlerSequence(editable.getEditedActions(), widgetIdentifier);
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
		String widgetIdentifier = UNKNOWN_WIDGET;
		if (removable instanceof Bound bound) {
			widgetIdentifier = "[onRemoved] event handler for widget with binding " + bound.getBinding();
		}
		else if (removable instanceof ListGrid grid) {
			widgetIdentifier = "[onRemoved] event handler for list grid with query " + grid.getQueryName();
		}
		validateEventHandlerSequence(removable.getRemovedActions(), widgetIdentifier);
	}

	@Override
	public void visitedOnRemovedEventHandler(@Nonnull Removable removable,
												boolean parentVisible,
												boolean parentEnabled) {
		// nothing to do here
	}

	@Override
	public void visitOnSelectedEventHandler(@Nonnull Selectable selectable,
												boolean parentVisible,
												boolean parentEnabled) {
		String widgetIdentifier = UNKNOWN_WIDGET;
		if (selectable instanceof Bound bound) {
			widgetIdentifier = "[onSelected] event handler for widget with binding " + bound.getBinding();
		}
		else if (selectable instanceof ListGrid grid) {
			widgetIdentifier = "[onSelected] event handler for list grid with query " + grid.getQueryName();
		}
		validateEventHandlerSequence(selectable.getSelectedActions(), widgetIdentifier);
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
		validateEventHandlerSequence(lookup.getPickedActions(),
										"[onPicked] event handler for lookup with binding " +
											lookup.getBinding());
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
		validateEventHandlerSequence(lookup.getClearedActions(),
										"[onCleared] event handler for lookup with binding " +
											lookup.getBinding());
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
		// no properties to check
	}

	@Override
	public void visitServerSideActionEventAction(@Nonnull ServerSideActionEventAction server,
													boolean parentVisible,
													boolean parentEnabled) {
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean actionNameMissing = (server.getActionName() == null);
		if (actionNameMissing) {
			throw new MetaDataException("[server] event action in an event handler" + IN + viewIdentifier + " - action is required.");
		}
		validateActionName(server.getActionName(), "[server] event action in an event handler");
	}

	@Override
	public void visitSetDisabledEventAction(@Nonnull SetDisabledEventAction setDisabled,
												boolean parentVisible,
												boolean parentEnabled) {
		String widgetIdentifier = "[setDisabled] event action in an event handler";
		validateBinding(null,
							setDisabled.getBinding(),
							true,
							false,
							false,
							false,
							widgetIdentifier,
							AttributeType.bool);
		String disabledCondition = setDisabled.getDisabledCondition();
		if (disabledCondition == null) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
											" requires a [disabled] or [enabled] condition name.");
		}
		validateCondition(disabledCondition, widgetIdentifier);
	}

	@Override
	public void visitToggleDisabledEventAction(@Nonnull ToggleDisabledEventAction toggleDisabled,
												boolean parentVisible,
												boolean parentEnabled) {
		String widgetIdentifier = "[toggleDisabled] event action in an event handler";
		validateBinding(null,
							toggleDisabled.getBinding(),
							true,
							false,
							false,
							false,
							widgetIdentifier,
							AttributeType.bool);
	}

	@Override
	public void visitToggleVisibilityEventAction(@Nonnull ToggleVisibilityEventAction toggleVisibility,
													boolean parentVisible,
													boolean parentEnabled) {
		String widgetIdentifier = "[toggleVisibility] event action in an event handler";
		validateBinding(null,
							toggleVisibility.getBinding(),
							true,
							false,
							false,
							false,
							widgetIdentifier,
							AttributeType.bool);
	}

	@Override
	public void visitSetInvisibleEventAction(@Nonnull SetInvisibleEventAction setInvisible,
												boolean parentVisible,
												boolean parentEnabled) {
		String widgetIdentifier = "[setInvisible] event action in an event handler";
		validateBinding(null,
							setInvisible.getBinding(),
							true,
							false,
							false,
							false,
							widgetIdentifier,
							AttributeType.bool);
		String invisibleCondition = setInvisible.getInvisibleCondition();
		if (invisibleCondition == null) {
			throw new MetaDataException(widgetIdentifier + IN + viewIdentifier +
											" requires an [invisible] or [visible] condition name.");
		}
		validateCondition(invisibleCondition, widgetIdentifier);
	}

	@Override
	public void visitSidebar(@Nonnull Sidebar sidebar, boolean parentVisible, boolean parentEnabled) {
		String sidebarIdentifier = "The sidebar";
		if ((sidebar.getPercentageWidth() == null) &&
				(sidebar.getPixelWidth() == null) &&
				(sidebar.getResponsiveWidth() == null)) {
			throw new MetaDataException(sidebarIdentifier + IN + viewIdentifier + " requires at least one of [percentageWidth, pixelWidth, responsiveWidth]");
		}
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean floatingPixelWidthBreakpointMissing = (sidebar.getFloatingPixelWidthBreakpoint() == null);
		if (floatingPixelWidthBreakpointMissing) {
			throw new MetaDataException(sidebarIdentifier + IN + viewIdentifier + " - floatingPixelWidthBreakpoint is required.");
		}
		validateCondition(sidebar.getInvisibleCondition(), sidebarIdentifier);
	}

	@Override
	public void visitedSidebar(@Nonnull Sidebar sidebar, boolean parentVisible, boolean parentEnabled) {
		// nothing to see here
	}
}
