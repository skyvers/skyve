package org.skyve.impl.web.service.smartclient;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.ListModel;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * SmartClient lookup definition encapsulates metadata used to render SmartClient option data sources and pick lists for lookup fields.
 * This includes the backing metadata query, display field, pick list fields, and filter fields.
 */
public class SmartClientLookupDefinition {
	private boolean bindingToDataGrid;
	// The data source for the drop down box
	private String optionDataSource;
    private String displayField;
    // List Grid fields for option data source
    private List<String> pickListFields = new ArrayList<>();
    // Filter fields for option data source
    private List<String> filterFields = new ArrayList<>();
    private MetaDataQueryDefinition query;
    private boolean canCreate = true;
    private boolean canUpdate = true;
    
	/**
	 * Creates lookup metadata used to render SmartClient option data sources and pick lists.
	 *
	 * @param bindingToDataGrid whether the lookup is bound to a data-grid context
	 * @param user active user, or {@code null}
	 * @param customer active customer metadata
	 * @param module module containing the relation/query metadata
	 * @param document document containing the lookup relation
	 * @param relation relation metadata for the lookup target
	 * @param lookup lookup widget metadata, or {@code null}
	 * @param runtime whether runtime domain/query values should be resolved
	 * @param uxui active UX/UI profile name
	 */
	@SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
	protected SmartClientLookupDefinition(boolean bindingToDataGrid,
											@Nullable User user,
											@Nonnull Customer customer,
											@Nonnull Module module,
											@Nonnull Document document,
											@Nonnull Relation relation,
											@Nullable LookupDescription lookup,
											boolean runtime,
											@Nonnull String uxui) {
		this.bindingToDataGrid = bindingToDataGrid;
		String modelName = (lookup == null) ? null : lookup.getModelName();
		Document queryDocument;
		List<MetaDataQueryColumn> columns;
		if (modelName != null) {
			ListModel<Bean> model = document.getListModel(customer, modelName, runtime);
			queryDocument = model.getDrivingDocument();
			if (queryDocument == null) {
				throw new IllegalStateException("List model " + modelName + " in document " + document.getName() + " has no driving document");
			}
			columns = model.getColumns();
			optionDataSource = new StringBuilder(128).append(document.getOwningModuleName()).append('_')
														.append(document.getName()).append("__")
														.append(modelName).append('_').append(relation.getName()).toString();
		}
		else {
			String queryName = (lookup == null) ? null : lookup.getQuery();
			if ((queryName == null) && (relation instanceof Reference reference)) {
				queryName = reference.getQueryName();
			}
			if (queryName == null) {
				query = module.getDocumentDefaultQuery(customer, relation.getDocumentName());
				queryName = query.getName();
			}
			else {
				query = module.getNullSafeMetaDataQuery(queryName);
			}
			optionDataSource = new StringBuilder(128).append(module.getName()).append('_')
														.append(queryName).append('_')
														.append(document.getName()).append('_')
														.append(relation.getName()).toString();
			queryDocument = query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
			columns = query.getColumns();
		}

		String descriptionBinding = (lookup == null) ? null : lookup.getDescriptionBinding();
		displayField = (descriptionBinding == null) ?
							Bean.BIZ_KEY :
							BindUtil.sanitiseBinding(descriptionBinding);


		if (user != null) {
			canCreate = user.canCreateDocument(queryDocument);
			canUpdate = user.canUpdateDocument(queryDocument);
		}

		List<LookupDescriptionColumn> dropDownColumns = (lookup == null) ? null : lookup.getDropDownColumns();
		if ((dropDownColumns == null) || dropDownColumns.isEmpty()) {
			pickListFields.add(displayField);
		}
		else {
			for (MetaDataQueryColumn column : columns) {
				String alias = column.getName();
				if (alias == null) {
					alias = column.getBinding();
					if (alias == null) { // validated when the query is loaded
						throw new MetaDataException("A column in the lookup query for " + relation.getName() + " has no name or binding");
					}
				}
				final String a = alias;
				Optional<LookupDescriptionColumn> optional = dropDownColumns.stream().filter(c -> a.equals(c.getName())).findAny();
				if (optional.isPresent() &&
						(column instanceof MetaDataQueryProjectedColumn projected) && projected.isProjected()) {
					SmartClientQueryColumnDefinition def = SmartClientViewRenderer.getQueryColumn(user,
																									customer,
																									(modelName == null) ? module : customer.getModule(queryDocument.getOwningModuleName()),
																									queryDocument,
																									column,
																									runtime,
																									uxui);

					pickListFields.add(def.getName());
					// only add fields that are filterable and can use the substring operator
					Boolean filterable = optional.get().getFilterable();
					if (Boolean.TRUE.equals(filterable) ||
							((filterable == null) && def.isCanFilter() && def.getHasTextFilterOperators())) {
						filterFields.add(def.getName());
					}
				}
			}
		}
	}

	/**
	 * Returns the field name used to display selected lookup values.
	 *
	 * @return display field name
	 */
	public @Nonnull String getDisplayField() {
        return displayField;
    }

	/**
	 * Sets the field name used to display selected lookup values.
	 *
	 * @param displayField display field name
	 */
    public void setDisplayField(@Nonnull String displayField) {
        this.displayField = displayField;
    }

	/**
	 * Returns the SmartClient option data source identifier for this lookup.
	 *
	 * @return option data source identifier
	 */
    public @Nonnull String getOptionDataSource() {
        return optionDataSource;
    }

	/**
	 * Sets the SmartClient option data source identifier for this lookup.
	 *
	 * @param optionDataSource option data source identifier
	 */
    public void setOptionDataSource(@Nonnull String optionDataSource) {
        this.optionDataSource = optionDataSource;
    }

	/**
	 * Returns the configured pick-list fields for lookup selection.
	 *
	 * @return configured pick-list fields
	 */
    public @Nonnull List<String> getPickListFields() {
        return pickListFields;
    }

	/**
	 * Returns the fields that should participate in lookup filtering.
	 *
	 * @return lookup filter fields
	 */
    public @Nonnull List<String> getFilterFields() {
        return filterFields;
    }

	/**
	 * Returns the metadata query backing this lookup.
	 *
	 * @return backing metadata query
	 */
    public @Nullable MetaDataQueryDefinition getQuery() {
        return query;
    }

	/**
	 * Sets the metadata query backing this lookup.
	 *
	 * @param query backing metadata query
	 */
    public void setQuery(@Nullable MetaDataQueryDefinition query) {
        this.query = query;
    }

	/**
	 * Indicates whether this lookup is being rendered for a data-grid binding.
	 *
	 * @return {@code true} when rendered for a data-grid binding
	 */
	public boolean isBindingToDataGrid() {
		return bindingToDataGrid;
	}

	/**
	 * Sets whether this lookup is being rendered for a data-grid binding.
	 *
	 * @param bindingToDataGrid whether rendered for a data-grid binding
	 */
	public void setBindingToDataGrid(boolean bindingToDataGrid) {
		this.bindingToDataGrid = bindingToDataGrid;
	}

	/**
	 * Indicates whether create access is available for the lookup target document.
	 *
	 * @return {@code true} when create access is available
	 */
	public boolean getCanCreate() {
		return canCreate;
	}

	/**
	 * Sets whether create access is available for the lookup target document.
	 *
	 * @param canCreate whether create access is available
	 */
	public void setCanCreate(boolean canCreate) {
		this.canCreate = canCreate;
	}

	/**
	 * Indicates whether update access is available for the lookup target document.
	 *
	 * @return {@code true} when update access is available
	 */
	public boolean getCanUpdate() {
		return canUpdate;
	}

	/**
	 * Sets whether update access is available for the lookup target document.
	 *
	 * @param canUpdate whether update access is available
	 */
	public void setCanUpdate(boolean canUpdate) {
		this.canUpdate = canUpdate;
	}
}
