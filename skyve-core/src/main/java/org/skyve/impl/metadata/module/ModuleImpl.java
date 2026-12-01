package org.skyve.impl.metadata.module;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.apache.commons.lang3.mutable.MutableBoolean;
import org.apache.commons.lang3.mutable.MutableInt;
import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.AbstractMetaDataMap;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.field.Content;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.module.query.MetaDataQueryContentColumnImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.module.MetaDataQueryContentColumnMetaData.DisplayType;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.view.container.form.FormLabelLayout;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.menu.Menu;
import org.skyve.metadata.module.query.BizQLDefinition;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.module.query.SQLDefinition;
import org.skyve.metadata.user.Role;
import org.skyve.metadata.view.View.ViewType;

import com.google.common.base.MoreObjects;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runtime implementation of the {@link Module} contract, populated from a
 * module XML descriptor during repository bootstrap.
 *
 * <p>Holds the module's document registrations, role definitions, query definitions
 * (MetaData, SQL, BizQL), menu structure, and job declarations.  The object graph
 * is fully resolved before being placed in the repository cache.
 *
 * <p>Threading: not thread-safe.  A {@code ModuleImpl} instance is written
 * exclusively during repository loading and is read-only afterwards.
 *
 * @see Module
 * @see CustomerImpl
 */
public class ModuleImpl extends AbstractMetaDataMap implements Module {
	private static final long serialVersionUID = -5291187014833234045L;

	private String name;

	private long lastModifiedMillis = Long.MAX_VALUE;
	private long lastCheckedMillis = System.currentTimeMillis();
	
	private String title;
	
	private boolean prototype;
	
	private FormLabelLayout formLabelLayout;
	
	private Map<String, DocumentRef> documentRefs = new TreeMap<>();

	/**
	 * The list of jobs for ths module in the order they are
	 */
	private List<JobMetaData> jobs = new ArrayList<>();
	
	/**
	 * The list of queries for this module in the order they are added.
	 */
	private List<QueryDefinition> queries = new ArrayList<>();

	/**
	 * The list of roles for this module in the order they are added.
	 */
	private List<Role> roles = new ArrayList<>();

	private ViewType homeRef;

	private String homeDocumentName;

	private Menu menu;

	private String documentation;
	
	private Map<String, String> properties = new LinkedHashMap<>();

	@Override
	public @Nonnull String getName() {
		return name;
	}

	public void setName(@Nonnull String name) {
		this.name = name;
	}

	@Override
	public long getLastModifiedMillis() {
		return lastModifiedMillis;
	}

	public void setLastModifiedMillis(long lastModifiedMillis) {
		this.lastModifiedMillis = lastModifiedMillis;
	}

	@Override
	public long getLastCheckedMillis() {
		return lastCheckedMillis;
	}

	@Override
	public void setLastCheckedMillis(long lastCheckedMillis) {
		this.lastCheckedMillis = lastCheckedMillis;
	}

	@Override
	public @Nonnull String getTitle() {
		return title;
	}

	public void setTitle(@Nonnull String title) {
		this.title = title;
	}

	@Override
	public boolean isPrototype() {
		return prototype;
	}

	public void setPrototype(boolean prototype) {
		this.prototype = prototype;
	}

	@Override
	public @Nullable FormLabelLayout getFormLabelLayout() {
		return formLabelLayout;
	}

	public void setFormLabelLayout(@Nullable FormLabelLayout formLabelLayout) {
		this.formLabelLayout = formLabelLayout;
	}

	@Override
	public @Nonnull Map<String, DocumentRef> getDocumentRefs() {
		return documentRefs;
	}

	@Override
	public @Nonnull MetaDataQueryDefinition getDocumentDefaultQuery(@Nullable Customer customer, @Nonnull String documentName) {
		return getDocumentDefaultQuery(customer, documentName, isPrototype());
	}

	@Override
	public @Nonnull MetaDataQueryDefinition getDocumentDefaultQuery(@Nullable Customer customer, @Nonnull String documentName, boolean includeAssociationBizKeys) {
		MetaDataQueryDefinition result = null;

		DocumentRef documentRef = documentRefs.get(documentName);
		if (documentRef == null) {
			throw new MetaDataException("The default query for document " + documentName + 
											" cannot be determined as there is no document ref in module " + name);
		}

		String queryName = documentRef.getDefaultQueryName();
		if (queryName != null) {
			result = getMetaDataQuery(queryName);
			if (result == null) {
				throw new MetaDataException("The default query of " + queryName + 
												" does not exist for document " + documentName);
			}
		}
		else {
			Document document = getDocument(customer, documentName);
			if (! document.isPersistable()) {
				throw new MetaDataException("Cannot create a query for transient Document " + document.getOwningModuleName() + "." + document.getName());
			}
			MetaDataQueryDefinitionImpl query = new MetaDataQueryDefinitionImpl();

			String queryTitle = "All " + document.getLocalisedPluralAlias();
			query.setDescription(queryTitle);
			query.setName(documentName);
			query.setDocumentName(documentName);
			query.setOwningModule(this);
			
			result = query;

			processColumns(customer,
							document,
							result.getColumns(),
							includeAssociationBizKeys,
							new MutableBoolean(true),
							new MutableInt(0));
		}

		return result;
	}

	/**
	 * Adds the columns for the persistent attributes of a document and of those up its hierarchy, the top one's first.
	 *
	 * @param customer	The customer to do this for, or {@code null} for vanilla metadata.
	 * @param document	The document, which this module may reference from another.
	 * @param columns	The columns to add to.
	 * @param includeAssociationBizKeys	Whether to add a column for each association that is not embedded.
	 * @param orderNotApplied	Whether no column is sorted yet, set to {@code false} by the first that can be.
	 * @param columnIndex	The number of columns added so far; those past the eighth are hidden.
	 * @throws MetaDataException	if the hierarchy cannot be resolved.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void processColumns(@Nullable Customer customer,
									@Nonnull Document document,
									@Nonnull List<MetaDataQueryColumn> columns,
									boolean includeAssociationBizKeys,
									@Nonnull MutableBoolean orderNotApplied,
									@Nonnull MutableInt columnIndex) {
		// NB We have to manually traverse the document inheritance hierarchy with the given customer
		// as we cannot use document.getAllAttributes() as this method is called from 
		// the domain generator and there is no Persistence set in there.
		Extends inherits = document.getExtends();
		if (inherits != null) {
			// NB The base document is known to the document's module, which is not this one if the document is referenced
			String owningModuleName = document.getOwningModuleName();
			Module owningModule = this;
			if (! name.equals(owningModuleName)) {
				owningModule = ProvidedRepositoryFactory.getNullSafe().getModule(customer, owningModuleName);
				if (owningModule == null) {
					throw new MetaDataException("Owning module " + owningModuleName + " was not found");
				}
			}
			Document baseDocument = owningModule.getDocument(customer, inherits.getDocumentName());
			processColumns(customer, baseDocument, columns, includeAssociationBizKeys, orderNotApplied, columnIndex);
		}

		for (Attribute attribute : document.getAttributes()) {
			if (attribute.isPersistent() && (! attribute.isDeprecated())) {
				// Note - collections not included in generated queries
				if (attribute instanceof Content) {
					MetaDataQueryContentColumnImpl column = new MetaDataQueryContentColumnImpl();
					column.setBinding(attribute.getName());
					column.setDisplay(DisplayType.thumbnail);
					column.setPixelWidth(Integer.valueOf(64));
					column.setPixelHeight(Integer.valueOf(64));
					if (columnIndex.intValue() > 7) {
						column.setHidden(true);
					}
					columns.add(column);
					columnIndex.increment();
				}
				else if (attribute instanceof Field) {
					MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
					column.setEditable(false);
					column.setBinding(attribute.getName());
					if (orderNotApplied.booleanValue()) {
						column.setSortOrder(SortDirection.ascending);
						orderNotApplied.setValue(false);
					}
					if (columnIndex.intValue() > 7) {
						column.setHidden(true);
					}
					columns.add(column);
					columnIndex.increment();
				}
				else if (includeAssociationBizKeys && (attribute instanceof Association association)) {
					// Don't include embedded associations since there is no bizKey
					if (AssociationType.embedded != association.getType()) {
						final MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
						column.setEditable(false);
						column.setBinding(BindUtil.createCompoundBinding(association.getName(), Bean.BIZ_KEY));
						if (orderNotApplied.booleanValue()) {
							column.setSortOrder(SortDirection.ascending);
							orderNotApplied.setValue(false);
						}
						if (columnIndex.intValue() > 7) {
							column.setHidden(true);
						}
						columns.add(column);
						columnIndex.increment();
					}
				}
/*
Commented this out as it inadvertently creates dependencies on first-level associations on the referenced document.
ie Link from an external module to admin.User and domain generation will moan about that module requiring admin.Contact document too.
				else if (attribute instanceof Association association) {
					String targetDocumentName = association.getDocumentName();
					Document targetDocument = getDocument(customer, targetDocumentName);
					Persistent targetPersistent = targetDocument.getPersistent();
					if (targetPersistent.getName() != null) { // make sure this isn't a transient document (probably mapped) that can't be queried
						org.skyve.impl.metadata.module.query.QueryColumn column = new org.skyve.impl.metadata.module.query.QueryColumn();
						column.setEditable(false);
						column.setDisplayName(attribute.getDisplayName());
						String binding = new StringBuilder(64).append(attribute.getName()).append('.').append(Bean.BIZ_KEY).toString();
						column.setBinding(binding);
						if (firstColumn) {
							column.setSortOrder(SortDirection.ascending);
							firstColumn = false;
						}
						columns.add(column);
					}
				}
*/
			}
		}
	}
	
	/**
	 * 
	 * @param customer Can be null which means that this method returns the un-overridden document.
	 * @param documentName
	 * @return
	 */
	@Override
	public @Nonnull Document getDocument(@Nullable Customer customer, @Nonnull String documentName) {
		Document result = ProvidedRepositoryFactory.getNullSafe().getDocument(customer, this, documentName);
		if (result == null) {
			throw new MetaDataException("Document " + documentName + " does not exist in module " + getName());
		}

		return result;
	}
	
	@Override
	public @Nonnull JobMetaData getJob(@Nonnull String jobName) {
		// another kind of metadata of the name is no job either
		if (! (getMetaData(jobName) instanceof JobMetaData result)) { // no job defined
			throw new MetaDataException("Job " + getName() + "." + jobName + " is not defined in the skyve metadata.");
		}
		return result;
	}

	public void putJob(@Nonnull JobMetaData job) {
		putMetaData(job.getName(), job);
		jobs.add(job);
	}
	
	@Override
	public @Nonnull List<JobMetaData> getJobs() {
		return Collections.unmodifiableList(jobs);
	}
	
	@Override
	public @Nullable MetaDataQueryDefinition getMetaDataQuery(@Nonnull String queryName) {
		// NB Cannot throw if null as QueryCommand tests it
		return (getMetaData(queryName) instanceof MetaDataQueryDefinition result) ? result : null;
	}

	@Override
	public @Nullable SQLDefinition getSQL(@Nonnull String queryName) {
		return (getMetaData(queryName) instanceof SQLDefinition result) ? result : null;
	}

	@Override
	public @Nullable BizQLDefinition getBizQL(@Nonnull String queryName) {
		return (getMetaData(queryName) instanceof BizQLDefinition result) ? result : null;
	}

	public void putQuery(@Nonnull QueryDefinition query) {
		putMetaData(query.getName(), query);
		queries.add(query);
	}

	@Override
	public @Nonnull List<QueryDefinition> getMetadataQueries() {
		return Collections.unmodifiableList(queries);
	}

	@Override
	public @Nullable Role getRole(@Nonnull String roleName) {
		return (getMetaData(roleName) instanceof Role result) ? result : null;
	}

	public void putRole(@Nonnull Role role) {
		((RoleImpl) role).setOwningModule(this);
		putMetaData(role.getName(), role);
		roles.add(role);
	}

	@Override
	public @Nonnull List<Role> getRoles() {
		return Collections.unmodifiableList(roles);
	}

	@Override
	public @Nullable ViewType getHomeRef() {
		return homeRef;
	}

	public void setHomeRef(@Nullable ViewType homeRef) {
		this.homeRef = homeRef;
	}

	@Override
	public @Nonnull String getHomeDocumentName() {
		return homeDocumentName;
	}

	public void setHomeDocumentName(@Nonnull String homeDocumentName) {
		this.homeDocumentName = homeDocumentName;
	}

	@Override
	public @Nonnull Menu getMenu() {
		return menu;
	}

	public void setMenu(@Nonnull Menu menu) {
		this.menu = menu;
	}

	@Override
	public @Nullable String getDocumentation() {
		return documentation;
	}

	public void setDocumentation(@Nullable String documentation) {
		this.documentation = documentation;
	}
	
	@Override
	public @Nonnull Map<String, String> getProperties() {
		return properties;
	}

    @Override
    public @Nonnull String toString() {

        return MoreObjects.toStringHelper(this)
                          .add("name", name)
                          .toString();
    }
}
