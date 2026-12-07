package org.skyve.impl.metadata.repository.module;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.TreeSet;

import org.skyve.domain.types.formatters.Formatter;
import org.skyve.domain.types.formatters.Formatters;
import org.skyve.impl.domain.types.jaxb.CDATAAdapter;
import org.skyve.impl.metadata.module.JobMetaDataImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.menu.AbstractMenuItem;
import org.skyve.impl.metadata.module.menu.MenuGroupImpl;
import org.skyve.impl.metadata.module.menu.MenuImpl;
import org.skyve.impl.metadata.module.query.AbstractMetaDataQueryColumn;
import org.skyve.impl.metadata.module.query.BizQLDefinitionImpl;
import org.skyve.impl.metadata.module.query.BizQLReferenceImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryContentColumnImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryReferenceImpl;
import org.skyve.impl.metadata.module.query.QueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.SQLDefinitionImpl;
import org.skyve.impl.metadata.module.query.SQLReferenceImpl;
import org.skyve.impl.metadata.repository.ConvertibleMetaData;
import org.skyve.impl.metadata.repository.NamedMetaData;
import org.skyve.impl.metadata.repository.PropertyMapAdapter;
import org.skyve.impl.metadata.repository.module.MetaDataQueryContentColumnMetaData.DisplayType;
import org.skyve.impl.metadata.user.ActionPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.metadata.view.container.form.FormLabelLayout;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.DecoratedMetaData;
import org.skyve.metadata.FilterOperator;
import org.skyve.metadata.FormatterName;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.View.ViewType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlElementRef;
import jakarta.xml.bind.annotation.XmlElementRefs;
import jakarta.xml.bind.annotation.XmlElementWrapper;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;

/**
 * JAXB root element for a module descriptor ({@code module.xml}), converted to a
 * runtime {@link Module} during repository bootstrap.
 *
 * <p>Holds the complete structural definition of a Skyve module: display aliases,
 * home document/view, document registrations, menu tree, queries (metadata, SQL,
 * BizQL), and role/privilege declarations.  Extends {@link NamedMetaData} to
 * bind the module to its symbolic name.
 *
 * <p>Threading: not thread-safe.  Instances are populated during JAXB unmarshalling
 * and are read-only once converted and placed in the repository cache.
 *
 * @see Module
 * @see org.skyve.impl.metadata.module.ModuleImpl
 */
@XmlRootElement(namespace = XMLMetaData.MODULE_NAMESPACE, name = "module")
@XmlType(namespace = XMLMetaData.MODULE_NAMESPACE,
			name = "module",
			propOrder = {"title",
							"prototype",
							"formLabelLayout",
							"documentation",
							"homeRef",
							"homeDocument",
							"jobs",
							"documents",
							"roles",
							"menu",
							"queries",
							"properties"})
public class ModuleMetaData extends NamedMetaData implements ConvertibleMetaData<Module>, DecoratedMetaData {
	private static final long serialVersionUID = -6257431975403255783L;
	
	private static final String FOR_MENU_ITEM = "for menu item ";
	private static final String IN_QUERY = " in query ";
	private static final String IN_ROLE = " in role ";
	private static final String IS_REQUIRED = " is required";
	private static final String IS_A_MODULE_DOCUMENT_NAME = " is a module document name.";
	private static final String MENU_DOCUMENT_QUERY_EXCLUSIVITY = " : If [document] is present, then [query] should be absent ";
	private static final String MENU_MODEL_DOCUMENT_REQUIRED = " : If [model] is present, then [document] is required ";
	private static final String MENU_QUERY_EXCLUSIVITY = " : If [query] is present, then [model] and [document] should be absent ";
	private static final String MENU_TARGET_REQUIRED = " : One of [document], [query] or [model] ";
	private static final String MENU_TARGET_REQUIRED_SUFFIX = "is required for menu item ";

	private String title;
	private Boolean prototype;
	private FormLabelLayout formLabelLayout;
	private ViewType homeRef;
	private String homeDocument;
	private List<JobMetaDataImpl> jobs = new ArrayList<>();
	private List<ModuleDocumentMetaData> documents = new ArrayList<>();
	private List<QueryMetaData> queries = new ArrayList<>();
	private List<ModuleRoleMetaData> roles = new ArrayList<>();
	private MenuMetaData menu;
	private String documentation;
	private long lastModifiedMillis = Long.MAX_VALUE;

	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE)
	@XmlJavaTypeAdapter(PropertyMapAdapter.class)
	private Map<String, String> properties = new LinkedHashMap<>();

	/**
	 * Returns the module display title.
	 *
	 * @return the module title
	 */
	public @Nonnull String getTitle() {
		return title;
	}

	/**
	 * Sets the module display title.
	 *
	 * <p>Side effects: normalises the supplied value with
	 * {@link UtilImpl#processStringValue(String)} before storing it.
	 *
	 * @param title the module title; blank values become {@code null}
	 */
	@XmlAttribute(required = true)
	public void setTitle(@Nonnull String title) {
		this.title = UtilImpl.processStringValue(title);
	}

	/**
	 * Returns whether this module is marked as a prototype.
	 *
	 * @return {@code Boolean.TRUE} when prototype-mode is enabled, otherwise {@code null} or {@code Boolean.FALSE}
	 */
	public @Nullable Boolean getPrototype() {
		return prototype;
	}

	/**
	 * Sets the prototype-mode marker for this module.
	 *
	 * @param prototype the prototype flag
	 */
	@XmlAttribute
	public void setPrototype(@Nullable Boolean prototype) {
		this.prototype = prototype;
	}

	/**
	 * Returns the home document name for the module.
	 *
	 * @return the home document name
	 */
	public @Nonnull String getHomeDocument() {
		return homeDocument;
	}

	/**
	 * Sets the default form label layout for views in this module.
	 *
	 * @param formLabelLayout the form label layout strategy
	 */
	@XmlAttribute
	public void setFormLabelLayout(@Nullable FormLabelLayout formLabelLayout) {
		this.formLabelLayout = formLabelLayout;
	}

	/**
	 * Returns the default form label layout for this module.
	 *
	 * @return the configured form label layout, or {@code null} when unspecified
	 */
	public @Nullable FormLabelLayout getFormLabelLayout() {
		return formLabelLayout;
	}

	/**
	 * Sets the home document name for this module.
	 *
	 * <p>Side effects: normalises the supplied value with
	 * {@link UtilImpl#processStringValue(String)} before storing it.
	 *
	 * @param homeDocument the home document name; blank values become {@code null}
	 */
	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE, required = true)
	public void setHomeDocument(@Nonnull String homeDocument) {
		this.homeDocument = UtilImpl.processStringValue(homeDocument);
	}

	/**
	 * Returns the home view reference for the module home document.
	 *
	 * @return the configured home view type, or {@code null} to default to list view during conversion
	 */
	public @Nullable ViewType getHomeRef() {
		return homeRef;
	}

	/**
	 * Sets the home view reference for the module home document.
	 *
	 * @param homeRef the home view type
	 */
	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE)
	public void setHomeRef(@Nullable ViewType homeRef) {
		this.homeRef = homeRef;
	}

	/**
	 * Returns the configured job descriptors for this module.
	 *
	 * <p>Returns the live mutable list used by JAXB population.
	 *
	 * @return the mutable job metadata list, never {@code null}
	 */
	@XmlElementWrapper(namespace = XMLMetaData.MODULE_NAMESPACE, name = "jobs")
	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE, name = "job", required = true)
	public @Nonnull List<JobMetaDataImpl> getJobs() {
		return jobs;
	}

	/**
	 * Returns the configured document references for this module.
	 *
	 * <p>Returns the live mutable list used by JAXB population.
	 *
	 * @return the mutable document metadata list, never {@code null}
	 */
	@XmlElementWrapper(namespace = XMLMetaData.MODULE_NAMESPACE, name = "documents")
	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE, name = "document", required = true)
	public @Nonnull List<ModuleDocumentMetaData> getDocuments() {
		return documents;
	}

	/**
	 * Returns the configured query declarations and references for this module.
	 *
	 * <p>Returns the live mutable list used by JAXB population.
	 *
	 * @return the mutable query metadata list, never {@code null}
	 */
	@XmlElementWrapper(namespace = XMLMetaData.MODULE_NAMESPACE, name = "queries")
	@XmlElementRefs({@XmlElementRef(type = MetaDataQueryMetaData.class),
						@XmlElementRef(type = SQLMetaData.class),
						@XmlElementRef(type = BizQLMetaData.class),
						@XmlElementRef(type = MetaDataQueryReferenceMetaData.class),
						@XmlElementRef(type = SQLReferenceMetaData.class),
						@XmlElementRef(type = BizQLReferenceMetaData.class)})
	public @Nonnull List<QueryMetaData> getQueries() {
		return queries;
	}

	/**
	 * Returns the configured role declarations for this module.
	 *
	 * <p>Returns the live mutable list used by JAXB population.
	 *
	 * @return the mutable role metadata list, never {@code null}
	 */
	@XmlElementWrapper(namespace = XMLMetaData.MODULE_NAMESPACE, name = "roles")
	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE, name = "role", required = true)
	public @Nonnull List<ModuleRoleMetaData> getRoles() {
		return roles;
	}

	/**
	 * Returns the module menu metadata descriptor.
	 *
	 * @return the menu descriptor
	 */
	public @Nonnull MenuMetaData getMenu() {
		return menu;
	}

	/**
	 * Sets the module menu metadata descriptor.
	 *
	 * @param menu the menu descriptor
	 */
	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE, required = true)
	public void setMenu(@Nonnull MenuMetaData menu) {
		this.menu = menu;
	}

	/**
	 * Returns developer-facing module documentation text.
	 *
	 * @return documentation text, or {@code null}
	 */
	public @Nullable String getDocumentation() {
		return documentation;
	}

	/**
	 * Sets developer-facing module documentation text.
	 *
	 * <p>Side effects: normalises the supplied value with
	 * {@link UtilImpl#processStringValue(String)} before storing it.
	 *
	 * @param documentation documentation text; blank values become {@code null}
	 */
	@XmlElement(namespace = XMLMetaData.MODULE_NAMESPACE)
	@XmlJavaTypeAdapter(CDATAAdapter.class)
	public void setDocumentation(@Nullable String documentation) {
		this.documentation = UtilImpl.processStringValue(documentation);
	}

	/**
	 * Returns the source metadata last-modified timestamp.
	 *
	 * @return last-modified timestamp in milliseconds since epoch
	 */
	@Override
	public long getLastModifiedMillis() {
		return lastModifiedMillis;
	}

	/**
	 * Sets the source metadata last-modified timestamp.
	 *
	 * @param lastModifiedMillis last-modified timestamp in milliseconds since epoch
	 */
	@XmlTransient
	public void setLastModifiedMillis(long lastModifiedMillis) {
		this.lastModifiedMillis = lastModifiedMillis;
	}

	/**
	 * Returns module-level custom properties.
	 *
	 * <p>Returns the live mutable map used during metadata conversion.
	 *
	 * @return the mutable module property map, never {@code null}
	 */
	@Override
	public @Nonnull Map<String, String> getProperties() {
		return properties;
	}

	/**
	 * Converts this JAXB metadata descriptor into a validated runtime {@link Module}.
	 *
	 * <p>Side effects: populates a new {@link ModuleImpl} with copied module
	 * properties, document references, jobs, queries, roles, and menu state.
	 *
	 * <p>Postconditions: returns a new module instance with required module identity,
	 * title, and home-document metadata resolved; validation fails fast when required
	 * names are missing or duplicated.
	 *
	 * <p>Complexity: O(d + j + q + r), where d is document refs, j is jobs,
	 * q is queries, and r is roles defined in this metadata.
	 *
	 * @param metaDataName the source metadata identifier used in validation errors
	 * @return a newly populated runtime module representation; never {@code null}
	 * @throws MetaDataException if required fields are missing or duplicate names are detected
	 */
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public @Nonnull Module convert(@Nonnull String metaDataName) {
		ModuleImpl result = new ModuleImpl();
		result.setLastModifiedMillis(getLastModifiedMillis());

		String moduleName = getName();
		if (moduleName == null) {
			throw new MetaDataException(metaDataName + " : The module [name] is required");
		}
		result.setName(moduleName);

		String value = getTitle();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean titleMissing = (value == null);
		if (titleMissing) {
			throw new MetaDataException(metaDataName + " : The module [title] is required");
		}
		result.setTitle(value);

		result.setPrototype(Boolean.TRUE.equals(prototype));

		result.setFormLabelLayout(getFormLabelLayout());

		result.setDocumentation(documentation);

		result.getProperties().putAll(properties);

		value = getHomeDocument();
		@SuppressWarnings("null") // metadata built in code bypasses the XSD
		boolean homeDocumentMissing = (value == null);
		if (homeDocumentMissing) {
			throw new MetaDataException(metaDataName + " : The module [homeDocument] is required");
		}
		result.setHomeDocumentName(value);
		if (getHomeRef() != null) {
			result.setHomeRef(getHomeRef());
		}
		else {
			result.setHomeRef(ViewType.list);
		}

		// Populate document refs

		List<ModuleDocumentMetaData> repositoryDocuments = getDocuments();
		Set<String> documentNames = new TreeSet<>();
		for (ModuleDocumentMetaData document : repositoryDocuments) {
			DocumentRef documentRef = new DocumentRef();
			documentRef.setDefaultQueryName(document.getDefaultQueryName());
			value = document.getRef();
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean refMissing = (value == null);
			if (refMissing) {
				throw new MetaDataException(metaDataName + " : The module document [ref] is required");
			}
			if (! documentNames.add(value)) {
				throw new MetaDataException(metaDataName + " : Duplicate document reference named " + value);
			}

			String referencedModuleName = document.getModuleRef();
			if (referencedModuleName != null) {
				documentRef.setReferencedModuleName(referencedModuleName);
				documentRef.setOwningModuleName(referencedModuleName);
			}
			else {
				documentRef.setOwningModuleName(getName());
			}

			documentRef.getProperties().putAll(document.getProperties());

			// TODO expand on document ref when add further modules documentRef.setRelatedTo();
			result.getDocumentRefs().put(document.getRef(), documentRef);
		}
		if (! documentNames.contains(result.getHomeDocumentName())) {
			throw new MetaDataException(metaDataName + " : The module [homeDocument] " +
											result.getHomeDocumentName() + " is not a module document");
		}

		// Populate Jobs

		List<JobMetaDataImpl> repositoryJobs = getJobs();
		Set<String> jobNames = new TreeSet<>();
		for (JobMetaDataImpl job : repositoryJobs) {
			value = job.getName();
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean nameMissing = (value == null);
			if (nameMissing) {
				throw new MetaDataException(metaDataName + " : The [name] for a job is required");
			}
			if (! jobNames.add(value)) {
				throw new MetaDataException(metaDataName + " : Duplicate job named " + value);
			}
			if (documentNames.contains(value)) {
				throw new MetaDataException(metaDataName + " : The job named " + value + IS_A_MODULE_DOCUMENT_NAME);
			}

			value = job.getDisplayName();
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean displayNameMissing = (value == null);
			if (displayNameMissing) {
				throw new MetaDataException(metaDataName + " : The [displayName] for job " + job.getName() + IS_REQUIRED);
			}

			value = job.getClassName();
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean classNameMissing = (value == null);
			if (classNameMissing) {
				throw new MetaDataException(metaDataName + " : The [className] for job " + job.getName() + IS_REQUIRED);
			}
			job.setOwningModuleName(result.getName());
			result.putJob(job);
		}

		// Populate queries

		List<QueryMetaData> repositoryQueries = getQueries();
		Set<String> queryNames = new TreeSet<>();
		for (QueryMetaData queryMetaData : repositoryQueries) {
			QueryDefinition query = null;
			if (queryMetaData instanceof MetaDataQueryMetaData documentQueryMetaData) {
				MetaDataQueryDefinitionImpl defn = new MetaDataQueryDefinitionImpl();
				populateQueryProperties(documentQueryMetaData,
											defn,
											metaDataName,
											queryNames,
											documentNames);
				defn.setOwningModule(result);

				value = documentQueryMetaData.getDocumentName();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean documentNameMissing = (value == null);
				if (documentNameMissing) {
					throw new MetaDataException(metaDataName + " : The [documentName] for query " +
													defn.getName() + IS_REQUIRED);
				}
				if (! documentNames.contains(value)) {
					throw new MetaDataException(metaDataName + " : The [documentName] of " + value + " for query " +
													defn.getName() + " is not a module document");
				}
				defn.setDocumentName(value);
				defn.setPolymorphic(documentQueryMetaData.getPolymorphic());
				defn.setAggregate(Boolean.TRUE.equals(documentQueryMetaData.getAggregate()));
				defn.setFromClause(documentQueryMetaData.getFrom());
				defn.setFilterClause(documentQueryMetaData.getFilter());
				defn.setGroupClause(documentQueryMetaData.getGrouping());
				defn.setOrderClause(documentQueryMetaData.getOrdering());

				List<MetaDataQueryColumnMetaData> repositoryQueryColumns = documentQueryMetaData.getColumns();
				for (MetaDataQueryColumnMetaData repositoryColumn : repositoryQueryColumns) {
					MetaDataQueryProjectedColumnMetaData projectedRepositoryColumn = null;
					MetaDataQueryContentColumnMetaData contentRepositoryColumn = null;
					AbstractMetaDataQueryColumn column = null;
					MetaDataQueryProjectedColumnImpl projectedColumn = null;
					MetaDataQueryContentColumnImpl contentColumn = null;
					if (repositoryColumn instanceof MetaDataQueryProjectedColumnMetaData pcmd) {
						projectedRepositoryColumn = pcmd;
						projectedColumn = new MetaDataQueryProjectedColumnImpl();
						column = projectedColumn;
					}
					else {
						contentRepositoryColumn = (MetaDataQueryContentColumnMetaData) repositoryColumn;
						contentColumn = new MetaDataQueryContentColumnImpl();
						column = contentColumn;
					}

					column.setName(repositoryColumn.getName());
					String binding = repositoryColumn.getBinding();
					if ((projectedColumn != null) && (projectedRepositoryColumn != null)) {
						String expression = projectedRepositoryColumn.getExpression();
						if ((binding == null) && (expression == null)) {
							throw new MetaDataException(metaDataName +
															" : The [binding] and [expression] for a query column is missing in query " +
															defn.getName());
						}
						if ((binding != null) && (expression != null)) {
							throw new MetaDataException(metaDataName +
															" : Both the [binding] and [expression] for a query column are entered in query " +
															defn.getName());
						}
						if ((expression != null) && (column.getName() == null)) {
							throw new MetaDataException(metaDataName +
															" : An [expression] query column requires the [name] to be entered in query " +
															defn.getName());
						}
						projectedColumn.setExpression(expression);
					}
					else if (contentColumn != null) {
						if (binding == null) {
							throw new MetaDataException(metaDataName +
															" : The [binding] for a content query column is missing in query " +
															defn.getName());
						}
					}
					column.setBinding(binding);
					column.setDisplayName(repositoryColumn.getDisplayName());
					column.getProperties().putAll(repositoryColumn.getProperties());

					FilterOperator filterOperator = repositoryColumn.getFilterOperator();
					String filterExpression = repositoryColumn.getFilterExpression();
					// A column filter restricts the column's binding, so it would be ignored on an expression column
					if ((filterOperator != null) && (binding == null)) {
						throw new MetaDataException(metaDataName + " : Operator " + filterOperator +
														" in column " + column.getName() +
														IN_QUERY + defn.getName() +
														" requires a [binding].");
					}
					if ((filterOperator != null) &&
							(! filterOperator.equals(FilterOperator.isNull)) &&
							(! filterOperator.equals(FilterOperator.notNull)) &&
							(filterExpression == null)) {
						throw new MetaDataException(metaDataName + " : Operator " + filterOperator +
														" in column " + column.getBinding() +
														IN_QUERY + defn.getName() +
														" requires an [expression].");
					}
					if (((filterOperator == null) ||
							filterOperator.equals(FilterOperator.isNull) ||
							filterOperator.equals(FilterOperator.notNull)) &&
							(filterExpression != null)) {
						throw new MetaDataException(metaDataName + " : Operator " + filterOperator +
														" in column " + column.getBinding() +
														IN_QUERY + defn.getName() +
														" does not require an [expression].");
					}
					column.setFilterOperator(filterOperator);
					column.setFilterExpression(filterExpression);
					column.setSortOrder(repositoryColumn.getSortOrder());
					Boolean hidden = repositoryColumn.getHidden();
					if (hidden != null) {
						column.setHidden(hidden.booleanValue());
					}
					column.setPixelWidth(repositoryColumn.getPixelWidth());
					column.setAlignment(repositoryColumn.getAlignment());

					if ((projectedColumn != null) && (projectedRepositoryColumn != null)) {
						Boolean projected = projectedRepositoryColumn.getProjected();
						if (projected != null) {
							projectedColumn.setSelected(projected.booleanValue());
						}
						Boolean sortable = projectedRepositoryColumn.getSortable();
						if (sortable != null) {
							projectedColumn.setSortable(sortable.booleanValue());
						}
						Boolean filterable = projectedRepositoryColumn.getFilterable();
						if (filterable != null) {
							projectedColumn.setFilterable(filterable.booleanValue());
						}
						Boolean editable = projectedRepositoryColumn.getEditable();
						if (editable != null) {
							projectedColumn.setEditable(editable.booleanValue());
						}
						Boolean escape = projectedRepositoryColumn.getEscape();
						if (escape != null) {
							projectedColumn.setEscape(escape.booleanValue());
						}
						Sanitisation sanitise = projectedRepositoryColumn.getSanitise();
						if (sanitise != null) {
							projectedColumn.setSanitise(sanitise);
						}
						FormatterName formatterName = projectedRepositoryColumn.getFormatterName();
						String customFormatterName = projectedRepositoryColumn.getCustomFormatterName();
						if ((formatterName != null) && (customFormatterName != null)) {
							throw new MetaDataException(metaDataName + " : formatter and customFormatter cannot both be defined in column " +
															column.getBinding() +  IN_QUERY + defn.getName());
						}
						else if (formatterName != null) {
							projectedColumn.setFormatterName(formatterName);
						}
						else if (customFormatterName != null) {
							Formatter<?> customFormatter = Formatters.get(customFormatterName);
							if (customFormatter == null) {
								throw new MetaDataException(metaDataName + " : customFormatter " + customFormatterName + " is not defined");
							}
							projectedColumn.setCustomFormatterName(customFormatterName);
						}
					}
					else if ((contentColumn != null) && (contentRepositoryColumn != null)) {
						DisplayType display = contentRepositoryColumn.getDisplay();
						@SuppressWarnings("null") // metadata built in code bypasses the XSD
						boolean displayMissing = (display == null);
						if (displayMissing) {
							throw new MetaDataException(metaDataName +
															" : The [display] for a content query column is missing in query " +
															defn.getName());
						}
						contentColumn.setDisplay(display);
						contentColumn.setPixelHeight(contentRepositoryColumn.getPixelHeight());
						String emptyThumbnailRelativeFile = contentRepositoryColumn.getEmptyThumbnailRelativeFile();
						if ((emptyThumbnailRelativeFile != null) &&
								(! DisplayType.thumbnail.equals(display))) {
							throw new MetaDataException(metaDataName + " : An [emptyThumbnailRelativeFile] should not be defined on content column " +
															column.getBinding() + IN_QUERY + defn.getName() +
															" as it is not a thumbnail content column");
						}
						contentColumn.setEmptyThumbnailRelativeFile(emptyThumbnailRelativeFile);
					}

					defn.getColumns().add(column);
				}
				query = defn;
			}
			else if (queryMetaData instanceof SQLMetaData sqlMetaData) {
				SQLDefinitionImpl defn = new SQLDefinitionImpl();
				populateQueryProperties(sqlMetaData,
											defn,
											metaDataName,
											queryNames,
											documentNames);
				value = sqlMetaData.getQuery();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean queryMissing = (value == null);
				if (queryMissing) {
					throw new MetaDataException(metaDataName + " : The [query] for SQL query " + defn.getName() + IS_REQUIRED);
				}
				defn.setQuery(value);
				defn.setOwningModule(result);
				query = defn;
			}
			else if (queryMetaData instanceof BizQLMetaData bizQLMetaData) {
				BizQLDefinitionImpl defn = new BizQLDefinitionImpl();
				populateQueryProperties(bizQLMetaData,
											defn,
											metaDataName,
											queryNames,
											documentNames);
				value = bizQLMetaData.getQuery();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean queryMissing = (value == null);
				if (queryMissing) {
					throw new MetaDataException(metaDataName + " : The [query] for BizQL query " + defn.getName() + IS_REQUIRED);
				}
				defn.setQuery(value);
				defn.setOwningModule(result);
				query = defn;
			}
			else if (queryMetaData instanceof MetaDataQueryReferenceMetaData documentQueryReferenceMetaData) {
				String name = documentQueryReferenceMetaData.getName();
				String ref = documentQueryReferenceMetaData.getRef();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean refMissing = (ref == null);
				if (refMissing) {
					throw new MetaDataException(metaDataName + " : The [ref] for a query import is required");
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean moduleRefMissing = (documentQueryReferenceMetaData.getModuleRef() == null);
				if (moduleRefMissing) {
					throw new MetaDataException(metaDataName + " : The [moduleRef] for query import " + ref + IS_REQUIRED);
				}
				validateQueryName((name != null) ? name : ref, metaDataName, queryNames, documentNames);

				MetaDataQueryReferenceImpl reference = new MetaDataQueryReferenceImpl(name,
																						documentQueryReferenceMetaData.getModuleRef(),
																						ref);
				reference.setOwningModule(result);
				query = reference;
			}
			else if (queryMetaData instanceof SQLReferenceMetaData sqlReferenceMetaData) {
				String name = sqlReferenceMetaData.getName();
				String ref = sqlReferenceMetaData.getRef();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean refMissing = (ref == null);
				if (refMissing) {
					throw new MetaDataException(metaDataName + " : The [ref] for an SQL import is required");
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean moduleRefMissing = (sqlReferenceMetaData.getModuleRef() == null);
				if (moduleRefMissing) {
					throw new MetaDataException(metaDataName + " : The [moduleRef] for SQL import " + ref + IS_REQUIRED);
				}
				validateQueryName((name != null) ? name : ref, metaDataName, queryNames, documentNames);

				SQLReferenceImpl reference = new SQLReferenceImpl(sqlReferenceMetaData.getName(),
																	sqlReferenceMetaData.getModuleRef(),
																	sqlReferenceMetaData.getRef());
				reference.setOwningModule(result);
				query = reference;
			}
			else if (queryMetaData instanceof BizQLReferenceMetaData bizQLReferenceMetaData) {
				String name = bizQLReferenceMetaData.getName();
				String ref = bizQLReferenceMetaData.getRef();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean refMissing = (ref == null);
				if (refMissing) {
					throw new MetaDataException(metaDataName + " : The [ref] for a BizQL import is required");
				}
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean moduleRefMissing = (bizQLReferenceMetaData.getModuleRef() == null);
				if (moduleRefMissing) {
					throw new MetaDataException(metaDataName + " : The [moduleRef] for BizQL import " + ref + IS_REQUIRED);
				}
				validateQueryName((name != null) ? name : ref, metaDataName, queryNames, documentNames);

				BizQLReferenceImpl reference = new BizQLReferenceImpl(bizQLReferenceMetaData.getName(),
																		bizQLReferenceMetaData.getModuleRef(),
																		bizQLReferenceMetaData.getRef());
				reference.setOwningModule(result);
				query = reference;
			}
			else {
				throw new MetaDataException(metaDataName + " : Unrecognised query type " +
												queryMetaData.getClass().getName());
			}

			result.putQuery(query);
		}

		// Check default query names exist as queries
		for (Entry<String, DocumentRef> ref : result.getDocumentRefs().entrySet()) {
			String defaultQueryName = ref.getValue().getDefaultQueryName();
			if ((defaultQueryName != null) && (! queryNames.contains(defaultQueryName))) {
				throw new MetaDataException(metaDataName + " : The default query of " + defaultQueryName +
												" does not exist for document " + ref.getKey());
			}
		}

		// Populate Roles

		Set<String> roleNames = new TreeSet<>();
		List<ModuleRoleMetaData> repositoryRoles = getRoles();
		for (ModuleRoleMetaData roleMetaData : repositoryRoles) {
			RoleImpl role = new RoleImpl();
			String roleName = roleMetaData.getName();
			if (roleName == null) {
				throw new MetaDataException(metaDataName + " : The [name] for a role is required");
			}
			if (! roleNames.add(roleName)) {
				throw new MetaDataException(metaDataName + " : Duplicate role named " + roleName);
			}
			if (documentNames.contains(roleName)) {
				throw new MetaDataException(metaDataName + " : The role named " + roleName + IS_A_MODULE_DOCUMENT_NAME);
			}
			role.setName(roleName);
			value = roleMetaData.getDescription();
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean descriptionMissing = (value == null);
			if (descriptionMissing) {
				throw new MetaDataException(metaDataName + " : The [description] for role " + roleName + IS_REQUIRED);
			}
			role.setDescription(value);
			role.setDocumentation(roleMetaData.getDocumentation());
			role.getProperties().putAll(roleMetaData.getProperties());

			// Populate privileges
			Set<String> docPrivNames = new TreeSet<>();
			List<DocumentPrivilegeMetaData> repositoryDocPrivileges = roleMetaData.getPrivileges();
			for (DocumentPrivilegeMetaData documentPrivilegeMetaData : repositoryDocPrivileges) {
				org.skyve.impl.metadata.user.DocumentPrivilege documentPrivilege = new org.skyve.impl.metadata.user.DocumentPrivilege();
				value = documentPrivilegeMetaData.getDocumentName();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean documentNameMissing = (value == null);
				if (documentNameMissing) {
					throw new MetaDataException(metaDataName + " : The [documentName] for a privilege is required for role " + roleName);
				}
				if (! docPrivNames.add(value)) {
					throw new MetaDataException(metaDataName + " : Duplicate document privilege for document " + value + IN_ROLE + roleName);
				}
				if (! documentNames.contains(value)) {
					String message = String.format("%1$s : The privilege [documentName] value of %2$s in role %3$s is not a module document. " +
														"Expected %2$s to be defined in the <documents> section of %4$s.xml",
													metaDataName, value, roleName, result.getName());
					throw new MetaDataException(message);
				}
				if (result.getDocumentRefs().get(value).getReferencedModuleName() != null) {
					throw new MetaDataException(metaDataName + " : The privilege [documentName] value of " + value +
													IN_ROLE + roleName +
													" cannot be for a document referenced from another module.  Document Privileges are to be made on the owning module only.");
				}

				documentPrivilege.setName(value);
				DocumentPermission docPermission = documentPrivilegeMetaData.getPermission();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean docPermissionMissing = (docPermission == null);
				if (docPermissionMissing) {
					throw new MetaDataException(metaDataName + " : Document permission is required for document " +
													documentPrivilege.getName() + IN_ROLE + roleName);
				}
				documentPrivilege.setPermission(docPermission);
				documentPrivilege.getProperties().putAll(documentPrivilegeMetaData.getProperties());

				role.getPrivileges().add(documentPrivilege);

				// Add the action privileges also
				List<ActionPrivilegeMetaData> repositoryActionPrivileges = documentPrivilegeMetaData.getActions();
				for (ActionPrivilegeMetaData actionPrivilegeMetaData : repositoryActionPrivileges) {
					ActionPrivilege actionPrivilege = new ActionPrivilege();
					value = actionPrivilegeMetaData.getActionName();
					@SuppressWarnings("null") // metadata built in code bypasses the XSD
					boolean actionNameMissing = (value == null);
					if (actionNameMissing) {
						throw new MetaDataException(metaDataName + " : The [actionName] for a privilege is required for document " +
														documentPrivilege.getName() + IN_ROLE + roleName);
					}
					actionPrivilege.setName(value);
					actionPrivilege.setDocumentName(documentPrivilege.getName());
					actionPrivilege.getProperties().putAll(actionPrivilegeMetaData.getProperties());

					role.getPrivileges().add(actionPrivilege);
				}

				// Add the content restrictions
				List<ContentRestriction> contentRestrictions = documentPrivilegeMetaData.getContentRestrictions();
				for (ContentRestriction contentRestriction : contentRestrictions) {
					value = contentRestriction.getAttributeName();
					@SuppressWarnings("null") // metadata built in code bypasses the XSD
					boolean attributeNameMissing = (value == null);
					if (attributeNameMissing) {
						throw new MetaDataException(metaDataName + " : The [attribute] for a content restriction is required for document " +
														documentPrivilege.getName() + IN_ROLE + roleName);
					}
					contentRestriction.setDocumentName(documentPrivilege.getName());

					role.getContentRestrictions().add(contentRestriction);
				}

				// Add the content permissions
				List<ContentPermission> contentPermissions = documentPrivilegeMetaData.getContentPermissions();
				for (ContentPermission contentPermission : contentPermissions) {
					value = contentPermission.getAttributeName();
					@SuppressWarnings("null") // metadata built in code bypasses the XSD
					boolean attributeNameMissing = (value == null);
					if (attributeNameMissing) {
						throw new MetaDataException(metaDataName + " : The [attribute] for a content permission is required for document " +
														documentPrivilege.getName() + IN_ROLE + roleName);
					}
					contentPermission.setDocumentName(documentPrivilege.getName());

					role.getContentPermissions().add(contentPermission);
				}
			}

			// Populate User Accesses
			List<ModuleRoleUserAccessMetaData> repositoryAccesses = roleMetaData.getAccesses();
			Map<UserAccess, Set<String>> accesses = role.getAccesses();
			for (ModuleRoleUserAccessMetaData accessMetaData : repositoryAccesses) {
				// Validate access metadata
				accessMetaData.validate(metaDataName, roleName, result);

				// Validate and add ux/uis
				Set<String> uxuis = null;
				List<ModuleRoleUserAccessUxUiMetadata> uxuisMetaData = accessMetaData.getUxuis();
				if (uxuisMetaData.isEmpty()) {
					uxuis = UserAccess.ALL_UX_UIS;
				}
				else {
					uxuis = new TreeSet<>();
					for (ModuleRoleUserAccessUxUiMetadata uxuiMetaData : uxuisMetaData) {
						String uxuiName = uxuiMetaData.getName();
						if (uxuiName == null) {
							throw new MetaDataException(metaDataName + " : [name] is required for UX/UI in user access " + accessMetaData.toUserAccess(moduleName).toString() + IN_ROLE + roleName);
						}
						if (! uxuis.add(uxuiMetaData.getName())) {
							throw new MetaDataException(metaDataName + " : Duplicate UX/UI of " + uxuiMetaData.getName() + " in user access " + accessMetaData.toUserAccess(moduleName).toString() + IN_ROLE + roleName);
						}
					}
				}

				// Put into accesses
				if (accesses.put(accessMetaData.toUserAccess(moduleName), uxuis) != null) {
					throw new MetaDataException(metaDataName + " : Duplicate user access " + accessMetaData.toUserAccess(moduleName).toString() + IN_ROLE + roleName);
				}
			}

			result.putRole(role);
		}

		// Populate the menu

		if (menu == null) {
			throw new MetaDataException(metaDataName + " : The module [menu] is required");
		}
		MenuImpl resultMenu = new MenuImpl();
		resultMenu.getProperties().putAll(menu.getProperties());

		List<MenuItem> items = resultMenu.getItems();
		populateModuleMenu(metaDataName, items, menu.getActions(), roleNames);
		result.setMenu(resultMenu);

		return result;
	}

	/**
	 * Converts menu action metadata into runtime menu items.
	 *
	 * <p>Side effects: appends converted runtime menu items to {@code items}.
	 *
	 * @param metaDataName the source metadata identifier used in validation errors
	 * @param items the destination list to receive converted runtime menu items
	 * @param actions source action metadata to convert
	 * @param validRoleNames role names valid for grants within this module
	 * @throws MetaDataException if required action attributes are missing or inconsistent
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void populateModuleMenu(@Nonnull String metaDataName,
										@Nonnull List<MenuItem> items,
										@Nonnull List<ActionMetaData> actions,
										@Nonnull Set<String> validRoleNames) {
		for (ActionMetaData action : actions) {
			if (action instanceof GroupMetaData group) {
				String value = action.getName();
				if (value == null) {
					throw new MetaDataException(metaDataName + " : The [name] for a menu group is required");
				}
				MenuGroupImpl menuGroup = new MenuGroupImpl();
				menuGroup.setName(value);
				menuGroup.getProperties().putAll(action.getProperties());
				populateUxuis(metaDataName, value, group.getUxuis(), menuGroup.getUxUis());
				populateModuleMenu(metaDataName, menuGroup.getItems(), group.getActions(), validRoleNames);

				items.add(menuGroup);
			}
			else if (action instanceof CalendarItemMetaData item) {
				org.skyve.impl.metadata.module.menu.CalendarItem result = new org.skyve.impl.metadata.module.menu.CalendarItem();
				populateItem(metaDataName, validRoleNames, result, item);

				String documentName = item.getDocumentName();
				String queryName = item.getQueryName();
				String modelName = item.getModelName();
				String startBinding = item.getStartBinding();
				String endBinding = item.getEndBinding();

				if (documentName != null) {
					if (modelName != null) {
						// a model supplies its own events so it doesn't need the bindings
						if ((queryName != null) ||
								(startBinding != null) ||
								(endBinding != null)) {
							throw new MetaDataException(metaDataName + " : If [model] is present, then [query], " +
															"[startBinding] and [endBinding] should be absent for menu item " + item.getName());
						}
					}
					else if ((queryName != null) ||
								(startBinding == null) ||
								(endBinding == null)) {
						throw new MetaDataException(metaDataName + MENU_DOCUMENT_QUERY_EXCLUSIVITY +
														"and [startBinding] and [endBinding] are required for menu item " + item.getName());
					}
				}
				else if (queryName != null) {
					if ((modelName != null) ||
							(startBinding == null) ||
							(endBinding == null)) {
						throw new MetaDataException(metaDataName + MENU_QUERY_EXCLUSIVITY +
														"and [startBinding] and [endBinding] are required for menu item " + item.getName());
					}
				}
				else if (modelName != null) {
					throw new MetaDataException(metaDataName + MENU_MODEL_DOCUMENT_REQUIRED +
													FOR_MENU_ITEM + item.getName());
				}
				else {
					throw new MetaDataException(metaDataName + MENU_TARGET_REQUIRED +
													MENU_TARGET_REQUIRED_SUFFIX + item.getName());
				}

				result.setDocumentName(documentName);
				result.setModelName(modelName);
				result.setQueryName(queryName);
				result.setStartBinding(startBinding);
				result.setEndBinding(endBinding);

				items.add(result);
			}
			else if (action instanceof LinkItemMetaData item) {
				org.skyve.impl.metadata.module.menu.LinkItem result = new org.skyve.impl.metadata.module.menu.LinkItem();
				populateItem(metaDataName, validRoleNames, result, item);

				String href = item.getHref();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean hrefMissing = (href == null);
				if (hrefMissing) {
					throw new MetaDataException(metaDataName + " : [href] is required for menu item " + item.getName());
				}
				result.setHref(href);

				items.add(result);
			}
			else if (action instanceof EditItemMetaData item) {
				org.skyve.impl.metadata.module.menu.EditItem result = new org.skyve.impl.metadata.module.menu.EditItem();
				populateItem(metaDataName, validRoleNames, result, item);

				String documentName = item.getDocumentName();
				@SuppressWarnings("null") // metadata built in code bypasses the XSD
				boolean documentNameMissing = (documentName == null);
				if (documentNameMissing) {
					throw new MetaDataException(metaDataName + " : [document] is required for menu item " + item.getName());
				}
				result.setDocumentName(documentName);

				items.add(result);
			}
			else if (action instanceof ListItemMetaData item) {
				org.skyve.impl.metadata.module.menu.ListItem result = new org.skyve.impl.metadata.module.menu.ListItem();
				populateItem(metaDataName, validRoleNames, result, item);

				String documentName = item.getDocumentName();
				String queryName = item.getQueryName();
				String modelName = item.getModelName();

				if (documentName != null) {
					if (queryName != null) {
						throw new MetaDataException(metaDataName +
														MENU_DOCUMENT_QUERY_EXCLUSIVITY +
														FOR_MENU_ITEM + item.getName());
					}
				}
				else if (queryName != null) {
					if (modelName != null) {
						throw new MetaDataException(metaDataName + MENU_QUERY_EXCLUSIVITY +
														FOR_MENU_ITEM + item.getName());
					}
				}
				else if (modelName != null) {
					throw new MetaDataException(metaDataName + MENU_MODEL_DOCUMENT_REQUIRED +
													FOR_MENU_ITEM + item.getName());
				}
				else {
					throw new MetaDataException(metaDataName + MENU_TARGET_REQUIRED +
													MENU_TARGET_REQUIRED_SUFFIX + item.getName());
				}

				result.setDocumentName(documentName);
				result.setQueryName(queryName);
				result.setModelName(modelName);
				result.setAutoPopulate(! Boolean.FALSE.equals(item.getAutoPopulate()));

				items.add(result);
			}
			else if (action instanceof MapItemMetaData item) {
				org.skyve.impl.metadata.module.menu.MapItem result = new org.skyve.impl.metadata.module.menu.MapItem();
				populateItem(metaDataName, validRoleNames, result, item);

				String documentName = item.getDocumentName();
				String queryName = item.getQueryName();
				String modelName = item.getModelName();
				String geometryBinding = item.getGeometryBinding();
				Integer refreshTimeInSeconds = item.getRefreshTimeInSeconds();

				if (documentName != null) {
					if ((queryName != null) ||
							(geometryBinding == null)) {
						throw new MetaDataException(metaDataName + MENU_DOCUMENT_QUERY_EXCLUSIVITY +
														"and [geometryBinding] is required for menu item " + item.getName());
					}
				}
				else if (queryName != null) {
					if ((modelName != null) ||
							(geometryBinding == null)) {
						throw new MetaDataException(metaDataName + MENU_QUERY_EXCLUSIVITY +
														"and [geometryBinding] is required for menu item " + item.getName());
					}
				}
				else if (modelName != null) {
					throw new MetaDataException(metaDataName + MENU_MODEL_DOCUMENT_REQUIRED +
													FOR_MENU_ITEM + item.getName());
				}
				else {
					throw new MetaDataException(metaDataName + MENU_TARGET_REQUIRED +
													MENU_TARGET_REQUIRED_SUFFIX + item.getName());
				}
				if ((refreshTimeInSeconds != null) && refreshTimeInSeconds.intValue() < 5) {
					throw new MetaDataException(metaDataName + " : [refreshTimeInSeconds] must be at least 5");
				}

				result.setDocumentName(documentName);
				result.setModelName(modelName);
				result.setQueryName(queryName);
				result.setGeometryBinding(geometryBinding);
				result.setShowRefreshControls(item.getShowRefreshControls());
				result.setRefreshTimeInSeconds(refreshTimeInSeconds);

				items.add(result);
			}
			else if (action instanceof TreeItemMetaData item) {
				org.skyve.impl.metadata.module.menu.TreeItem result = new org.skyve.impl.metadata.module.menu.TreeItem();
				populateItem(metaDataName, validRoleNames, result, item);

				String documentName = item.getDocumentName();
				String queryName = item.getQueryName();
				String modelName = item.getModelName();

				if (documentName != null) {
					if (queryName != null) {
						throw new MetaDataException(metaDataName + " : If [document] is present, " +
														"then [query] should be absent for menu item " +
														item.getName());
					}
				}
				else if (queryName != null) {
					if (modelName != null) {
						throw new MetaDataException(metaDataName + MENU_QUERY_EXCLUSIVITY +
														FOR_MENU_ITEM + item.getName());
					}
				}
				else if (modelName != null) {
					throw new MetaDataException(metaDataName + MENU_MODEL_DOCUMENT_REQUIRED +
													FOR_MENU_ITEM + item.getName());
				}
				else {
					throw new MetaDataException(metaDataName + MENU_TARGET_REQUIRED +
													MENU_TARGET_REQUIRED_SUFFIX + item.getName());
				}

				result.setDocumentName(documentName);
				result.setModelName(modelName);
				result.setQueryName(queryName);
				result.setAutoPopulate(! Boolean.FALSE.equals(item.getAutoPopulate()));

				items.add(result);
			}
			else {
				throw new MetaDataException("Item " + action.getClass() + " is not supported");
			}
		}
	}

	/**
	 * Populates common runtime menu-item state from source metadata.
	 *
	 * <p>Side effects: mutates {@code result} by setting name, properties, role
	 * grants, and UX/UI constraints.
	 *
	 * @param metaDataName the source metadata identifier used in validation errors
	 * @param validRoleNames role names valid for grants within this module
	 * @param result the destination runtime menu item
	 * @param metadata the source item metadata
	 * @throws MetaDataException if required name/grant attributes are missing, duplicated, or invalid
	 */
	private void populateItem(@Nonnull String metaDataName,
								@Nonnull Set<String> validRoleNames,
								@Nonnull AbstractMenuItem result,
								@Nonnull ItemMetaData metadata) {
		String value = metadata.getName();
		if (value == null) {
			throw new MetaDataException(metaDataName + " : The [name] for a menu item is required");
		}
		result.setName(value);
		result.getProperties().putAll(metadata.getProperties());

		Set<String> grantNames = new TreeSet<>();
		List<GrantedTo> grants = metadata.getRoles();
		if (grants.isEmpty()) {
			throw new MetaDataException(metaDataName + " : At least one role is required for menu item " + result.getName());
		}
		for (GrantedTo grant : grants) {
			value = grant.getRoleName();
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean roleNameMissing = (value == null);
			if (roleNameMissing) {
				throw new MetaDataException(metaDataName + " : The [roleName] is required for a grant for menu item " +
												result.getName());
			}
			if (! grantNames.add(value)) {
				throw new MetaDataException(metaDataName + " : Duplicate grant for role " +
												value + " in menu item " + result.getName());
			}
			if (! validRoleNames.contains(value)) {
				// allow implicit data administrator role through
				if (! UserImpl.DATA_ADMINISTRATOR_ROLE.equals(getName() + '.' + value)) {
					throw new MetaDataException(metaDataName + " : The role " + value + " granted in menu item " +
													result.getName() + " is not defined in this module");
				}
			}
			result.getRoleNames().add(value);
		}
		populateUxuis(metaDataName, result.getName(), metadata.getUxuis(), result.getUxUis());
	}

	/**
	 * Copies shared query-definition fields from repository metadata into a runtime query.
	 *
	 * @param queryMetaData the source query metadata
	 * @param query the destination runtime query definition
	 * @param metaDataName the source metadata identifier used in validation errors
	 * @param queryNames accumulator used to detect duplicate query names
	 * @param documentNames document names used to prevent query/document naming collisions
	 * @throws MetaDataException if required fields are missing or naming rules are violated
	 */
	private static void populateQueryProperties(@Nonnull QueryDefinitionMetaData queryMetaData,
													@Nonnull QueryDefinitionImpl query,
													@Nonnull String metaDataName,
													@Nonnull Set<String> queryNames,
													@Nonnull Set<String> documentNames) {
		String value = queryMetaData.getName();

		if (value == null) {
			throw new MetaDataException(metaDataName + " : The [name] for a query is required");
		}
		validateQueryName(value, metaDataName, queryNames, documentNames);
		query.setName(value);

		value = queryMetaData.getDescription();
		if (value == null) {
			throw new MetaDataException(metaDataName + " : The [description] for query " + query.getName() + IS_REQUIRED);
		}
		query.setDescription(value);
		query.setDocumentation(queryMetaData.getDocumentation());

		Integer timeoutInSeconds = queryMetaData.getTimeoutInSeconds();
		if (timeoutInSeconds != null) {
			query.setTimeoutInSeconds(timeoutInSeconds.intValue());
		}

		query.getProperties().putAll(queryMetaData.getProperties());
	}

	/**
	 * Validates that a query name is unique and does not clash with module document names.
	 *
	 * @param name the query name to validate
	 * @param metaDataName the source metadata identifier used in validation errors
	 * @param queryNames accumulator used to detect duplicate query names
	 * @param documentNames document names used to prevent query/document naming collisions
	 * @throws MetaDataException if the query name is duplicated or conflicts with a document name
	 */
	private static void validateQueryName(@Nonnull String name,
											@Nonnull String metaDataName,
											@Nonnull Set<String> queryNames,
											@Nonnull Set<String> documentNames) {
		if (! queryNames.add(name)) {
			throw new MetaDataException(metaDataName + " : Duplicate query named " + name);
		}
		if (documentNames.contains(name)) {
			throw new MetaDataException(metaDataName + " : The query named " + name + IS_A_MODULE_DOCUMENT_NAME);
		}
	}

	/**
	 * Validates and copies UX/UI applicability entries.
	 *
	 * <p>Side effects: adds validated UX/UI names into {@code uxuisToAddTo}.
	 *
	 * @param metaDataName the source metadata identifier used in validation errors
	 * @param itemName the owning menu item name
	 * @param uxuis source UX/UI applicability metadata
	 * @param uxuisToAddTo destination set receiving validated UX/UI names
	 * @throws MetaDataException if a UX/UI name is missing or duplicated
	 */
	private static void populateUxuis(@Nonnull String metaDataName,
										@Nonnull String itemName,
										@Nonnull List<ApplicableTo> uxuis,
										@Nonnull Set<String> uxuisToAddTo) {
		Set<String> applicableUxuis = new TreeSet<>();
		for (ApplicableTo uxui : uxuis) {
			String value = uxui.getUxUi();
			@SuppressWarnings("null") // metadata built in code bypasses the XSD
			boolean uxUiMissing = (value == null);
			if (uxUiMissing) {
				throw new MetaDataException(metaDataName + " : The [name] is required for a uxui for menu item " +
												itemName);
			}
			if (! applicableUxuis.add(value)) {
				throw new MetaDataException(metaDataName + " : Duplicate uxui " +
												value + " in menu item " + itemName);
			}
			uxuisToAddTo.add(value);
		}
	}
}
