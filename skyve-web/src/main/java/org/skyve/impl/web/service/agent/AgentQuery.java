package org.skyve.impl.web.service.agent;

import java.time.DateTimeException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.ResolverStyle;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Pattern;

import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.web.SortParameterImpl;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.view.model.list.DocumentQueryListModel;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.util.Binder;
import org.skyve.util.OWASP;
import org.skyve.web.SortParameter;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The {@value AgentToolNames#QUERY} tool: a page of rows of a list the user can reach, as the user's list would show
 * them, with the user's document permissions and data scope.
 *
 * <p>Stricter than SmartClient's list servlet, which takes a filter on any binding of the document and a sort on any
 * binding: a filter or a sort here may name only a column of the list that is filterable or sortable (and a filter
 * not an expression column), so that an agent cannot probe values the list does not show. A column bound to a
 * {@code secret} attribute, or to an attribute type the agent service cannot convert, is left out of the list
 * altogether. Aggregate queries, and queries whose from or filter clause or a column's expression or filter takes a
 * parameter, are refused. A page of a query is in a total order: the list's sort, then bizId, so that paging neither
 * repeats nor skips a row. A list model, as a menu names it (its document and its name), is read as the menu's list
 * reads it, with no bean, in the model's own order.
 *
 * <p>A date ({@code yyyy-MM-dd}) on a date-time or timestamp column compares with that whole local day, as both
 * browsers' list grids filter a date-time shown as a date (SmartClient's {@code BizUtil.dayCriteria}, the Vue list
 * grid's {@code Criteria.js dayCriteria}): equals is from the day's start to the next day's, notEquals outside that
 * or no value, lessThan before the day, lessThanOrEqualTo before the next day, greaterThan from the next day and
 * greaterThanOrEqualTo from the day.
 *
 * <p>Threading: thread-confined; an instance serves one call, on the thread's persistence.
 */
final class AgentQuery {
	/** A named parameter in a query's from or filter clause or a column's expression, such as {@code :contactId}. */
	private static final Pattern PARAMETER = Pattern.compile(":[A-Za-z_]");
	/** The refusal of a call that names both or neither of a query and a document, or a model without its document. */
	private static final String GIVE_ONE_LIST = "Give one of query and document, and a model only with its document";
	/** A day on the wire, strictly, as {@link AgentValues} reads a date. */
	private static final DateTimeFormatter DAY = DateTimeFormatter.ofPattern("uuuu-MM-dd").withResolverStyle(ResolverStyle.STRICT);

	/** What the user can see. */
	private final @Nonnull AgentDiscovery discovery;

	/**
	 * A column of a list as an agent sees it.
	 *
	 * @param key the binding, or for an expression column the column's name, under which a row holds its value;
	 * 			never {@code null}
	 * @param column the column; never {@code null}
	 * @param title the column's title; never {@code null}
	 * @param attribute the attribute the column's binding resolves to, or {@code null} for an expression column or an
	 * 			implicit attribute
	 * @param sortable whether a sort may name the column
	 * @param filterable whether a filter may name the column
	 */
	record Column(@Nonnull String key,
					@Nonnull MetaDataQueryProjectedColumn column,
					@Nonnull String title,
					@Nullable Attribute attribute,
					boolean sortable,
					boolean filterable) {
		/**
		 * Returns the column as a list that cannot be queried shows it: neither sortable nor filterable.
		 *
		 * @return a new column; never {@code null}
		 */
		@Nonnull Column unqueryable() {
			return new Column(key, column, title, attribute, false, false);
		}

		/**
		 * Returns the column as a list whose model has no filter shows it: sortable as before, but not filterable.
		 *
		 * @return a new column; never {@code null}
		 */
		@Nonnull Column unfilterable() {
			return new Column(key, column, title, attribute, sortable, false);
		}
	}

	/**
	 * A page of a list's rows, as an agent is answered them.
	 *
	 * @param rows the page's rows, sanitised as SmartClient's list servlet sanitises them; never {@code null}
	 * @param totalRows how many rows the whole list has
	 */
	record Fetched(@Nonnull List<Bean> rows, long totalRows) {}

	/**
	 * The list a call names, ready to read.
	 *
	 * @param model the list's model; never {@code null}
	 * @param document the model's driving document, which the user may read; never {@code null}
	 */
	private record Listed(@Nonnull ListModel<Bean> model, @Nonnull Document document) {}

	/**
	 * A list model of a query over a persistent document whose detail query orders by bizId last, after the list's
	 * own orderings and a call's sort, so that every page of it is in a total order.
	 */
	private static final class TotalOrderListModel extends DocumentQueryListModel<Bean> {
		/**
		 * Creates the model.
		 *
		 * @param query the query; never {@code null}
		 */
		TotalOrderListModel(@Nonnull MetaDataQueryDefinition query) {
			super(query);
		}

		/**
		 * {@inheritDoc}
		 *
		 * @implNote Appends an ordering by bizId to the detail query; a call's sort is inserted ahead of the query's
		 * 			own orderings, and both are ahead of this one.
		 */
		@Override
		public @Nonnull Page fetch() throws Exception {
			establishQueries();
			Objects.requireNonNull(getDetailQuery(), "A list model established no detail query")
					.addBoundOrdering(Bean.DOCUMENT_ID, SortDirection.ascending);
			return super.fetch();
		}
	}

	/**
	 * Creates the tool for the user that a discovery serves.
	 *
	 * @param discovery what the user can see; never {@code null}
	 */
	AgentQuery(@Nonnull AgentDiscovery discovery) {
		this.discovery = discovery;
	}

	/**
	 * Returns the columns of a query that an agent sees: its projected columns, except those bound to a
	 * {@code secret} attribute or to an attribute whose values {@link AgentValues} cannot convert, in the query's
	 * order.
	 *
	 * <p>Complexity: O(c) time, where c is the number of the query's columns.
	 *
	 * @param discovery what the user can see; never {@code null}
	 * @param query the query; never {@code null}
	 * @return a new list; never {@code null}
	 */
	static @Nonnull List<Column> columns(@Nonnull AgentDiscovery discovery, @Nonnull MetaDataQueryDefinition query) {
		return columns(discovery.getCustomer(), discovery.drivingDocument(query), EXT.newListModel(query));
	}

	/**
	 * Returns the columns of a list model that an agent sees.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param document the model's driving document; never {@code null}
	 * @param model the model; never {@code null}
	 * @return a new list; never {@code null}
	 */
	static @Nonnull List<Column> columns(@Nonnull Customer customer,
											@Nonnull Document document,
											@Nonnull ListModel<Bean> model) {
		Module module = customer.getModule(document.getOwningModuleName());
		List<MetaDataQueryColumn> queryColumns = model.getColumns();
		List<Column> result = new ArrayList<>(queryColumns.size());
		for (MetaDataQueryColumn queryColumn : queryColumns) {
			if ((queryColumn instanceof MetaDataQueryProjectedColumn column) && column.isProjected()) {
				Column agentColumn = column(customer, module, document, model, column);
				if (agentColumn != null) {
					result.add(agentColumn);
				}
			}
		}
		return result;
	}

	/**
	 * Returns a projected column as an agent sees it, unless it is bound to a {@code secret} or view-only attribute, or
	 * to an attribute whose values {@link AgentValues} cannot convert.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param module the module of the column's query; never {@code null}
	 * @param document the query's driving document; never {@code null}
	 * @param model the query's list model, which titles its columns; never {@code null}
	 * @param column the column; never {@code null}
	 * @return the column, or {@code null} if an agent may not see it
	 */
	static @Nullable Column column(@Nonnull Customer customer,
									@Nonnull Module module,
									@Nonnull Document document,
									@Nonnull ListModel<Bean> model,
									@Nonnull MetaDataQueryProjectedColumn column) {
		String binding = column.getBinding();
		Attribute attribute = (binding == null) ?
								null :
								Binder.getMetaDataForBinding(customer, module, document, binding).getAttribute();
		if ((attribute != null) &&
				((! AgentDiscovery.isDescribed(attribute)) || (! AgentValues.isSupported(attribute.getAttributeType())))) {
			return null;
		}
		String title = model.determineColumnTitle(column);
		String key = (binding == null) ?
						Objects.requireNonNull(column.getName(), "A query column has neither a binding nor a name") :
						binding;
		return new Column(key,
							column,
							(title == null) ? key : title,
							attribute,
							column.isSortable(),
							column.isFilterable() && (binding != null));
	}

	/**
	 * Describes columns as {@value AgentToolNames#DESCRIBE_DOCUMENT} and {@value AgentToolNames#QUERY} answer them.
	 *
	 * <p>A hidden column is marked {@code "hidden": true}.
	 *
	 * @param columns the columns; never {@code null}
	 * @return a new list; never {@code null}
	 */
	static @Nonnull List<Map<String, Object>> describe(@Nonnull List<Column> columns) {
		List<Map<String, Object>> result = new ArrayList<>(columns.size());
		for (Column column : columns) {
			Map<String, Object> entry = entry(column, AgentToolNames.NAME_KEY, AgentToolNames.TITLE_KEY);
			MetaDataQueryProjectedColumn queryColumn = column.column();
			AgentDiscovery.putIfNotNull(entry, AgentToolNames.BINDING_KEY, queryColumn.getBinding());
			// a hidden column is in the list's data, which a SmartClient user can show, but not in its grid
			if (queryColumn.isHidden()) {
				entry.put(AgentToolNames.HIDDEN_KEY, Boolean.TRUE);
			}
			entry.put(AgentToolNames.SORTABLE_KEY, Boolean.valueOf(column.sortable()));
			entry.put(AgentToolNames.FILTERABLE_KEY, Boolean.valueOf(column.filterable()));
			result.add(entry);
		}
		return result;
	}

	/**
	 * Starts the entry of a column as an agent is answered it: its key, its title and, for an attribute, its type, under
	 * the names the tool answers them by.
	 *
	 * @param column the column; never {@code null}
	 * @param keyName the name of the column's key, {@code name} or {@code binding}; never {@code null}
	 * @param titleName the name of the column's title, {@code title} or {@code label}; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	static @Nonnull Map<String, Object> entry(@Nonnull Column column, @Nonnull String keyName, @Nonnull String titleName) {
		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(keyName, column.key());
		result.put(titleName, column.title());
		Attribute attribute = column.attribute();
		if (attribute != null) {
			result.put(AgentToolNames.TYPE_KEY, attribute.getAttributeType().name());
		}
		return result;
	}

	/**
	 * Fetches a page of a list: from a row, at most a number of rows, sanitised as SmartClient's list servlet sanitises
	 * them, with no HTML escaping, as the agent reads JSON.
	 *
	 * <p>Side effects: the rows read are sanitised in place, so the caller should roll back.
	 *
	 * @param model the list; never {@code null}
	 * @param start the first row, from 0
	 * @param limit the most rows
	 * @return the page; never {@code null}
	 * @throws Exception if the list cannot be read
	 */
	static @Nonnull Fetched fetch(@Nonnull ListModel<Bean> model, int start, int limit) throws Exception {
		model.setStartRow(start);
		model.setEndRow((int) Math.min((long) start + limit, Integer.MAX_VALUE));
		Page page = model.fetch();
		List<Bean> rows = rows(page);
		OWASP.sanitiseAndEscapeListModelRows(rows, model.getColumns(), false);
		return new Fetched(rows, page.getTotalRows());
	}

	/**
	 * Returns a fetched page's rows.
	 *
	 * @param page the page; never {@code null}
	 * @return the rows; never {@code null}
	 * @throws NullPointerException if the list model answered no rows list
	 */
	static @Nonnull List<Bean> rows(@Nonnull Page page) {
		return Objects.requireNonNull(page.getRows(), "A list model fetched a page with no rows list");
	}

	/**
	 * Says why a query cannot be queried, if it cannot: it is an aggregate, or its from or filter clause, or a column's
	 * expression or filter, takes a named parameter, which an agent has no way to give.
	 *
	 * <p>Complexity: O(c) time, where c is the number of the query's columns.
	 *
	 * @param query the query; never {@code null}
	 * @return why, or {@code null} if it can be queried
	 */
	static @Nullable String unsupported(@Nonnull MetaDataQueryDefinition query) {
		if (query.isAggregate()) {
			return "An aggregate list cannot be queried";
		}
		boolean parameter = hasParameter(query.getFromClause()) || hasParameter(query.getFilterClause());
		for (MetaDataQueryColumn column : query.getColumns()) {
			parameter = parameter ||
							hasParameter(column.getFilterExpression()) ||
							((column instanceof MetaDataQueryProjectedColumn projected) && hasParameter(projected.getExpression()));
		}
		return parameter ? "A list that takes parameters cannot be queried" : null;
	}

	/**
	 * Answers {@value AgentToolNames#QUERY}.
	 *
	 * <p>Side effects: reads through the thread's persistence, which applies the user's data scope; the rows read are
	 * sanitised in place as SmartClient's list servlet sanitises them, so the caller should roll back.
	 *
	 * @param arguments {@code module}, one of {@code query} and {@code document} (and with the document, optionally a
	 * 			{@code model} of it), and optionally {@code filter}, {@code sort}, {@code start} and {@code limit}; never
	 * 			{@code null}
	 * @return the result; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} for a list the user cannot reach (or that does not exist),
	 * 			{@value AgentRefusal#UNSUPPORTED} for an aggregate query or one that takes parameters,
	 * 			{@value AgentRefusal#BAD_REQUEST} for arguments the tool does not take, more than
	 * 			{@value AgentToolNames#MAX_FILTER_TERMS} filter or {@value AgentToolNames#MAX_SORT_TERMS} sort terms, and
	 * 			{@value AgentRefusal#TYPE_MISMATCH} for a filter value of the wrong type
	 * @throws Exception if the list cannot be read
	 */
	@Nonnull Map<String, Object> query(@Nonnull Map<String, Object> arguments) throws Exception {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.MODULE_KEY, AgentToolNames.QUERY_KEY, AgentToolNames.DOCUMENT_KEY, AgentToolNames.MODEL_KEY,
											AgentToolNames.FILTER_KEY, AgentToolNames.SORT_KEY, AgentToolNames.START_KEY, AgentToolNames.LIMIT_KEY);
		String moduleName = AgentTools.requiredString(arguments, AgentToolNames.MODULE_KEY);
		String queryName = AgentTools.optionalString(arguments, AgentToolNames.QUERY_KEY);
		String documentName = AgentTools.optionalString(arguments, AgentToolNames.DOCUMENT_KEY);
		String modelName = AgentTools.optionalString(arguments, AgentToolNames.MODEL_KEY);
		if (((queryName != null) && (documentName != null)) || ((modelName != null) && (documentName == null))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, GIVE_ONE_LIST);
		}
		int start = AgentTools.integer(arguments, AgentToolNames.START_KEY, 0, 0, Integer.MAX_VALUE);
		int limit = AgentTools.integer(arguments, AgentToolNames.LIMIT_KEY, AgentToolNames.DEFAULT_QUERY_LIMIT, 1, AgentToolNames.MAX_QUERY_LIMIT);

		Customer customer = discovery.getCustomer();
		Listed listed = (modelName == null) ?
							queryList(customer, list(moduleName, queryName, documentName)) :
							modelList(moduleName, Objects.requireNonNull(documentName), modelName);
		Document document = listed.document();
		ListModel<Bean> model = listed.model();
		List<Column> columns = columns(customer, document, model);
		boolean bizKey = AgentDiscovery.isBizKeyDescribed(customer, document);
		addFilter(model, columns, arguments.get(AgentToolNames.FILTER_KEY));
		model.setSortParameters(sorts(columns, arguments.get(AgentToolNames.SORT_KEY)));
		Fetched page = fetch(model, start, limit);
		List<Bean> beans = page.rows();

		List<Map<String, Object>> rows = new ArrayList<>(beans.size());
		for (Bean bean : beans) {
			rows.add(row(bean, columns, bizKey));
		}
		long totalRows = page.totalRows();
		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		AgentDiscovery.putIfNotNull(result, AgentToolNames.QUERY_KEY, queryName);
		AgentDiscovery.putIfNotNull(result, AgentToolNames.MODEL_KEY, modelName);
		result.put(AgentToolNames.DOCUMENT_KEY, document.getName());
		result.put(AgentToolNames.COLUMNS_KEY, describe(columns));
		result.put(AgentToolNames.ROWS_KEY, rows);
		result.put(AgentToolNames.START_KEY, Integer.valueOf(start));
		result.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(limit));
		result.put(AgentToolNames.TOTAL_ROWS_KEY, Long.valueOf(totalRows));
		result.put(AgentToolNames.MORE_KEY, Boolean.valueOf(start + (long) rows.size() < totalRows));
		return result;
	}

	/**
	 * Returns a list model of a query whose pages are in a total order.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param query the query; never {@code null}
	 * @param document the query's driving document; never {@code null}
	 * @return the model; never {@code null}
	 */
	static @Nonnull ListModel<Bean> newListModel(@Nonnull Customer customer,
															@Nonnull MetaDataQueryDefinition query,
															@Nonnull Document document) {
		if (document.isDynamic()) {
			// a dynamic list reads its rows in bizId order and sorts them in memory, stably: bizId breaks ties already
			return EXT.newListModel(query);
		}
		TotalOrderListModel result = new TotalOrderListModel(query);
		result.postConstruct(customer, true);
		return result;
	}

	/**
	 * Returns a query's list, ready to read, if an agent can query it.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param query the query, which the user can reach; never {@code null}
	 * @return the list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} for an aggregate query or one that takes parameters
	 */
	private @Nonnull Listed queryList(@Nonnull Customer customer, @Nonnull MetaDataQueryDefinition query) {
		String unsupported = unsupported(query);
		if (unsupported != null) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, unsupported);
		}
		Document document = discovery.drivingDocument(query);
		return new Listed(newListModel(customer, query, document), document);
	}

	/**
	 * Returns a document's list model, ready to read, if the module's menu offers the user a list of it, as the menu's
	 * list is served ({@link AgentDiscovery#menuListModel}).
	 *
	 * @param moduleName the module, as the menu names it; never {@code null}
	 * @param documentName the model's document, as the module refers to it; never {@code null}
	 * @param modelName the model; never {@code null}
	 * @return the list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the menu offers the user no list of it, the user cannot
	 * 			reach it, or it does not exist
	 * @throws NullPointerException if the model has no driving document
	 */
	private @Nonnull Listed modelList(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String modelName) {
		Module module = module(moduleName);
		ListModel<Bean> model = (module == null) ? null : discovery.menuListModel(module, documentName, modelName);
		if (model == null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no model " + modelName + " of document " + documentName + " in module " + moduleName);
		}
		return new Listed(model, Objects.requireNonNull(model.getDrivingDocument()));
	}

	/**
	 * Returns the list a call names, if the user can reach it.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param queryName the module query, or {@code null} for a document's default list
	 * @param documentName the document whose default list it is, or {@code null} for a module query
	 * @return the query; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the user cannot reach it, or it does not exist;
	 * 			{@value AgentRefusal#BAD_REQUEST} if neither a query nor a document is named
	 */
	private @Nonnull MetaDataQueryDefinition list(@Nonnull String moduleName,
													@Nullable String queryName,
													@Nullable String documentName) {
		if (queryName != null) {
			return moduleQuery(moduleName, queryName);
		}
		if (documentName != null) {
			return defaultList(moduleName, documentName);
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST, GIVE_ONE_LIST);
	}

	/**
	 * Returns a module query, if the user can list it.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param queryName the query; never {@code null}
	 * @return the query; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the user cannot list it, or it does not exist
	 */
	private @Nonnull MetaDataQueryDefinition moduleQuery(@Nonnull String moduleName, @Nonnull String queryName) {
		Module module = module(moduleName);
		MetaDataQueryDefinition query = (module == null) ? null : module.getMetaDataQuery(queryName);
		if ((query == null) || (! discovery.isVisible(moduleName, query, discovery.drivingDocument(query)))) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no query " + queryName + " in module " + moduleName);
		}
		return query;
	}

	/**
	 * Returns a document's default list from a module, if the user can list it.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param documentName the document; never {@code null}
	 * @return the list's query; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the user cannot list it, or it does not exist
	 */
	private @Nonnull MetaDataQueryDefinition defaultList(@Nonnull String moduleName, @Nonnull String documentName) {
		Module module = module(moduleName);
		Document document = (module == null) ? null : discovery.document(module, documentName);
		if ((module == null) || (document == null) || (! discovery.isDefaultListVisible(moduleName, document))) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no document " + documentName + " in module " + moduleName);
		}
		return module.getDocumentDefaultQuery(discovery.getCustomer(), documentName);
	}

	/**
	 * Returns a module of the user's customer, whether or not its menu shows the user anything: a list the user can
	 * reach (which the callers check) may be in such a module.
	 *
	 * <p>Complexity: O(m) time, where m is the number of the customer's modules.
	 *
	 * @param moduleName the module's name, as the agent gave it; never {@code null}
	 * @return the module, or {@code null} if the customer has none of that name
	 */
	private @Nullable Module module(@Nonnull String moduleName) {
		for (Module module : discovery.getCustomer().getModules()) {
			if (module.getName().equals(moduleName)) {
				return module;
			}
		}
		return null;
	}

	/**
	 * Indicates whether a from or filter clause takes a named parameter.
	 *
	 * @param clause the clause, or {@code null}
	 * @return {@code true} if it names a parameter
	 */
	private static boolean hasParameter(@Nullable String clause) {
		return (clause != null) && PARAMETER.matcher(clause).find();
	}

	/**
	 * Adds a call's filter terms to a list's filter, all of which must match.
	 *
	 * @param model the list; never {@code null}
	 * @param columns the list's columns as the agent sees them; never {@code null}
	 * @param filter the {@code filter} argument: a JSON array of terms, or {@code null} for none
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for more than {@value AgentToolNames#MAX_FILTER_TERMS} terms, a
	 * 			list whose model has no filter (one that lists what it has, as admin's backups), a term that is malformed
	 * 			or does not name a filterable column, an operator the column's type does not take, or a {@code notEquals}
	 * 			on a list whose model makes no new filter; {@value AgentRefusal#TYPE_MISMATCH} for a value of the wrong
	 * 			type
	 */
	static void addFilter(@Nonnull ListModel<Bean> model, @Nonnull List<Column> columns, @Nullable Object filter) {
		if (filter == null) {
			return;
		}
		if (! (filter instanceof List<?> terms)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument filter must be an array");
		}
		if (terms.isEmpty()) {
			return;
		}
		if (terms.size() > AgentToolNames.MAX_FILTER_TERMS) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "A filter takes at most " + AgentToolNames.MAX_FILTER_TERMS + " terms");
		}
		Filter modelFilter = model.getFilter();
		if (modelFilter == null) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "This list lists what it has and cannot be filtered");
		}
		for (Object term : terms) {
			Map<String, Object> map = term(term, AgentToolNames.FILTER_KEY);
			AgentTools.refuseOtherArguments(map, AgentToolNames.BINDING_KEY, AgentToolNames.OP_KEY, AgentToolNames.VALUE_KEY);
			String binding = AgentTools.requiredString(map, AgentToolNames.BINDING_KEY);
			String code = AgentTools.requiredString(map, AgentToolNames.OP_KEY);
			FilterOp op = FilterOp.of(code);
			if (op == null) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "There is no filter operator " + code);
			}
			Column column = column(columns, binding, true);
			Object value = map.get(AgentToolNames.VALUE_KEY);
			Attribute attribute = column.attribute();
			AttributeType type = (attribute == null) ? null : attribute.getAttributeType();
			LocalDate day = day(type, op, value);
			if (day != null) {
				addDay(model, modelFilter, column.key(), type == AttributeType.timestamp, op, day);
			}
			else if (op == FilterOp.NOT_EQUALS) {
				addNullOrNotEquals(model, modelFilter, column, binding, value);
			}
			else {
				addTerm(modelFilter, column, binding, op, value);
			}
		}
	}

	/**
	 * Returns the day a term compares a date-time or timestamp column with: its value when that is a date
	 * ({@code yyyy-MM-dd}) and its operator a comparison the browsers make by the day (BizUtil.dayCriteria).
	 *
	 * @param type the type of the column's attribute, or {@code null} for a column with none
	 * @param op the term's operator; never {@code null}
	 * @param json the term's value, as the agent sent it, or {@code null}
	 * @return the day, or {@code null} if the term does not compare with a day
	 */
	private static @Nullable LocalDate day(@Nullable AttributeType type, @Nonnull FilterOp op, @Nullable Object json) {
		if (((type != AttributeType.dateTime) && (type != AttributeType.timestamp)) || (! (json instanceof String text))) {
			return null;
		}
		return switch (op) {
			case EQUALS, NOT_EQUALS, LESS_THAN, LESS_THAN_OR_EQUAL_TO, GREATER_THAN, GREATER_THAN_OR_EQUAL_TO -> {
				try {
					yield LocalDate.parse(text, DAY);
				}
				catch (@SuppressWarnings("unused") DateTimeException e) {
					// not a day: the term's value is read as the column's type, or refused as not of it
					yield null;
				}
			}
			default -> null;
		};
	}

	/**
	 * Adds a term that compares a date-time or timestamp column with a whole local day (see the class's comment): the
	 * day's start and the next day's start bound it, and {@code notEquals} is outside them or no value, an OR as both
	 * browsers' list grids build it (BizUtil.dayCriteria, Criteria.js dayCriteria).
	 *
	 * @param model the list, for the OR's own filters; never {@code null}
	 * @param filter the list's filter; never {@code null}
	 * @param binding the binding of the filterable date-time or timestamp column the term names; never {@code null}
	 * @param timestamp whether the column is a timestamp rather than a date-time
	 * @param op a comparison {@link #day} answers a day for; never {@code null}
	 * @param day the day; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for {@code notEquals} on a list that makes no new filter
	 */
	private static void addDay(@Nonnull ListModel<Bean> model,
								@Nonnull Filter filter,
								@Nonnull String binding,
								boolean timestamp,
								@Nonnull FilterOp op,
								@Nonnull LocalDate day) {
		LocalDateTime start = day.atStartOfDay();
		LocalDateTime next = day.plusDays(1).atStartOfDay();
		switch (op) {
			case EQUALS -> {
				addAtOrAfter(filter, binding, timestamp, start);
				addBefore(filter, binding, timestamp, next);
			}
			case NOT_EQUALS -> {
				Filter before = newFilter(model);
				addBefore(before, binding, timestamp, start);
				Filter after = newFilter(model);
				addAtOrAfter(after, binding, timestamp, next);
				Filter outside = newFilter(model);
				outside.addNull(binding);
				outside.addOr(before);
				outside.addOr(after);
				filter.addAnd(outside);
			}
			case LESS_THAN -> addBefore(filter, binding, timestamp, start);
			case LESS_THAN_OR_EQUAL_TO -> addBefore(filter, binding, timestamp, next);
			case GREATER_THAN -> addAtOrAfter(filter, binding, timestamp, next);
			default -> addAtOrAfter(filter, binding, timestamp, start);
		}
	}

	/**
	 * Adds a term that a date-time or timestamp column is before a local moment, as the column's own type.
	 *
	 * @param filter the filter to add the term to; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @param timestamp whether the column is a timestamp rather than a date-time
	 * @param moment the moment; never {@code null}
	 */
	private static void addBefore(@Nonnull Filter filter,
									@Nonnull String binding,
									boolean timestamp,
									@Nonnull LocalDateTime moment) {
		filter.addLessThan(binding, timestamp ? new Timestamp(moment) : new DateTime(moment));
	}

	/**
	 * Adds a term that a date-time or timestamp column is at or after a local moment, as the column's own type.
	 *
	 * @param filter the filter to add the term to; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @param timestamp whether the column is a timestamp rather than a date-time
	 * @param moment the moment; never {@code null}
	 */
	private static void addAtOrAfter(@Nonnull Filter filter,
										@Nonnull String binding,
										boolean timestamp,
										@Nonnull LocalDateTime moment) {
		filter.addGreaterThanOrEqualTo(binding, timestamp ? new Timestamp(moment) : new DateTime(moment));
	}

	/**
	 * Adds a {@code notEquals} term that also matches a row with no value in the column, as both browsers' list grids
	 * negate a filter (SmartClientListServlet.addNullOrCriterion; docs/sail.md "Filtering lists"): a row with no value
	 * does not equal the value. An association's null check is on its bizId, as its term's is.
	 *
	 * @param model the list, for the term's own filters; never {@code null}
	 * @param filter the list's filter; never {@code null}
	 * @param column the filterable column the term names; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @param json the term's value, as the agent sent it, or {@code null}
	 * @throws AgentRefusal as {@link #addTerm} does, and {@value AgentRefusal#BAD_REQUEST} for a list that makes no new
	 * 			filter
	 */
	private static void addNullOrNotEquals(@Nonnull ListModel<Bean> model,
											@Nonnull Filter filter,
											@Nonnull Column column,
											@Nonnull String binding,
											@Nullable Object json) {
		Filter notEquals = newFilter(model);
		addTerm(notEquals, column, binding, FilterOp.NOT_EQUALS, json);
		Filter nullOr = newFilter(model);
		nullOr.addNull(filterBinding(column.attribute(), binding));
		nullOr.addOr(notEquals);
		filter.addAnd(nullOr);
	}

	/**
	 * Makes a new filter of a list, for the terms a {@code notEquals} ORs: a list whose model gives none cannot be
	 * filtered so.
	 *
	 * @param model the list; never {@code null}
	 * @return the new filter; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the model makes no new filter
	 */
	private static @Nonnull Filter newFilter(@Nonnull ListModel<Bean> model) {
		Filter result = model.newFilter();
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "This list cannot be filtered by notEquals");
		}
		return result;
	}

	/**
	 * Adds one filter term.
	 *
	 * @param filter the list's filter; never {@code null}
	 * @param column the filterable column the term names; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @param op the operator; never {@code null}
	 * @param json the term's value, as the agent sent it, or {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for an operator the column's type does not take, or a value
	 * 			the operator does not take; {@value AgentRefusal#TYPE_MISMATCH} for a value of the wrong type
	 */
	static void addTerm(@Nonnull Filter filter,
							@Nonnull Column column,
							@Nonnull String binding,
							@Nonnull FilterOp op,
							@Nullable Object json) {
		Attribute attribute = column.attribute();
		AttributeType type = (attribute == null) ? AttributeType.text : attribute.getAttributeType();
		String filterBinding = filterBinding(attribute, binding);
		switch (op) {
			case NULL, NOT_NULL -> addNull(filter, filterBinding, op, json);
			case IN -> filter.addIn(filterBinding, values(attribute, binding, json));
			case EQUALS -> ListModel.addEquals(filter, filterBinding, value(attribute, binding, json));
			case NOT_EQUALS -> ListModel.addNotEquals(filter, filterBinding, value(attribute, binding, json));
			case CONTAINS, STARTS_WITH, ENDS_WITH -> addText(filter, filterBinding, op, type, value(attribute, binding, json));
			// greaterThan, greaterThanOrEqualTo, lessThan and lessThanOrEqualTo
			default -> addRange(filter, filterBinding, op, type, value(attribute, binding, json));
		}
	}

	/**
	 * Returns the binding a condition on a column filters: an association's related record's bizId, which is on the
	 * row, else the column's binding.
	 *
	 * @param attribute the column's attribute, or {@code null} for an implicit attribute
	 * @param binding the column's binding; never {@code null}
	 * @return the binding to filter; never {@code null}
	 */
	private static @Nonnull String filterBinding(@Nullable Attribute attribute, @Nonnull String binding) {
		return ((attribute != null) && (attribute.getAttributeType() == AttributeType.association)) ? binding + '.' + Bean.DOCUMENT_ID : binding;
	}

	/**
	 * Adds a {@code null} or {@code notNull} condition, which takes no value.
	 *
	 * @param filter the list's filter; never {@code null}
	 * @param binding the binding to filter on; never {@code null}
	 * @param op {@link FilterOp#NULL} or {@link FilterOp#NOT_NULL}; never {@code null}
	 * @param json the term's value, which must be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a value
	 */
	private static void addNull(@Nonnull Filter filter, @Nonnull String binding, @Nonnull FilterOp op, @Nullable Object json) {
		if (json != null) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The operator " + op.code() + " takes no value");
		}
		if (op == FilterOp.NULL) {
			filter.addNull(binding);
		}
		else {
			filter.addNotNull(binding);
		}
	}

	/**
	 * Decodes the values of an {@code in} condition: a JSON array of 1 to {@value AgentToolNames#MAX_IN_VALUES} values.
	 *
	 * @param attribute the column's attribute, or {@code null} for an implicit attribute, which holds text
	 * @param binding the column's binding, for a refusal's message; never {@code null}
	 * @param json the term's value, as the agent sent it, or {@code null}
	 * @return the decoded values; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if it is not such an array,
	 * 			{@value AgentRefusal#TYPE_MISMATCH} for a value of the wrong type
	 */
	private static @Nonnull Object[] values(@Nullable Attribute attribute, @Nonnull String binding, @Nullable Object json) {
		if (! ((json instanceof List<?> list) && (! list.isEmpty()) && (list.size() <= AgentToolNames.MAX_IN_VALUES))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The operator in takes an array of 1 to " + AgentToolNames.MAX_IN_VALUES + " values");
		}
		Object[] result = new Object[list.size()];
		for (int i = 0; i < result.length; i++) {
			result[i] = value(attribute, binding, list.get(i));
		}
		return result;
	}

	/**
	 * Adds a text condition, for a column of a text type.
	 *
	 * @param filter the list's filter; never {@code null}
	 * @param binding the binding to filter on; never {@code null}
	 * @param op {@link FilterOp#CONTAINS}, {@link FilterOp#STARTS_WITH} or {@link FilterOp#ENDS_WITH}; never
	 * 			{@code null}
	 * @param type the column's attribute type; never {@code null}
	 * @param value the decoded value; never {@code null}
	 */
	private static void addText(@Nonnull Filter filter,
									@Nonnull String binding,
									@Nonnull FilterOp op,
									@Nonnull AttributeType type,
									@Nonnull Object value) {
		if (! (isText(type) && (value instanceof String text))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The operator " + op.code() + " is only for text");
		}
		switch (op) {
			case CONTAINS -> filter.addContains(binding, text);
			case STARTS_WITH -> filter.addStartsWith(binding, text);
			default -> filter.addEndsWith(binding, text);
		}
	}

	/**
	 * Adds a range condition, for a column of a text, number, date or time type; a boolean, enumeration, association or
	 * geometry column has no order to compare in.
	 *
	 * @param filter the list's filter; never {@code null}
	 * @param binding the binding to filter on; never {@code null}
	 * @param op {@link FilterOp#GREATER_THAN}, {@link FilterOp#GREATER_THAN_OR_EQUAL_TO}, {@link FilterOp#LESS_THAN} or
	 * 			{@link FilterOp#LESS_THAN_OR_EQUAL_TO}; never {@code null}
	 * @param type the column's attribute type; never {@code null}
	 * @param value the decoded value; never {@code null}
	 */
	private static void addRange(@Nonnull Filter filter,
									@Nonnull String binding,
									@Nonnull FilterOp op,
									@Nonnull AttributeType type,
									@Nonnull Object value) {
		if ((type == AttributeType.bool) ||
				(type == AttributeType.enumeration) ||
				(type == AttributeType.association) ||
				(type == AttributeType.geometry)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The operator " + op.code() + " is not for a " + type);
		}
		switch (op) {
			case GREATER_THAN -> ListModel.addGreaterThan(filter, binding, value);
			case GREATER_THAN_OR_EQUAL_TO -> ListModel.addGreaterThanOrEqualTo(filter, binding, value);
			case LESS_THAN -> ListModel.addLessThan(filter, binding, value);
			default -> ListModel.addLessThanOrEqualTo(filter, binding, value);
		}
	}

	/**
	 * Indicates whether an attribute type holds text that a text condition can search.
	 *
	 * @param type the type; never {@code null}
	 * @return {@code true} for text, memo, markup, colour and id
	 */
	private static boolean isText(@Nonnull AttributeType type) {
		return switch (type) {
			case text, memo, markup, colour, id -> true;
			default -> false;
		};
	}

	/**
	 * Decodes a filter value, which must not be {@code null}.
	 *
	 * @param attribute the column's attribute, or {@code null} for an implicit attribute, which holds text
	 * @param binding the column's binding, for a refusal's message; never {@code null}
	 * @param json the value as the agent sent it, or {@code null}
	 * @return the decoded value; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for no value, {@value AgentRefusal#TYPE_MISMATCH} for a
	 * 			value of the wrong type
	 */
	private static @Nonnull Object value(@Nullable Attribute attribute, @Nonnull String binding, @Nullable Object json) {
		if (json == null) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "A filter on " + binding + " needs a value; use the null operator for none");
		}
		if (attribute == null) {
			if (json instanceof String text) {
				return text;
			}
			throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH, binding + " is text and cannot take " + json);
		}
		// a value that is not null decodes to a value or is refused
		return Objects.requireNonNull(AgentValues.decode(attribute, binding, json));
	}

	/**
	 * Returns the sort a call asks for.
	 *
	 * @param columns the list's columns as the agent sees them; never {@code null}
	 * @param sort the {@code sort} argument: a JSON array of terms, or {@code null} for the list's own order
	 * @return the sort parameters, or {@code null} for none
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for more than {@value AgentToolNames#MAX_SORT_TERMS} terms, or
	 * 			a term that is malformed or does not name a sortable column
	 */
	static @Nullable SortParameter[] sorts(@Nonnull List<Column> columns, @Nullable Object sort) {
		if (sort == null) {
			return null;
		}
		if (! (sort instanceof List<?> terms)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument sort must be an array");
		}
		if (terms.isEmpty()) {
			return null;
		}
		if (terms.size() > AgentToolNames.MAX_SORT_TERMS) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "A sort takes at most " + AgentToolNames.MAX_SORT_TERMS + " terms");
		}
		SortParameter[] result = new SortParameter[terms.size()];
		for (int i = 0; i < result.length; i++) {
			Map<String, Object> map = term(terms.get(i), AgentToolNames.SORT_KEY);
			AgentTools.refuseOtherArguments(map, AgentToolNames.BINDING_KEY, AgentToolNames.DIRECTION_KEY);
			String binding = AgentTools.requiredString(map, AgentToolNames.BINDING_KEY);
			String direction = AgentTools.optionalString(map, AgentToolNames.DIRECTION_KEY);
			Column column = column(columns, binding, false);
			SortParameter parameter = new SortParameterImpl();
			parameter.setBy(column.key());
			parameter.setDirection((direction == null) ? SortDirection.ascending : direction(direction));
			result[i] = parameter;
		}
		return result;
	}

	/**
	 * Returns the sort direction a sort term names.
	 *
	 * @param name the direction's name, as the agent sent it; never {@code null}
	 * @return the direction; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if it is not the name of a direction
	 */
	private static @Nonnull SortDirection direction(@Nonnull String name) {
		for (SortDirection direction : SortDirection.values()) {
			if (direction.name().equals(name)) {
				return direction;
			}
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "A sort direction is ascending or descending");
	}

	/**
	 * Reads one filter or sort term.
	 *
	 * @param term the term as the agent sent it, or {@code null}
	 * @param argument {@code filter} or {@code sort}, for a refusal's message; never {@code null}
	 * @return the term; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the term is not a JSON object
	 */
	@SuppressWarnings("unchecked") // JSON objects are read as maps of strings
	private static @Nonnull Map<String, Object> term(@Nullable Object term, @Nonnull String argument) {
		if (term instanceof Map<?, ?> map) {
			return (Map<String, Object>) map;
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "Each " + argument + " term must be an object");
	}

	/**
	 * Returns the column a filter or sort term names, if it may.
	 *
	 * @param columns the list's columns as the agent sees them; never {@code null}
	 * @param binding the term's binding; never {@code null}
	 * @param filtering {@code true} for a filter, which needs a filterable column; {@code false} for a sort, which
	 * 			needs a sortable one
	 * @return the column; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if no such column of the list may be filtered or sorted
	 */
	private static @Nonnull Column column(@Nonnull List<Column> columns, @Nonnull String binding, boolean filtering) {
		for (Column column : columns) {
			if (column.key().equals(binding) && (filtering ? column.filterable() : column.sortable())) {
				return column;
			}
		}
		throw new AgentRefusal(AgentRefusal.BAD_REQUEST,
								binding + " is not a " + (filtering ? "filterable" : "sortable") + " column of this list");
	}

	/**
	 * Answers one row: its bizId, bizKey (unless its expression names an attribute an agent may not see) and each
	 * column's value, typed.
	 *
	 * @param bean the row; never {@code null}
	 * @param columns the list's columns as the agent sees them; never {@code null}
	 * @param bizKey whether the row's bizKey may be sent (see {@link AgentDiscovery#isBizKeyDescribed})
	 * @return a new row; never {@code null}
	 */
	static @Nonnull Map<String, Object> row(@Nonnull Bean bean, @Nonnull List<Column> columns, boolean bizKey) {
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(Bean.DOCUMENT_ID, bean.getBizId());
		if (bizKey) {
			AgentDiscovery.putIfNotNull(result, Bean.BIZ_KEY, Binder.get(bean, Bean.BIZ_KEY));
		}
		result.put(AgentToolNames.VALUES_KEY, values(bean, columns));
		return result;
	}

	/**
	 * Answers a row's column values, typed, by column key.
	 *
	 * <p>Complexity: O(c) time and space, where c is the number of columns.
	 *
	 * @param bean the row; never {@code null}
	 * @param columns the list's columns as the agent sees them; never {@code null}
	 * @return a new map, in the columns' order; never {@code null}
	 */
	static @Nonnull Map<String, Object> values(@Nonnull Bean bean, @Nonnull List<Column> columns) {
		Map<String, Object> result = new LinkedHashMap<>(columns.size() * 4 / 3 + 1);
		for (Column column : columns) {
			String key = column.key();
			Object value = Binder.get(bean, key);
			Attribute attribute = column.attribute();
			result.put(key, (attribute == null) ? AgentValues.encodeByJavaType(value) : AgentValues.encode(attribute.getAttributeType(), value));
		}
		return result;
	}
}
