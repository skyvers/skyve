package modules.admin.MessageAudit.models;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.UUID;

import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.ModuleDocument;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.AutoClosingIterable;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A read-only grid whose rows its model makes itself, as {@link DynamicBean}s of a transient driving document, for
 * the admin module's message views: the message auditor's grids ({@link MessageAuditModel}) and the administrators'
 * channel list ({@code modules.admin.MessageChannelList.models.MessageChannelListModel}).
 *
 * <p>Its columns are the driving document's {@link #getBindings()}, in order, none of them sortable, filterable or
 * editable, and escaped with the default sanitising unless {@link #newColumn(String)} says otherwise. It takes no
 * filter and no parameter, and its rows cannot be changed, removed or exported. A subclass reads its rows in
 * {@link #fetch()} and gives the page its summary with {@link #summarise(Page)}.
 *
 * <p>Not thread-safe: an instance serves one request.
 *
 * @param <T>	The driving document's bean.
 */
public abstract class ReadOnlyListModel<T extends Bean> extends ListModel<T> {
	/** The name of the customer parameter of a subclass's queries. */
	protected static final String CUSTOMER = "customer";
	/** The name of the thread ids parameter of a subclass's queries. */
	protected static final String THREAD_IDS = "threadIds";

	private final ModuleDocument drivingModuleDocument;
	private Document drivingDocument;
	private final List<MetaDataQueryColumn> columns = new ArrayList<>();
	private final Set<String> projections = new LinkedHashSet<>();

	/**
	 * Creates the model of a driving document.
	 *
	 * @param drivingModuleDocument	The transient document whose beans the rows are.
	 */
	protected ReadOnlyListModel(@Nonnull ModuleDocument drivingModuleDocument) {
		this.drivingModuleDocument = drivingModuleDocument;
	}

	/**
	 * Returns the bindings of the driving document that the grid shows, in order.
	 *
	 * @return	The bindings.
	 */
	protected abstract @Nonnull List<String> getBindings();

	/**
	 * Makes the column of one binding: not sortable, filterable or editable, escaped, with the default sanitising. A
	 * subclass changes what it needs of it.
	 *
	 * @param binding	The binding.
	 * @return	A new column.
	 */
	@SuppressWarnings("static-method") // a subclass overrides it
	protected @Nonnull MetaDataQueryProjectedColumnImpl newColumn(@Nonnull String binding) {
		MetaDataQueryProjectedColumnImpl result = new MetaDataQueryProjectedColumnImpl();
		result.setBinding(binding);
		result.setSortable(false);
		result.setFilterable(false);
		result.setEditable(false);
		return result;
	}

	/**
	 * Resolves the driving document and sets up the columns and projections of {@link #getBindings()}.
	 *
	 * @param customer	The customer.
	 * @param runtime	Whether this is at run time.
	 */
	@Override
	public void postConstruct(@Nonnull Customer customer, boolean runtime) {
		drivingDocument = drivingModuleDocument.toDocument(customer);

		projections.add(Bean.DOCUMENT_ID);
		projections.add(PersistentBean.LOCK_NAME);
		projections.add(PersistentBean.TAGGED_NAME);
		projections.add(PersistentBean.FLAG_COMMENT_NAME);
		projections.add(Bean.BIZ_KEY);
		for (String binding : getBindings()) {
			projections.add(binding);
			columns.add(newColumn(binding));
		}
	}

	/**
	 * Returns the driving document.
	 *
	 * @return	The document, once {@link #postConstruct(Customer, boolean)} has run.
	 */
	@Override
	public @Nullable Document getDrivingDocument() {
		return drivingDocument;
	}

	/**
	 * Returns the columns, in the order of {@link #getBindings()}.
	 *
	 * @return	The columns.
	 */
	@Override
	public @Nonnull List<MetaDataQueryColumn> getColumns() {
		return columns;
	}

	/**
	 * Returns the projections: the bean's identity and the columns' bindings.
	 *
	 * @return	The projections.
	 */
	@Override
	public @Nonnull Set<String> getProjections() {
		return projections;
	}

	/**
	 * Returns no filter: the grid offers no filtering.
	 *
	 * @return	{@code null}.
	 */
	@Override
	public @Nullable Filter getFilter() {
		return null;
	}

	/**
	 * Returns no filter: the grid offers no filtering.
	 *
	 * @return	{@code null}.
	 */
	@Override
	public @Nullable Filter newFilter() {
		return null;
	}

	/**
	 * Ignores a parameter: the grid takes none.
	 *
	 * @param name	The parameter's name.
	 * @param value	Its value.
	 */
	@Override
	public void putParameter(@Nonnull String name, @Nullable Object value) {
		// the grid takes no parameters
	}

	/**
	 * Refuses: the grid cannot be exported.
	 *
	 * @return	Never.
	 * @throws UnsupportedOperationException	always.
	 */
	@Override
	public @Nonnull AutoClosingIterable<Bean> iterate() {
		throw new UnsupportedOperationException(drivingModuleDocument.documentName() + " rows cannot be exported");
	}

	/**
	 * Refuses: the rows cannot be changed.
	 *
	 * @param bizId	The row's id.
	 * @param properties	The values.
	 * @return	Never.
	 * @throws UnsupportedOperationException	always.
	 */
	@Override
	public @Nullable Bean update(@Nonnull String bizId, @Nonnull SortedMap<String, Object> properties) {
		throw new UnsupportedOperationException(drivingModuleDocument.documentName() + " rows cannot be changed");
	}

	/**
	 * Refuses: the rows cannot be removed.
	 *
	 * @param bizId	The row's id.
	 * @throws UnsupportedOperationException	always.
	 */
	@Override
	public void remove(@Nonnull String bizId) {
		throw new UnsupportedOperationException(drivingModuleDocument.documentName() + " rows cannot be removed");
	}

	/**
	 * Gives a page its summary: an empty bean of the driving document, as the grid asks for one.
	 *
	 * @param page	The page.
	 */
	protected void summarise(@Nonnull Page page) {
		Map<String, Object> summary = new TreeMap<>();
		summary.put(Bean.DOCUMENT_ID, UUID.randomUUID().toString());
		page.setSummary(new DynamicBean(drivingModuleDocument.moduleName(), drivingModuleDocument.documentName(), summary));
	}
}
