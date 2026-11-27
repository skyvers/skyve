package modules.admin.MessageChannelList.models;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedMap;
import java.util.StringJoiner;
import java.util.TreeMap;
import java.util.UUID;

import org.apache.commons.lang3.StringUtils;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.impl.cockpit.MessageLimits;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.DocumentQuery.AggregateFunction;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.MessageChannelList;
import modules.admin.domain.MessageThread;

/**
 * The administrators' read-only list of the customer's cockpit channels (plan decisions 29 and 47): each channel's
 * title, owner, member count, members' names and when it was made, newest first. It shows no message: administrators
 * list channels and their members but read no message, and nothing here adds a member.
 *
 * <p>The channels are read with customer-wide document permission scopes, because no role has privileges on the
 * message documents, and restricted to the user's customer. Direct and record threads are not listed. The members'
 * names are sorted, joined by commas and cut at the attribute's 200 characters with an ellipsis; a member whose user
 * no longer exists is counted but not named.
 *
 * <p>Cost of a fetch: a count of the channels, one page of them, and one query over the page's members.
 *
 * <p>Rows cannot be sorted, filtered, edited, removed or exported. Each row is a {@link DynamicBean} of
 * {@code admin.MessageChannelList} whose bizId is the channel's. Its text columns are escaped, with the default
 * sanitising.
 *
 * <p>Not thread-safe: an instance serves one request.
 */
public class MessageChannelListModel extends ListModel<MessageChannelList> {
	/** The most channels one fetch reads, however many rows the grid asks for. */
	static final int MAX_PAGE_SIZE = MessageLimits.MAX_AUDIT_PAGE_SIZE;

	/** The most characters of the members' names, the ellipsis included: the attribute's length. */
	static final int MEMBER_NAMES_LENGTH = 200;

	private static final List<String> BINDINGS = List.of(MessageChannelList.titlePropertyName,
															MessageChannelList.ownerNamePropertyName,
															MessageChannelList.memberCountPropertyName,
															MessageChannelList.memberNamesPropertyName,
															MessageChannelList.createdTimePropertyName);

	private static final String CUSTOMER = "customer";
	private static final String THREAD_IDS = "threadIds";
	/** The members of some threads, with their contact names where their users still exist, by name. */
	private static final String SELECT_MEMBERS = "select m.threadId as threadId, m.userId as userId, c.name as name " +
													"from {admin.MessageThreadMember} as m " +
														"left join {admin.UserProxy} as u " +
															"on u.bizId = m.userId and u.bizCustomer = :" + CUSTOMER + " " +
														"left join u.contact as c " +
													"where m.bizCustomer = :" + CUSTOMER + " " +
														"and m.threadId in (:" + THREAD_IDS + ") " +
													"order by c.name, m.userId";

	private Document drivingDocument;
	private final List<MetaDataQueryColumn> columns = new ArrayList<>();
	private final Set<String> projections = new LinkedHashSet<>();

	/**
	 * Resolves the driving document and sets up the columns and projections.
	 *
	 * @param customer	The customer.
	 * @param runtime	Whether this is at run time.
	 */
	@Override
	public void postConstruct(@Nonnull Customer customer, boolean runtime) {
		drivingDocument = AdminDocument.MESSAGE_CHANNEL_LIST.toDocument(customer);

		projections.add(Bean.DOCUMENT_ID);
		projections.add(PersistentBean.LOCK_NAME);
		projections.add(PersistentBean.TAGGED_NAME);
		projections.add(PersistentBean.FLAG_COMMENT_NAME);
		projections.add(Bean.BIZ_KEY);
		for (String binding : BINDINGS) {
			projections.add(binding);
			MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
			column.setBinding(binding);
			column.setSortable(false);
			column.setFilterable(false);
			column.setEditable(false);
			columns.add(column);
		}
	}

	/**
	 * Describes the model.
	 *
	 * @return	The description.
	 */
	@Override
	public @Nonnull String getDescription() {
		return "The customer's cockpit channels and their members.";
	}

	/**
	 * Returns the driving document, {@code admin.MessageChannelList}.
	 *
	 * @return	The document.
	 */
	@Override
	public @Nullable Document getDrivingDocument() {
		return drivingDocument;
	}

	/**
	 * Returns the columns: title, owner, member count, members' names and when the channel was made.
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
	 * Ignores a parameter: the list takes none.
	 *
	 * @param name	The parameter's name.
	 * @param value	Its value.
	 */
	@Override
	public void putParameter(@Nonnull String name, @Nullable Object value) {
		// the list takes no parameters
	}

	/**
	 * Reads rows {@code startRow} to {@code endRow} (exclusive) of the customer's channels, newest first, at most
	 * {@link #MAX_PAGE_SIZE} of them.
	 *
	 * @return	The page, with the number of channels as its total.
	 */
	@Override
	public @Nonnull Page fetch() {
		int startRow = Math.max(0, getStartRow());
		// a request with no end row asks for every channel; a page holds at most MAX_PAGE_SIZE of them
		int endRow = (int) Math.min(getEndRow(), (long) startRow + MAX_PAGE_SIZE);
		String customerName = CORE.getUser().getCustomer().getName();

		Page result = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, (Persistence p) -> {
			DocumentQuery count = channels(p, customerName);
			count.addAggregateProjection(AggregateFunction.Count, Bean.DOCUMENT_ID, Bean.DOCUMENT_ID);
			Number total = count.scalarResult(Number.class);

			List<Bean> rows = new ArrayList<>();
			if (endRow > startRow) {
				DocumentQuery page = channels(p, customerName);
				page.addBoundProjection(Bean.DOCUMENT_ID);
				page.addBoundProjection(MessageThread.titlePropertyName);
				page.addBoundProjection(MessageThread.ownerUserIdPropertyName);
				page.addBoundProjection(MessageThread.createdTimePropertyName);
				page.addBoundOrdering(MessageThread.createdTimePropertyName, SortDirection.descending);
				page.addBoundOrdering(Bean.DOCUMENT_ID, SortDirection.descending);
				page.setFirstResult(startRow).setMaxResults(endRow - startRow);
				List<Bean> channels = page.projectedResults();
				rows = toRows(p, customerName, channels);
			}

			Page answer = new Page();
			answer.setRows(rows);
			answer.setTotalRows((total == null) ? 0 : total.longValue());
			return answer;
		});

		Map<String, Object> summary = new TreeMap<>();
		summary.put(Bean.DOCUMENT_ID, UUID.randomUUID().toString());
		result.setSummary(new DynamicBean(MessageChannelList.MODULE_NAME, MessageChannelList.DOCUMENT_NAME, summary));
		return result;
	}

	/**
	 * Refuses: the list cannot be exported.
	 *
	 * @return	Never.
	 * @throws UnsupportedOperationException	always.
	 */
	@Override
	public @Nonnull AutoClosingIterable<Bean> iterate() {
		throw new UnsupportedOperationException("The channel list cannot be exported");
	}

	/**
	 * Refuses: channels cannot be changed here.
	 *
	 * @param bizId	The row's id.
	 * @param properties	The values.
	 * @return	Never.
	 * @throws UnsupportedOperationException	always.
	 */
	@Override
	public @Nullable Bean update(@Nonnull String bizId, @Nonnull SortedMap<String, Object> properties) {
		throw new UnsupportedOperationException("Channels cannot be changed by an administrator");
	}

	/**
	 * Refuses: channels cannot be removed here.
	 *
	 * @param bizId	The row's id.
	 * @throws UnsupportedOperationException	always.
	 */
	@Override
	public void remove(@Nonnull String bizId) {
		throw new UnsupportedOperationException("Channels cannot be removed by an administrator");
	}

	/**
	 * Starts a query of the customer's channels.
	 *
	 * @param p	The persistence.
	 * @param customerName	The customer.
	 * @return	The query, with no projection.
	 */
	private static @Nonnull DocumentQuery channels(@Nonnull Persistence p, @Nonnull String customerName) {
		DocumentQuery result = p.newDocumentQuery(AdminDocument.MESSAGE_THREAD);
		result.getFilter().addEquals(MessageThread.kindPropertyName, Kind.channel);
		result.getFilter().addEquals(Bean.CUSTOMER_NAME, customerName);
		return result;
	}

	/**
	 * Makes the rows of a page of channels, with their members.
	 *
	 * @param p	The persistence.
	 * @param customerName	The customer.
	 * @param channels	The channels, projected.
	 * @return	A row for each channel, in the same order.
	 */
	private static @Nonnull List<Bean> toRows(@Nonnull Persistence p, @Nonnull String customerName, @Nonnull List<Bean> channels) {
		List<Bean> result = new ArrayList<>(channels.size());
		if (channels.isEmpty()) {
			return result;
		}
		List<String> threadIds = new ArrayList<>(channels.size());
		for (Bean channel : channels) {
			threadIds.add(channel.getBizId());
		}

		Map<String, Integer> counts = new HashMap<>();
		Map<String, StringJoiner> names = new HashMap<>();
		Map<String, String> namesById = new HashMap<>();
		for (Object[] member : p.newBizQL(SELECT_MEMBERS)
									.putParameter(CUSTOMER, customerName)
									.putParameter(THREAD_IDS, threadIds)
									.tupleResults()) {
			String threadId = (String) member[0];
			String name = (String) member[2];
			counts.merge(threadId, Integer.valueOf(1), (a, b) -> Integer.valueOf(a.intValue() + b.intValue()));
			if (name != null) {
				names.computeIfAbsent(threadId, k -> new StringJoiner(", ")).add(name);
				namesById.put(threadId + ':' + member[1], name);
			}
		}

		for (Bean channel : channels) {
			String threadId = channel.getBizId();
			Map<String, Object> properties = new HashMap<>();
			properties.put(Bean.DOCUMENT_ID, threadId);
			properties.put(PersistentBean.FLAG_COMMENT_NAME, null);
			properties.put(MessageChannelList.titlePropertyName, Binder.get(channel, MessageThread.titlePropertyName));
			properties.put(MessageChannelList.ownerNamePropertyName,
							namesById.get(threadId + ':' + Binder.get(channel, MessageThread.ownerUserIdPropertyName)));
			properties.put(MessageChannelList.memberCountPropertyName, counts.getOrDefault(threadId, Integer.valueOf(0)));
			StringJoiner joined = names.get(threadId);
			properties.put(MessageChannelList.memberNamesPropertyName,
							(joined == null) ? null : StringUtils.abbreviate(joined.toString(), "…", MEMBER_NAMES_LENGTH));
			properties.put(MessageChannelList.createdTimePropertyName, Binder.get(channel, MessageThread.createdTimePropertyName));
			result.add(new DynamicBean(MessageChannelList.MODULE_NAME, MessageChannelList.DOCUMENT_NAME, properties));
		}
		return result;
	}
}
