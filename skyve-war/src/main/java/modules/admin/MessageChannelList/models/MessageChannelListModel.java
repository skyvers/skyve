package modules.admin.MessageChannelList.models;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.StringJoiner;

import org.apache.commons.lang3.StringUtils;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.impl.cockpit.MessageLimits;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.DocumentQuery.AggregateFunction;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;

import jakarta.annotation.Nonnull;
import modules.admin.MessageAudit.models.ReadOnlyListModel;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.MessageChannelList;
import modules.admin.domain.MessageThread;

/**
 * The administrators' read-only list of the customer's cockpit channels: each channel's title, owner, member count,
 * members' names and when it was made, newest first. It shows no message: administrators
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
public class MessageChannelListModel extends ReadOnlyListModel<MessageChannelList> {
	/** The most channels one fetch reads, however many rows the grid asks for. */
	static final int MAX_PAGE_SIZE = MessageLimits.MAX_AUDIT_PAGE_SIZE;

	/** The most characters of the members' names, the ellipsis included: the attribute's length. */
	static final int MEMBER_NAMES_LENGTH = 200;

	private static final List<String> BINDINGS = List.of(MessageChannelList.titlePropertyName,
															MessageChannelList.ownerNamePropertyName,
															MessageChannelList.memberCountPropertyName,
															MessageChannelList.memberNamesPropertyName,
															MessageChannelList.createdTimePropertyName);

	/** The members of some threads, with their contact names where their users still exist, by name. */
	private static final String SELECT_MEMBERS = "select m.threadId as threadId, m.userId as userId, c.name as name " +
													"from {admin.MessageThreadMember} as m " +
														"left join {admin.UserProxy} as u " +
															"on u.bizId = m.userId and u.bizCustomer = :" + CUSTOMER + " " +
														"left join u.contact as c " +
													"where m.bizCustomer = :" + CUSTOMER + " " +
														"and m.threadId in (:" + THREAD_IDS + ") " +
													"order by c.name, m.userId";

	/**
	 * Creates the model, driven by {@code admin.MessageChannelList}.
	 */
	public MessageChannelListModel() {
		super(AdminDocument.MESSAGE_CHANNEL_LIST);
	}

	/**
	 * Returns the columns: title, owner, member count, members' names and when the channel was made.
	 *
	 * @return	The bindings.
	 */
	@Override
	protected @Nonnull List<String> getBindings() {
		return BINDINGS;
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

		summarise(result);
		return result;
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
