package modules.admin.MessageAudit.models;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.StringJoiner;

import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.MessageAuditService;
import org.skyve.impl.cockpit.MessageLimits;
import org.skyve.impl.cockpit.MessageRow;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.Persistence;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.MessageAudit;

/**
 * A read-only grid of messages for a message auditor, read through the cockpit's message audit service
 * ({@link MessageAuditService}) with the criteria on the view's {@link MessageAudit} bean.
 *
 * <p>Each fetch is one read of the service, which refuses a user without {@code admin.MessageAuditor} and logs the
 * read in {@code admin.MessageAuditLog} before any row is returned. A fetch whose criteria name nothing to read
 * returns no rows and reads nothing, so opening the view logs nothing. The service pages by a row to start after, and
 * a grid by start and end row, so a fetch of rows {@code startRow} to {@code endRow} (exclusive) reads
 * {@code endRow + 1} rows from the start: the extra row tells the grid that there are more. A read returns at most
 * {@link MessageLimits#MAX_AUDIT_PAGE_SIZE} rows, so the grid shows at most that many messages. When a read reaches
 * that cap the grid says so: a notice row ({@link #CAPPED_ROW_ID}) follows the last message, its text that of
 * {@link #CAPPED_KEY}, as there may be more; narrower criteria find the rest.
 *
 * <p>Rows are newest first and cannot be sorted, filtered, edited, removed or exported. Each row is a
 * {@link DynamicBean} of {@code admin.MessageAudit} whose bizId is the message's; a deleted message keeps its text
 * and shows who deleted it and when. Every text column is escaped, so the message text, author, thread name and the
 * deleter's name never show as markup. The message text is not sanitised ({@link #TEXT_SANITISATION}), so that it
 * shows exactly as typed; the other columns take the default sanitising.
 *
 * <p>When the grid shows the thread's name, the names are read once per fetch for the threads on the page: a
 * channel's title, a record thread's record, or the two people of a direct thread.
 *
 * <p>Not thread-safe: an instance serves one request.
 */
public abstract class MessageAuditModel extends ReadOnlyListModel<MessageAudit> {
	/**
	 * How the message text column is sanitised before it is escaped: not at all, so that an auditor sees a message
	 * exactly as it was typed. The column is escaped, so text that looks like markup shows as text: PrimeFaces is sent
	 * it escaped, and SmartClient's grid field escapes it.
	 */
	static final Sanitisation TEXT_SANITISATION = Sanitisation.none;

	/** The bizId of the notice row that follows the last message of a read that reached the cap. */
	static final String CAPPED_ROW_ID = "capped";

	/** The i18n key of the notice row's text; {@code {0}} is {@link MessageLimits#MAX_AUDIT_PAGE_SIZE}. */
	static final String CAPPED_KEY = "admin.messageView.audit.capped";

	private static final String SELECT_THREADS = "select bean.bizId as bizId, bean.kind as kind, " +
														"bean.title as title, bean.aboutBizKey as aboutBizKey " +
													"from {admin.MessageThread} as bean " +
													"where bean.bizCustomer = :" + CUSTOMER + " " +
														"and bean.bizId in (:" + THREAD_IDS + ")";
	private static final String SELECT_MEMBER_NAMES = "select m.threadId as threadId, c.name as name " +
														"from {admin.MessageThreadMember} as m, " +
															"{admin.UserProxy} as u inner join u.contact as c " +
														"where u.bizId = m.userId " +
															"and m.bizCustomer = :" + CUSTOMER + " " +
															"and u.bizCustomer = :" + CUSTOMER + " " +
															"and m.threadId in (:" + THREAD_IDS + ") " +
														"order by c.name";

	/**
	 * Creates the model, driven by {@code admin.MessageAudit}.
	 */
	protected MessageAuditModel() {
		super(AdminDocument.MESSAGE_AUDIT);
	}

	/**
	 * Reads the rows the criteria ask for, through the audit service, or nothing when they name nothing to read.
	 *
	 * @param audit	The auditor's audit service, which logs the read.
	 * @param criteria	The view's bean.
	 * @param limit	The most rows to read.
	 * @return	The rows, newest first, or {@code null} when there is nothing to read.
	 */
	protected abstract @Nullable List<MessageRow> read(@Nonnull MessageAuditService audit,
														@Nonnull MessageAudit criteria,
														int limit);

	/**
	 * Makes a column as the base does, the message text's sanitised with {@link #TEXT_SANITISATION}.
	 *
	 * @param binding	The binding.
	 * @return	A new column.
	 */
	@Override
	protected @Nonnull MetaDataQueryProjectedColumnImpl newColumn(@Nonnull String binding) {
		MetaDataQueryProjectedColumnImpl result = super.newColumn(binding);
		if (MessageAudit.textPropertyName.equals(binding)) {
			result.setSanitise(TEXT_SANITISATION);
		}
		return result;
	}

	/**
	 * Reads rows {@code startRow} to {@code endRow} through the audit service, with their thread names.
	 *
	 * @return	The page: those rows, and as the total the number of rows read, which is one more than the page
	 * 			reaches when there are more; and, when the read reached the cap, the notice row after the last message,
	 * 			counted in the total.
	 * @throws org.skyve.domain.messages.SecurityException	when the user is not a message auditor.
	 */
	@Override
	public @Nonnull Page fetch() {
		MessageAudit criteria = getBean();
		int startRow = Math.max(0, getStartRow());
		int endRow = getEndRow();
		int limit = (int) Math.min(endRow + 1L, MessageLimits.MAX_AUDIT_PAGE_SIZE);
		List<MessageRow> rows = null;
		if (criteria != null) {
			rows = read(CockpitStaticSingleton.get().messages().audit(CORE.getUser()), criteria, limit);
		}
		if (rows == null) {
			rows = List.of();
		}

		int size = rows.size();
		boolean capped = (limit == MessageLimits.MAX_AUDIT_PAGE_SIZE) && (size == limit);
		int from = Math.min(startRow, size);
		List<MessageRow> shown = rows.subList(from, Math.max(from, Math.min(endRow, size)));
		Map<String, String> threadNames = getBindings().contains(MessageAudit.threadNamePropertyName) ?
												threadNames(shown) :
												Map.of();
		List<Bean> beans = new ArrayList<>(shown.size());
		for (MessageRow row : shown) {
			beans.add(toBean(row, threadNames.get(row.threadId())));
		}
		if (capped && (startRow <= size) && (endRow > size)) {
			beans.add(cappedNotice());
		}

		Page result = new Page();
		result.setRows(beans);
		result.setTotalRows(capped ? (size + 1L) : size);
		summarise(result);
		return result;
	}

	/**
	 * Makes the notice row that says a read reached the cap, in the user's language.
	 *
	 * @return	A {@link DynamicBean} of {@code admin.MessageAudit} with {@link #CAPPED_ROW_ID} as its bizId and the
	 * 			notice as its text.
	 */
	private static @Nonnull Bean cappedNotice() {
		Map<String, Object> properties = new HashMap<>();
		properties.put(Bean.DOCUMENT_ID, CAPPED_ROW_ID);
		properties.put(PersistentBean.FLAG_COMMENT_NAME, null);
		properties.put(MessageAudit.textPropertyName, Util.i18n(CAPPED_KEY, String.valueOf(MessageLimits.MAX_AUDIT_PAGE_SIZE)));
		return new DynamicBean(MessageAudit.MODULE_NAME, MessageAudit.DOCUMENT_NAME, properties);
	}

	/**
	 * Makes a grid row of a message.
	 *
	 * @param row	The message.
	 * @param threadName	Its thread's name, or {@code null} when the thread was not found.
	 * @return	A {@link DynamicBean} of {@code admin.MessageAudit} with the message's bizId.
	 */
	private static @Nonnull Bean toBean(@Nonnull MessageRow row, @Nullable String threadName) {
		Map<String, Object> properties = new HashMap<>();
		properties.put(Bean.DOCUMENT_ID, row.bizId());
		properties.put(PersistentBean.FLAG_COMMENT_NAME, null);
		properties.put(MessageAudit.threadIdPropertyName, row.threadId());
		properties.put(MessageAudit.threadNamePropertyName, threadName);
		properties.put(MessageAudit.authorNamePropertyName, row.authorName());
		properties.put(MessageAudit.textPropertyName, row.text());
		properties.put(MessageAudit.createdTimePropertyName, row.createdTime());
		properties.put(MessageAudit.editedTimePropertyName, row.editedTime());
		properties.put(MessageAudit.deletedPropertyName, Boolean.valueOf(row.deletedTime() != null));
		properties.put(MessageAudit.deletedByNamePropertyName, row.deletedByName());
		properties.put(MessageAudit.deletedTimePropertyName, row.deletedTime());
		properties.put(MessageAudit.archivedPropertyName, Boolean.valueOf(row.archived()));
		return new DynamicBean(MessageAudit.MODULE_NAME, MessageAudit.DOCUMENT_NAME, properties);
	}

	/**
	 * Names the threads of some messages, in the auditor's customer: a channel's title, a record thread's record
	 * (its bizKey when last seen), or the names of the two people of a direct thread, joined by a comma.
	 *
	 * <p>Cost: one query over the threads, and one over the members of the direct threads among them; none for no
	 * rows.
	 *
	 * @param rows	The messages.
	 * @return	Each thread's name by its id; a thread not found has none.
	 */
	private static @Nonnull Map<String, String> threadNames(@Nonnull List<MessageRow> rows) {
		Map<String, String> result = new HashMap<>();
		if (rows.isEmpty()) {
			return result;
		}
		Set<String> threadIds = new LinkedHashSet<>();
		for (MessageRow row : rows) {
			threadIds.add(row.threadId());
		}
		String customerName = CORE.getUser().getCustomer().getName();
		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, (Persistence p) -> {
			List<String> directIds = new ArrayList<>();
			for (Object[] thread : p.newBizQL(SELECT_THREADS)
										.putParameter(CUSTOMER, customerName)
										.putParameter(THREAD_IDS, new ArrayList<>(threadIds))
										.tupleResults()) {
				String threadId = (String) thread[0];
				Object kind = thread[1];
				if (Kind.direct.equals(kind)) {
					directIds.add(threadId);
				}
				else {
					result.put(threadId, Kind.channel.equals(kind) ? (String) thread[2] : (String) thread[3]);
				}
			}
			if (! directIds.isEmpty()) {
				result.putAll(directThreadNames(p, customerName, directIds));
			}
		});
		return result;
	}

	/**
	 * Names direct threads by their two people: their contact names, sorted and joined by a comma.
	 *
	 * @param p	The persistence, with customer-wide document permission scopes.
	 * @param customerName	The auditor's customer.
	 * @param threadIds	The direct threads' ids.
	 * @return	Each thread's name by its id; a thread whose people are not found has none.
	 */
	private static @Nonnull Map<String, String> directThreadNames(@Nonnull Persistence p,
																	@Nonnull String customerName,
																	@Nonnull List<String> threadIds) {
		Map<String, StringJoiner> names = new HashMap<>();
		for (Object[] member : p.newBizQL(SELECT_MEMBER_NAMES)
									.putParameter(CUSTOMER, customerName)
									.putParameter(THREAD_IDS, threadIds)
									.tupleResults()) {
			names.computeIfAbsent((String) member[0], k -> new StringJoiner(", ")).add((String) member[1]);
		}
		Map<String, String> result = new HashMap<>();
		names.forEach((threadId, joined) -> result.put(threadId, joined.toString()));
		return result;
	}
}
