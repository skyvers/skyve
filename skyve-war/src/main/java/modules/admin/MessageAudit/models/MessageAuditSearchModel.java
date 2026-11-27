package modules.admin.MessageAudit.models;

import java.util.List;

import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.MessageAuditService;
import org.skyve.impl.cockpit.MessageRow;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.domain.MessageAudit;
import modules.admin.domain.UserProxy;

/**
 * The messages a message auditor's search finds (plan decision 29): by author, by member, by thread, by a range of
 * creation times and by text, across the auditor's whole customer, over the database and the archive. Each fetch is
 * logged as a {@code search}; a search with no criterion reads and logs nothing.
 *
 * <p>Not thread-safe: an instance serves one request.
 */
public class MessageAuditSearchModel extends MessageAuditModel {
	private static final List<String> BINDINGS = List.of(MessageAudit.createdTimePropertyName,
															MessageAudit.threadNamePropertyName,
															MessageAudit.authorNamePropertyName,
															MessageAudit.textPropertyName,
															MessageAudit.editedTimePropertyName,
															MessageAudit.deletedPropertyName,
															MessageAudit.deletedByNamePropertyName,
															MessageAudit.deletedTimePropertyName,
															MessageAudit.archivedPropertyName,
															MessageAudit.threadIdPropertyName);

	/**
	 * Describes the model.
	 *
	 * @return	The description.
	 */
	@Override
	public @Nonnull String getDescription() {
		return "The messages a message auditor's search finds.";
	}

	/**
	 * Returns the columns: when, the thread, the author, the text, the edit, the deletion, whether archived and the
	 * thread's id, which the thread tab opens.
	 *
	 * @return	The bindings.
	 */
	@Override
	protected @Nonnull List<String> getBindings() {
		return BINDINGS;
	}

	/**
	 * Searches with the view's criteria; blank text counts as not given.
	 *
	 * @param audit	The auditor's audit service.
	 * @param criteria	The view's bean.
	 * @param limit	The most rows to read.
	 * @return	The messages found, or {@code null} when no criterion is given.
	 */
	@Override
	protected @Nullable List<MessageRow> read(@Nonnull MessageAuditService audit, @Nonnull MessageAudit criteria, int limit) {
		String authorUserId = id(criteria.getAuthor());
		String memberUserId = id(criteria.getMember());
		String threadId = Util.processStringValue(criteria.getThreadId());
		Timestamp from = timestamp(criteria.getCreatedFrom());
		Timestamp to = timestamp(criteria.getCreatedTo());
		String containing = Util.processStringValue(criteria.getContaining());
		if ((authorUserId == null) && (memberUserId == null) && (threadId == null) &&
				(from == null) && (to == null) && (containing == null)) {
			return null;
		}
		return audit.search(new MessageAuditService.Criteria(authorUserId, memberUserId, threadId, from, to, containing),
								null,
								null,
								limit);
	}

	/**
	 * Returns a chosen user's id.
	 *
	 * @param user	The user chosen, or {@code null}.
	 * @return	The user's bizId, or {@code null} for none.
	 */
	private static @Nullable String id(@Nullable UserProxy user) {
		return (user == null) ? null : user.getBizId();
	}

	/**
	 * Returns a criterion's time as a timestamp.
	 *
	 * @param time	The time, or {@code null}.
	 * @return	The timestamp, or {@code null} for none.
	 */
	private static @Nullable Timestamp timestamp(@Nullable DateTime time) {
		return (time == null) ? null : new Timestamp(time.getTime());
	}
}
