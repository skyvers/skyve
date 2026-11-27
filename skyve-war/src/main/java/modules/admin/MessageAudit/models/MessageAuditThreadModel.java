package modules.admin.MessageAudit.models;

import java.util.List;

import org.skyve.impl.cockpit.MessageAuditService;
import org.skyve.impl.cockpit.MessageRow;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.domain.MessageAudit;

/**
 * The messages of the thread a message auditor opens by its id (plan decision 29): any thread of the auditor's
 * customer, over the database and the archive, deleted messages included with who deleted them and when. Each fetch is
 * logged as an {@code openThread}; with no thread id it reads and logs nothing.
 *
 * <p>Not thread-safe: an instance serves one request.
 */
public class MessageAuditThreadModel extends MessageAuditModel {
	private static final List<String> BINDINGS = List.of(MessageAudit.createdTimePropertyName,
															MessageAudit.authorNamePropertyName,
															MessageAudit.textPropertyName,
															MessageAudit.editedTimePropertyName,
															MessageAudit.deletedPropertyName,
															MessageAudit.deletedByNamePropertyName,
															MessageAudit.deletedTimePropertyName,
															MessageAudit.archivedPropertyName);

	/**
	 * Describes the model.
	 *
	 * @return	The description.
	 */
	@Override
	public @Nonnull String getDescription() {
		return "The messages of a thread a message auditor opens.";
	}

	/**
	 * Returns the columns: when, the author, the text, the edit, the deletion and whether archived.
	 *
	 * @return	The bindings.
	 */
	@Override
	protected @Nonnull List<String> getBindings() {
		return BINDINGS;
	}

	/**
	 * Opens the thread whose id the view holds.
	 *
	 * @param audit	The auditor's audit service.
	 * @param criteria	The view's bean.
	 * @param limit	The most rows to read.
	 * @return	The thread's messages, or {@code null} when no thread id is given.
	 */
	@Override
	protected @Nullable List<MessageRow> read(@Nonnull MessageAuditService audit, @Nonnull MessageAudit criteria, int limit) {
		String threadId = Util.processStringValue(criteria.getThreadId());
		return (threadId == null) ? null : audit.openThread(threadId, null, null, limit);
	}
}
