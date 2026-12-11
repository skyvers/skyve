package sail.parity;

import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * One row of {@code ADM_Audit} ({@code admin.Audit}) as a parity leg wrote it on the deployed server: what the
 * {@code RDBMSAuditInterceptor} recorded for one insert, update or delete of an audited document.
 *
 * @param bizId the audit row's own id; never {@code null}
 * @param millis when the row was written, in milliseconds since the epoch, on the server's clock
 * @param operation {@code I}, {@code U} or {@code D}; never {@code null}
 * @param moduleName the audited record's module; never {@code null}
 * @param documentName the audited record's document; never {@code null}
 * @param auditBizId the audited record's id; never {@code null}
 * @param auditBizKey the audited record's business key when it was written; never {@code null}
 * @param userName the user whose permissions were used; never {@code null}
 * @param actedBy who acted for the user (an agent's token), or {@code null} when the user acted in a browser
 * @param actionName the action that made the change, known for an agent's changes only, or {@code null}
 * @param conversationId the agent conversation that made the change, or {@code null} for none
 * @param taskRun the agent task run that made the change (its id, then its outermost task's key), or {@code null} for
 * 			none
 * @param detail the audit detail ({@code AuditJSONGenerator}): each audited bean's binding from the record (the record
 * 			itself is {@code ""}, a collection element {@code rows[0]}) to its audited attribute values, its
 * 			{@code bizId} and its {@code bizKey}; never {@code null}
 */
public record AuditRow(@Nonnull String bizId,
						long millis,
						@Nonnull String operation,
						@Nonnull String moduleName,
						@Nonnull String documentName,
						@Nonnull String auditBizId,
						@Nonnull String auditBizKey,
						@Nonnull String userName,
						@Nullable String actedBy,
						@Nullable String actionName,
						@Nullable String conversationId,
						@Nullable String taskRun,
						@Nonnull Map<String, Map<String, Object>> detail) {
	/**
	 * Copies the detail, so that the row cannot change after it is read.
	 */
	public AuditRow {
		detail = Map.copyOf(detail);
	}

	/**
	 * Returns the row in one line for a report: its operation, record and who wrote it, never its detail.
	 *
	 * @return the line; never {@code null}
	 */
	public @Nonnull String describe() {
		return operation + ' ' + moduleName + '.' + documentName + " \"" + auditBizKey + "\" by " + userName +
				((actedBy == null) ? "" : (" (acted by " + actedBy + ')'));
	}
}
