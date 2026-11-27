package org.skyve.impl.cockpit;

import java.util.List;

import org.skyve.domain.types.Timestamp;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reads messages for a message auditor: searches across the auditor's whole customer and opens
 * any of its threads, over the database and the archive, and logs every read in {@code admin.MessageAuditLog}.
 *
 * <p>Obtained for one auditor from {@link CockpitMessages#audit(org.skyve.metadata.user.User)}; skyve-war's message
 * audit list models reach it through
 * {@code CockpitStaticSingleton.get().messages().audit(user)}. It refuses an auditor who does not hold the
 * {@code admin.MessageAuditor} role, whatever route reached it: each read then throws a
 * {@link org.skyve.domain.messages.SecurityException} before it reads anything.
 *
 * <p><b>A read that is not logged does not happen.</b> Each call writes its {@code MessageAuditLog} row in a
 * transaction of the service's own, on a persistence it opens and closes itself, not the calling thread's: it
 * inserts the row (the auditor, the time, the action, the criteria or thread with the page asked for, as JSON),
 * reads through {@code MessageStore} (on the calling thread's persistence), sets the row's result count and commits,
 * and only then returns the rows. When the insert or the commit fails it throws, and no row is returned. This is the
 * one exception to {@link InternalCockpit}'s "the caller commits", because the callers are list models, not servlet
 * calls, and the log must be committed before any row is returned. Each call writes one log row, so paging through
 * a result writes a row per page.
 *
 * <p>Rows are newest first, by created time and then bizId, both descending, and the next page starts after the
 * last row shown: pass its created time and bizId as {@code before} and {@code beforeId}. Ask
 * for one row more than a page to find out whether there are more. A list model, which pages by start and end row,
 * asks for {@code endRow + 1} rows from the start and shows rows {@code startRow} to {@code endRow}, the extra row
 * telling it there are more; a {@code limit} above {@link MessageLimits#MAX_AUDIT_PAGE_SIZE} is reduced to it, so one
 * read returns at most that many rows. Data groups do not limit auditing. A deleted
 * message keeps its text, and its row has the deletion fields set ({@link MessageRow#deletedTime()}).
 *
 * <p>Not thread-safe: an instance is for one auditor's request.
 */
public interface MessageAuditService {
	/**
	 * Holds what an auditor searches messages by. Every criterion given narrows the search; none given matches every
	 * message of the customer.
	 *
	 * @param authorUserId	Only messages by this user.
	 * @param memberUserId	Only messages in threads this user is a member of.
	 * @param threadId	Only messages in this thread.
	 * @param from	Only messages created at or after this time.
	 * @param to	Only messages created at or before this time.
	 * @param containing	Only messages whose text contains this, ignoring case, normalised by the caller as
	 * 						{@link org.skyve.util.Util#processStringValue(String)} does ({@code null} when not given).
	 */
	record Criteria(@Nullable String authorUserId,
						@Nullable String memberUserId,
						@Nullable String threadId,
						@Nullable Timestamp from,
						@Nullable Timestamp to,
						@Nullable String containing) {
		// the criteria only
	}

	/**
	 * Searches the messages of the auditor's customer, and logs the search as a {@code search} row.
	 *
	 * @param criteria	What to search by.
	 * @param before	The created time of the last row shown, or {@code null} for the first page.
	 * @param beforeId	The bizId of the last row shown, or {@code null} for the first page; given exactly when
	 * 					{@code before} is.
	 * @param limit	The most rows to return; at least 1, and reduced to {@link MessageLimits#MAX_AUDIT_PAGE_SIZE}.
	 * @return	A new mutable list of at most {@code limit} rows strictly after {@code (before, beforeId)} in the order
	 * 			above; never {@code null}.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given, or
	 * 			{@code limit} is less than 1.
	 * @throws org.skyve.domain.messages.SecurityException	when the auditor does not hold {@code admin.MessageAuditor}.
	 */
	@Nonnull List<MessageRow> search(@Nonnull Criteria criteria,
										@Nullable Timestamp before,
										@Nullable String beforeId,
										int limit);

	/**
	 * Reads a page of any thread of the auditor's customer, and logs it as an {@code openThread} row with the thread's
	 * id. A thread that is not the customer's, or does not exist, has no messages, and the read is logged all the same.
	 *
	 * @param threadId	The thread's bizId.
	 * @param before	The created time of the last row shown, or {@code null} for the first page.
	 * @param beforeId	The bizId of the last row shown, or {@code null} for the first page; given exactly when
	 * 					{@code before} is.
	 * @param limit	The most rows to return; at least 1, and reduced to {@link MessageLimits#MAX_AUDIT_PAGE_SIZE}.
	 * @return	A new mutable list of at most {@code limit} of the thread's messages strictly after
	 * 			{@code (before, beforeId)} in the order above; never {@code null}.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given, or
	 * 			{@code limit} is less than 1.
	 * @throws org.skyve.domain.messages.SecurityException	when the auditor does not hold {@code admin.MessageAuditor}.
	 */
	@Nonnull List<MessageRow> openThread(@Nonnull String threadId,
											@Nullable Timestamp before,
											@Nullable String beforeId,
											int limit);
}
