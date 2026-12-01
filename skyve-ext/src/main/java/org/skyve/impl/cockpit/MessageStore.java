package org.skyve.impl.cockpit;

import java.util.List;

import org.skyve.domain.types.Timestamp;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reads messages across both of their stores: the {@code admin.Message} rows in the database, and the archive files
 * that the archive job exports them to, indexed by Lucene. It is the merged read behind a member's thread
 * ({@link CockpitMessages#messages}) and an auditor's reads ({@link MessageAuditService}).
 *
 * <p><b>It checks no access</b>: callers check that the user may read what they ask for first, and never ask before
 * that check passes. It applies no deletion overlay either: a message deleted after its window is returned with its
 * text, and its deletion fields are {@code null}; callers apply the overlay that suits them.
 *
 * <p>Both reads are of one customer's messages only, whatever the thread id or criteria say: the archive index is
 * shared by every customer, so every archive query carries the customer, and the database query is restricted to
 * it. Without an archive configured for {@code admin.Message}, or without an index yet, rows come from the database
 * alone.
 *
 * <p>Rows are newest first, by created time and then bizId, both descending (times have whole seconds, so many
 * messages can share one). The page after the last row shown starts strictly after it: pass its
 * created time and bizId as {@code before} and {@code beforeId}. Each read asks both stores for {@code limit} rows
 * strictly after that point, takes the union without duplicates (a row in both stores is taken from the database) and
 * keeps the first {@code limit}, so a page has no gaps even where the database lacks rows that the archive holds. A
 * thread's page ({@link #page}) need not ask the archive when the database fills it with messages that the archive
 * job cannot have deleted yet. It then lacks a message of that age that the database lost in another way, as when it was
 * restored from an older backup, the archive's retention was raised after messages had been deleted, or a second archive
 * of messages has a shorter retention; the message is missing until it is too old for the archive to be left out. A search
 * ({@link #search}) always asks both, so an auditor's reads are searches. To find out whether there are more, ask for one
 * row more than a page.
 *
 * <p>Reads run on the calling thread's persistence ({@link org.skyve.CORE#getPersistence()}), in its transaction,
 * with customer-wide document permission scopes, and write nothing.
 *
 * <p>Thread-safe: implementations hold no mutable state.
 */
interface MessageStore {
	/**
	 * Returns a page of one thread's messages.
	 *
	 * @param customerName	The customer whose messages to read.
	 * @param threadId	The thread's bizId.
	 * @param before	The created time of the last message shown, or {@code null} for the newest page.
	 * @param beforeId	The bizId of the last message shown, or {@code null} for the newest page; given exactly when
	 * 					{@code before} is.
	 * @param limit	The most rows to return; at least 1.
	 * @return	A new mutable list of the newest {@code limit} messages of the thread strictly after
	 * 			{@code (before, beforeId)} in the order above; never {@code null}.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given, or
	 * 			{@code limit} is less than 1.
	 */
	@Nonnull List<MessageRow> page(@Nonnull String customerName,
									@Nonnull String threadId,
									@Nullable Timestamp before,
									@Nullable String beforeId,
									int limit);

	/**
	 * Returns a page of the messages of a customer that meet an auditor's criteria, across threads. A member
	 * criterion counts the threads the user is a member of now.
	 *
	 * @param customerName	The customer whose messages to read.
	 * @param criteria	What to search by.
	 * @param before	The created time of the last message shown, or {@code null} for the newest page.
	 * @param beforeId	The bizId of the last message shown, or {@code null} for the newest page; given exactly when
	 * 					{@code before} is.
	 * @param limit	The most rows to return; at least 1.
	 * @return	A new mutable list of the newest {@code limit} matching messages strictly after
	 * 			{@code (before, beforeId)} in the order above; never {@code null}.
	 * @throws IllegalArgumentException	when only one of {@code before} and {@code beforeId} is given, or
	 * 			{@code limit} is less than 1.
	 */
	@Nonnull List<MessageRow> search(@Nonnull String customerName,
										@Nonnull MessageAuditService.Criteria criteria,
										@Nullable Timestamp before,
										@Nullable String beforeId,
										int limit);
}
