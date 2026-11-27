package org.skyve.impl.cockpit;

import org.skyve.domain.types.Timestamp;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Holds one message as the merged read across the database and the archive returns it: the stored fields of an
 * {@code admin.Message} row, whether it has been exported to the archive, and who deleted it after its edit window,
 * when a deletion overlay has been applied.
 *
 * <p>{@code MessageStore} fills the message's own fields and {@code archived}, and leaves the deletion fields
 * {@code null}, as it applies no overlay. {@link MessageAuditService} fills them from the message's
 * {@code admin.MessageDeletion} row, keeping the text, for an auditor. A member's read never takes the text of a
 * deleted message from a row (see {@link CockpitMessages#messages}).
 *
 * <p>Public, because skyve-war's message audit list models read the rows that {@link MessageAuditService} returns.
 *
 * @param bizId	The message's bizId.
 * @param threadId	The bizId of its {@code admin.MessageThread}.
 * @param authorUserId	The author's user id.
 * @param authorName	The author's contact name when the message was posted, or {@code null} when none was stored.
 * @param text	The text as typed, at most {@link MessageLimits#MAX_TEXT_LENGTH} characters.
 * @param mentionedUserIds	The ids of the users the message mentions, as stored: comma-separated, or {@code null}
 * 							for none.
 * @param aboutModuleName	The module of the record the message links to, or {@code null} for no link.
 * @param aboutDocumentName	The document of that record, or {@code null}.
 * @param aboutBizId	The bizId of that record, or {@code null}.
 * @param aboutBizKey	The bizKey of that record when the message was posted, or {@code null}.
 * @param createdTime	When it was posted, by the server's clock, in whole seconds.
 * @param editedTime	When its text was last edited, or {@code null} when it never was.
 * @param archived	Whether it has been exported to the archive: read from the archive, or a database row whose
 * 					{@code archiveTimestamp} is set. An archived message can no longer be edited or deleted inside
 * 					its window.
 * @param deletedByUserId	The id of the user who deleted it after its window, or {@code null} when it is not deleted
 * 							or no overlay was applied.
 * @param deletedByName	That user's contact name when they deleted it, or {@code null}.
 * @param deletedTime	When it was deleted, or {@code null}.
 */
public record MessageRow(@Nonnull String bizId,
							@Nonnull String threadId,
							@Nonnull String authorUserId,
							@Nullable String authorName,
							@Nonnull String text,
							@Nullable String mentionedUserIds,
							@Nullable String aboutModuleName,
							@Nullable String aboutDocumentName,
							@Nullable String aboutBizId,
							@Nullable String aboutBizKey,
							@Nonnull Timestamp createdTime,
							@Nullable Timestamp editedTime,
							boolean archived,
							@Nullable String deletedByUserId,
							@Nullable String deletedByName,
							@Nullable Timestamp deletedTime) {
	// the fields only
}
