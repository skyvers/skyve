package org.skyve.domain.app.admin;

import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Domain contract for one cockpit message in a thread.
 *
 * <p>The thread, the author, the mentioned users and the record the message links to are referred to by id, so that
 * the archive job can export and delete a message with no foreign key in the way, and an archived message is a flat
 * line. The text is stored as typed. A message is editable by its author for a short window after it was created, and
 * only until it is archived; the archive job exports it once the window has passed.
 *
 * <p>The class that implements this interface also implements the archive's {@code ArchiveableBean}, which declares
 * the same two archive accessors as this interface.
 */
public interface Message extends PersistentBean {
	/**
	 * Creates a new message.
	 *
	 * <p>The new bean takes the supplied user's customer, {@code bizUserId} and {@code bizDataGroupId}. Set
	 * {@link #setAuthorUserId(String)} to the author's id.
	 *
	 * @param user the author, whose customer also resolves the document
	 * @return a new message
	 * @throws DomainException when metadata lookup or instantiation fails
	 */
	public static @Nonnull Message newInstance(@Nonnull org.skyve.metadata.user.User user) {
		try {
			Customer customer = user.getCustomer();
			org.skyve.metadata.module.Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
			Document document = module.getDocument(customer, AppConstants.MESSAGE_DOCUMENT_NAME);

			return document.newInstance(user);
		}
		catch (Exception e) {
			throw new DomainException("Could not instantiate a new Message", e);
		}
	}

	/**
	 * Returns the id of the thread the message is in.
	 *
	 * @return the thread id
	 */
	@Nullable String getThreadId();

	/**
	 * Returns the id of the user who wrote the message.
	 *
	 * @return the author's user id
	 */
	@Nullable String getAuthorUserId();

	/**
	 * Returns the author's contact name as it was when the message was posted, so that the message reads after the
	 * user is deleted.
	 *
	 * @return the author's name
	 */
	@Nullable String getAuthorName();

	/**
	 * Returns the text, as typed.
	 *
	 * @return the text
	 */
	@Nullable String getText();

	/**
	 * Returns the ids of the users the message mentions and notifies, joined with commas.
	 *
	 * @return the ids, or {@code null} when it mentions no one
	 */
	@Nullable String getMentionedUserIds();

	/**
	 * Returns the module name of the record the message links to.
	 *
	 * @return the module name, or {@code null} when it links to no record
	 */
	@Nullable String getAboutModuleName();

	/**
	 * Returns the document name of the record the message links to.
	 *
	 * @return the document name, or {@code null} when it links to no record
	 */
	@Nullable String getAboutDocumentName();

	/**
	 * Returns the bizId of the record the message links to.
	 *
	 * @return the bizId, or {@code null} when it links to no record
	 */
	@Nullable String getAboutBizId();

	/**
	 * Returns the bizKey of the record the message links to, as it was when the message was posted.
	 *
	 * @return the bizKey, or {@code null} when it links to no record
	 */
	@Nullable String getAboutBizKey();

	/**
	 * Returns when the message was posted, by the server's clock. A thread's messages are ordered and paged by it,
	 * with the bizId breaking ties, and the archive exports a message only once it is old enough.
	 *
	 * @return the creation time
	 */
	@Nullable Timestamp getCreatedTime();

	/**
	 * Returns when the message was last edited.
	 *
	 * @return the edit time, or {@code null} when it was never edited
	 */
	@Nullable Timestamp getEditedTime();

	/**
	 * Returns when the archive job exported the message.
	 *
	 * @return the export time, or {@code null} while the message is not archived
	 */
	@Nullable Timestamp getArchiveTimestamp();

	/**
	 * Returns the archive file the message was exported to.
	 *
	 * @return the file name, or {@code null} while the message is not archived
	 */
	@Nullable String getArchiveFilename();

	/**
	 * Sets the id of the thread the message is in.
	 *
	 * @param threadId the thread id, a bizId (36 characters); required
	 */
	void setThreadId(@Nullable String threadId);

	/**
	 * Sets the id of the user who wrote the message.
	 *
	 * @param authorUserId the author's user id, a bizId (36 characters); required
	 */
	void setAuthorUserId(@Nullable String authorUserId);

	/**
	 * Sets the author's contact name as it is when the message is posted.
	 *
	 * @param authorName the name, at most 200 characters (longer fails validation on save)
	 */
	void setAuthorName(@Nullable String authorName);

	/**
	 * Sets the text, as typed. The messaging service limits its length; the column does not.
	 *
	 * @param text the text; required
	 */
	void setText(@Nullable String text);

	/**
	 * Sets the ids of the users the message mentions and notifies, joined with commas.
	 *
	 * @param mentionedUserIds the ids, at most 800 characters (longer fails validation on save), or {@code null}
	 *        when it mentions no one
	 */
	void setMentionedUserIds(@Nullable String mentionedUserIds);

	/**
	 * Sets the module name of the record the message links to.
	 *
	 * @param aboutModuleName the module name, at most 128 characters (longer fails validation on save)
	 */
	void setAboutModuleName(@Nullable String aboutModuleName);

	/**
	 * Sets the document name of the record the message links to.
	 *
	 * @param aboutDocumentName the document name, at most 128 characters (longer fails validation on save)
	 */
	void setAboutDocumentName(@Nullable String aboutDocumentName);

	/**
	 * Sets the bizId of the record the message links to.
	 *
	 * @param aboutBizId the bizId (36 characters)
	 */
	void setAboutBizId(@Nullable String aboutBizId);

	/**
	 * Sets the bizKey of the record the message links to.
	 *
	 * @param aboutBizKey the bizKey, at most 1024 characters (longer fails validation on save)
	 */
	void setAboutBizKey(@Nullable String aboutBizKey);

	/**
	 * Sets when the message was posted.
	 *
	 * @param createdTime the creation time; required (a new bean defaults it to now)
	 */
	void setCreatedTime(@Nullable Timestamp createdTime);

	/**
	 * Sets when the message was last edited.
	 *
	 * @param editedTime the edit time, or {@code null} when it was never edited
	 */
	void setEditedTime(@Nullable Timestamp editedTime);

	/**
	 * Sets when the archive job exported the message.
	 *
	 * @param archiveTimestamp the export time, or {@code null} while the message is not archived
	 */
	void setArchiveTimestamp(@Nullable Timestamp archiveTimestamp);

	/**
	 * Sets the archive file the message was exported to.
	 *
	 * @param archiveFilename the file name, at most 500 characters (longer fails validation on save)
	 */
	void setArchiveFilename(@Nullable String archiveFilename);
}
