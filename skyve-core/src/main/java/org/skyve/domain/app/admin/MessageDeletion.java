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
 * Domain contract for the deletion of a cockpit message after its edit window.
 *
 * <p>A message deleted inside its window is removed. One deleted after it is kept, in the database or in the archive,
 * and a deletion row hides its text from the thread's members from then on; message auditors still read it, with who
 * deleted it and when. Deletions are kept in the database for ever and never archived, so that every read of a thread
 * can apply them to both stores.
 */
public interface MessageDeletion extends PersistentBean {
	/**
	 * Creates a new deletion.
	 *
	 * <p>The new bean takes the supplied user's customer, {@code bizUserId} and {@code bizDataGroupId}. Set
	 * {@link #setDeletedByUserId(String)} to the same user's id.
	 *
	 * @param user the user who deletes the message, whose customer also resolves the document
	 * @return a new deletion
	 * @throws DomainException when metadata lookup or instantiation fails
	 */
	public static @Nonnull MessageDeletion newInstance(@Nonnull org.skyve.metadata.user.User user) {
		try {
			Customer customer = user.getCustomer();
			org.skyve.metadata.module.Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
			Document document = module.getDocument(customer, AppConstants.MESSAGE_DELETION_DOCUMENT_NAME);

			return document.newInstance(user);
		}
		catch (Exception e) {
			throw new DomainException("Could not instantiate a new MessageDeletion", e);
		}
	}

	/**
	 * Returns the id of the deleted message.
	 *
	 * @return the message id
	 */
	@Nullable String getMessageId();

	/**
	 * Returns the id of the thread the deleted message is in.
	 *
	 * @return the thread id
	 */
	@Nullable String getThreadId();

	/**
	 * Returns the id of the user who deleted the message.
	 *
	 * @return the user id
	 */
	@Nullable String getDeletedByUserId();

	/**
	 * Returns the contact name of the user who deleted the message, as it was when they deleted it.
	 *
	 * @return the name
	 */
	@Nullable String getDeletedByName();

	/**
	 * Returns when the message was deleted.
	 *
	 * @return the deletion time
	 */
	@Nullable Timestamp getDeletedTime();

	/**
	 * Sets the id of the deleted message.
	 *
	 * @param messageId the message id, a bizId (36 characters); required
	 */
	void setMessageId(@Nullable String messageId);

	/**
	 * Sets the id of the thread the deleted message is in.
	 *
	 * @param threadId the thread id, a bizId (36 characters); required
	 */
	void setThreadId(@Nullable String threadId);

	/**
	 * Sets the id of the user who deleted the message.
	 *
	 * @param deletedByUserId the user id, a bizId (36 characters); required
	 */
	void setDeletedByUserId(@Nullable String deletedByUserId);

	/**
	 * Sets the contact name of the user who deleted the message.
	 *
	 * @param deletedByName the name, at most 200 characters (longer fails validation on save)
	 */
	void setDeletedByName(@Nullable String deletedByName);

	/**
	 * Sets when the message was deleted.
	 *
	 * @param deletedTime the deletion time; required (a new bean defaults it to now)
	 */
	void setDeletedTime(@Nullable Timestamp deletedTime);
}
