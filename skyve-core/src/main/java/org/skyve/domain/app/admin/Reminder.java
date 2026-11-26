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
 * Domain contract for a cockpit reminder: text that a user is reminded of at a due time.
 *
 * <p>A reminder is for one user (by user id) and may be about a record, stored as its module,
 * document and bizId, with its bizKey as it was when the reminder was made. When it fires, it
 * becomes a reminder notification and its fired time is set.
 */
public interface Reminder extends PersistentBean {
	/**
	 * Creates a new reminder for the user to remind.
	 *
	 * <p>Pass the user the reminder is for, not the user who makes it: the new bean takes the
	 * supplied user's customer, {@code bizUserId} and {@code bizDataGroupId}, so that the user's
	 * data-group-scoped queries find it. Set {@link #setOwnerUserId(String)} to the same user's id.
	 *
	 * @param user the user to remind, whose customer also resolves the document
	 * @return a new reminder
	 * @throws DomainException when metadata lookup or instantiation fails
	 */
	public static @Nonnull Reminder newInstance(@Nonnull org.skyve.metadata.user.User user) {
		try {
			Customer customer = user.getCustomer();
			org.skyve.metadata.module.Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
			Document document = module.getDocument(customer, AppConstants.REMINDER_DOCUMENT_NAME);

			return document.newInstance(user);
		}
		catch (Exception e) {
			throw new DomainException("Could not instantiate a new Reminder", e);
		}
	}

	/**
	 * Returns the id of the user to remind, whose reminder it is.
	 *
	 * <p>This is the authoritative owner of the reminder: it must equal the bean's
	 * {@code bizUserId}, and queries filter on it because it is indexed, which {@code bizUserId}
	 * cannot be from metadata.
	 *
	 * @return the user id
	 */
	@Nullable String getOwnerUserId();

	/**
	 * Returns when the reminder is due.
	 *
	 * @return the due time
	 */
	@Nullable Timestamp getDueTime();

	/**
	 * Returns what to remind the user of.
	 *
	 * @return the text
	 */
	@Nullable String getText();

	/**
	 * Returns the module name of the record the reminder is about.
	 *
	 * @return the module name, or {@code null} when it is about no record
	 */
	@Nullable String getAboutModuleName();

	/**
	 * Returns the document name of the record the reminder is about.
	 *
	 * @return the document name, or {@code null} when it is about no record
	 */
	@Nullable String getAboutDocumentName();

	/**
	 * Returns the bizId of the record the reminder is about.
	 *
	 * @return the bizId, or {@code null} when it is about no record
	 */
	@Nullable String getAboutBizId();

	/**
	 * Returns the bizKey of the record the reminder is about, as it was when the reminder was made.
	 *
	 * @return the bizKey, or {@code null} when it is about no record
	 */
	@Nullable String getAboutBizKey();

	/**
	 * Returns when the reminder fired.
	 *
	 * @return the fired time, or {@code null} while it has not fired
	 */
	@Nullable Timestamp getFiredTime();

	/**
	 * Sets the id of the user to remind, whose reminder it is; it must equal the bean's {@code bizUserId}.
	 *
	 * @param ownerUserId the user id, a bizId (36 characters); required
	 */
	void setOwnerUserId(@Nullable String ownerUserId);

	/**
	 * Sets when the reminder is due.
	 *
	 * @param dueTime the due time; required
	 */
	void setDueTime(@Nullable Timestamp dueTime);

	/**
	 * Sets what to remind the user of.
	 *
	 * @param text the text, at most 500 characters (longer fails validation on save); required
	 */
	void setText(@Nullable String text);

	/**
	 * Sets the module name of the record the reminder is about.
	 *
	 * @param aboutModuleName the module name, at most 128 characters (longer fails validation on save)
	 */
	void setAboutModuleName(@Nullable String aboutModuleName);

	/**
	 * Sets the document name of the record the reminder is about.
	 *
	 * @param aboutDocumentName the document name, at most 128 characters (longer fails validation on save)
	 */
	void setAboutDocumentName(@Nullable String aboutDocumentName);

	/**
	 * Sets the bizId of the record the reminder is about.
	 *
	 * @param aboutBizId the bizId (36 characters)
	 */
	void setAboutBizId(@Nullable String aboutBizId);

	/**
	 * Sets the bizKey of the record the reminder is about.
	 *
	 * @param aboutBizKey the bizKey, at most 1024 characters (longer fails validation on save)
	 */
	void setAboutBizKey(@Nullable String aboutBizKey);

	/**
	 * Sets when the reminder fired.
	 *
	 * @param firedTime the fired time, or {@code null} while it has not fired
	 */
	void setFiredTime(@Nullable Timestamp firedTime);
}
