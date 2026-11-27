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
 * Domain contract for one user's membership of a cockpit message thread, with their unread tracking and their
 * notification settings for it.
 *
 * <p>The thread and the user are referred to by id. A user is a member of a thread at most once: the thread id and the
 * user id together are a unique constraint in the customer.
 */
public interface MessageThreadMember extends PersistentBean {
	/**
	 * Creates a new membership.
	 *
	 * <p>The new bean takes the supplied user's customer, {@code bizUserId} and {@code bizDataGroupId}. The messaging
	 * service reads memberships in the customer's scope, by thread and user id, so the user may be the one who adds
	 * the member rather than the member.
	 *
	 * @param user the user who creates the membership, whose customer also resolves the document
	 * @return a new membership
	 * @throws DomainException when metadata lookup or instantiation fails
	 */
	public static @Nonnull MessageThreadMember newInstance(@Nonnull org.skyve.metadata.user.User user) {
		try {
			Customer customer = user.getCustomer();
			org.skyve.metadata.module.Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
			Document document = module.getDocument(customer, AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME);

			return document.newInstance(user);
		}
		catch (Exception e) {
			throw new DomainException("Could not instantiate a new MessageThreadMember", e);
		}
	}

	/**
	 * Returns the id of the thread.
	 *
	 * @return the thread id
	 */
	@Nullable String getThreadId();

	/**
	 * Returns the id of the member.
	 *
	 * @return the user id
	 */
	@Nullable String getUserId();

	/**
	 * Returns when the member last read the thread; messages created after it are unread.
	 *
	 * @return the time, or {@code null} when the member has not read the thread
	 */
	@Nullable Timestamp getLastReadTime();

	/**
	 * Returns how many of the thread's messages the member has not read. It rises with every message from someone
	 * else, muted or not.
	 *
	 * @return the count
	 */
	@Nullable Integer getUnreadCount();

	/**
	 * Returns whether the member muted the thread: a muted thread notifies the member of nothing.
	 *
	 * @return {@code true} when muted
	 */
	@Nullable Boolean getMuted();

	/**
	 * Returns whether the member asked to be notified of every message in the thread, not only of mentions.
	 *
	 * @return {@code true} when every message notifies the member
	 */
	@Nullable Boolean getNotifyAll();

	/**
	 * Sets the id of the thread.
	 *
	 * @param threadId the thread id, a bizId (36 characters); required
	 */
	void setThreadId(@Nullable String threadId);

	/**
	 * Sets the id of the member.
	 *
	 * @param userId the user id, a bizId (36 characters); required
	 */
	void setUserId(@Nullable String userId);

	/**
	 * Sets when the member last read the thread.
	 *
	 * @param lastReadTime the time, or {@code null} when the member has not read the thread
	 */
	void setLastReadTime(@Nullable Timestamp lastReadTime);

	/**
	 * Sets how many of the thread's messages the member has not read.
	 *
	 * @param unreadCount the count; required (a new bean defaults it to 0)
	 */
	void setUnreadCount(@Nullable Integer unreadCount);

	/**
	 * Sets whether the member muted the thread.
	 *
	 * @param muted {@code true} to mute (a new bean defaults it to {@code false})
	 */
	void setMuted(@Nullable Boolean muted);

	/**
	 * Sets whether the member is notified of every message in the thread.
	 *
	 * @param notifyAll {@code true} to be notified of every message (a new bean defaults it to {@code false})
	 */
	void setNotifyAll(@Nullable Boolean notifyAll);
}
