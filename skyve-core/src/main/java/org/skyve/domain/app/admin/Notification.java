package org.skyve.domain.app.admin;

import java.util.List;
import java.util.stream.Stream;

import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Enumeration;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlEnum;

/**
 * Domain contract for a cockpit notification: one item in a user's Activity tab.
 *
 * <p>A notification is for one user (by user id) and may link to a record (by module, document
 * and bizId) or to a message thread (by thread id). Links are stored as strings, not foreign keys,
 * because a notification is written in a transaction of its own that cannot see the caller's
 * uncommitted rows, and the record can be deleted while the notification remains.
 */
public interface Notification extends PersistentBean {
	/**
	 * Enumerates what a notification is about.
	 *
	 * <p>The code is persisted and sent to the cockpit's client, so it must stay stable.
	 */
	@XmlEnum
	@SuppressWarnings({"java:S115", "java:S1150"}) // Enum names are stable persisted domain codes; Enumeration is Skyve's, not java.util's.
	public enum Kind implements Enumeration {
		/**
		 * The user was mentioned in a message.
		 */
		mention("mention", "admin.notification.kind.mention"),
		/**
		 * A message arrived in a thread that notifies the user.
		 */
		message("message", "admin.notification.kind.message"),
		/**
		 * An item arrived in the user's inbox.
		 */
		inbox("inbox", "admin.notification.kind.inbox"),
		/**
		 * One of the user's reminders fell due.
		 */
		reminder("reminder", "admin.notification.kind.reminder"),
		/**
		 * Skyve or the application told the user something.
		 */
		system("system", "admin.notification.kind.system");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Kind::toDomainValue).toList();

		private Kind(@Nonnull String code, @Nonnull String description) {
			this.code = code;
			this.description = description;
			this.domainValue = new DomainValue(code, description);
		}

		/**
		 * Returns the stable code persisted for this kind.
		 *
		 * @return the persisted kind code
		 */
		@Override
		public @Nonnull String toCode() {
			return code;
		}

		/**
		 * Returns the localised display description for this kind.
		 *
		 * @return the localised description
		 */
		@Override
		public @Nonnull String toLocalisedDescription() {
			return Util.nullSafeI18n(description);
		}

		/**
		 * Returns this enum value as a domain value suitable for UI/domain lists.
		 *
		 * @return the corresponding domain value
		 */
		@Override
		public @Nonnull DomainValue toDomainValue() {
			return domainValue;
		}

		/**
		 * Resolves the enum value from its persisted code.
		 *
		 * @param code the persisted code to match
		 * @return the matching enum value, or {@code null} when no value matches
		 */
		public static @Nullable Kind fromCode(@Nullable String code) {
			Kind result = null;

			for (Kind value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		/**
		 * Resolves the enum value from a localised description.
		 *
		 * @param description the localised description to match
		 * @return the matching enum value, or {@code null} when no value matches
		 */
		public static @Nullable Kind fromLocalisedDescription(@Nullable String description) {
			Kind result = null;

			for (Kind value : values()) {
				if (value.toLocalisedDescription().equals(description)) {
					result = value;
					break;
				}
			}

			return result;
		}

		/**
		 * Returns the domain values for all enum constants.
		 *
		 * @return immutable domain values for this enum
		 */
		public static @Nonnull List<DomainValue> toDomainValues() {
			return domainValues;
		}
	}

	/**
	 * Creates a new notification for its recipient.
	 *
	 * <p>Pass the user the notification is for, not the user who causes it: the new bean takes the
	 * supplied user's customer, {@code bizUserId} and {@code bizDataGroupId}, so that the recipient's
	 * data-group-scoped queries find it. Set {@link #setRecipientUserId(String)} to the same user's id.
	 *
	 * @param user the recipient, whose customer also resolves the document
	 * @return a new notification
	 * @throws DomainException when metadata lookup or instantiation fails
	 */
	public static @Nonnull Notification newInstance(@Nonnull org.skyve.metadata.user.User user) {
		try {
			Customer customer = user.getCustomer();
			org.skyve.metadata.module.Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
			Document document = module.getDocument(customer, AppConstants.NOTIFICATION_DOCUMENT_NAME);

			return document.newInstance(user);
		}
		catch (Exception e) {
			throw new DomainException("Could not instantiate a new Notification", e);
		}
	}

	/**
	 * Returns the id of the user the notification is for.
	 *
	 * <p>This is the authoritative owner of the notification: it must equal the bean's
	 * {@code bizUserId}, and queries filter on it because it is indexed, which {@code bizUserId}
	 * cannot be from metadata.
	 *
	 * @return the recipient's user id
	 */
	@Nullable String getRecipientUserId();

	/**
	 * Returns what the notification is about.
	 *
	 * @return the kind
	 */
	@Nullable Kind getKind();

	/**
	 * Returns the notification's title.
	 *
	 * @return the title
	 */
	@Nullable String getTitle();

	/**
	 * Returns the notification's short text.
	 *
	 * @return the text, or {@code null} for none
	 */
	@Nullable String getText();

	/**
	 * Returns the module name of the record the notification links to.
	 *
	 * @return the module name, or {@code null} when it links to no record
	 */
	@Nullable String getLinkModuleName();

	/**
	 * Returns the document name of the record the notification links to.
	 *
	 * @return the document name, or {@code null} when it links to no record
	 */
	@Nullable String getLinkDocumentName();

	/**
	 * Returns the bizId of the record the notification links to.
	 *
	 * @return the bizId, or {@code null} when it links to no record
	 */
	@Nullable String getLinkBizId();

	/**
	 * Returns the id of the message thread the notification links to.
	 *
	 * @return the thread id, or {@code null} when it links to no thread
	 */
	@Nullable String getLinkThreadId();

	/**
	 * Returns the id of the message the notification is about, so that an edit of the message can refresh the
	 * notification's text and a delete can remove the notification.
	 *
	 * @return the message id, or {@code null} when it is about no message
	 */
	@Nullable String getLinkMessageId();

	/**
	 * Returns the id of the user who caused the notification.
	 *
	 * @return the user id, or {@code null} when no user caused it
	 */
	@Nullable String getFromUserId();

	/**
	 * Returns the name of who or what caused the notification, as it was when it was created.
	 *
	 * @return the name, or {@code null} when nothing is named
	 */
	@Nullable String getFromName();

	/**
	 * Returns when the notification was created.
	 *
	 * @return the creation time
	 */
	@Nullable Timestamp getCreatedTime();

	/**
	 * Returns when the user read the notification.
	 *
	 * @return the read time, or {@code null} while it is unread
	 */
	@Nullable Timestamp getReadTime();

	/**
	 * Returns when the notification was included in an email digest of unread messages, so that no later digest
	 * includes it again.
	 *
	 * @return the time, or {@code null} while no digest has included it
	 */
	@Nullable Timestamp getDigestedTime();

	/**
	 * Sets the id of the user the notification is for; it must equal the bean's {@code bizUserId}.
	 *
	 * @param recipientUserId the recipient's user id, a bizId (36 characters); required
	 */
	void setRecipientUserId(@Nullable String recipientUserId);

	/**
	 * Sets what the notification is about.
	 *
	 * @param kind the kind; required
	 */
	void setKind(@Nullable Kind kind);

	/**
	 * Sets the notification's title.
	 *
	 * @param title the title, at most 200 characters (longer fails validation on save); required
	 */
	void setTitle(@Nullable String title);

	/**
	 * Sets the notification's short text.
	 *
	 * @param text the text, at most 500 characters (longer fails validation on save), or {@code null} for none
	 */
	void setText(@Nullable String text);

	/**
	 * Sets the module name of the record the notification links to.
	 *
	 * @param linkModuleName the module name, at most 128 characters (longer fails validation on save)
	 */
	void setLinkModuleName(@Nullable String linkModuleName);

	/**
	 * Sets the document name of the record the notification links to.
	 *
	 * @param linkDocumentName the document name, at most 128 characters (longer fails validation on save)
	 */
	void setLinkDocumentName(@Nullable String linkDocumentName);

	/**
	 * Sets the bizId of the record the notification links to.
	 *
	 * @param linkBizId the bizId (36 characters)
	 */
	void setLinkBizId(@Nullable String linkBizId);

	/**
	 * Sets the id of the message thread the notification links to.
	 *
	 * @param linkThreadId the thread id, a bizId (36 characters)
	 */
	void setLinkThreadId(@Nullable String linkThreadId);

	/**
	 * Sets the id of the message the notification is about.
	 *
	 * @param linkMessageId the message id, a bizId (36 characters)
	 */
	void setLinkMessageId(@Nullable String linkMessageId);

	/**
	 * Sets the id of the user who caused the notification.
	 *
	 * @param fromUserId the user id, a bizId (36 characters)
	 */
	void setFromUserId(@Nullable String fromUserId);

	/**
	 * Sets the name of who or what caused the notification.
	 *
	 * @param fromName the name, at most 200 characters (longer fails validation on save)
	 */
	void setFromName(@Nullable String fromName);

	/**
	 * Sets when the notification was created.
	 *
	 * @param createdTime the creation time; required (a new bean defaults it to now)
	 */
	void setCreatedTime(@Nullable Timestamp createdTime);

	/**
	 * Sets when the user read the notification.
	 *
	 * @param readTime the read time, or {@code null} to mark it unread
	 */
	void setReadTime(@Nullable Timestamp readTime);

	/**
	 * Sets when the notification was included in an email digest of unread messages.
	 *
	 * @param digestedTime the time, or {@code null} while no digest has included it
	 */
	void setDigestedTime(@Nullable Timestamp digestedTime);
}
