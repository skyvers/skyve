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
 * Domain contract for a cockpit message thread: a direct thread between two users, a private channel, or the
 * discussion about one record.
 *
 * <p>Users and records are referred to by id, not by association, so that no foreign key ties a thread to a user or a
 * record, and a record thread outlives its record. At most one direct thread exists for a pair of users
 * ({@link #getDirectKey()}) and one record thread for a record (its module, document and bizId together): both are
 * unique constraints in the customer, which apply only to the kind whose fields are set.
 */
public interface MessageThread extends PersistentBean {
	/**
	 * Enumerates the kinds of thread.
	 *
	 * <p>The code is persisted and sent to the cockpit's client, so it must stay stable.
	 */
	@XmlEnum
	@SuppressWarnings({"java:S115", "java:S1150"}) // Enum names are stable persisted domain codes; Enumeration is Skyve's, not java.util's.
	public enum Kind implements Enumeration {
		/**
		 * A thread between two users.
		 */
		direct("direct", "admin.messageThread.kind.direct"),
		/**
		 * A private channel, whose owner adds and removes its members.
		 */
		channel("channel", "admin.messageThread.kind.channel"),
		/**
		 * The discussion about one record, readable by anyone who can read the record.
		 */
		record("record", "admin.messageThread.kind.record");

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
	 * Creates a new thread.
	 *
	 * <p>The new bean takes the supplied user's customer, {@code bizUserId} and {@code bizDataGroupId}. The messaging
	 * service reads threads in the customer's scope, by membership, not by those ids.
	 *
	 * @param user the user who creates the thread, whose customer also resolves the document
	 * @return a new thread
	 * @throws DomainException when metadata lookup or instantiation fails
	 */
	public static @Nonnull MessageThread newInstance(@Nonnull org.skyve.metadata.user.User user) {
		try {
			Customer customer = user.getCustomer();
			org.skyve.metadata.module.Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
			Document document = module.getDocument(customer, AppConstants.MESSAGE_THREAD_DOCUMENT_NAME);

			return document.newInstance(user);
		}
		catch (Exception e) {
			throw new DomainException("Could not instantiate a new MessageThread", e);
		}
	}

	/**
	 * Returns the kind of thread.
	 *
	 * @return the kind
	 */
	@Nullable Kind getKind();

	/**
	 * Returns the channel's name.
	 *
	 * @return the title, or {@code null} for a thread that is not a channel
	 */
	@Nullable String getTitle();

	/**
	 * Returns the id of the user who owns the channel.
	 *
	 * @return the owner's user id, or {@code null} for a thread that is not a channel
	 */
	@Nullable String getOwnerUserId();

	/**
	 * Returns the key of a direct thread: the ids of its two users, sorted and joined with {@code :}.
	 *
	 * @return the key, or {@code null} for a thread that is not direct
	 */
	@Nullable String getDirectKey();

	/**
	 * Returns the module name of the record a record thread is about: the retrieved bean's own {@code bizModule}.
	 *
	 * @return the module name, or {@code null} for a thread that is not a record thread
	 */
	@Nullable String getAboutModuleName();

	/**
	 * Returns the document name of the record a record thread is about: the retrieved bean's own
	 * {@code bizDocument}.
	 *
	 * @return the document name, or {@code null} for a thread that is not a record thread
	 */
	@Nullable String getAboutDocumentName();

	/**
	 * Returns the bizId of the record a record thread is about.
	 *
	 * @return the bizId, or {@code null} for a thread that is not a record thread
	 */
	@Nullable String getAboutBizId();

	/**
	 * Returns the bizKey of the record a record thread is about, as it was when the record was last seen.
	 *
	 * @return the bizKey, or {@code null} for a thread that is not a record thread
	 */
	@Nullable String getAboutBizKey();

	/**
	 * Returns whether the last read of a record thread found its record deleted.
	 *
	 * @return {@code true} when the record was not found, {@code false} or {@code null} otherwise
	 */
	@Nullable Boolean getAboutDeleted();

	/**
	 * Returns when the thread was made.
	 *
	 * @return the creation time
	 */
	@Nullable Timestamp getCreatedTime();

	/**
	 * Returns the time of the thread's newest message, or its creation time while it has none. The thread list is
	 * ordered and paged by it, with the bizId breaking ties.
	 *
	 * @return the time
	 */
	@Nullable Timestamp getLastMessageTime();

	/**
	 * Sets the kind of thread.
	 *
	 * @param kind the kind; required
	 */
	void setKind(@Nullable Kind kind);

	/**
	 * Sets the channel's name.
	 *
	 * @param title the title, at most 100 characters (longer fails validation on save); {@code null} for a thread
	 *        that is not a channel
	 */
	void setTitle(@Nullable String title);

	/**
	 * Sets the id of the user who owns the channel.
	 *
	 * @param ownerUserId the owner's user id, a bizId (36 characters); {@code null} for a thread that is not a channel
	 */
	void setOwnerUserId(@Nullable String ownerUserId);

	/**
	 * Sets the key of a direct thread: the ids of its two users, sorted and joined with {@code :}.
	 *
	 * @param directKey the key, at most 73 characters (longer fails validation on save); {@code null} for a thread
	 *        that is not direct
	 */
	void setDirectKey(@Nullable String directKey);

	/**
	 * Sets the module name of the record a record thread is about.
	 *
	 * @param aboutModuleName the module name, at most 128 characters (longer fails validation on save)
	 */
	void setAboutModuleName(@Nullable String aboutModuleName);

	/**
	 * Sets the document name of the record a record thread is about.
	 *
	 * @param aboutDocumentName the document name, at most 128 characters (longer fails validation on save)
	 */
	void setAboutDocumentName(@Nullable String aboutDocumentName);

	/**
	 * Sets the bizId of the record a record thread is about.
	 *
	 * @param aboutBizId the bizId (36 characters)
	 */
	void setAboutBizId(@Nullable String aboutBizId);

	/**
	 * Sets the bizKey of the record a record thread is about.
	 *
	 * @param aboutBizKey the bizKey, at most 1024 characters (longer fails validation on save)
	 */
	void setAboutBizKey(@Nullable String aboutBizKey);

	/**
	 * Sets whether the last read of a record thread found its record deleted.
	 *
	 * @param aboutDeleted {@code true} when the record was not found
	 */
	void setAboutDeleted(@Nullable Boolean aboutDeleted);

	/**
	 * Sets when the thread was made.
	 *
	 * @param createdTime the creation time; required (a new bean defaults it to now)
	 */
	void setCreatedTime(@Nullable Timestamp createdTime);

	/**
	 * Sets the time of the thread's newest message, or its creation time while it has none.
	 *
	 * @param lastMessageTime the time; required (a new bean defaults it to now)
	 */
	void setLastMessageTime(@Nullable Timestamp lastMessageTime);
}
