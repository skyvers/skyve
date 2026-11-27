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
 * Domain contract for one read by a message auditor: a search of the customer's messages, or a thread opened.
 *
 * <p>A row is written before the messages are read, in the same transaction, so a read that is not logged does not
 * happen. Rows are never changed after the read, except for the count of messages it returned. The class that
 * implements this interface also implements the archive's {@code ArchiveableBean}, which declares the same two archive
 * accessors as this interface, so that archiving the log is a matter of configuration.
 */
public interface MessageAuditLog extends PersistentBean {
	/**
	 * Enumerates what an auditor did.
	 *
	 * <p>The code is persisted, so it must stay stable.
	 */
	@XmlEnum
	@SuppressWarnings({"java:S115", "java:S1150"}) // Enum names are stable persisted domain codes; Enumeration is Skyve's, not java.util's.
	public enum Action implements Enumeration {
		/**
		 * The auditor searched the customer's messages.
		 */
		search("search", "admin.messageAuditLog.action.search"),
		/**
		 * The auditor opened a thread.
		 */
		openThread("openThread", "admin.messageAuditLog.action.openThread");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Action::toDomainValue).toList();

		private Action(@Nonnull String code, @Nonnull String description) {
			this.code = code;
			this.description = description;
			this.domainValue = new DomainValue(code, description);
		}

		/**
		 * Returns the stable code persisted for this action.
		 *
		 * @return the persisted action code
		 */
		@Override
		public @Nonnull String toCode() {
			return code;
		}

		/**
		 * Returns the localised display description for this action.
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
		public static @Nullable Action fromCode(@Nullable String code) {
			Action result = null;

			for (Action value : values()) {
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
		public static @Nullable Action fromLocalisedDescription(@Nullable String description) {
			Action result = null;

			for (Action value : values()) {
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
	 * Creates a new audit log row.
	 *
	 * <p>The new bean takes the supplied user's customer, {@code bizUserId} and {@code bizDataGroupId}. Set
	 * {@link #setAuditorUserId(String)} to the auditor's id.
	 *
	 * @param user the user the row is written as, whose customer also resolves the document
	 * @return a new audit log row
	 * @throws DomainException when metadata lookup or instantiation fails
	 */
	public static @Nonnull MessageAuditLog newInstance(@Nonnull org.skyve.metadata.user.User user) {
		try {
			Customer customer = user.getCustomer();
			org.skyve.metadata.module.Module module = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
			Document document = module.getDocument(customer, AppConstants.MESSAGE_AUDIT_LOG_DOCUMENT_NAME);

			return document.newInstance(user);
		}
		catch (Exception e) {
			throw new DomainException("Could not instantiate a new MessageAuditLog", e);
		}
	}

	/**
	 * Returns the id of the auditor who read.
	 *
	 * @return the auditor's user id
	 */
	@Nullable String getAuditorUserId();

	/**
	 * Returns the auditor's contact name as it was when they read.
	 *
	 * @return the auditor's name
	 */
	@Nullable String getAuditorName();

	/**
	 * Returns when the auditor read.
	 *
	 * @return the time
	 */
	@Nullable Timestamp getTimestamp();

	/**
	 * Returns what the auditor did.
	 *
	 * @return the action
	 */
	@Nullable Action getAction();

	/**
	 * Returns the search criteria, or the thread id, as JSON, with the page asked for.
	 *
	 * @return the criteria
	 */
	@Nullable String getCriteria();

	/**
	 * Returns the id of the thread the auditor opened.
	 *
	 * @return the thread id, or {@code null} for a search
	 */
	@Nullable String getThreadId();

	/**
	 * Returns how many messages the read returned.
	 *
	 * @return the count, or {@code null} until the read has run
	 */
	@Nullable Integer getResultCount();

	/**
	 * Returns when the archive job exported the row.
	 *
	 * @return the export time, or {@code null} while the row is not archived
	 */
	@Nullable Timestamp getArchiveTimestamp();

	/**
	 * Returns the archive file the row was exported to.
	 *
	 * @return the file name, or {@code null} while the row is not archived
	 */
	@Nullable String getArchiveFilename();

	/**
	 * Sets the id of the auditor who read.
	 *
	 * @param auditorUserId the auditor's user id, a bizId (36 characters); required
	 */
	void setAuditorUserId(@Nullable String auditorUserId);

	/**
	 * Sets the auditor's contact name as it is when they read.
	 *
	 * @param auditorName the name, at most 200 characters (longer fails validation on save)
	 */
	void setAuditorName(@Nullable String auditorName);

	/**
	 * Sets when the auditor read.
	 *
	 * @param timestamp the time; required (a new bean defaults it to now)
	 */
	void setTimestamp(@Nullable Timestamp timestamp);

	/**
	 * Sets what the auditor did.
	 *
	 * @param action the action; required
	 */
	void setAction(@Nullable Action action);

	/**
	 * Sets the search criteria, or the thread id, as JSON, with the page asked for.
	 *
	 * @param criteria the criteria
	 */
	void setCriteria(@Nullable String criteria);

	/**
	 * Sets the id of the thread the auditor opened.
	 *
	 * @param threadId the thread id, a bizId (36 characters), or {@code null} for a search
	 */
	void setThreadId(@Nullable String threadId);

	/**
	 * Sets how many messages the read returned.
	 *
	 * @param resultCount the count, or {@code null} until the read has run
	 */
	void setResultCount(@Nullable Integer resultCount);

	/**
	 * Sets when the archive job exported the row.
	 *
	 * @param archiveTimestamp the export time, or {@code null} while the row is not archived
	 */
	void setArchiveTimestamp(@Nullable Timestamp archiveTimestamp);

	/**
	 * Sets the archive file the row was exported to.
	 *
	 * @param archiveFilename the file name, at most 500 characters (longer fails validation on save)
	 */
	void setArchiveFilename(@Nullable String archiveFilename);
}
