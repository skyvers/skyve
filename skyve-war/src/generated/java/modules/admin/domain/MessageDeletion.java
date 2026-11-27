package modules.admin.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlSchemaType;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.domain.types.jaxb.TimestampMapper;
import org.skyve.util.ExpressionEvaluator;

/**
 * Message Deletion
 * <br/>
 * The deletion of a cockpit message after its edit window: the message is kept, in the database or in the archive, and this row hides its text from the thread's members.
			Message auditors still read the text, with who deleted it and when.
			No role has privileges on this document. Deletions are kept in the database for ever and never archived, so that every read of a thread can apply them to the database and the archive alike.
 * 
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class MessageDeletion extends AbstractPersistentBean implements org.skyve.domain.app.admin.MessageDeletion {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "MessageDeletion";

	/** @hidden */
	public static final String messageIdPropertyName = "messageId";

	/** @hidden */
	public static final String threadIdPropertyName = "threadId";

	/** @hidden */
	public static final String deletedByUserIdPropertyName = "deletedByUserId";

	/** @hidden */
	public static final String deletedByNamePropertyName = "deletedByName";

	/** @hidden */
	public static final String deletedTimePropertyName = "deletedTime";

	/**
	 * Message Id
	 * <br/>
	 * Indexed for the deletions of a page of messages.
	 **/
	private String messageId;

	/**
	 * Thread Id
	 **/
	private String threadId;

	/**
	 * Deleted By User Id
	 **/
	private String deletedByUserId;

	/**
	 * Deleted By
	 * <br/>
	 * The name of the user who deleted the message, as it was when they deleted it.
	 **/
	private String deletedByName;

	/**
	 * Deleted
	 **/
	private Timestamp deletedTime = (Timestamp) ExpressionEvaluator.evaluate("{TIMESTAMP}", this);

	@Override
	@XmlTransient
	public String getBizModule() {
		return MessageDeletion.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return MessageDeletion.DOCUMENT_NAME;
	}

	public static MessageDeletion newInstance() {
		try {
			return AdminDocument.MESSAGE_DELETION.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
		}
		catch (RuntimeException e) {
			throw e;
		}
		catch (Exception e) {
			throw new DomainException(e);
		}
	}

	@Override
	@XmlTransient
	public String getBizKey() {
		try {
			return org.skyve.util.Binder.formatMessage("{deletedByName} at {deletedTime}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #messageId} accessor.
	 * @return	The value.
	 **/
	public String getMessageId() {
		return messageId;
	}

	/**
	 * {@link #messageId} mutator.
	 * @param messageId	The new value.
	 **/
	@XmlElement
	public void setMessageId(String messageId) {
		preset(messageIdPropertyName, messageId);
		this.messageId = messageId;
	}

	/**
	 * {@link #threadId} accessor.
	 * @return	The value.
	 **/
	public String getThreadId() {
		return threadId;
	}

	/**
	 * {@link #threadId} mutator.
	 * @param threadId	The new value.
	 **/
	@XmlElement
	public void setThreadId(String threadId) {
		preset(threadIdPropertyName, threadId);
		this.threadId = threadId;
	}

	/**
	 * {@link #deletedByUserId} accessor.
	 * @return	The value.
	 **/
	public String getDeletedByUserId() {
		return deletedByUserId;
	}

	/**
	 * {@link #deletedByUserId} mutator.
	 * @param deletedByUserId	The new value.
	 **/
	@XmlElement
	public void setDeletedByUserId(String deletedByUserId) {
		preset(deletedByUserIdPropertyName, deletedByUserId);
		this.deletedByUserId = deletedByUserId;
	}

	/**
	 * {@link #deletedByName} accessor.
	 * @return	The value.
	 **/
	public String getDeletedByName() {
		return deletedByName;
	}

	/**
	 * {@link #deletedByName} mutator.
	 * @param deletedByName	The new value.
	 **/
	@XmlElement
	public void setDeletedByName(String deletedByName) {
		preset(deletedByNamePropertyName, deletedByName);
		this.deletedByName = deletedByName;
	}

	/**
	 * {@link #deletedTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getDeletedTime() {
		return deletedTime;
	}

	/**
	 * {@link #deletedTime} mutator.
	 * @param deletedTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setDeletedTime(Timestamp deletedTime) {
		preset(deletedTimePropertyName, deletedTime);
		this.deletedTime = deletedTime;
	}
}
