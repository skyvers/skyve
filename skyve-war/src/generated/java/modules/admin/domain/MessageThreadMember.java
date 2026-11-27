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

/**
 * Message Thread Member
 * <br/>
 * One user's membership of a cockpit message thread, with their unread tracking and their notification settings for it.
			No role has privileges on this document; users reach it only through the cockpit's servlet.
			The thread and the user are referred to by id. The unique constraint keeps one membership per user and thread, also between concurrent transactions.
			The unread count is changed by single SQL updates (an increment per message, a reset on read), so that no entity save can lose a concurrent increment.
 * 
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class MessageThreadMember extends AbstractPersistentBean implements org.skyve.domain.app.admin.MessageThreadMember {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "MessageThreadMember";

	/** @hidden */
	public static final String threadIdPropertyName = "threadId";

	/** @hidden */
	public static final String userIdPropertyName = "userId";

	/** @hidden */
	public static final String lastReadTimePropertyName = "lastReadTime";

	/** @hidden */
	public static final String unreadCountPropertyName = "unreadCount";

	/** @hidden */
	public static final String mutedPropertyName = "muted";

	/** @hidden */
	public static final String notifyAllPropertyName = "notifyAll";

	/**
	 * Thread Id
	 * <br/>
	 * Not indexed: the index name IDX_threadId is Message.threadId's (the generator does not prefix H2 index names with the table, and H2 refuses a second index of the same name).
	 **/
	private String threadId;

	/**
	 * User Id
	 * <br/>
	 * Indexed for a user's threads and unread count.
	 **/
	private String userId;

	/**
	 * Last Read
	 * <br/>
	 * When the member last read the conversation; messages after it are unread.
	 **/
	private Timestamp lastReadTime;

	/**
	 * Unread
	 * <br/>
	 * How many messages the member has not read.
	 **/
	private Integer unreadCount = Integer.valueOf(0);

	/**
	 * Muted
	 * <br/>
	 * A muted conversation notifies the member of nothing.
	 **/
	private Boolean muted = Boolean.valueOf(false);

	/**
	 * Notify Of Every Message
	 * <br/>
	 * Notify the member of every message, not only of mentions.
	 **/
	private Boolean notifyAll = Boolean.valueOf(false);

	@Override
	@XmlTransient
	public String getBizModule() {
		return MessageThreadMember.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return MessageThreadMember.DOCUMENT_NAME;
	}

	public static MessageThreadMember newInstance() {
		try {
			return AdminDocument.MESSAGE_THREAD_MEMBER.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{threadId} {userId}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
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
	 * {@link #userId} accessor.
	 * @return	The value.
	 **/
	public String getUserId() {
		return userId;
	}

	/**
	 * {@link #userId} mutator.
	 * @param userId	The new value.
	 **/
	@XmlElement
	public void setUserId(String userId) {
		preset(userIdPropertyName, userId);
		this.userId = userId;
	}

	/**
	 * {@link #lastReadTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getLastReadTime() {
		return lastReadTime;
	}

	/**
	 * {@link #lastReadTime} mutator.
	 * @param lastReadTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setLastReadTime(Timestamp lastReadTime) {
		preset(lastReadTimePropertyName, lastReadTime);
		this.lastReadTime = lastReadTime;
	}

	/**
	 * {@link #unreadCount} accessor.
	 * @return	The value.
	 **/
	public Integer getUnreadCount() {
		return unreadCount;
	}

	/**
	 * {@link #unreadCount} mutator.
	 * @param unreadCount	The new value.
	 **/
	@XmlElement
	public void setUnreadCount(Integer unreadCount) {
		preset(unreadCountPropertyName, unreadCount);
		this.unreadCount = unreadCount;
	}

	/**
	 * {@link #muted} accessor.
	 * @return	The value.
	 **/
	public Boolean getMuted() {
		return muted;
	}

	/**
	 * {@link #muted} mutator.
	 * @param muted	The new value.
	 **/
	@XmlElement
	public void setMuted(Boolean muted) {
		preset(mutedPropertyName, muted);
		this.muted = muted;
	}

	/**
	 * {@link #notifyAll} accessor.
	 * @return	The value.
	 **/
	public Boolean getNotifyAll() {
		return notifyAll;
	}

	/**
	 * {@link #notifyAll} mutator.
	 * @param notifyAll	The new value.
	 **/
	@XmlElement
	public void setNotifyAll(Boolean notifyAll) {
		preset(notifyAllPropertyName, notifyAll);
		this.notifyAll = notifyAll;
	}
}
