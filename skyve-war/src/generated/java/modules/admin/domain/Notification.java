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
 * Notification
 * <br/>
 * One item in a user's cockpit Activity tab: a mention, a message, an inbox item, a reminder that fell due or a system notice.
			No role has privileges on this document; users reach their own notifications only through the cockpit's servlet, which reads them by user id.
			Links (to a record, or to a message thread) are stored as strings, not foreign keys, because a notification is written in a transaction of its own that cannot see the caller's uncommitted rows, and it outlives the record it points at.
			Notifications are purged, not archived: a read one cockpit.notificationRetentionDays (default 30) after it was read, and an unread one cockpit.unreadNotificationRetentionDays (default 365) after it was created.
 * 
 * @depend - - - Kind
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class Notification extends AbstractPersistentBean implements org.skyve.domain.app.admin.Notification {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "Notification";

	/** @hidden */
	public static final String recipientUserIdPropertyName = "recipientUserId";

	/** @hidden */
	public static final String kindPropertyName = "kind";

	/** @hidden */
	public static final String titlePropertyName = "title";

	/** @hidden */
	public static final String textPropertyName = "text";

	/** @hidden */
	public static final String linkModuleNamePropertyName = "linkModuleName";

	/** @hidden */
	public static final String linkDocumentNamePropertyName = "linkDocumentName";

	/** @hidden */
	public static final String linkBizIdPropertyName = "linkBizId";

	/** @hidden */
	public static final String linkThreadIdPropertyName = "linkThreadId";

	/** @hidden */
	public static final String linkMessageIdPropertyName = "linkMessageId";

	/** @hidden */
	public static final String fromUserIdPropertyName = "fromUserId";

	/** @hidden */
	public static final String fromNamePropertyName = "fromName";

	/** @hidden */
	public static final String createdTimePropertyName = "createdTime";

	/** @hidden */
	public static final String readTimePropertyName = "readTime";

	/** @hidden */
	public static final String digestedTimePropertyName = "digestedTime";

	/**
	 * User Id
	 * <br/>
	 * The id of the user the notification is for. Indexed for a user's unread count and pages.
	 **/
	private String recipientUserId;

	/**
	 * Kind
	 **/
	private Kind kind;

	/**
	 * Title
	 **/
	private String title;

	/**
	 * Text
	 **/
	private String text;

	/**
	 * Link Module
	 * <br/>
	 * The module, document and id of the record the notification links to, if it links to one.
	 **/
	private String linkModuleName;

	/**
	 * Link Document
	 **/
	private String linkDocumentName;

	/**
	 * Link Record Id
	 **/
	private String linkBizId;

	/**
	 * Link Thread Id
	 * <br/>
	 * The id of the message thread the notification links to, if it links to one.
	 **/
	private String linkThreadId;

	/**
	 * Link Message Id
	 * <br/>
	 * The id of the message the notification is about, if it is about one.
	 * <br/>
	 * The message a message or mention notification is about. Indexed so that an edit of the message refreshes its notifications' text and a delete removes them.
	 **/
	private String linkMessageId;

	/**
	 * From User Id
	 * <br/>
	 * The id of the user who caused the notification, if a user did.
	 **/
	private String fromUserId;

	/**
	 * From
	 * <br/>
	 * The name of who or what caused the notification, as it was when the notification was created.
	 **/
	private String fromName;

	/**
	 * Created
	 * <br/>
	 * When the notification was created. Indexed for the purge of unread notifications created before a date.
	 **/
	private Timestamp createdTime = (Timestamp) ExpressionEvaluator.evaluate("{TIMESTAMP}", this);

	/**
	 * Read
	 * <br/>
	 * When the user read the notification; null while it is unread. Indexed for the purge of read notifications, which deletes those read before a date.
	 **/
	private Timestamp readTime;

	/**
	 * Digest Sent
	 * <br/>
	 * When an email digest of unread messages included the notification.
	 * <br/>
	 * When an email digest of unread messages included the notification; null until one does, so that no later digest includes it again.
	 **/
	private Timestamp digestedTime;

	@Override
	@XmlTransient
	public String getBizModule() {
		return Notification.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return Notification.DOCUMENT_NAME;
	}

	public static Notification newInstance() {
		try {
			return AdminDocument.NOTIFICATION.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{title}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #recipientUserId} accessor.
	 * @return	The value.
	 **/
	public String getRecipientUserId() {
		return recipientUserId;
	}

	/**
	 * {@link #recipientUserId} mutator.
	 * @param recipientUserId	The new value.
	 **/
	@XmlElement
	public void setRecipientUserId(String recipientUserId) {
		preset(recipientUserIdPropertyName, recipientUserId);
		this.recipientUserId = recipientUserId;
	}

	/**
	 * {@link #kind} accessor.
	 * @return	The value.
	 **/
	public Kind getKind() {
		return kind;
	}

	/**
	 * {@link #kind} mutator.
	 * @param kind	The new value.
	 **/
	@XmlElement
	public void setKind(Kind kind) {
		preset(kindPropertyName, kind);
		this.kind = kind;
	}

	/**
	 * {@link #title} accessor.
	 * @return	The value.
	 **/
	public String getTitle() {
		return title;
	}

	/**
	 * {@link #title} mutator.
	 * @param title	The new value.
	 **/
	@XmlElement
	public void setTitle(String title) {
		preset(titlePropertyName, title);
		this.title = title;
	}

	/**
	 * {@link #text} accessor.
	 * @return	The value.
	 **/
	public String getText() {
		return text;
	}

	/**
	 * {@link #text} mutator.
	 * @param text	The new value.
	 **/
	@XmlElement
	public void setText(String text) {
		preset(textPropertyName, text);
		this.text = text;
	}

	/**
	 * {@link #linkModuleName} accessor.
	 * @return	The value.
	 **/
	public String getLinkModuleName() {
		return linkModuleName;
	}

	/**
	 * {@link #linkModuleName} mutator.
	 * @param linkModuleName	The new value.
	 **/
	@XmlElement
	public void setLinkModuleName(String linkModuleName) {
		preset(linkModuleNamePropertyName, linkModuleName);
		this.linkModuleName = linkModuleName;
	}

	/**
	 * {@link #linkDocumentName} accessor.
	 * @return	The value.
	 **/
	public String getLinkDocumentName() {
		return linkDocumentName;
	}

	/**
	 * {@link #linkDocumentName} mutator.
	 * @param linkDocumentName	The new value.
	 **/
	@XmlElement
	public void setLinkDocumentName(String linkDocumentName) {
		preset(linkDocumentNamePropertyName, linkDocumentName);
		this.linkDocumentName = linkDocumentName;
	}

	/**
	 * {@link #linkBizId} accessor.
	 * @return	The value.
	 **/
	public String getLinkBizId() {
		return linkBizId;
	}

	/**
	 * {@link #linkBizId} mutator.
	 * @param linkBizId	The new value.
	 **/
	@XmlElement
	public void setLinkBizId(String linkBizId) {
		preset(linkBizIdPropertyName, linkBizId);
		this.linkBizId = linkBizId;
	}

	/**
	 * {@link #linkThreadId} accessor.
	 * @return	The value.
	 **/
	public String getLinkThreadId() {
		return linkThreadId;
	}

	/**
	 * {@link #linkThreadId} mutator.
	 * @param linkThreadId	The new value.
	 **/
	@XmlElement
	public void setLinkThreadId(String linkThreadId) {
		preset(linkThreadIdPropertyName, linkThreadId);
		this.linkThreadId = linkThreadId;
	}

	/**
	 * {@link #linkMessageId} accessor.
	 * @return	The value.
	 **/
	public String getLinkMessageId() {
		return linkMessageId;
	}

	/**
	 * {@link #linkMessageId} mutator.
	 * @param linkMessageId	The new value.
	 **/
	@XmlElement
	public void setLinkMessageId(String linkMessageId) {
		preset(linkMessageIdPropertyName, linkMessageId);
		this.linkMessageId = linkMessageId;
	}

	/**
	 * {@link #fromUserId} accessor.
	 * @return	The value.
	 **/
	public String getFromUserId() {
		return fromUserId;
	}

	/**
	 * {@link #fromUserId} mutator.
	 * @param fromUserId	The new value.
	 **/
	@XmlElement
	public void setFromUserId(String fromUserId) {
		preset(fromUserIdPropertyName, fromUserId);
		this.fromUserId = fromUserId;
	}

	/**
	 * {@link #fromName} accessor.
	 * @return	The value.
	 **/
	public String getFromName() {
		return fromName;
	}

	/**
	 * {@link #fromName} mutator.
	 * @param fromName	The new value.
	 **/
	@XmlElement
	public void setFromName(String fromName) {
		preset(fromNamePropertyName, fromName);
		this.fromName = fromName;
	}

	/**
	 * {@link #createdTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getCreatedTime() {
		return createdTime;
	}

	/**
	 * {@link #createdTime} mutator.
	 * @param createdTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setCreatedTime(Timestamp createdTime) {
		preset(createdTimePropertyName, createdTime);
		this.createdTime = createdTime;
	}

	/**
	 * {@link #readTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getReadTime() {
		return readTime;
	}

	/**
	 * {@link #readTime} mutator.
	 * @param readTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setReadTime(Timestamp readTime) {
		preset(readTimePropertyName, readTime);
		this.readTime = readTime;
	}

	/**
	 * {@link #digestedTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getDigestedTime() {
		return digestedTime;
	}

	/**
	 * {@link #digestedTime} mutator.
	 * @param digestedTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setDigestedTime(Timestamp digestedTime) {
		preset(digestedTimePropertyName, digestedTime);
		this.digestedTime = digestedTime;
	}
}
