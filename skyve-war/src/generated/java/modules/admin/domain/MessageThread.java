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
 * Message Thread
 * <br/>
 * A cockpit message thread: a direct thread between two users, a private channel, or the discussion about one record.
			No role has privileges on this document; users reach their threads only through the cockpit's servlet, which reads them in the customer's scope by membership, or for a record thread by the user's read access to the record.
			Users and records are referred to by id, not by association, so that no foreign key ties a thread to a user or a record and a record thread outlives its record.
			The unique constraints keep one direct thread per pair of users and one record thread per record; each applies only to the kind whose fields are set, because a constraint with a null field is not checked.
 * 
 * @depend - - - Kind
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class MessageThread extends AbstractPersistentBean implements org.skyve.domain.app.admin.MessageThread {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "MessageThread";

	/** @hidden */
	public static final String kindPropertyName = "kind";

	/** @hidden */
	public static final String titlePropertyName = "title";

	/** @hidden */
	public static final String ownerUserIdPropertyName = "ownerUserId";

	/** @hidden */
	public static final String directKeyPropertyName = "directKey";

	/** @hidden */
	public static final String aboutModuleNamePropertyName = "aboutModuleName";

	/** @hidden */
	public static final String aboutDocumentNamePropertyName = "aboutDocumentName";

	/** @hidden */
	public static final String aboutBizIdPropertyName = "aboutBizId";

	/** @hidden */
	public static final String aboutBizKeyPropertyName = "aboutBizKey";

	/** @hidden */
	public static final String aboutDeletedPropertyName = "aboutDeleted";

	/** @hidden */
	public static final String createdTimePropertyName = "createdTime";

	/** @hidden */
	public static final String lastMessageTimePropertyName = "lastMessageTime";

	/**
	 * Kind
	 **/
	private Kind kind;

	/**
	 * Title
	 * <br/>
	 * The channel's name.
	 **/
	private String title;

	/**
	 * Owner User Id
	 * <br/>
	 * The id of the user who owns the channel.
	 * <br/>
	 * The channel's owner.
	 **/
	private String ownerUserId;

	/**
	 * Direct Key
	 * <br/>
	 * The ids of the two users of a direct conversation, sorted and joined with a colon.
	 * <br/>
	 * The two user ids of a direct thread, sorted and joined with a colon (36 + 1 + 36 characters). Indexed to find an existing direct thread.
	 **/
	private String directKey;

	/**
	 * About Module
	 * <br/>
	 * The module, document and id of the record a record conversation is about.
	 **/
	private String aboutModuleName;

	/**
	 * About Document
	 **/
	private String aboutDocumentName;

	/**
	 * About Record Id
	 * <br/>
	 * The record a record thread is about. Indexed to find a record's thread.
	 **/
	private String aboutBizId;

	/**
	 * About Record
	 * <br/>
	 * The description of the record the conversation is about, as it was when the record was last seen.
	 **/
	private String aboutBizKey;

	/**
	 * Record Deleted
	 * <br/>
	 * Whether the record the conversation is about was found to be deleted.
	 **/
	private Boolean aboutDeleted = Boolean.valueOf(false);

	/**
	 * Created
	 * <br/>
	 * When the conversation was started.
	 * <br/>
	 * When the thread was made. The administrators' channel list shows it.
	 **/
	private Timestamp createdTime = (Timestamp) ExpressionEvaluator.evaluate("{TIMESTAMP}", this);

	/**
	 * Last Message
	 * <br/>
	 * The time of the newest message, or when the conversation was started while it has none.
	 * <br/>
	 * The creation time when the thread is made, then the time of each new message; never null. Indexed for the thread list, which is ordered and paged by it with the bizId breaking ties.
	 **/
	private Timestamp lastMessageTime = (Timestamp) ExpressionEvaluator.evaluate("{TIMESTAMP}", this);

	@Override
	@XmlTransient
	public String getBizModule() {
		return MessageThread.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return MessageThread.DOCUMENT_NAME;
	}

	public static MessageThread newInstance() {
		try {
			return AdminDocument.MESSAGE_THREAD.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
return (getTitle() != null) ? getTitle() : (getKind() + " " + getBizId());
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
	 * {@link #ownerUserId} accessor.
	 * @return	The value.
	 **/
	public String getOwnerUserId() {
		return ownerUserId;
	}

	/**
	 * {@link #ownerUserId} mutator.
	 * @param ownerUserId	The new value.
	 **/
	@XmlElement
	public void setOwnerUserId(String ownerUserId) {
		preset(ownerUserIdPropertyName, ownerUserId);
		this.ownerUserId = ownerUserId;
	}

	/**
	 * {@link #directKey} accessor.
	 * @return	The value.
	 **/
	public String getDirectKey() {
		return directKey;
	}

	/**
	 * {@link #directKey} mutator.
	 * @param directKey	The new value.
	 **/
	@XmlElement
	public void setDirectKey(String directKey) {
		preset(directKeyPropertyName, directKey);
		this.directKey = directKey;
	}

	/**
	 * {@link #aboutModuleName} accessor.
	 * @return	The value.
	 **/
	public String getAboutModuleName() {
		return aboutModuleName;
	}

	/**
	 * {@link #aboutModuleName} mutator.
	 * @param aboutModuleName	The new value.
	 **/
	@XmlElement
	public void setAboutModuleName(String aboutModuleName) {
		preset(aboutModuleNamePropertyName, aboutModuleName);
		this.aboutModuleName = aboutModuleName;
	}

	/**
	 * {@link #aboutDocumentName} accessor.
	 * @return	The value.
	 **/
	public String getAboutDocumentName() {
		return aboutDocumentName;
	}

	/**
	 * {@link #aboutDocumentName} mutator.
	 * @param aboutDocumentName	The new value.
	 **/
	@XmlElement
	public void setAboutDocumentName(String aboutDocumentName) {
		preset(aboutDocumentNamePropertyName, aboutDocumentName);
		this.aboutDocumentName = aboutDocumentName;
	}

	/**
	 * {@link #aboutBizId} accessor.
	 * @return	The value.
	 **/
	public String getAboutBizId() {
		return aboutBizId;
	}

	/**
	 * {@link #aboutBizId} mutator.
	 * @param aboutBizId	The new value.
	 **/
	@XmlElement
	public void setAboutBizId(String aboutBizId) {
		preset(aboutBizIdPropertyName, aboutBizId);
		this.aboutBizId = aboutBizId;
	}

	/**
	 * {@link #aboutBizKey} accessor.
	 * @return	The value.
	 **/
	public String getAboutBizKey() {
		return aboutBizKey;
	}

	/**
	 * {@link #aboutBizKey} mutator.
	 * @param aboutBizKey	The new value.
	 **/
	@XmlElement
	public void setAboutBizKey(String aboutBizKey) {
		preset(aboutBizKeyPropertyName, aboutBizKey);
		this.aboutBizKey = aboutBizKey;
	}

	/**
	 * {@link #aboutDeleted} accessor.
	 * @return	The value.
	 **/
	public Boolean getAboutDeleted() {
		return aboutDeleted;
	}

	/**
	 * {@link #aboutDeleted} mutator.
	 * @param aboutDeleted	The new value.
	 **/
	@XmlElement
	public void setAboutDeleted(Boolean aboutDeleted) {
		preset(aboutDeletedPropertyName, aboutDeleted);
		this.aboutDeleted = aboutDeleted;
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
	 * {@link #lastMessageTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getLastMessageTime() {
		return lastMessageTime;
	}

	/**
	 * {@link #lastMessageTime} mutator.
	 * @param lastMessageTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setLastMessageTime(Timestamp lastMessageTime) {
		preset(lastMessageTimePropertyName, lastMessageTime);
		this.lastMessageTime = lastMessageTime;
	}
}
