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
 * Message
 * <br/>
 * One cockpit message in a thread, as typed (plain text with a small markdown subset, at most 8,000 characters, checked by the messaging service).
			No role has privileges on this document; members reach messages only through the cockpit's servlet, and message auditors through the audit views.
			The thread, the author, the mentions and the linked record are referred to by id, so that the archive job can export and hard-delete a message with no foreign key in the way and an archived message is one flat line.
			A message is exported to the archive (when admin.Message is configured in archive.documents) once its edit window has passed; until then it can be edited or deleted by its author.
 * 
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class Message extends AbstractPersistentBean implements org.skyve.domain.app.admin.Message, org.skyve.archive.support.ArchiveableBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "Message";

	/** @hidden */
	public static final String threadIdPropertyName = "threadId";

	/** @hidden */
	public static final String authorUserIdPropertyName = "authorUserId";

	/** @hidden */
	public static final String authorNamePropertyName = "authorName";

	/** @hidden */
	public static final String textPropertyName = "text";

	/** @hidden */
	public static final String mentionedUserIdsPropertyName = "mentionedUserIds";

	/** @hidden */
	public static final String aboutModuleNamePropertyName = "aboutModuleName";

	/** @hidden */
	public static final String aboutDocumentNamePropertyName = "aboutDocumentName";

	/** @hidden */
	public static final String aboutBizIdPropertyName = "aboutBizId";

	/** @hidden */
	public static final String aboutBizKeyPropertyName = "aboutBizKey";

	/** @hidden */
	public static final String createdTimePropertyName = "createdTime";

	/** @hidden */
	public static final String editedTimePropertyName = "editedTime";

	/** @hidden */
	public static final String archiveTimestampPropertyName = "archiveTimestamp";

	/** @hidden */
	public static final String archiveFilenamePropertyName = "archiveFilename";

	/**
	 * Thread Id
	 * <br/>
	 * Indexed for a thread's messages.
	 **/
	private String threadId;

	/**
	 * Author User Id
	 * <br/>
	 * Indexed for an auditor's search by author.
	 **/
	private String authorUserId;

	/**
	 * Author
	 * <br/>
	 * The author's name as it was when the message was posted.
	 **/
	private String authorName;

	/**
	 * Text
	 * <br/>
	 * A memo rather than a text of 8000, because some databases cap a varchar below that. The messaging service limits it to 8,000 characters.
	 **/
	private String text;

	/**
	 * Mentioned User Ids
	 * <br/>
	 * The ids of the users the message mentions, separated by commas.
	 * <br/>
	 * Comma-separated user ids, at most 20 (20 x 36 + 19 = 739 characters).
	 **/
	private String mentionedUserIds;

	/**
	 * Linked Module
	 * <br/>
	 * The module, document and id of the record the message links to, if it links to one.
	 **/
	private String aboutModuleName;

	/**
	 * Linked Document
	 **/
	private String aboutDocumentName;

	/**
	 * Linked Record Id
	 **/
	private String aboutBizId;

	/**
	 * Linked Record
	 * <br/>
	 * The description of the record the message links to, as it was when the message was posted.
	 **/
	private String aboutBizKey;

	/**
	 * Posted
	 * <br/>
	 * Set by the server when the message is posted. The export rule and a thread's pages use it. Not indexed: the index name IDX_createdTime is Notification.createdTime's (the generator does not prefix H2 index names with the table, and H2 refuses a second index of the same name).
	 **/
	private Timestamp createdTime = (Timestamp) ExpressionEvaluator.evaluate("{TIMESTAMP}", this);

	/**
	 * Edited
	 **/
	private Timestamp editedTime;

	/**
	 * Archived
	 **/
	private Timestamp archiveTimestamp;

	/**
	 * Archive File
	 **/
	private String archiveFilename;

	@Override
	@XmlTransient
	public String getBizModule() {
		return Message.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return Message.DOCUMENT_NAME;
	}

	public static Message newInstance() {
		try {
			return AdminDocument.MESSAGE.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{authorName} at {createdTime}", this);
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
	 * {@link #authorUserId} accessor.
	 * @return	The value.
	 **/
	public String getAuthorUserId() {
		return authorUserId;
	}

	/**
	 * {@link #authorUserId} mutator.
	 * @param authorUserId	The new value.
	 **/
	@XmlElement
	public void setAuthorUserId(String authorUserId) {
		preset(authorUserIdPropertyName, authorUserId);
		this.authorUserId = authorUserId;
	}

	/**
	 * {@link #authorName} accessor.
	 * @return	The value.
	 **/
	public String getAuthorName() {
		return authorName;
	}

	/**
	 * {@link #authorName} mutator.
	 * @param authorName	The new value.
	 **/
	@XmlElement
	public void setAuthorName(String authorName) {
		preset(authorNamePropertyName, authorName);
		this.authorName = authorName;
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
	 * {@link #mentionedUserIds} accessor.
	 * @return	The value.
	 **/
	public String getMentionedUserIds() {
		return mentionedUserIds;
	}

	/**
	 * {@link #mentionedUserIds} mutator.
	 * @param mentionedUserIds	The new value.
	 **/
	@XmlElement
	public void setMentionedUserIds(String mentionedUserIds) {
		preset(mentionedUserIdsPropertyName, mentionedUserIds);
		this.mentionedUserIds = mentionedUserIds;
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
	 * {@link #editedTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getEditedTime() {
		return editedTime;
	}

	/**
	 * {@link #editedTime} mutator.
	 * @param editedTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setEditedTime(Timestamp editedTime) {
		preset(editedTimePropertyName, editedTime);
		this.editedTime = editedTime;
	}

	/**
	 * {@link #archiveTimestamp} accessor.
	 * @return	The value.
	 **/
	public Timestamp getArchiveTimestamp() {
		return archiveTimestamp;
	}

	/**
	 * {@link #archiveTimestamp} mutator.
	 * @param archiveTimestamp	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setArchiveTimestamp(Timestamp archiveTimestamp) {
		preset(archiveTimestampPropertyName, archiveTimestamp);
		this.archiveTimestamp = archiveTimestamp;
	}

	/**
	 * {@link #archiveFilename} accessor.
	 * @return	The value.
	 **/
	public String getArchiveFilename() {
		return archiveFilename;
	}

	/**
	 * {@link #archiveFilename} mutator.
	 * @param archiveFilename	The new value.
	 **/
	@XmlElement
	public void setArchiveFilename(String archiveFilename) {
		preset(archiveFilenamePropertyName, archiveFilename);
		this.archiveFilename = archiveFilename;
	}
}
