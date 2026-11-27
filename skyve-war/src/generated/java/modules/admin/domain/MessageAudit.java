package modules.admin.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlSchemaType;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;
import modules.admin.UserProxy.UserProxyExtension;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.domain.AbstractTransientBean;
import org.skyve.impl.domain.types.jaxb.DateTimeMapper;
import org.skyve.impl.domain.types.jaxb.TimestampMapper;

/**
 * Message Audit
 * <br/>
 * This transient document holds a message auditor's search criteria, and describes the rows of the auditor's result grids: the messages a search found, and the messages of a thread opened.
			The criteria are the author, a member of the threads, a thread id, a range of creation times and text the message contains; a row is one message with its thread and, when it was deleted after its edit window, who deleted it and when.
			Every search and every thread opened is logged in admin.MessageAuditLog before any message is returned.
 * 
 * @navhas n author 0..1 UserProxy
 * @navhas n member 0..1 UserProxy
 * @stereotype "transient"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class MessageAudit extends AbstractTransientBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "MessageAudit";

	/** @hidden */
	public static final String authorPropertyName = "author";

	/** @hidden */
	public static final String memberPropertyName = "member";

	/** @hidden */
	public static final String threadIdPropertyName = "threadId";

	/** @hidden */
	public static final String createdFromPropertyName = "createdFrom";

	/** @hidden */
	public static final String createdToPropertyName = "createdTo";

	/** @hidden */
	public static final String containingPropertyName = "containing";

	/** @hidden */
	public static final String threadNamePropertyName = "threadName";

	/** @hidden */
	public static final String authorNamePropertyName = "authorName";

	/** @hidden */
	public static final String textPropertyName = "text";

	/** @hidden */
	public static final String createdTimePropertyName = "createdTime";

	/** @hidden */
	public static final String editedTimePropertyName = "editedTime";

	/** @hidden */
	public static final String deletedPropertyName = "deleted";

	/** @hidden */
	public static final String deletedByNamePropertyName = "deletedByName";

	/** @hidden */
	public static final String deletedTimePropertyName = "deletedTime";

	/** @hidden */
	public static final String archivedPropertyName = "archived";

	/**
	 * Author
	 * <br/>
	 * Only messages written by this user.
	 * <br/>
	 * Criteria: messages written by this user. The picker lists the customer's whole user list, as an auditor needs former and inactive users.
	 **/
	private UserProxyExtension author = null;

	/**
	 * Member
	 * <br/>
	 * Only messages in the conversations this user is a member of.
	 * <br/>
	 * Criteria: messages in the threads this user is a member of.
	 **/
	private UserProxyExtension member = null;

	/**
	 * Thread Id
	 * <br/>
	 * Only messages in the conversation with this id.
	 * <br/>
	 * Criteria: messages in this thread. In a result row, the thread of the message, which opening the row shows.
	 **/
	private String threadId;

	/**
	 * Posted From
	 * <br/>
	 * Criteria: messages created at or after this time.
	 **/
	private DateTime createdFrom;

	/**
	 * Posted To
	 * <br/>
	 * Criteria: messages created at or before this time.
	 **/
	private DateTime createdTo;

	/**
	 * Containing
	 * <br/>
	 * Only messages whose text contains this text.
	 * <br/>
	 * Criteria: messages whose text contains this text.
	 **/
	private String containing;

	/**
	 * Conversation
	 * <br/>
	 * Result: the thread's name - a channel's title, the two people of a direct thread, or a record thread's record.
	 **/
	private String threadName;

	/**
	 * Author
	 * <br/>
	 * Result: the author's name.
	 **/
	private String authorName;

	/**
	 * Text
	 * <br/>
	 * Result: the message's text, also when it was deleted after its edit window.
	 **/
	private String text;

	/**
	 * Posted
	 * <br/>
	 * Result: when the message was posted.
	 **/
	private Timestamp createdTime;

	/**
	 * Edited
	 * <br/>
	 * Result: when the message was last edited.
	 **/
	private Timestamp editedTime;

	/**
	 * Deleted
	 * <br/>
	 * Result: whether the message was deleted after its edit window.
	 **/
	private Boolean deleted;

	/**
	 * Deleted By
	 * <br/>
	 * Result: who deleted the message.
	 **/
	private String deletedByName;

	/**
	 * Deleted At
	 * <br/>
	 * Result: when the message was deleted.
	 **/
	private Timestamp deletedTime;

	/**
	 * Archived
	 * <br/>
	 * Result: whether the message was read from the archive rather than the database.
	 **/
	private Boolean archived;

	@Override
	@XmlTransient
	public String getBizModule() {
		return MessageAudit.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return MessageAudit.DOCUMENT_NAME;
	}

	public static MessageAudit newInstance() {
		try {
			return AdminDocument.MESSAGE_AUDIT.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("Message Audit", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #author} accessor.
	 * @return	The value.
	 **/
	public UserProxyExtension getAuthor() {
		return author;
	}

	/**
	 * {@link #author} mutator.
	 * @param author	The new value.
	 **/
	@XmlElement
	public void setAuthor(UserProxyExtension author) {
		if (this.author != author) {
			preset(authorPropertyName, author);
			this.author = author;
		}
	}

	/**
	 * {@link #member} accessor.
	 * @return	The value.
	 **/
	public UserProxyExtension getMember() {
		return member;
	}

	/**
	 * {@link #member} mutator.
	 * @param member	The new value.
	 **/
	@XmlElement
	public void setMember(UserProxyExtension member) {
		if (this.member != member) {
			preset(memberPropertyName, member);
			this.member = member;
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
	 * {@link #createdFrom} accessor.
	 * @return	The value.
	 **/
	public DateTime getCreatedFrom() {
		return createdFrom;
	}

	/**
	 * {@link #createdFrom} mutator.
	 * @param createdFrom	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(DateTimeMapper.class)
	public void setCreatedFrom(DateTime createdFrom) {
		preset(createdFromPropertyName, createdFrom);
		this.createdFrom = createdFrom;
	}

	/**
	 * {@link #createdTo} accessor.
	 * @return	The value.
	 **/
	public DateTime getCreatedTo() {
		return createdTo;
	}

	/**
	 * {@link #createdTo} mutator.
	 * @param createdTo	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(DateTimeMapper.class)
	public void setCreatedTo(DateTime createdTo) {
		preset(createdToPropertyName, createdTo);
		this.createdTo = createdTo;
	}

	/**
	 * {@link #containing} accessor.
	 * @return	The value.
	 **/
	public String getContaining() {
		return containing;
	}

	/**
	 * {@link #containing} mutator.
	 * @param containing	The new value.
	 **/
	@XmlElement
	public void setContaining(String containing) {
		preset(containingPropertyName, containing);
		this.containing = containing;
	}

	/**
	 * {@link #threadName} accessor.
	 * @return	The value.
	 **/
	public String getThreadName() {
		return threadName;
	}

	/**
	 * {@link #threadName} mutator.
	 * @param threadName	The new value.
	 **/
	@XmlElement
	public void setThreadName(String threadName) {
		preset(threadNamePropertyName, threadName);
		this.threadName = threadName;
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
	 * {@link #deleted} accessor.
	 * @return	The value.
	 **/
	public Boolean getDeleted() {
		return deleted;
	}

	/**
	 * {@link #deleted} mutator.
	 * @param deleted	The new value.
	 **/
	@XmlElement
	public void setDeleted(Boolean deleted) {
		preset(deletedPropertyName, deleted);
		this.deleted = deleted;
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

	/**
	 * {@link #archived} accessor.
	 * @return	The value.
	 **/
	public Boolean getArchived() {
		return archived;
	}

	/**
	 * {@link #archived} mutator.
	 * @param archived	The new value.
	 **/
	@XmlElement
	public void setArchived(Boolean archived) {
		preset(archivedPropertyName, archived);
		this.archived = archived;
	}
}
