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
 * Message Audit Log
 * <br/>
 * One read by a message auditor: a search of the customer's messages, or a thread opened.
			The row is written before the messages are read, in the same transaction, so a read that is not logged does not happen; it is not changed afterwards except for the count of messages returned.
			Roles that list the log get read access only, so it cannot be edited or deleted through the UI.
			The archive attributes and interface are here so that archiving the log later is a configuration change; nothing archives it yet.
 * 
 * @depend - - - Action
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class MessageAuditLog extends AbstractPersistentBean implements org.skyve.domain.app.admin.MessageAuditLog, org.skyve.archive.support.ArchiveableBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "MessageAuditLog";

	/** @hidden */
	public static final String auditorUserIdPropertyName = "auditorUserId";

	/** @hidden */
	public static final String auditorNamePropertyName = "auditorName";

	/** @hidden */
	public static final String timestampPropertyName = "timestamp";

	/** @hidden */
	public static final String actionPropertyName = "action";

	/** @hidden */
	public static final String criteriaPropertyName = "criteria";

	/** @hidden */
	public static final String threadIdPropertyName = "threadId";

	/** @hidden */
	public static final String resultCountPropertyName = "resultCount";

	/** @hidden */
	public static final String archiveTimestampPropertyName = "archiveTimestamp";

	/** @hidden */
	public static final String archiveFilenamePropertyName = "archiveFilename";

	/**
	 * Auditor User Id
	 * <br/>
	 * Indexed for one auditor's reads.
	 **/
	private String auditorUserId;

	/**
	 * Auditor
	 * <br/>
	 * The auditor's name as it was when they read the messages.
	 **/
	private String auditorName;

	/**
	 * Timestamp
	 * <br/>
	 * Indexed for the log's list, newest first.
	 **/
	private Timestamp timestamp = (Timestamp) ExpressionEvaluator.evaluate("{TIMESTAMP}", this);

	/**
	 * Action
	 **/
	private Action action;

	/**
	 * Criteria
	 * <br/>
	 * What the auditor asked for: the search criteria or the conversation, with the page.
	 **/
	private String criteria;

	/**
	 * Thread Id
	 * <br/>
	 * The id of the conversation the auditor opened.
	 **/
	private String threadId;

	/**
	 * Messages Returned
	 * <br/>
	 * How many messages the read returned.
	 **/
	private Integer resultCount;

	/**
	 * Archived
	 * <br/>
	 * Set by the archive job when the message audit log entry is exported. Indexed for the job's export (not yet exported) and delete (exported before the retention).
	 **/
	private Timestamp archiveTimestamp;

	/**
	 * Archive File
	 **/
	private String archiveFilename;

	@Override
	@XmlTransient
	public String getBizModule() {
		return MessageAuditLog.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return MessageAuditLog.DOCUMENT_NAME;
	}

	public static MessageAuditLog newInstance() {
		try {
			return AdminDocument.MESSAGE_AUDIT_LOG.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{action} by {auditorName} at {timestamp}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #auditorUserId} accessor.
	 * @return	The value.
	 **/
	public String getAuditorUserId() {
		return auditorUserId;
	}

	/**
	 * {@link #auditorUserId} mutator.
	 * @param auditorUserId	The new value.
	 **/
	@XmlElement
	public void setAuditorUserId(String auditorUserId) {
		preset(auditorUserIdPropertyName, auditorUserId);
		this.auditorUserId = auditorUserId;
	}

	/**
	 * {@link #auditorName} accessor.
	 * @return	The value.
	 **/
	public String getAuditorName() {
		return auditorName;
	}

	/**
	 * {@link #auditorName} mutator.
	 * @param auditorName	The new value.
	 **/
	@XmlElement
	public void setAuditorName(String auditorName) {
		preset(auditorNamePropertyName, auditorName);
		this.auditorName = auditorName;
	}

	/**
	 * {@link #timestamp} accessor.
	 * @return	The value.
	 **/
	public Timestamp getTimestamp() {
		return timestamp;
	}

	/**
	 * {@link #timestamp} mutator.
	 * @param timestamp	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setTimestamp(Timestamp timestamp) {
		preset(timestampPropertyName, timestamp);
		this.timestamp = timestamp;
	}

	/**
	 * {@link #action} accessor.
	 * @return	The value.
	 **/
	public Action getAction() {
		return action;
	}

	/**
	 * {@link #action} mutator.
	 * @param action	The new value.
	 **/
	@XmlElement
	public void setAction(Action action) {
		preset(actionPropertyName, action);
		this.action = action;
	}

	/**
	 * {@link #criteria} accessor.
	 * @return	The value.
	 **/
	public String getCriteria() {
		return criteria;
	}

	/**
	 * {@link #criteria} mutator.
	 * @param criteria	The new value.
	 **/
	@XmlElement
	public void setCriteria(String criteria) {
		preset(criteriaPropertyName, criteria);
		this.criteria = criteria;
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
	 * {@link #resultCount} accessor.
	 * @return	The value.
	 **/
	public Integer getResultCount() {
		return resultCount;
	}

	/**
	 * {@link #resultCount} mutator.
	 * @param resultCount	The new value.
	 **/
	@XmlElement
	public void setResultCount(Integer resultCount) {
		preset(resultCountPropertyName, resultCount);
		this.resultCount = resultCount;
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
