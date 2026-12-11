package modules.admin.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlEnum;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlSchemaType;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Enumeration;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.domain.types.jaxb.TimestampMapper;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.util.Util;

/**
 * Audit
 * <br/>
 * Records audit trail information for data changes, capturing insert, update, and delete operations with timestamps, user details, and change details for compliance and tracking purposes.
 * 
 * @depend - - - Operation
 * @navhas n comparisonVersion 0..1 Audit
 * @navhas n sourceVersion 1 Audit
 * @navhas n me 0..1 Audit
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class Audit extends AbstractPersistentBean implements org.skyve.archive.support.ArchiveableBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "Audit";

	/** @hidden */
	public static final String auditModuleNamePropertyName = "auditModuleName";

	/** @hidden */
	public static final String auditDocumentNamePropertyName = "auditDocumentName";

	/** @hidden */
	public static final String auditBizIdPropertyName = "auditBizId";

	/** @hidden */
	public static final String auditBizKeyPropertyName = "auditBizKey";

	/** @hidden */
	public static final String operationPropertyName = "operation";

	/** @hidden */
	public static final String timestampPropertyName = "timestamp";

	/** @hidden */
	public static final String millisPropertyName = "millis";

	/** @hidden */
	public static final String userNamePropertyName = "userName";

	/** @hidden */
	public static final String actedByPropertyName = "actedBy";

	/** @hidden */
	public static final String actionNamePropertyName = "actionName";

	/** @hidden */
	public static final String conversationIdPropertyName = "conversationId";

	/** @hidden */
	public static final String taskRunPropertyName = "taskRun";

	/** @hidden */
	public static final String auditDetailPropertyName = "auditDetail";

	/** @hidden */
	public static final String sourceVersionPropertyName = "sourceVersion";

	/** @hidden */
	public static final String comparisonVersionPropertyName = "comparisonVersion";

	/** @hidden */
	public static final String mePropertyName = "me";

	/** @hidden */
	public static final String archiveTimestampPropertyName = "archiveTimestamp";

	/** @hidden */
	public static final String archiveFilenamePropertyName = "archiveFilename";

	/**
	 * Operation
	 **/
	@XmlEnum
	@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
	public enum Operation implements Enumeration {
		insert("I", "Insert"),
		update("U", "Update"),
		delete("D", "Delete");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Operation::toDomainValue).collect(Collectors.toUnmodifiableList());

		private Operation(String code, String description) {
			this.code = code;
			this.description = description;
			this.domainValue = new DomainValue(code, description);
		}

		@Override
		public String toCode() {
			return code;
		}

		@Override
		public String toLocalisedDescription() {
			return Util.nullSafeI18n(description);
		}

		@Override
		public DomainValue toDomainValue() {
			return domainValue;
		}

		public static Operation fromCode(String code) {
			Operation result = null;

			for (Operation value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static Operation fromLocalisedDescription(String description) {
			Operation result = null;

			for (Operation value : values()) {
				if (value.toLocalisedDescription().equals(description)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static List<DomainValue> toDomainValues() {
			return domainValues;
		}
	}

	/**
	 * Module
	 **/
	private String auditModuleName;

	/**
	 * Document
	 **/
	private String auditDocumentName;

	/**
	 * BizId
	 **/
	private String auditBizId;

	/**
	 * Description
	 **/
	private String auditBizKey;

	/**
	 * Operation
	 **/
	private Operation operation;

	/**
	 * Timestamp
	 **/
	private Timestamp timestamp;

	/**
	 * Millis
	 **/
	private Long millis;

	/**
	 * User
	 **/
	private String userName;

	/**
	 * Acted By
	 * <br/>
	 * Who acted for the user whose permissions were used (userName), such as an agent's token; null when the user acted.
	 **/
	private String actedBy;

	/**
	 * Action
	 * <br/>
	 * The action that made the change, when it is known: an agent's action class name, Save or Delete; null for a change made in the browser.
	 **/
	private String actionName;

	/**
	 * Conversation
	 * <br/>
	 * The key of the agent conversation that made the change; null when there was none.
	 **/
	private String conversationId;

	/**
	 * Task Run
	 * <br/>
	 * The agent task run that made the change: the run's id, then the key of its outermost task; null when no task run made it.
	 **/
	private String taskRun;

	/**
	 * Audit
	 **/
	private String auditDetail;

	/**
	 * Source Version To Compare
	 **/
	private Audit sourceVersion = null;

	/**
	 * Other Version To Compare
	 **/
	private Audit comparisonVersion = null;

	/**
	 * Me
	 **/
	private Audit me = null;

	/**
	 * Archive Timestamp
	 * <br/>
	 * Set by the archive job when the audit is exported. Indexed for the job's export (not yet exported) and delete (exported before the retention).
	 **/
	private Timestamp archiveTimestamp;

	/**
	 * Archive File
	 **/
	private String archiveFilename;

	@Override
	@XmlTransient
	public String getBizModule() {
		return Audit.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return Audit.DOCUMENT_NAME;
	}

	public static Audit newInstance() {
		try {
			return AdminDocument.AUDIT.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{operation} by {userName} at {timestamp}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #auditModuleName} accessor.
	 * @return	The value.
	 **/
	public String getAuditModuleName() {
		return auditModuleName;
	}

	/**
	 * {@link #auditModuleName} mutator.
	 * @param auditModuleName	The new value.
	 **/
	@XmlElement
	public void setAuditModuleName(String auditModuleName) {
		preset(auditModuleNamePropertyName, auditModuleName);
		this.auditModuleName = auditModuleName;
	}

	/**
	 * {@link #auditDocumentName} accessor.
	 * @return	The value.
	 **/
	public String getAuditDocumentName() {
		return auditDocumentName;
	}

	/**
	 * {@link #auditDocumentName} mutator.
	 * @param auditDocumentName	The new value.
	 **/
	@XmlElement
	public void setAuditDocumentName(String auditDocumentName) {
		preset(auditDocumentNamePropertyName, auditDocumentName);
		this.auditDocumentName = auditDocumentName;
	}

	/**
	 * {@link #auditBizId} accessor.
	 * @return	The value.
	 **/
	public String getAuditBizId() {
		return auditBizId;
	}

	/**
	 * {@link #auditBizId} mutator.
	 * @param auditBizId	The new value.
	 **/
	@XmlElement
	public void setAuditBizId(String auditBizId) {
		preset(auditBizIdPropertyName, auditBizId);
		this.auditBizId = auditBizId;
	}

	/**
	 * {@link #auditBizKey} accessor.
	 * @return	The value.
	 **/
	public String getAuditBizKey() {
		return auditBizKey;
	}

	/**
	 * {@link #auditBizKey} mutator.
	 * @param auditBizKey	The new value.
	 **/
	@XmlElement
	public void setAuditBizKey(String auditBizKey) {
		preset(auditBizKeyPropertyName, auditBizKey);
		this.auditBizKey = auditBizKey;
	}

	/**
	 * {@link #operation} accessor.
	 * @return	The value.
	 **/
	public Operation getOperation() {
		return operation;
	}

	/**
	 * {@link #operation} mutator.
	 * @param operation	The new value.
	 **/
	@XmlElement
	public void setOperation(Operation operation) {
		preset(operationPropertyName, operation);
		this.operation = operation;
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
	 * {@link #millis} accessor.
	 * @return	The value.
	 **/
	public Long getMillis() {
		return millis;
	}

	/**
	 * {@link #millis} mutator.
	 * @param millis	The new value.
	 **/
	@XmlElement
	public void setMillis(Long millis) {
		preset(millisPropertyName, millis);
		this.millis = millis;
	}

	/**
	 * {@link #userName} accessor.
	 * @return	The value.
	 **/
	public String getUserName() {
		return userName;
	}

	/**
	 * {@link #userName} mutator.
	 * @param userName	The new value.
	 **/
	@XmlElement
	public void setUserName(String userName) {
		preset(userNamePropertyName, userName);
		this.userName = userName;
	}

	/**
	 * {@link #actedBy} accessor.
	 * @return	The value.
	 **/
	public String getActedBy() {
		return actedBy;
	}

	/**
	 * {@link #actedBy} mutator.
	 * @param actedBy	The new value.
	 **/
	@XmlElement
	public void setActedBy(String actedBy) {
		preset(actedByPropertyName, actedBy);
		this.actedBy = actedBy;
	}

	/**
	 * {@link #actionName} accessor.
	 * @return	The value.
	 **/
	public String getActionName() {
		return actionName;
	}

	/**
	 * {@link #actionName} mutator.
	 * @param actionName	The new value.
	 **/
	@XmlElement
	public void setActionName(String actionName) {
		preset(actionNamePropertyName, actionName);
		this.actionName = actionName;
	}

	/**
	 * {@link #conversationId} accessor.
	 * @return	The value.
	 **/
	public String getConversationId() {
		return conversationId;
	}

	/**
	 * {@link #conversationId} mutator.
	 * @param conversationId	The new value.
	 **/
	@XmlElement
	public void setConversationId(String conversationId) {
		preset(conversationIdPropertyName, conversationId);
		this.conversationId = conversationId;
	}

	/**
	 * {@link #taskRun} accessor.
	 * @return	The value.
	 **/
	public String getTaskRun() {
		return taskRun;
	}

	/**
	 * {@link #taskRun} mutator.
	 * @param taskRun	The new value.
	 **/
	@XmlElement
	public void setTaskRun(String taskRun) {
		preset(taskRunPropertyName, taskRun);
		this.taskRun = taskRun;
	}

	/**
	 * {@link #auditDetail} accessor.
	 * @return	The value.
	 **/
	public String getAuditDetail() {
		return auditDetail;
	}

	/**
	 * {@link #auditDetail} mutator.
	 * @param auditDetail	The new value.
	 **/
	@XmlElement
	public void setAuditDetail(String auditDetail) {
		preset(auditDetailPropertyName, auditDetail);
		this.auditDetail = auditDetail;
	}

	/**
	 * {@link #sourceVersion} accessor.
	 * @return	The value.
	 **/
	public Audit getSourceVersion() {
		return sourceVersion;
	}

	/**
	 * {@link #sourceVersion} mutator.
	 * @param sourceVersion	The new value.
	 **/
	@XmlElement
	public void setSourceVersion(Audit sourceVersion) {
		if (this.sourceVersion != sourceVersion) {
			preset(sourceVersionPropertyName, sourceVersion);
			this.sourceVersion = sourceVersion;
		}
	}

	/**
	 * {@link #comparisonVersion} accessor.
	 * @return	The value.
	 **/
	public Audit getComparisonVersion() {
		return comparisonVersion;
	}

	/**
	 * {@link #comparisonVersion} mutator.
	 * @param comparisonVersion	The new value.
	 **/
	@XmlElement
	public void setComparisonVersion(Audit comparisonVersion) {
		if (this.comparisonVersion != comparisonVersion) {
			preset(comparisonVersionPropertyName, comparisonVersion);
			this.comparisonVersion = comparisonVersion;
		}
	}

	/**
	 * {@link #me} accessor.
	 * @return	The value.
	 **/
	public Audit getMe() {
		return me;
	}

	/**
	 * {@link #me} mutator.
	 * @param me	The new value.
	 **/
	@XmlElement
	public void setMe(Audit me) {
		if (this.me != me) {
			preset(mePropertyName, me);
			this.me = me;
		}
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
