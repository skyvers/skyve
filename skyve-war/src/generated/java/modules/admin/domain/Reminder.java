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
 * Reminder
 * <br/>
 * Text that a user is reminded of in the cockpit at a due time, optionally about a record.
			No role has privileges on this document; users reach their own reminders only through the cockpit's servlet, which reads them by user id.
			The record it is about is stored as strings, not a foreign key, with its bizKey as it was when the reminder was made.
			When a reminder falls due, the cockpit's job creates a reminder notification and sets the fired time.
 * 
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class Reminder extends AbstractPersistentBean implements org.skyve.domain.app.admin.Reminder {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "Reminder";

	/** @hidden */
	public static final String ownerUserIdPropertyName = "ownerUserId";

	/** @hidden */
	public static final String dueTimePropertyName = "dueTime";

	/** @hidden */
	public static final String textPropertyName = "text";

	/** @hidden */
	public static final String aboutModuleNamePropertyName = "aboutModuleName";

	/** @hidden */
	public static final String aboutDocumentNamePropertyName = "aboutDocumentName";

	/** @hidden */
	public static final String aboutBizIdPropertyName = "aboutBizId";

	/** @hidden */
	public static final String aboutBizKeyPropertyName = "aboutBizKey";

	/** @hidden */
	public static final String firedTimePropertyName = "firedTime";

	/**
	 * User Id
	 * <br/>
	 * The id of the user to remind, whose reminder it is. Indexed for a user's reminders.
	 **/
	private String ownerUserId;

	/**
	 * Due
	 **/
	private Timestamp dueTime;

	/**
	 * Text
	 **/
	private String text;

	/**
	 * About Module
	 * <br/>
	 * The module, document and id of the record the reminder is about, if it is about one.
	 **/
	private String aboutModuleName;

	/**
	 * About Document
	 **/
	private String aboutDocumentName;

	/**
	 * About Record Id
	 **/
	private String aboutBizId;

	/**
	 * About Record
	 * <br/>
	 * The description of the record the reminder is about, as it was when the reminder was made.
	 **/
	private String aboutBizKey;

	/**
	 * Fired
	 * <br/>
	 * When the reminder fired; null until then. Indexed for the job's search for reminders that are due and have not fired, the few rows among the many that have.
	 **/
	private Timestamp firedTime;

	@Override
	@XmlTransient
	public String getBizModule() {
		return Reminder.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return Reminder.DOCUMENT_NAME;
	}

	public static Reminder newInstance() {
		try {
			return AdminDocument.REMINDER.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{text}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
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
	 * {@link #dueTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getDueTime() {
		return dueTime;
	}

	/**
	 * {@link #dueTime} mutator.
	 * @param dueTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setDueTime(Timestamp dueTime) {
		preset(dueTimePropertyName, dueTime);
		this.dueTime = dueTime;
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
	 * {@link #firedTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getFiredTime() {
		return firedTime;
	}

	/**
	 * {@link #firedTime} mutator.
	 * @param firedTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setFiredTime(Timestamp firedTime) {
		preset(firedTimePropertyName, firedTime);
		this.firedTime = firedTime;
	}
}
