package modules.admin.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.domain.AbstractPersistentBean;

/**
 * Cockpit Preferences
 * <br/>
 * A user's own cockpit preferences, embedded in admin.User (the "cockpit" association), so its columns are named cockpit_ and the attribute name in ADM_SecurityUser (cockpit_digest).
			The cockpit reads and writes these columns by SQL, not by retrieving or saving the user, and a null value means the default.
			An application that overrides admin.User in a customer must keep the embedded association in its override.
 * 
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class CockpitPreferences extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "CockpitPreferences";

	/** @hidden */
	public static final String digestPropertyName = "digest";

	/**
	 * Email Digest
	 * <br/>
	 * Whether the user gets an email digest of the messages they have not read. Not set means yes.
	 * <br/>
	 * Whether the user gets the email digest of unread messages. Null, as for every user who existed before the setting, means yes.
	 **/
	private Boolean digest;

	@Override
	@XmlTransient
	public String getBizModule() {
		return CockpitPreferences.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return CockpitPreferences.DOCUMENT_NAME;
	}

	public static CockpitPreferences newInstance() {
		try {
			return AdminDocument.COCKPIT_PREFERENCES.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("Cockpit Preferences", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #digest} accessor.
	 * @return	The value.
	 **/
	public Boolean getDigest() {
		return digest;
	}

	/**
	 * {@link #digest} mutator.
	 * @param digest	The new value.
	 **/
	@XmlElement
	public void setDigest(Boolean digest) {
		preset(digestPropertyName, digest);
		this.digest = digest;
	}
}
