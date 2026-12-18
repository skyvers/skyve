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
 * Stored Definition
 * <br/>
 * What every definition kept in the database shares: an agent task now (admin.Task), and Flows' processes and
			behaviours later, each a document of its own that extends this one, with its own table, unique key, Bizlet,
			actions, views and grants (P15). This document is abstract and mapped: it has no table and no rows, and nothing
			queries it; its attributes are columns of each extending document's table.

			A row holds the definition's XML, the same text a file of its kind holds, under a namespace: saved (a user's
			own, shared as sharing says) or system (an administrator's override of the file definition of the same module
			and name, for the row's customer). Its status columns (state, errors, validatedTime, errorsDigest) and
			fileChangedTime are written by SQL by the startup check, not by a save, so they are not audited.
 * 
 * @depend - - - Namespace
 * @depend - - - Sharing
 * @depend - - - State
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public abstract class StoredDefinition extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "StoredDefinition";

	/** @hidden */
	public static final String namespacePropertyName = "namespace";

	/** @hidden */
	public static final String modulePropertyName = "module";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String xmlPropertyName = "xml";

	/** @hidden */
	public static final String versionPropertyName = "version";

	/** @hidden */
	public static final String descriptionPropertyName = "description";

	/** @hidden */
	public static final String enabledPropertyName = "enabled";

	/** @hidden */
	public static final String sharingPropertyName = "sharing";

	/** @hidden */
	public static final String sharedWithPropertyName = "sharedWith";

	/** @hidden */
	public static final String shareSearchPropertyName = "shareSearch";

	/** @hidden */
	public static final String statePropertyName = "state";

	/** @hidden */
	public static final String errorsPropertyName = "errors";

	/** @hidden */
	public static final String validatedTimePropertyName = "validatedTime";

	/** @hidden */
	public static final String errorsDigestPropertyName = "errorsDigest";

	/** @hidden */
	public static final String overridesDigestPropertyName = "overridesDigest";

	/** @hidden */
	public static final String fileChangedTimePropertyName = "fileChangedTime";

	/**
	 * Namespace
	 * <br/>
	 * saved: a user's own definition, which never masks a file definition. system: an administrator's override of the file definition of the same module and name, for the row's customer; written only by the Override action.
	 **/
	@XmlEnum
	@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
	public enum Namespace implements Enumeration {
		saved("saved", "admin.storedDefinition.namespace.saved.description"),
		system("system", "admin.storedDefinition.namespace.system.description");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Namespace::toDomainValue).collect(Collectors.toUnmodifiableList());

		private Namespace(String code, String description) {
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

		public static Namespace fromCode(String code) {
			Namespace result = null;

			for (Namespace value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static Namespace fromLocalisedDescription(String description) {
			Namespace result = null;

			for (Namespace value : values()) {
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
	 * Sharing
	 * <br/>
	 * Who else may use a saved definition: no one, one user, one group, one role or the whole customer (P16). Changed only by the Share action.
	 **/
	@XmlEnum
	@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
	public enum Sharing implements Enumeration {
		none("private", "admin.storedDefinition.sharing.private.description"),
		user("user", "admin.storedDefinition.sharing.user.description"),
		group("group", "admin.storedDefinition.sharing.group.description"),
		role("role", "admin.storedDefinition.sharing.role.description"),
		customer("customer", "admin.storedDefinition.sharing.customer.description");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Sharing::toDomainValue).collect(Collectors.toUnmodifiableList());

		private Sharing(String code, String description) {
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

		public static Sharing fromCode(String code) {
			Sharing result = null;

			for (Sharing value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static Sharing fromLocalisedDescription(String description) {
			Sharing result = null;

			for (Sharing value : values()) {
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
	 * State
	 * <br/>
	 * Whether the definition validated against the customer's metadata when it was last checked: at its save, or by the startup check.
	 **/
	@XmlEnum
	@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
	public enum State implements Enumeration {
		valid("valid", "admin.storedDefinition.state.valid.description"),
		invalid("invalid", "admin.storedDefinition.state.invalid.description");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(State::toDomainValue).collect(Collectors.toUnmodifiableList());

		private State(String code, String description) {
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

		public static State fromCode(String code) {
			State result = null;

			for (State value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static State fromLocalisedDescription(String description) {
			State result = null;

			for (State value : values()) {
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
	 * Namespace
	 * <br/>
	 * saved: a user's own definition, which never masks a file definition. system: an administrator's override of the file definition of the same module and name, for the row's customer; written only by the Override action.
	 **/
	private Namespace namespace = Namespace.saved;

	/**
	 * Module
	 * <br/>
	 * The module the definition is in.
	 **/
	private String module;

	/**
	 * Name
	 * <br/>
	 * The definition's name, which must equal the name its XML gives.
	 **/
	private String name;

	/**
	 * Definition
	 * <br/>
	 * The definition: the same XML a file of its kind holds. Never redacted by a backup, so that a backup can be validated in the build.
	 **/
	private String xml;

	/**
	 * Version
	 * <br/>
	 * Starts at 1 and goes up by one each time the XML changes; the audit keeps every version.
	 **/
	private Integer version = Integer.valueOf(1);

	/**
	 * Description
	 * <br/>
	 * The XML's description, derived on each save, for lists and the catalogue.
	 **/
	private String description;

	/**
	 * Enabled
	 * <br/>
	 * Whether the definition is in use: a disabled saved task is not listed or run, and a disabled override leaves the file definition in place.
	 **/
	private Boolean enabled = Boolean.valueOf(true);

	/**
	 * Sharing
	 * <br/>
	 * Who else may use a saved definition: no one, one user, one group, one role or the whole customer (P16). Changed only by the Share action.
	 **/
	private Sharing sharing = Sharing.none;

	/**
	 * Shared With
	 * <br/>
	 * The one user (their bizId), group (its bizId) or role (module.role) a definition is shared with; empty when it is private or shared with the whole customer.
	 **/
	private String sharedWith;

	/**
	 * Search Names
	 * <br/>
	 * Lists only the users, groups or roles whose names contain this text, so that one past the first 100 can be chosen.
	 * <br/>
	 * Never stored: text that narrows whom sharedWith lists to the users, groups or roles whose names contain it, case ignored, so that a person or an agent can reach one past the first 100. Cleared when sharing changes.
	 **/
	private String shareSearch;

	/**
	 * State
	 * <br/>
	 * Whether the definition validated against the customer's metadata when it was last checked: at its save, or by the startup check.
	 **/
	private State state = State.valid;

	/**
	 * Errors
	 * <br/>
	 * The problems the startup check found, one a line; empty when the definition is valid.
	 **/
	private String errors;

	/**
	 * Validated
	 * <br/>
	 * When the definition was last validated.
	 **/
	private Timestamp validatedTime;

	/**
	 * Errors Digest
	 * <br/>
	 * The SHA-256 of the errors, so that the startup check tells people of a changed problem once.
	 **/
	private String errorsDigest;

	/**
	 * Overrides Digest
	 * <br/>
	 * For a system row: the SHA-256 of the file definition it was made from, so that a change to the file is seen.
	 **/
	private String overridesDigest;

	/**
	 * File Changed
	 * <br/>
	 * For a system row: when the startup check found the file definition changed since the override was made; empty until then, and emptied by the Override action.
	 **/
	private Timestamp fileChangedTime;

	@Override
	@XmlTransient
	public String getBizModule() {
		return StoredDefinition.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return StoredDefinition.DOCUMENT_NAME;
	}

	public static StoredDefinition newInstance() {
		try {
			return AdminDocument.STORED_DEFINITION.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{module}.{name}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #namespace} accessor.
	 * @return	The value.
	 **/
	public Namespace getNamespace() {
		return namespace;
	}

	/**
	 * {@link #namespace} mutator.
	 * @param namespace	The new value.
	 **/
	@XmlElement
	public void setNamespace(Namespace namespace) {
		preset(namespacePropertyName, namespace);
		this.namespace = namespace;
	}

	/**
	 * {@link #module} accessor.
	 * @return	The value.
	 **/
	public String getModule() {
		return module;
	}

	/**
	 * {@link #module} mutator.
	 * @param module	The new value.
	 **/
	@XmlElement
	public void setModule(String module) {
		preset(modulePropertyName, module);
		this.module = module;
	}

	/**
	 * {@link #name} accessor.
	 * @return	The value.
	 **/
	public String getName() {
		return name;
	}

	/**
	 * {@link #name} mutator.
	 * @param name	The new value.
	 **/
	@XmlElement
	public void setName(String name) {
		preset(namePropertyName, name);
		this.name = name;
	}

	/**
	 * {@link #xml} accessor.
	 * @return	The value.
	 **/
	public String getXml() {
		return xml;
	}

	/**
	 * {@link #xml} mutator.
	 * @param xml	The new value.
	 **/
	@XmlElement
	public void setXml(String xml) {
		preset(xmlPropertyName, xml);
		this.xml = xml;
	}

	/**
	 * {@link #version} accessor.
	 * @return	The value.
	 **/
	public Integer getVersion() {
		return version;
	}

	/**
	 * {@link #version} mutator.
	 * @param version	The new value.
	 **/
	@XmlElement
	public void setVersion(Integer version) {
		preset(versionPropertyName, version);
		this.version = version;
	}

	/**
	 * {@link #description} accessor.
	 * @return	The value.
	 **/
	public String getDescription() {
		return description;
	}

	/**
	 * {@link #description} mutator.
	 * @param description	The new value.
	 **/
	@XmlElement
	public void setDescription(String description) {
		preset(descriptionPropertyName, description);
		this.description = description;
	}

	/**
	 * {@link #enabled} accessor.
	 * @return	The value.
	 **/
	public Boolean getEnabled() {
		return enabled;
	}

	/**
	 * {@link #enabled} mutator.
	 * @param enabled	The new value.
	 **/
	@XmlElement
	public void setEnabled(Boolean enabled) {
		preset(enabledPropertyName, enabled);
		this.enabled = enabled;
	}

	/**
	 * {@link #sharing} accessor.
	 * @return	The value.
	 **/
	public Sharing getSharing() {
		return sharing;
	}

	/**
	 * {@link #sharing} mutator.
	 * @param sharing	The new value.
	 **/
	@XmlElement
	public void setSharing(Sharing sharing) {
		preset(sharingPropertyName, sharing);
		this.sharing = sharing;
	}

	/**
	 * {@link #sharedWith} accessor.
	 * @return	The value.
	 **/
	public String getSharedWith() {
		return sharedWith;
	}

	/**
	 * {@link #sharedWith} mutator.
	 * @param sharedWith	The new value.
	 **/
	@XmlElement
	public void setSharedWith(String sharedWith) {
		preset(sharedWithPropertyName, sharedWith);
		this.sharedWith = sharedWith;
	}

	/**
	 * {@link #shareSearch} accessor.
	 * @return	The value.
	 **/
	public String getShareSearch() {
		return shareSearch;
	}

	/**
	 * {@link #shareSearch} mutator.
	 * @param shareSearch	The new value.
	 **/
	@XmlElement
	public void setShareSearch(String shareSearch) {
		this.shareSearch = shareSearch;
	}

	/**
	 * {@link #state} accessor.
	 * @return	The value.
	 **/
	public State getState() {
		return state;
	}

	/**
	 * {@link #state} mutator.
	 * @param state	The new value.
	 **/
	@XmlElement
	public void setState(State state) {
		preset(statePropertyName, state);
		this.state = state;
	}

	/**
	 * {@link #errors} accessor.
	 * @return	The value.
	 **/
	public String getErrors() {
		return errors;
	}

	/**
	 * {@link #errors} mutator.
	 * @param errors	The new value.
	 **/
	@XmlElement
	public void setErrors(String errors) {
		preset(errorsPropertyName, errors);
		this.errors = errors;
	}

	/**
	 * {@link #validatedTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getValidatedTime() {
		return validatedTime;
	}

	/**
	 * {@link #validatedTime} mutator.
	 * @param validatedTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setValidatedTime(Timestamp validatedTime) {
		preset(validatedTimePropertyName, validatedTime);
		this.validatedTime = validatedTime;
	}

	/**
	 * {@link #errorsDigest} accessor.
	 * @return	The value.
	 **/
	public String getErrorsDigest() {
		return errorsDigest;
	}

	/**
	 * {@link #errorsDigest} mutator.
	 * @param errorsDigest	The new value.
	 **/
	@XmlElement
	public void setErrorsDigest(String errorsDigest) {
		preset(errorsDigestPropertyName, errorsDigest);
		this.errorsDigest = errorsDigest;
	}

	/**
	 * {@link #overridesDigest} accessor.
	 * @return	The value.
	 **/
	public String getOverridesDigest() {
		return overridesDigest;
	}

	/**
	 * {@link #overridesDigest} mutator.
	 * @param overridesDigest	The new value.
	 **/
	@XmlElement
	public void setOverridesDigest(String overridesDigest) {
		preset(overridesDigestPropertyName, overridesDigest);
		this.overridesDigest = overridesDigest;
	}

	/**
	 * {@link #fileChangedTime} accessor.
	 * @return	The value.
	 **/
	public Timestamp getFileChangedTime() {
		return fileChangedTime;
	}

	/**
	 * {@link #fileChangedTime} mutator.
	 * @param fileChangedTime	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setFileChangedTime(Timestamp fileChangedTime) {
		preset(fileChangedTimePropertyName, fileChangedTime);
		this.fileChangedTime = fileChangedTime;
	}
}
