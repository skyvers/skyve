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
import modules.admin.User.UserExtension;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Enumeration;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.domain.types.jaxb.TimestampMapper;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.util.Util;

/**
 * Agent Token
 * <br/>
 * A bearer token a user issued for an agent (an MCP client, say), so that the agent can act for the user with the
			user's own permissions, or fewer. Tokens are issued only by the Issue action (org.skyve.impl.agent.AgentTokens),
			and only to a user whose customer lists one of the user's roles in its agentRoles. The token itself is shown once,
			in the action's message; only its SHA-256 hash is stored. Revoking a token deletes its row.
			Users hold their own tokens (user scope); a security administrator sees and deletes every token of the customer.
 * 
 * @depend - - - Scope
 * @navhas n user 1 User
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentToken extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "admin";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentToken";

	/** @hidden */
	public static final String userPropertyName = "user";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String daysPropertyName = "days";

	/** @hidden */
	public static final String tokenHashPropertyName = "tokenHash";

	/** @hidden */
	public static final String scopePropertyName = "scope";

	/** @hidden */
	public static final String issuedPropertyName = "issued";

	/** @hidden */
	public static final String expiresPropertyName = "expires";

	/** @hidden */
	public static final String lastUsedPropertyName = "lastUsed";

	/**
	 * Scope
	 * <br/>
	 * What the token lets an agent do: read, or read and write (write includes read). Chosen when the token is issued, never changed.
	 **/
	@XmlEnum
	@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
	public enum Scope implements Enumeration {
		read("read", "admin.agentToken.scope.read.description"),
		write("write", "admin.agentToken.scope.write.description");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Scope::toDomainValue).collect(Collectors.toUnmodifiableList());

		private Scope(String code, String description) {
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

		public static Scope fromCode(String code) {
			Scope result = null;

			for (Scope value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static Scope fromLocalisedDescription(String description) {
			Scope result = null;

			for (Scope value : values()) {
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
	 * User
	 * <br/>
	 * The user the agent acts for: who issued the token. Set when the token is issued, never changed.
	 **/
	private UserExtension user = null;

	/**
	 * Name
	 * <br/>
	 * What the user calls the agent the token is for, as the audit shows it.
	 **/
	private String name;

	/**
	 * Lifetime (days)
	 * <br/>
	 * The token's lifetime in days, chosen when it is issued.
	 **/
	private Integer days = Integer.valueOf(30);

	/**
	 * Token Hash
	 * <br/>
	 * The SHA-256 hash of the token, in lower case hexadecimal. The token itself is never stored. Indexed to find the token of a request.
	 **/
	private String tokenHash;

	/**
	 * Scope
	 * <br/>
	 * What the token lets an agent do: read, or read and write (write includes read). Chosen when the token is issued, never changed.
	 **/
	private Scope scope = Scope.read;

	/**
	 * Issued
	 **/
	private Timestamp issued;

	/**
	 * Expires
	 * <br/>
	 * When the token stops working.
	 **/
	private Timestamp expires;

	/**
	 * Last Used
	 * <br/>
	 * When an agent last used the token, recorded at most every 5 minutes.
	 **/
	private Timestamp lastUsed;

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentToken.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentToken.DOCUMENT_NAME;
	}

	public static AgentToken newInstance() {
		try {
			return AdminDocument.AGENT_TOKEN.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("{name}", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #user} accessor.
	 * @return	The value.
	 **/
	public UserExtension getUser() {
		return user;
	}

	/**
	 * {@link #user} mutator.
	 * @param user	The new value.
	 **/
	@XmlElement
	public void setUser(UserExtension user) {
		if (this.user != user) {
			preset(userPropertyName, user);
			this.user = user;
		}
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
	 * {@link #days} accessor.
	 * @return	The value.
	 **/
	public Integer getDays() {
		return days;
	}

	/**
	 * {@link #days} mutator.
	 * @param days	The new value.
	 **/
	@XmlElement
	public void setDays(Integer days) {
		this.days = days;
	}

	/**
	 * {@link #tokenHash} accessor.
	 * @return	The value.
	 **/
	public String getTokenHash() {
		return tokenHash;
	}

	/**
	 * {@link #tokenHash} mutator.
	 * @param tokenHash	The new value.
	 **/
	@XmlElement
	public void setTokenHash(String tokenHash) {
		preset(tokenHashPropertyName, tokenHash);
		this.tokenHash = tokenHash;
	}

	/**
	 * {@link #scope} accessor.
	 * @return	The value.
	 **/
	public Scope getScope() {
		return scope;
	}

	/**
	 * {@link #scope} mutator.
	 * @param scope	The new value.
	 **/
	@XmlElement
	public void setScope(Scope scope) {
		preset(scopePropertyName, scope);
		this.scope = scope;
	}

	/**
	 * {@link #issued} accessor.
	 * @return	The value.
	 **/
	public Timestamp getIssued() {
		return issued;
	}

	/**
	 * {@link #issued} mutator.
	 * @param issued	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setIssued(Timestamp issued) {
		preset(issuedPropertyName, issued);
		this.issued = issued;
	}

	/**
	 * {@link #expires} accessor.
	 * @return	The value.
	 **/
	public Timestamp getExpires() {
		return expires;
	}

	/**
	 * {@link #expires} mutator.
	 * @param expires	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setExpires(Timestamp expires) {
		preset(expiresPropertyName, expires);
		this.expires = expires;
	}

	/**
	 * {@link #lastUsed} accessor.
	 * @return	The value.
	 **/
	public Timestamp getLastUsed() {
		return lastUsed;
	}

	/**
	 * {@link #lastUsed} mutator.
	 * @param lastUsed	The new value.
	 **/
	@XmlElement
	@XmlSchemaType(name = "dateTime")
	@XmlJavaTypeAdapter(TimestampMapper.class)
	public void setLastUsed(Timestamp lastUsed) {
		preset(lastUsedPropertyName, lastUsed);
		this.lastUsed = lastUsed;
	}
}
