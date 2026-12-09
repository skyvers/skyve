package modules.kitchensink.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.domain.types.jaxb.Decimal2Mapper;

/**
 * Agent Grid Fixture Line
 * <br/>
 * A line of the agent grid fixture's inline Lines grid: Name and Amount are editable in the grid, Code is not.
			Pin is secret, and has a column in the grid, so a test can see that a secret column is never sent.
 * 
 * @stereotype "persistent child"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentGridFixtureLine extends AbstractPersistentBean implements ChildBean<AgentGridFixture> {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentGridFixtureLine";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String amountPropertyName = "amount";

	/** @hidden */
	public static final String codePropertyName = "code";

	/** @hidden */
	public static final String pinPropertyName = "pin";

	/**
	 * Name
	 **/
	private String name;

	/**
	 * Amount
	 **/
	private Decimal2 amount;

	/**
	 * Code
	 * <br/>
	 * Shown in the Lines grid, but not editable there.
	 **/
	private String code;

	/**
	 * PIN
	 * <br/>
	 * A secret value with a column in the Lines grid.
	 **/
	private String pin;

	private AgentGridFixture parent;

	private Integer bizOrdinal;

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentGridFixtureLine.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentGridFixtureLine.DOCUMENT_NAME;
	}

	public static AgentGridFixtureLine newInstance() {
		try {
			return KitchensinkDocument.AGENT_GRID_FIXTURE_LINE.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
	 * {@link #amount} accessor.
	 * @return	The value.
	 **/
	public Decimal2 getAmount() {
		return amount;
	}

	/**
	 * {@link #amount} mutator.
	 * @param amount	The new value.
	 **/
	@XmlElement
	@XmlJavaTypeAdapter(Decimal2Mapper.class)
	public void setAmount(Decimal2 amount) {
		preset(amountPropertyName, amount);
		this.amount = amount;
	}

	/**
	 * {@link #code} accessor.
	 * @return	The value.
	 **/
	public String getCode() {
		return code;
	}

	/**
	 * {@link #code} mutator.
	 * @param code	The new value.
	 **/
	@XmlElement
	public void setCode(String code) {
		preset(codePropertyName, code);
		this.code = code;
	}

	/**
	 * {@link #pin} accessor.
	 * @return	The value.
	 **/
	public String getPin() {
		return pin;
	}

	/**
	 * {@link #pin} mutator.
	 * @param pin	The new value.
	 **/
	@XmlElement
	public void setPin(String pin) {
		preset(pinPropertyName, pin);
		this.pin = pin;
	}

	@Override
	public AgentGridFixture getParent() {
		return parent;
	}

	@Override
	@XmlElement
	public void setParent(AgentGridFixture parent) {
		if (this.parent != parent) {
			preset(ChildBean.PARENT_NAME, parent);
			this.parent = parent;
		}
	}

	@Override
	public Integer getBizOrdinal() {
		return bizOrdinal;
	}

	@Override
	@XmlElement
	public void setBizOrdinal(Integer bizOrdinal) {
		preset(Bean.ORDINAL_NAME, bizOrdinal);
		this.bizOrdinal =  bizOrdinal;
	}
}
