package modules.kitchensink.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlEnum;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.Enumeration;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.domain.types.jaxb.Decimal5Mapper;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.util.Util;

/**
 * Agent Fixture Category
 * <br/>
 * Kitchen Sink fixture for the agent conversation engine: an expense category, as the Biz Hub Apps expense
			claim's category is. Agent Fixture offers a category only if it is active and of the fixture's kind
			(qAgentFixtureCategories, with a filter parameter on Kind), and takes its tax rate and whether it is taxable
			from the category.
 * 
 * @depend - - - Kind
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentFixtureCategory extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentFixtureCategory";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String kindPropertyName = "kind";

	/** @hidden */
	public static final String taxRatePropertyName = "taxRate";

	/** @hidden */
	public static final String taxablePropertyName = "taxable";

	/** @hidden */
	public static final String activePropertyName = "active";

	/**
	 * Kind
	 **/
	@XmlEnum
	@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
	public enum Kind implements Enumeration {
		travel("Travel", "Travel"),
		office("Office", "Office");

		private String code;
		private String description;

		/** @hidden */
		private DomainValue domainValue;

		/** @hidden */
		private static List<DomainValue> domainValues = Stream.of(values()).map(Kind::toDomainValue).collect(Collectors.toUnmodifiableList());

		private Kind(String code, String description) {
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

		public static Kind fromCode(String code) {
			Kind result = null;

			for (Kind value : values()) {
				if (value.code.equals(code)) {
					result = value;
					break;
				}
			}

			return result;
		}

		public static Kind fromLocalisedDescription(String description) {
			Kind result = null;

			for (Kind value : values()) {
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
	 * Name
	 **/
	private String name;

	/**
	 * Kind
	 **/
	private Kind kind;

	/**
	 * Tax Rate
	 * <br/>
	 * The tax rate as a fraction: 0.10000 is 10 percent.
	 **/
	private Decimal5 taxRate;

	/**
	 * Taxable
	 **/
	private Boolean taxable = Boolean.valueOf(true);

	/**
	 * Active
	 * <br/>
	 * Only active categories are offered by Agent Fixture's Category.
	 **/
	private Boolean active = Boolean.valueOf(true);

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentFixtureCategory.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentFixtureCategory.DOCUMENT_NAME;
	}

	public static AgentFixtureCategory newInstance() {
		try {
			return KitchensinkDocument.AGENT_FIXTURE_CATEGORY.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
	 * {@link #taxRate} accessor.
	 * @return	The value.
	 **/
	public Decimal5 getTaxRate() {
		return taxRate;
	}

	/**
	 * {@link #taxRate} mutator.
	 * @param taxRate	The new value.
	 **/
	@XmlElement
	@XmlJavaTypeAdapter(Decimal5Mapper.class)
	public void setTaxRate(Decimal5 taxRate) {
		preset(taxRatePropertyName, taxRate);
		this.taxRate = taxRate;
	}

	/**
	 * {@link #taxable} accessor.
	 * @return	The value.
	 **/
	public Boolean getTaxable() {
		return taxable;
	}

	/**
	 * {@link #taxable} mutator.
	 * @param taxable	The new value.
	 **/
	@XmlElement
	public void setTaxable(Boolean taxable) {
		preset(taxablePropertyName, taxable);
		this.taxable = taxable;
	}

	/**
	 * {@link #active} accessor.
	 * @return	The value.
	 **/
	public Boolean getActive() {
		return active;
	}

	/**
	 * {@link #active} mutator.
	 * @param active	The new value.
	 **/
	@XmlElement
	public void setActive(Boolean active) {
		preset(activePropertyName, active);
		this.active = active;
	}
}
