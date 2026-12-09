package modules.kitchensink.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.domain.AbstractPersistentBean;

/**
 * Agent Frame Fixture Item
 * <br/>
 * The agent frame fixture's Item, edited and made through a lookup description. While its own Replace Beans is
			set, AgentFrameFixtureItemBizlet returns a copy of it from preExecute Edit and ZoomOut; while the fixture's is
			set, a copy of a new item from preExecute Add. Each copy has Copy Count one more.
 * 
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentFrameFixtureItem extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentFrameFixtureItem";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String replaceBeansPropertyName = "replaceBeans";

	/** @hidden */
	public static final String copyCountPropertyName = "copyCount";

	/**
	 * Name
	 **/
	private String name;

	/**
	 * Replace Beans
	 * <br/>
	 * While set, the item bizlet returns a copy of the item from preExecute Edit and ZoomOut.
	 **/
	private Boolean replaceBeans = Boolean.valueOf(false);

	/**
	 * Copy Count
	 * <br/>
	 * How many times the item bizlet has copied the item.
	 **/
	private Integer copyCount = Integer.valueOf(0);

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentFrameFixtureItem.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentFrameFixtureItem.DOCUMENT_NAME;
	}

	public static AgentFrameFixtureItem newInstance() {
		try {
			return KitchensinkDocument.AGENT_FRAME_FIXTURE_ITEM.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
	 * {@link #replaceBeans} accessor.
	 * @return	The value.
	 **/
	public Boolean getReplaceBeans() {
		return replaceBeans;
	}

	/**
	 * {@link #replaceBeans} mutator.
	 * @param replaceBeans	The new value.
	 **/
	@XmlElement
	public void setReplaceBeans(Boolean replaceBeans) {
		preset(replaceBeansPropertyName, replaceBeans);
		this.replaceBeans = replaceBeans;
	}

	/**
	 * {@link #copyCount} accessor.
	 * @return	The value.
	 **/
	public Integer getCopyCount() {
		return copyCount;
	}

	/**
	 * {@link #copyCount} mutator.
	 * @param copyCount	The new value.
	 **/
	@XmlElement
	public void setCopyCount(Integer copyCount) {
		preset(copyCountPropertyName, copyCount);
		this.copyCount = copyCount;
	}
}
