package modules.kitchensink.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.domain.AbstractPersistentBean;

/**
 * Agent Frame Fixture Row
 * <br/>
 * A row of the agent frame fixture's Rows grid. While the fixture's Replace Beans is set,
			AgentFrameFixtureRowBizlet returns a copy of the row from preExecute Add, Edit and ZoomOut, with Copy Count one
			more, so a test sees which instance the engine kept.
 * 
 * @stereotype "persistent child"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentFrameFixtureRow extends AbstractPersistentBean implements ChildBean<AgentFrameFixture> {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentFrameFixtureRow";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String copyCountPropertyName = "copyCount";

	/**
	 * Name
	 * <br/>
	 * Required.
	 **/
	private String name;

	/**
	 * Copy Count
	 * <br/>
	 * How many times the row bizlet has copied the row.
	 **/
	private Integer copyCount = Integer.valueOf(0);

	private AgentFrameFixture parent;

	private Integer bizOrdinal;

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentFrameFixtureRow.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentFrameFixtureRow.DOCUMENT_NAME;
	}

	public static AgentFrameFixtureRow newInstance() {
		try {
			return KitchensinkDocument.AGENT_FRAME_FIXTURE_ROW.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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

	@Override
	public AgentFrameFixture getParent() {
		return parent;
	}

	@Override
	@XmlElement
	public void setParent(AgentFrameFixture parent) {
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
