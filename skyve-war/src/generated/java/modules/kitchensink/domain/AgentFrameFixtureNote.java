package modules.kitchensink.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlEnum;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Enumeration;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.util.Util;

/**
 * Agent Frame Fixture Note
 * <br/>
 * A note listed in the agent frame fixture's Notes grid. Its edit view declares Fixture, Kind and Category as
			new parameters, so a note added from Notes takes them from the grid's filter parameters: Fixture and Category
			by bizId (retrieved), Kind by its code.
 * 
 * @depend - - - Kind
 * @navhas n fixture 0..1 AgentFrameFixture
 * @navhas n category 0..1 AgentFixtureCategory
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentFrameFixtureNote extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentFrameFixtureNote";

	/** @hidden */
	public static final String textPropertyName = "text";

	/** @hidden */
	public static final String fixturePropertyName = "fixture";

	/** @hidden */
	public static final String kindPropertyName = "kind";

	/** @hidden */
	public static final String categoryPropertyName = "category";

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
	 * Text
	 **/
	private String text;

	/**
	 * Fixture
	 **/
	private AgentFrameFixture fixture = null;

	/**
	 * Kind
	 **/
	private Kind kind;

	/**
	 * Category
	 **/
	private AgentFixtureCategory category = null;

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentFrameFixtureNote.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentFrameFixtureNote.DOCUMENT_NAME;
	}

	public static AgentFrameFixtureNote newInstance() {
		try {
			return KitchensinkDocument.AGENT_FRAME_FIXTURE_NOTE.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
	 * {@link #fixture} accessor.
	 * @return	The value.
	 **/
	public AgentFrameFixture getFixture() {
		return fixture;
	}

	/**
	 * {@link #fixture} mutator.
	 * @param fixture	The new value.
	 **/
	@XmlElement
	public void setFixture(AgentFrameFixture fixture) {
		if (this.fixture != fixture) {
			preset(fixturePropertyName, fixture);
			this.fixture = fixture;
		}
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
	 * {@link #category} accessor.
	 * @return	The value.
	 **/
	public AgentFixtureCategory getCategory() {
		return category;
	}

	/**
	 * {@link #category} mutator.
	 * @param category	The new value.
	 **/
	@XmlElement
	public void setCategory(AgentFixtureCategory category) {
		if (this.category != category) {
			preset(categoryPropertyName, category);
			this.category = category;
		}
	}
}
