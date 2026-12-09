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
import org.skyve.impl.domain.ChangeTrackingArrayList;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.util.Util;

/**
 * Agent Frame Fixture
 * <br/>
 * Persistent Kitchen Sink fixture for the agent conversation engine's frames: handlers that need a person's
			confirmation when a frame closes, application code that replaces the bean, and a list grid whose new record
			receives the grid's parameters. It sits beside Agent Grid Fixture, whose grids and handlers it leaves alone.

			Rows is a data grid that adds, zooms and removes; its edited handler (after a zoomed-in row is zoomed out of)
			and its removed handler each run Human Handler, which is tagged @AgentPolicy(human). Item is a lookup
			description whose Edit and New also run Human Handler. Human Count counts each run.

			Replace Beans is off by default. While it is set, the row bizlet returns a copy of the row (same bizId, a new
			instance, Copy Count one more) from preExecute Add, Edit and ZoomOut, and the fixture bizlet returns a copy of
			the fixture from preExecute OK and Save. The item's own Replace Beans does the same for the item's preExecute
			Edit and ZoomOut, and the fixture's for the item's preExecute Add.

			Notes is a list grid over qAgentFrameFixtureNotes (the notes whose fixture is this one, chosen by the fixtureId
			parameter) that continues the conversation. Its filter parameters give a new note this fixture (by bizId),
			this fixture's Kind and this fixture's Category, which the note's edit view takes as new parameters.
 * 
 * @depend - - - Kind
 * @navhas n item 0..1 AgentFrameFixtureItem
 * @navhas n category 0..1 AgentFixtureCategory
 * @navcomposed 1 rows 0..n AgentFrameFixtureRow
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentFrameFixture extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentFrameFixture";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String kindPropertyName = "kind";

	/** @hidden */
	public static final String categoryPropertyName = "category";

	/** @hidden */
	public static final String itemPropertyName = "item";

	/** @hidden */
	public static final String rowsPropertyName = "rows";

	/** @hidden */
	public static final String replaceBeansPropertyName = "replaceBeans";

	/** @hidden */
	public static final String humanCountPropertyName = "humanCount";

	/** @hidden */
	public static final String copyCountPropertyName = "copyCount";

	/**
	 * Kind
	 * <br/>
	 * Given to a new note added from Notes.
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
	 * <br/>
	 * Given to a new note added from Notes.
	 **/
	private Kind kind;

	/**
	 * Category
	 * <br/>
	 * Given to a new note added from Notes.
	 **/
	private AgentFixtureCategory category = null;

	/**
	 * Item
	 * <br/>
	 * A lookup description whose Edit and New run Human Handler.
	 **/
	private AgentFrameFixtureItem item = null;

	/**
	 * Rows
	 * <br/>
	 * A data grid whose edited and removed handlers run Human Handler.
	 **/
	private List<AgentFrameFixtureRow> rows = new ChangeTrackingArrayList<>("rows", this);

	/**
	 * Replace Beans
	 * <br/>
	 * While set, the bizlets return copies: a row's for Add, Edit and ZoomOut, a new item's for Add, and the fixture's for OK and Save.
	 **/
	private Boolean replaceBeans = Boolean.valueOf(false);

	/**
	 * Human Count
	 * <br/>
	 * How many times Human Handler has run.
	 **/
	private Integer humanCount = Integer.valueOf(0);

	/**
	 * Copy Count
	 * <br/>
	 * How many times the fixture bizlet has copied the fixture (preExecute OK or Save with Replace Beans set).
	 **/
	private Integer copyCount = Integer.valueOf(0);

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentFrameFixture.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentFrameFixture.DOCUMENT_NAME;
	}

	public static AgentFrameFixture newInstance() {
		try {
			return KitchensinkDocument.AGENT_FRAME_FIXTURE.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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

	/**
	 * {@link #item} accessor.
	 * @return	The value.
	 **/
	public AgentFrameFixtureItem getItem() {
		return item;
	}

	/**
	 * {@link #item} mutator.
	 * @param item	The new value.
	 **/
	@XmlElement
	public void setItem(AgentFrameFixtureItem item) {
		if (this.item != item) {
			preset(itemPropertyName, item);
			this.item = item;
		}
	}

	/**
	 * {@link #rows} accessor.
	 * @return	The value.
	 **/
	@XmlElement
	public List<AgentFrameFixtureRow> getRows() {
		return rows;
	}

	/**
	 * {@link #rows} accessor.
	 * @param bizId	The bizId of the element in the list.
	 * @return	The value of the element in the list.
	 **/
	public AgentFrameFixtureRow getRowsElementById(String bizId) {
		return getElementById(rows, bizId);
	}

	/**
	 * {@link #rows} mutator.
	 * @param bizId	The bizId of the element in the list.
	 * @param element	The new value of the element in the list.
	 **/
	public void setRowsElementById(String bizId, AgentFrameFixtureRow element) {
		setElementById(rows, element);
	}

	/**
	 * {@link #rows} add.
	 * @param element	The element to add.
	 **/
	public boolean addRowsElement(AgentFrameFixtureRow element) {
		boolean result = rows.add(element);
		if (result) {
			element.setParent(this);
		}
		return result;
	}

	/**
	 * {@link #rows} add.
	 * @param index	The index in the list to add the element to.
	 * @param element	The element to add.
	 **/
	public void addRowsElement(int index, AgentFrameFixtureRow element) {
		rows.add(index, element);
		element.setParent(this);
	}

	/**
	 * {@link #rows} remove.
	 * @param element	The element to remove.
	 **/
	public boolean removeRowsElement(AgentFrameFixtureRow element) {
		boolean result = rows.remove(element);
		if (result) {
			element.setParent(null);
		}
		return result;
	}

	/**
	 * {@link #rows} remove.
	 * @param index	The index in the list to remove the element from.
	 **/
	public AgentFrameFixtureRow removeRowsElement(int index) {
		AgentFrameFixtureRow result = rows.remove(index);
		result.setParent(null);
		return result;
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
	 * {@link #humanCount} accessor.
	 * @return	The value.
	 **/
	public Integer getHumanCount() {
		return humanCount;
	}

	/**
	 * {@link #humanCount} mutator.
	 * @param humanCount	The new value.
	 **/
	@XmlElement
	public void setHumanCount(Integer humanCount) {
		preset(humanCountPropertyName, humanCount);
		this.humanCount = humanCount;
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
