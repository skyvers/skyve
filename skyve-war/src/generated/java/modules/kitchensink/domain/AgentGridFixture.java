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
 * Agent Grid Fixture
 * <br/>
 * Persistent Kitchen Sink fixture for the agent conversation engine's rows and zoom: grids, cells, a zoomIn,
			a lookup's Edit and New, and actions tagged for the agent.

			Rows is a data grid that adds, zooms and removes; its row's Name is required. Remove is disabled while Lock
			Rows is set (the rowsLocked condition). Selecting a row sets Selected Row Id and runs Note Selection. Lines is
			an inline data grid: Name and Amount are editable, Code is not; selecting a line runs Human Action.
			The first Categories list grid lists the active categories of the fixture's Kind (so its rows depend on the
			bean); selecting one sets Selected Category Id and runs Note Selection. The second runs Never Action on
			selection, and the third continues the conversation (it adds and zooms in the fixture's conversation).
			Category is a lookup description whose Edit and New run Lookup Edited and Lookup Added, and a zoomIn on
			Category zooms into the chosen category. Nodes is a tree grid over the conditions fixture's hierarchical
			nodes. Name is in the component fragment _agentGridName. A line's PIN
			is secret and has a column in Lines.
			Human Action's agent policy is human and Never Action's never (each returns it from getAgentPolicy()). Each
			is reachable from a button, from a check box's change handler (Run Human, Run Never) and from a grid's
			selected handler. Meta Human, Meta Never and Meta Allow are metadata actions (behaviour XML): Meta Human
			declares the agent policy human and counts in Human Count, Meta Never declares never and counts in Never
			Count, and Meta Allow declares none (so allow) and counts in Allow Count. Each has a button, and Run Meta
			Never's change handler runs Meta Never.
			Each action, handler and bizlet hook counts in a disabled counter on the view, so a test sees what ran:
			the row bizlet counts preExecute Add, Edit, Remove and ZoomOut, and the fixture bizlet counts preExecute OK.
 * 
 * @depend - - - Kind
 * @navhas n category 0..1 AgentFixtureCategory
 * @navcomposed 1 rows 0..n AgentGridFixtureRow
 * @navcomposed 1 lines 0..n AgentGridFixtureLine
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentGridFixture extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentGridFixture";

	/** @hidden */
	public static final String namePropertyName = "name";

	/** @hidden */
	public static final String kindPropertyName = "kind";

	/** @hidden */
	public static final String categoryPropertyName = "category";

	/** @hidden */
	public static final String rowsPropertyName = "rows";

	/** @hidden */
	public static final String linesPropertyName = "lines";

	/** @hidden */
	public static final String lockRowsPropertyName = "lockRows";

	/** @hidden */
	public static final String selectedRowIdPropertyName = "selectedRowId";

	/** @hidden */
	public static final String selectedCategoryIdPropertyName = "selectedCategoryId";

	/** @hidden */
	public static final String neverCategoryIdPropertyName = "neverCategoryId";

	/** @hidden */
	public static final String runHumanPropertyName = "runHuman";

	/** @hidden */
	public static final String runNeverPropertyName = "runNever";

	/** @hidden */
	public static final String runMetaNeverPropertyName = "runMetaNever";

	/** @hidden */
	public static final String humanCountPropertyName = "humanCount";

	/** @hidden */
	public static final String neverCountPropertyName = "neverCount";

	/** @hidden */
	public static final String allowCountPropertyName = "allowCount";

	/** @hidden */
	public static final String selectedCountPropertyName = "selectedCount";

	/** @hidden */
	public static final String addCountPropertyName = "addCount";

	/** @hidden */
	public static final String editCountPropertyName = "editCount";

	/** @hidden */
	public static final String removeCountPropertyName = "removeCount";

	/** @hidden */
	public static final String zoomOutCountPropertyName = "zoomOutCount";

	/** @hidden */
	public static final String okCountPropertyName = "okCount";

	/** @hidden */
	public static final String lookupEditedCountPropertyName = "lookupEditedCount";

	/** @hidden */
	public static final String lookupAddedCountPropertyName = "lookupAddedCount";

	/**
	 * Kind
	 * <br/>
	 * Chooses which categories Category and the Categories list grids offer.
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
	 * Chooses which categories Category and the Categories list grids offer.
	 **/
	private Kind kind;

	/**
	 * Category
	 * <br/>
	 * A category of this fixture's Kind. Its Edit and New run server handlers; a zoomIn zooms into it.
	 **/
	private AgentFixtureCategory category = null;

	/**
	 * Rows
	 * <br/>
	 * A data grid that adds, zooms and removes. Remove is disabled while Lock Rows is set.
	 **/
	private List<AgentGridFixtureRow> rows = new ChangeTrackingArrayList<>("rows", this);

	/**
	 * Lines
	 * <br/>
	 * An inline data grid: Name and Amount are editable, Code is not.
	 **/
	private List<AgentGridFixtureLine> lines = new ChangeTrackingArrayList<>("lines", this);

	/**
	 * Lock Rows
	 * <br/>
	 * Disables Remove on Rows.
	 **/
	private Boolean lockRows = Boolean.valueOf(false);

	/**
	 * Selected Row Id
	 * <br/>
	 * The bizId of the row selected in Rows.
	 **/
	private String selectedRowId;

	/**
	 * Selected Category Id
	 * <br/>
	 * The bizId of the category selected in the first Categories list grid.
	 **/
	private String selectedCategoryId;

	/**
	 * Never Category Id
	 * <br/>
	 * The bizId of the category selected in the second Categories list grid.
	 **/
	private String neverCategoryId;

	/**
	 * Run Human
	 * <br/>
	 * Changing it disables Lock Rows on the client, according to the rowsLocked condition, then runs Human Action.
	 **/
	private Boolean runHuman;

	/**
	 * Run Never
	 * <br/>
	 * Changing it disables Lock Rows on the client, according to the rowsLocked condition, then runs Never Action.
	 **/
	private Boolean runNever;

	/**
	 * Run Meta Never
	 * <br/>
	 * Changing it runs Meta Never.
	 **/
	private Boolean runMetaNever;

	/**
	 * Human Count
	 * <br/>
	 * How many times Human Action or Meta Human has run.
	 **/
	private Integer humanCount = Integer.valueOf(0);

	/**
	 * Never Count
	 * <br/>
	 * How many times Never Action or Meta Never has run.
	 **/
	private Integer neverCount = Integer.valueOf(0);

	/**
	 * Allow Count
	 * <br/>
	 * How many times Meta Allow has run.
	 **/
	private Integer allowCount = Integer.valueOf(0);

	/**
	 * Selected Count
	 * <br/>
	 * How many times Note Selection has run: a selection in Rows or in the first Categories list grid.
	 **/
	private Integer selectedCount = Integer.valueOf(0);

	/**
	 * Add Count
	 * <br/>
	 * How many times a row has been added to Rows (the row bizlet's preExecute Add).
	 **/
	private Integer addCount = Integer.valueOf(0);

	/**
	 * Edit Count
	 * <br/>
	 * How many times a row of Rows has been zoomed into (the row bizlet's preExecute Edit).
	 **/
	private Integer editCount = Integer.valueOf(0);

	/**
	 * Remove Count
	 * <br/>
	 * How many times a row has been removed from Rows (the row bizlet's preExecute Remove).
	 **/
	private Integer removeCount = Integer.valueOf(0);

	/**
	 * Zoom Out Count
	 * <br/>
	 * How many times a row of Rows has been zoomed out of (the row bizlet's preExecute ZoomOut).
	 **/
	private Integer zoomOutCount = Integer.valueOf(0);

	/**
	 * OK Count
	 * <br/>
	 * How many times the fixture has been saved with OK (the fixture bizlet's preExecute OK).
	 **/
	private Integer okCount = Integer.valueOf(0);

	/**
	 * Lookup Edited Count
	 * <br/>
	 * How many times Category's edited handler has run Lookup Edited.
	 **/
	private Integer lookupEditedCount = Integer.valueOf(0);

	/**
	 * Lookup Added Count
	 * <br/>
	 * How many times Category's added handler has run Lookup Added.
	 **/
	private Integer lookupAddedCount = Integer.valueOf(0);

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentGridFixture.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentGridFixture.DOCUMENT_NAME;
	}

	public static AgentGridFixture newInstance() {
		try {
			return KitchensinkDocument.AGENT_GRID_FIXTURE.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
	 * {@link #rows} accessor.
	 * @return	The value.
	 **/
	@XmlElement
	public List<AgentGridFixtureRow> getRows() {
		return rows;
	}

	/**
	 * {@link #rows} accessor.
	 * @param bizId	The bizId of the element in the list.
	 * @return	The value of the element in the list.
	 **/
	public AgentGridFixtureRow getRowsElementById(String bizId) {
		return getElementById(rows, bizId);
	}

	/**
	 * {@link #rows} mutator.
	 * @param bizId	The bizId of the element in the list.
	 * @param element	The new value of the element in the list.
	 **/
	public void setRowsElementById(String bizId, AgentGridFixtureRow element) {
		setElementById(rows, element);
	}

	/**
	 * {@link #rows} add.
	 * @param element	The element to add.
	 **/
	public boolean addRowsElement(AgentGridFixtureRow element) {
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
	public void addRowsElement(int index, AgentGridFixtureRow element) {
		rows.add(index, element);
		element.setParent(this);
	}

	/**
	 * {@link #rows} remove.
	 * @param element	The element to remove.
	 **/
	public boolean removeRowsElement(AgentGridFixtureRow element) {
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
	public AgentGridFixtureRow removeRowsElement(int index) {
		AgentGridFixtureRow result = rows.remove(index);
		result.setParent(null);
		return result;
	}

	/**
	 * {@link #lines} accessor.
	 * @return	The value.
	 **/
	@XmlElement
	public List<AgentGridFixtureLine> getLines() {
		return lines;
	}

	/**
	 * {@link #lines} accessor.
	 * @param bizId	The bizId of the element in the list.
	 * @return	The value of the element in the list.
	 **/
	public AgentGridFixtureLine getLinesElementById(String bizId) {
		return getElementById(lines, bizId);
	}

	/**
	 * {@link #lines} mutator.
	 * @param bizId	The bizId of the element in the list.
	 * @param element	The new value of the element in the list.
	 **/
	public void setLinesElementById(String bizId, AgentGridFixtureLine element) {
		setElementById(lines, element);
	}

	/**
	 * {@link #lines} add.
	 * @param element	The element to add.
	 **/
	public boolean addLinesElement(AgentGridFixtureLine element) {
		boolean result = lines.add(element);
		if (result) {
			element.setParent(this);
		}
		return result;
	}

	/**
	 * {@link #lines} add.
	 * @param index	The index in the list to add the element to.
	 * @param element	The element to add.
	 **/
	public void addLinesElement(int index, AgentGridFixtureLine element) {
		lines.add(index, element);
		element.setParent(this);
	}

	/**
	 * {@link #lines} remove.
	 * @param element	The element to remove.
	 **/
	public boolean removeLinesElement(AgentGridFixtureLine element) {
		boolean result = lines.remove(element);
		if (result) {
			element.setParent(null);
		}
		return result;
	}

	/**
	 * {@link #lines} remove.
	 * @param index	The index in the list to remove the element from.
	 **/
	public AgentGridFixtureLine removeLinesElement(int index) {
		AgentGridFixtureLine result = lines.remove(index);
		result.setParent(null);
		return result;
	}

	/**
	 * {@link #lockRows} accessor.
	 * @return	The value.
	 **/
	public Boolean getLockRows() {
		return lockRows;
	}

	/**
	 * {@link #lockRows} mutator.
	 * @param lockRows	The new value.
	 **/
	@XmlElement
	public void setLockRows(Boolean lockRows) {
		preset(lockRowsPropertyName, lockRows);
		this.lockRows = lockRows;
	}

	/**
	 * {@link #selectedRowId} accessor.
	 * @return	The value.
	 **/
	public String getSelectedRowId() {
		return selectedRowId;
	}

	/**
	 * {@link #selectedRowId} mutator.
	 * @param selectedRowId	The new value.
	 **/
	@XmlElement
	public void setSelectedRowId(String selectedRowId) {
		preset(selectedRowIdPropertyName, selectedRowId);
		this.selectedRowId = selectedRowId;
	}

	/**
	 * {@link #selectedCategoryId} accessor.
	 * @return	The value.
	 **/
	public String getSelectedCategoryId() {
		return selectedCategoryId;
	}

	/**
	 * {@link #selectedCategoryId} mutator.
	 * @param selectedCategoryId	The new value.
	 **/
	@XmlElement
	public void setSelectedCategoryId(String selectedCategoryId) {
		preset(selectedCategoryIdPropertyName, selectedCategoryId);
		this.selectedCategoryId = selectedCategoryId;
	}

	/**
	 * {@link #neverCategoryId} accessor.
	 * @return	The value.
	 **/
	public String getNeverCategoryId() {
		return neverCategoryId;
	}

	/**
	 * {@link #neverCategoryId} mutator.
	 * @param neverCategoryId	The new value.
	 **/
	@XmlElement
	public void setNeverCategoryId(String neverCategoryId) {
		preset(neverCategoryIdPropertyName, neverCategoryId);
		this.neverCategoryId = neverCategoryId;
	}

	/**
	 * {@link #runHuman} accessor.
	 * @return	The value.
	 **/
	public Boolean getRunHuman() {
		return runHuman;
	}

	/**
	 * {@link #runHuman} mutator.
	 * @param runHuman	The new value.
	 **/
	@XmlElement
	public void setRunHuman(Boolean runHuman) {
		preset(runHumanPropertyName, runHuman);
		this.runHuman = runHuman;
	}

	/**
	 * {@link #runNever} accessor.
	 * @return	The value.
	 **/
	public Boolean getRunNever() {
		return runNever;
	}

	/**
	 * {@link #runNever} mutator.
	 * @param runNever	The new value.
	 **/
	@XmlElement
	public void setRunNever(Boolean runNever) {
		preset(runNeverPropertyName, runNever);
		this.runNever = runNever;
	}

	/**
	 * {@link #runMetaNever} accessor.
	 * @return	The value.
	 **/
	public Boolean getRunMetaNever() {
		return runMetaNever;
	}

	/**
	 * {@link #runMetaNever} mutator.
	 * @param runMetaNever	The new value.
	 **/
	@XmlElement
	public void setRunMetaNever(Boolean runMetaNever) {
		preset(runMetaNeverPropertyName, runMetaNever);
		this.runMetaNever = runMetaNever;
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
	 * {@link #neverCount} accessor.
	 * @return	The value.
	 **/
	public Integer getNeverCount() {
		return neverCount;
	}

	/**
	 * {@link #neverCount} mutator.
	 * @param neverCount	The new value.
	 **/
	@XmlElement
	public void setNeverCount(Integer neverCount) {
		preset(neverCountPropertyName, neverCount);
		this.neverCount = neverCount;
	}

	/**
	 * {@link #allowCount} accessor.
	 * @return	The value.
	 **/
	public Integer getAllowCount() {
		return allowCount;
	}

	/**
	 * {@link #allowCount} mutator.
	 * @param allowCount	The new value.
	 **/
	@XmlElement
	public void setAllowCount(Integer allowCount) {
		preset(allowCountPropertyName, allowCount);
		this.allowCount = allowCount;
	}

	/**
	 * {@link #selectedCount} accessor.
	 * @return	The value.
	 **/
	public Integer getSelectedCount() {
		return selectedCount;
	}

	/**
	 * {@link #selectedCount} mutator.
	 * @param selectedCount	The new value.
	 **/
	@XmlElement
	public void setSelectedCount(Integer selectedCount) {
		preset(selectedCountPropertyName, selectedCount);
		this.selectedCount = selectedCount;
	}

	/**
	 * {@link #addCount} accessor.
	 * @return	The value.
	 **/
	public Integer getAddCount() {
		return addCount;
	}

	/**
	 * {@link #addCount} mutator.
	 * @param addCount	The new value.
	 **/
	@XmlElement
	public void setAddCount(Integer addCount) {
		preset(addCountPropertyName, addCount);
		this.addCount = addCount;
	}

	/**
	 * {@link #editCount} accessor.
	 * @return	The value.
	 **/
	public Integer getEditCount() {
		return editCount;
	}

	/**
	 * {@link #editCount} mutator.
	 * @param editCount	The new value.
	 **/
	@XmlElement
	public void setEditCount(Integer editCount) {
		preset(editCountPropertyName, editCount);
		this.editCount = editCount;
	}

	/**
	 * {@link #removeCount} accessor.
	 * @return	The value.
	 **/
	public Integer getRemoveCount() {
		return removeCount;
	}

	/**
	 * {@link #removeCount} mutator.
	 * @param removeCount	The new value.
	 **/
	@XmlElement
	public void setRemoveCount(Integer removeCount) {
		preset(removeCountPropertyName, removeCount);
		this.removeCount = removeCount;
	}

	/**
	 * {@link #zoomOutCount} accessor.
	 * @return	The value.
	 **/
	public Integer getZoomOutCount() {
		return zoomOutCount;
	}

	/**
	 * {@link #zoomOutCount} mutator.
	 * @param zoomOutCount	The new value.
	 **/
	@XmlElement
	public void setZoomOutCount(Integer zoomOutCount) {
		preset(zoomOutCountPropertyName, zoomOutCount);
		this.zoomOutCount = zoomOutCount;
	}

	/**
	 * {@link #okCount} accessor.
	 * @return	The value.
	 **/
	public Integer getOkCount() {
		return okCount;
	}

	/**
	 * {@link #okCount} mutator.
	 * @param okCount	The new value.
	 **/
	@XmlElement
	public void setOkCount(Integer okCount) {
		preset(okCountPropertyName, okCount);
		this.okCount = okCount;
	}

	/**
	 * {@link #lookupEditedCount} accessor.
	 * @return	The value.
	 **/
	public Integer getLookupEditedCount() {
		return lookupEditedCount;
	}

	/**
	 * {@link #lookupEditedCount} mutator.
	 * @param lookupEditedCount	The new value.
	 **/
	@XmlElement
	public void setLookupEditedCount(Integer lookupEditedCount) {
		preset(lookupEditedCountPropertyName, lookupEditedCount);
		this.lookupEditedCount = lookupEditedCount;
	}

	/**
	 * {@link #lookupAddedCount} accessor.
	 * @return	The value.
	 **/
	public Integer getLookupAddedCount() {
		return lookupAddedCount;
	}

	/**
	 * {@link #lookupAddedCount} mutator.
	 * @param lookupAddedCount	The new value.
	 **/
	@XmlElement
	public void setLookupAddedCount(Integer lookupAddedCount) {
		preset(lookupAddedCountPropertyName, lookupAddedCount);
		this.lookupAddedCount = lookupAddedCount;
	}

	/**
	 * Lock Rows is set, so Rows cannot remove.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isRowsLocked() {
		return (Boolean.TRUE.equals(getLockRows()));
	}

	/**
	 * {@link #isRowsLocked} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotRowsLocked() {
		return (! isRowsLocked());
	}
}
