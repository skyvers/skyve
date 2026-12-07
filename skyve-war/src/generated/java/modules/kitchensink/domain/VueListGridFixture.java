package modules.kitchensink.domain;

import jakarta.annotation.Generated;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.domain.AbstractTransientBean;

/**
 * Vue List Grid Fixture
 * <br/>
 * Non-persistent Kitchen Sink fixture for the Vue list grid's regression suite (sail/kitchenSink/vueListGrid.suite.xml).

			Make Rows makes a set of list attributes tagged with the tag (in their Id attribute), with numbers that
			give known summaries, a bold markup value, a memo and, on the first row, an image. Delete Rows deletes them.
			Its view lists the tagged rows in embedded Vue list grids, each with its own query so that their saved
			states are apart: one with filter parameters and disable conditions, one with a selected action, one with
			a parameter and every tool hidden, and an aggregate one.
 * 
 * @stereotype "transient"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class VueListGridFixture extends AbstractTransientBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "VueListGridFixture";

	/** @hidden */
	public static final String tagPropertyName = "tag";

	/** @hidden */
	public static final String rowCountPropertyName = "rowCount";

	/** @hidden */
	public static final String outcomePropertyName = "outcome";

	/** @hidden */
	public static final String disableAddPropertyName = "disableAdd";

	/** @hidden */
	public static final String disableZoomPropertyName = "disableZoom";

	/** @hidden */
	public static final String disableGridPropertyName = "disableGrid";

	/** @hidden */
	public static final String selectedRowIdPropertyName = "selectedRowId";

	/** @hidden */
	public static final String selectionsPropertyName = "selections";

	/**
	 * Tag
	 * <br/>
	 * Tags the rows that Make Rows makes, Delete Rows deletes and the grids list.
	 **/
	private String tag;

	/**
	 * Row Count
	 * <br/>
	 * How many rows Make Rows makes.
	 **/
	private Integer rowCount = Integer.valueOf(12);

	/**
	 * Outcome
	 * <br/>
	 * What Make Rows or Delete Rows did.
	 **/
	private String outcome;

	/**
	 * Disable Add
	 * <br/>
	 * Disables New in the grid of rows with conditions.
	 **/
	private Boolean disableAdd = Boolean.valueOf(false);

	/**
	 * Disable Zoom
	 * <br/>
	 * Disables zooming into a row of the grid of rows with conditions.
	 **/
	private Boolean disableZoom = Boolean.valueOf(false);

	/**
	 * Disable Grid
	 * <br/>
	 * Disables the grid of rows with conditions, which disables its New.
	 **/
	private Boolean disableGrid = Boolean.valueOf(false);

	/**
	 * Selected Row Id
	 * <br/>
	 * The bizId of the row selected in the grid with a selected action.
	 **/
	private String selectedRowId;

	/**
	 * Selections
	 * <br/>
	 * How many times the selected action ran: each selection and each unselection.
	 **/
	private Integer selections = Integer.valueOf(0);

	@Override
	@XmlTransient
	public String getBizModule() {
		return VueListGridFixture.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return VueListGridFixture.DOCUMENT_NAME;
	}

	public static VueListGridFixture newInstance() {
		try {
			return KitchensinkDocument.VUE_LIST_GRID_FIXTURE.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
			return org.skyve.util.Binder.formatMessage("Vue List Grid Fixture", this);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			return "Unknown";
		}
	}

	/**
	 * {@link #tag} accessor.
	 * @return	The value.
	 **/
	public String getTag() {
		return tag;
	}

	/**
	 * {@link #tag} mutator.
	 * @param tag	The new value.
	 **/
	@XmlElement
	public void setTag(String tag) {
		preset(tagPropertyName, tag);
		this.tag = tag;
	}

	/**
	 * {@link #rowCount} accessor.
	 * @return	The value.
	 **/
	public Integer getRowCount() {
		return rowCount;
	}

	/**
	 * {@link #rowCount} mutator.
	 * @param rowCount	The new value.
	 **/
	@XmlElement
	public void setRowCount(Integer rowCount) {
		preset(rowCountPropertyName, rowCount);
		this.rowCount = rowCount;
	}

	/**
	 * {@link #outcome} accessor.
	 * @return	The value.
	 **/
	public String getOutcome() {
		return outcome;
	}

	/**
	 * {@link #outcome} mutator.
	 * @param outcome	The new value.
	 **/
	@XmlElement
	public void setOutcome(String outcome) {
		preset(outcomePropertyName, outcome);
		this.outcome = outcome;
	}

	/**
	 * {@link #disableAdd} accessor.
	 * @return	The value.
	 **/
	public Boolean getDisableAdd() {
		return disableAdd;
	}

	/**
	 * {@link #disableAdd} mutator.
	 * @param disableAdd	The new value.
	 **/
	@XmlElement
	public void setDisableAdd(Boolean disableAdd) {
		preset(disableAddPropertyName, disableAdd);
		this.disableAdd = disableAdd;
	}

	/**
	 * {@link #disableZoom} accessor.
	 * @return	The value.
	 **/
	public Boolean getDisableZoom() {
		return disableZoom;
	}

	/**
	 * {@link #disableZoom} mutator.
	 * @param disableZoom	The new value.
	 **/
	@XmlElement
	public void setDisableZoom(Boolean disableZoom) {
		preset(disableZoomPropertyName, disableZoom);
		this.disableZoom = disableZoom;
	}

	/**
	 * {@link #disableGrid} accessor.
	 * @return	The value.
	 **/
	public Boolean getDisableGrid() {
		return disableGrid;
	}

	/**
	 * {@link #disableGrid} mutator.
	 * @param disableGrid	The new value.
	 **/
	@XmlElement
	public void setDisableGrid(Boolean disableGrid) {
		preset(disableGridPropertyName, disableGrid);
		this.disableGrid = disableGrid;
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
	 * {@link #selections} accessor.
	 * @return	The value.
	 **/
	public Integer getSelections() {
		return selections;
	}

	/**
	 * {@link #selections} mutator.
	 * @param selections	The new value.
	 **/
	@XmlElement
	public void setSelections(Integer selections) {
		preset(selectionsPropertyName, selections);
		this.selections = selections;
	}

	/**
	 * Disable Add is set.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isAddDisabled() {
		return (Boolean.TRUE.equals(getDisableAdd()));
	}

	/**
	 * {@link #isAddDisabled} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotAddDisabled() {
		return (! isAddDisabled());
	}

	/**
	 * Disable Grid is set.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isGridDisabled() {
		return (Boolean.TRUE.equals(getDisableGrid()));
	}

	/**
	 * {@link #isGridDisabled} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotGridDisabled() {
		return (! isGridDisabled());
	}

	/**
	 * Disable Zoom is set.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isZoomDisabled() {
		return (Boolean.TRUE.equals(getDisableZoom()));
	}

	/**
	 * {@link #isZoomDisabled} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotZoomDisabled() {
		return (! isZoomDisabled());
	}
}
