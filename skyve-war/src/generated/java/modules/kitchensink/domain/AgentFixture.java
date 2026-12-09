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
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Enumeration;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.domain.types.jaxb.Decimal2Mapper;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.util.Util;

/**
 * Agent Fixture
 * <br/>
 * Persistent Kitchen Sink fixture for the agent conversation engine: one edit view with a deliberate case
			for each thing a conversation must handle, modelled on a Biz Hub Apps expense claim.

			Kind is a combo. Category is a lookup description over qAgentFixtureCategories, filtered to the fixture's
			Kind, so a category is offered only if it is active and of the fixture's kind. Amount rerenders the view when
			it is left (clientValidation off): AgentFixtureBizlet.preRerender then sets the disabled Amount Ex Tax and
			Amount Tax from the category's tax rate (10 percent with no category), as ExpenseClaimBizlet does.
			Reference is disabled while Locked is set. Notes is invisible unless Show Notes is set. Internal Code is an
			attribute that is not on the view. Approve is on the toolbar only while the fixture is approvable (not yet
			approved, an amount above zero and a category), and sets the disabled Approved. The business key names the
			claim by its reference and amount ("Claim R-1 for 22.00"), so a delete confirmation says which claim it is.
			Flagged runs the server action Mark Reviewed from its change handler, which counts in the disabled Reviewed
			Count. Priority disables Priority Target on the client when it changes, according to the referenceLocked
			condition (a setDisabled target must be a boolean).
			For the observation: Approve asks to be confirmed, Amount has help on the view, Reference has a label of its own
			on the view ("Claim Reference"), and Show Notes, Notes, Priority and Priority Target are in a second form with
			the border title "Notes and Priority".
 * 
 * @depend - - - Kind
 * @navhas n category 0..1 AgentFixtureCategory
 * @stereotype "persistent"
 */
@XmlType
@XmlRootElement
@Generated(value = "org.skyve.impl.generate.OverridableDomainGenerator")
public class AgentFixture extends AbstractPersistentBean {
	/**
	 * For Serialization
	 * @hidden
	 */
	private static final long serialVersionUID = 1L;

	/** @hidden */
	public static final String MODULE_NAME = "kitchensink";

	/** @hidden */
	public static final String DOCUMENT_NAME = "AgentFixture";

	/** @hidden */
	public static final String kindPropertyName = "kind";

	/** @hidden */
	public static final String categoryPropertyName = "category";

	/** @hidden */
	public static final String amountPropertyName = "amount";

	/** @hidden */
	public static final String amountExTaxPropertyName = "amountExTax";

	/** @hidden */
	public static final String amountTaxPropertyName = "amountTax";

	/** @hidden */
	public static final String lockedPropertyName = "locked";

	/** @hidden */
	public static final String referencePropertyName = "reference";

	/** @hidden */
	public static final String showNotesPropertyName = "showNotes";

	/** @hidden */
	public static final String notesPropertyName = "notes";

	/** @hidden */
	public static final String internalCodePropertyName = "internalCode";

	/** @hidden */
	public static final String approvedPropertyName = "approved";

	/** @hidden */
	public static final String flaggedPropertyName = "flagged";

	/** @hidden */
	public static final String reviewedCountPropertyName = "reviewedCount";

	/** @hidden */
	public static final String priorityPropertyName = "priority";

	/** @hidden */
	public static final String priorityTargetPropertyName = "priorityTarget";

	/**
	 * Kind
	 * <br/>
	 * Chooses which categories Category offers.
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
	 * Kind
	 * <br/>
	 * Chooses which categories Category offers.
	 **/
	private Kind kind;

	/**
	 * Category
	 * <br/>
	 * A category that is active and of this fixture's Kind. Its tax rate and Taxable decide the tax on Amount.
	 **/
	private AgentFixtureCategory category = null;

	/**
	 * Amount
	 * <br/>
	 * The amount including tax. Leaving it rerenders the view, which sets Amount Ex Tax and Amount Tax.
	 **/
	private Decimal2 amount;

	/**
	 * Amount Ex Tax
	 * <br/>
	 * Set from Amount by the bizlet's preRerender.
	 **/
	private Decimal2 amountExTax;

	/**
	 * Amount Tax
	 * <br/>
	 * Set from Amount by the bizlet's preRerender.
	 **/
	private Decimal2 amountTax;

	/**
	 * Locked
	 * <br/>
	 * Disables Reference.
	 **/
	private Boolean locked;

	/**
	 * Reference
	 * <br/>
	 * Disabled while the fixture is locked.
	 **/
	private String reference;

	/**
	 * Show Notes
	 * <br/>
	 * Shows Notes.
	 **/
	private Boolean showNotes;

	/**
	 * Notes
	 * <br/>
	 * Invisible unless Show Notes is set.
	 **/
	private String notes;

	/**
	 * Internal Code
	 * <br/>
	 * An attribute of the document that is not on the view.
	 **/
	private String internalCode;

	/**
	 * Approved
	 * <br/>
	 * Set by the Approve action.
	 **/
	private Boolean approved = Boolean.valueOf(false);

	/**
	 * Flagged
	 * <br/>
	 * Changing it runs the server action Mark Reviewed.
	 **/
	private Boolean flagged;

	/**
	 * Reviewed Count
	 * <br/>
	 * How many times Mark Reviewed has run.
	 **/
	private Integer reviewedCount = Integer.valueOf(0);

	/**
	 * Priority
	 * <br/>
	 * Changing it runs a client-only handler that disables Priority Target, according to the referenceLocked condition.
	 **/
	private Boolean priority;

	/**
	 * Priority Target
	 * <br/>
	 * Nothing reads this. It is what Priority's client-only change handler disables, according to the referenceLocked condition. It is a checkbox because only a boolean attribute can be the target of a setDisabled event action.
	 **/
	private Boolean priorityTarget;

	@Override
	@XmlTransient
	public String getBizModule() {
		return AgentFixture.MODULE_NAME;
	}

	@Override
	@XmlTransient
	public String getBizDocument() {
		return AgentFixture.DOCUMENT_NAME;
	}

	public static AgentFixture newInstance() {
		try {
			return KitchensinkDocument.AGENT_FIXTURE.toDocument(CORE.getUser().getCustomer()).newInstance(CORE.getUser());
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
String claimReference = getReference();
			org.skyve.domain.types.Decimal2 claimAmount = getAmount();
			return ((claimReference == null) ? "Claim" : ("Claim " + claimReference)) +
					((claimAmount == null) ? "" : (" for " + claimAmount));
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
	 * {@link #amountExTax} accessor.
	 * @return	The value.
	 **/
	public Decimal2 getAmountExTax() {
		return amountExTax;
	}

	/**
	 * {@link #amountExTax} mutator.
	 * @param amountExTax	The new value.
	 **/
	@XmlElement
	@XmlJavaTypeAdapter(Decimal2Mapper.class)
	public void setAmountExTax(Decimal2 amountExTax) {
		preset(amountExTaxPropertyName, amountExTax);
		this.amountExTax = amountExTax;
	}

	/**
	 * {@link #amountTax} accessor.
	 * @return	The value.
	 **/
	public Decimal2 getAmountTax() {
		return amountTax;
	}

	/**
	 * {@link #amountTax} mutator.
	 * @param amountTax	The new value.
	 **/
	@XmlElement
	@XmlJavaTypeAdapter(Decimal2Mapper.class)
	public void setAmountTax(Decimal2 amountTax) {
		preset(amountTaxPropertyName, amountTax);
		this.amountTax = amountTax;
	}

	/**
	 * {@link #locked} accessor.
	 * @return	The value.
	 **/
	public Boolean getLocked() {
		return locked;
	}

	/**
	 * {@link #locked} mutator.
	 * @param locked	The new value.
	 **/
	@XmlElement
	public void setLocked(Boolean locked) {
		preset(lockedPropertyName, locked);
		this.locked = locked;
	}

	/**
	 * {@link #reference} accessor.
	 * @return	The value.
	 **/
	public String getReference() {
		return reference;
	}

	/**
	 * {@link #reference} mutator.
	 * @param reference	The new value.
	 **/
	@XmlElement
	public void setReference(String reference) {
		preset(referencePropertyName, reference);
		this.reference = reference;
	}

	/**
	 * {@link #showNotes} accessor.
	 * @return	The value.
	 **/
	public Boolean getShowNotes() {
		return showNotes;
	}

	/**
	 * {@link #showNotes} mutator.
	 * @param showNotes	The new value.
	 **/
	@XmlElement
	public void setShowNotes(Boolean showNotes) {
		preset(showNotesPropertyName, showNotes);
		this.showNotes = showNotes;
	}

	/**
	 * {@link #notes} accessor.
	 * @return	The value.
	 **/
	public String getNotes() {
		return notes;
	}

	/**
	 * {@link #notes} mutator.
	 * @param notes	The new value.
	 **/
	@XmlElement
	public void setNotes(String notes) {
		preset(notesPropertyName, notes);
		this.notes = notes;
	}

	/**
	 * {@link #internalCode} accessor.
	 * @return	The value.
	 **/
	public String getInternalCode() {
		return internalCode;
	}

	/**
	 * {@link #internalCode} mutator.
	 * @param internalCode	The new value.
	 **/
	@XmlElement
	public void setInternalCode(String internalCode) {
		preset(internalCodePropertyName, internalCode);
		this.internalCode = internalCode;
	}

	/**
	 * {@link #approved} accessor.
	 * @return	The value.
	 **/
	public Boolean getApproved() {
		return approved;
	}

	/**
	 * {@link #approved} mutator.
	 * @param approved	The new value.
	 **/
	@XmlElement
	public void setApproved(Boolean approved) {
		preset(approvedPropertyName, approved);
		this.approved = approved;
	}

	/**
	 * {@link #flagged} accessor.
	 * @return	The value.
	 **/
	public Boolean getFlagged() {
		return flagged;
	}

	/**
	 * {@link #flagged} mutator.
	 * @param flagged	The new value.
	 **/
	@XmlElement
	public void setFlagged(Boolean flagged) {
		preset(flaggedPropertyName, flagged);
		this.flagged = flagged;
	}

	/**
	 * {@link #reviewedCount} accessor.
	 * @return	The value.
	 **/
	public Integer getReviewedCount() {
		return reviewedCount;
	}

	/**
	 * {@link #reviewedCount} mutator.
	 * @param reviewedCount	The new value.
	 **/
	@XmlElement
	public void setReviewedCount(Integer reviewedCount) {
		preset(reviewedCountPropertyName, reviewedCount);
		this.reviewedCount = reviewedCount;
	}

	/**
	 * {@link #priority} accessor.
	 * @return	The value.
	 **/
	public Boolean getPriority() {
		return priority;
	}

	/**
	 * {@link #priority} mutator.
	 * @param priority	The new value.
	 **/
	@XmlElement
	public void setPriority(Boolean priority) {
		preset(priorityPropertyName, priority);
		this.priority = priority;
	}

	/**
	 * {@link #priorityTarget} accessor.
	 * @return	The value.
	 **/
	public Boolean getPriorityTarget() {
		return priorityTarget;
	}

	/**
	 * {@link #priorityTarget} mutator.
	 * @param priorityTarget	The new value.
	 **/
	@XmlElement
	public void setPriorityTarget(Boolean priorityTarget) {
		preset(priorityTargetPropertyName, priorityTarget);
		this.priorityTarget = priorityTarget;
	}

	/**
	 * Not yet approved, Amount is above zero and a Category is chosen, so the Approve action is offered.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isApprovable() {
		return ((! Boolean.TRUE.equals(getApproved())) && getAmount() != null && getAmount().compareTo(org.skyve.domain.types.Decimal2.ZERO) > 0 && getCategory() != null);
	}

	/**
	 * {@link #isApprovable} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotApprovable() {
		return (! isApprovable());
	}

	/**
	 * Locked is set, so Reference is disabled.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isReferenceLocked() {
		return (Boolean.TRUE.equals(getLocked()));
	}

	/**
	 * {@link #isReferenceLocked} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotReferenceLocked() {
		return (! isReferenceLocked());
	}

	/**
	 * Show Notes is set, so Notes is shown.
	 *
	 * @return The condition
	 */
	@XmlTransient
	public boolean isShowingNotes() {
		return (Boolean.TRUE.equals(getShowNotes()));
	}

	/**
	 * {@link #isShowingNotes} negation.
	 *
	 * @return The negated condition
	 */
	public boolean isNotShowingNotes() {
		return (! isShowingNotes());
	}
}
