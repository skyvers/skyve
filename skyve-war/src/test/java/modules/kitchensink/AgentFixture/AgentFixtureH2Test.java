package modules.kitchensink.AgentFixture;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.io.InputStream;
import java.math.BigDecimal;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.xpath.XPathConstants;
import javax.xml.xpath.XPathFactory;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.view.ActionAvailability;
import org.skyve.impl.metadata.view.ActionAvailability.Offer;
import org.skyve.impl.metadata.view.ViewGuard;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.widget.bound.AbstractBound;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;
import org.w3c.dom.Document;
import org.w3c.dom.Node;

import modules.kitchensink.AgentFixture.actions.Approve;
import modules.kitchensink.AgentFixture.actions.MarkReviewed;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentFixtureCategory.Kind;
import util.AbstractH2Test;

/**
 * Tests the agent fixture's tax calculation on rerender, its actions and conditions, and the query that lists the
 * categories its Category offers.
 */
@SuppressWarnings("static-method")
class AgentFixtureH2Test extends AbstractH2Test {
	/** A web context for the bizlet, which does not use it. */
	private static final WebContext WEB_CONTEXT = mock(WebContext.class);
	/** The UX/UI the edit view is chosen for: the generic view, as there is no other. */
	private static final String UX_UI = "desktop";

	/** Returns an unsaved category. */
	private static AgentFixtureCategory category(String name, Kind kind, String taxRate, boolean taxable, boolean active) {
		AgentFixtureCategory result = AgentFixtureCategory.newInstance();
		result.setName(name);
		result.setKind(kind);
		result.setTaxRate((taxRate == null) ? null : new Decimal5(taxRate));
		result.setTaxable(Boolean.valueOf(taxable));
		result.setActive(Boolean.valueOf(active));
		return result;
	}

	/** Returns a new fixture with the amount and category, after the bizlet has been sent a rerender from the source. */
	private static AgentFixture rerender(String amount, AgentFixtureCategory category, String source) throws Exception {
		AgentFixture fixture = AgentFixture.newInstance();
		fixture.setAmount((amount == null) ? null : new Decimal2(amount));
		fixture.setCategory(category);
		new AgentFixtureBizlet().preRerender(source, fixture, WEB_CONTEXT);
		return fixture;
	}

	/** Asserts the fixture's ex tax and tax amounts. */
	private static void assertTax(AgentFixture fixture, String exTax, String tax) {
		Decimal2 actualExTax = fixture.getAmountExTax();
		Decimal2 actualTax = fixture.getAmountTax();
		assertAll(() -> assertEquals(new BigDecimal(exTax), (actualExTax == null) ? null : actualExTax.bigDecimalValue(), "ex tax"),
					() -> assertEquals(new BigDecimal(tax), (actualTax == null) ? null : actualTax.bigDecimalValue(), "tax"));
	}

	/** A taxable category taxes the amount at its rate. */
	@Test
	void taxableCategoryTaxesAtItsRate() throws Exception {
		assertTax(rerender("22.00", category("Fares", Kind.travel, "0.10000", true, true), AgentFixture.amountPropertyName), "20.00", "2.00");
	}

	/** Ex tax is rounded to 2 places and tax is what is left. */
	@Test
	void ratesRoundHalfUp() throws Exception {
		// 10.00 / 1.15 = 8.6956... ex tax, 1.30 tax; 0.05 / 1.5 = 0.0333... rounds to 0.03
		AgentFixture fixture = rerender("10.00", category("Fares", Kind.travel, "0.15000", true, true), AgentFixture.amountPropertyName);
		AgentFixture small = rerender("0.05", category("Bus", Kind.travel, "0.50000", true, true), AgentFixture.amountPropertyName);
		assertAll(() -> assertTax(fixture, "8.70", "1.30"), () -> assertTax(small, "0.03", "0.02"));
	}

	/** A tie rounds up, not to even or down. */
	@Test
	void halfBoundaryRoundsUp() throws Exception {
		// 0.05 / 2.00 = 0.025 exactly: half up gives 0.03 (half even or half down would give 0.02)
		assertTax(rerender("0.05", category("Fares", Kind.travel, "1.00000", true, true), AgentFixture.amountPropertyName), "0.03", "0.02");
	}

	/** A category that is not taxable leaves the amount as it is. */
	@Test
	void notTaxableCategoryHasNoTax() throws Exception {
		assertTax(rerender("22.00", category("Gifts", Kind.office, "0.10000", false, true), AgentFixture.amountPropertyName), "22.00", "0.00");
	}

	/** With no category the rate is 10 percent. */
	@Test
	void noCategoryTaxesAtTenPercent() throws Exception {
		assertTax(rerender("22.00", null, AgentFixture.amountPropertyName), "20.00", "2.00");
	}

	/** A category with no tax rate is taxed at 10 percent. */
	@Test
	void categoryWithNoRateTaxesAtTenPercent() throws Exception {
		assertTax(rerender("22.00", category("Pens", Kind.office, null, true, true), AgentFixture.amountPropertyName), "20.00", "2.00");
	}

	/** A null amount clears both tax amounts. */
	@Test
	void nullAmountClearsBoth() throws Exception {
		AgentFixture fixture = AgentFixture.newInstance();
		fixture.setAmountExTax(new Decimal2("1.00"));
		fixture.setAmountTax(new Decimal2("0.10"));
		new AgentFixtureBizlet().preRerender(AgentFixture.amountPropertyName, fixture, WEB_CONTEXT);
		Decimal2 exTax = fixture.getAmountExTax();
		Decimal2 tax = fixture.getAmountTax();
		assertAll(() -> assertNull(exTax), () -> assertNull(tax));
	}

	/** A rerender from another widget does not calculate the tax. */
	@Test
	void otherSourcesLeaveTheTaxAlone() throws Exception {
		AgentFixture fixture = rerender("22.00", null, AgentFixture.kindPropertyName);
		Decimal2 exTax = fixture.getAmountExTax();
		Decimal2 tax = fixture.getAmountTax();
		assertAll(() -> assertNull(exTax), () -> assertNull(tax));
	}

	/** Approve sets Approved. */
	@Test
	void approveSetsApproved() {
		AgentFixture fixture = AgentFixture.newInstance();
		Boolean before = fixture.getApproved();
		new Approve().execute(fixture, null);
		Boolean after = fixture.getApproved();
		assertAll(() -> assertEquals(Boolean.FALSE, before), () -> assertEquals(Boolean.TRUE, after));
	}

	/** Mark Reviewed adds one each time, from the default 0. */
	@Test
	void markReviewedCountsFromZero() {
		AgentFixture fixture = AgentFixture.newInstance();
		Integer before = fixture.getReviewedCount();
		new MarkReviewed().execute(fixture, null);
		new MarkReviewed().execute(fixture, null);
		Integer after = fixture.getReviewedCount();
		assertAll(() -> assertEquals(Integer.valueOf(0), before), () -> assertEquals(Integer.valueOf(2), after));
	}

	/** Mark Reviewed counts from a null Reviewed Count as 0. */
	@Test
	void markReviewedCountsFromNull() {
		AgentFixture fixture = AgentFixture.newInstance();
		fixture.setReviewedCount(null);
		new MarkReviewed().execute(fixture, null);
		assertEquals(Integer.valueOf(1), fixture.getReviewedCount());
	}

	/** The referenceLocked condition holds when Locked is set. */
	@Test
	void lockedConditionFollowsLocked() {
		AgentFixture fixture = AgentFixture.newInstance();
		boolean unlocked = fixture.isReferenceLocked();
		fixture.setLocked(Boolean.TRUE);
		boolean locked = fixture.isReferenceLocked();
		assertAll(() -> assertFalse(unlocked), () -> assertTrue(locked));
	}

	/** The showingNotes condition holds when Show Notes is set. */
	@Test
	void showingNotesConditionFollowsShowNotes() {
		AgentFixture fixture = AgentFixture.newInstance();
		boolean hidden = fixture.isShowingNotes();
		fixture.setShowNotes(Boolean.TRUE);
		boolean shown = fixture.isShowingNotes();
		assertAll(() -> assertFalse(hidden), () -> assertTrue(shown));
	}

	/** The approvable condition needs an amount above zero and a category, and holds no longer once approved. */
	@Test
	void approvableNeedsAPositiveAmountAndACategoryAndNoApproval() {
		AgentFixture fixture = AgentFixture.newInstance();
		boolean empty = fixture.isApprovable();
		fixture.setAmount(new Decimal2("5.00"));
		boolean noCategory = fixture.isApprovable();
		fixture.setCategory(category("Fares", Kind.travel, "0.10000", true, true));
		boolean complete = fixture.isApprovable();
		fixture.setApproved(Boolean.TRUE);
		boolean approved = fixture.isApprovable();
		fixture.setApproved(Boolean.FALSE);
		fixture.setAmount(Decimal2.ZERO);
		boolean zero = fixture.isApprovable();
		assertAll(() -> assertFalse(empty), () -> assertFalse(noCategory), () -> assertTrue(complete),
					() -> assertFalse(approved, "approved"), () -> assertFalse(zero));
	}

	/** The business key names the claim by its reference and amount, as far as it has them. */
	@Test
	void theBizKeyNamesTheClaimByItsReferenceAndAmount() {
		AgentFixture fixture = AgentFixture.newInstance();
		String empty = fixture.getBizKey();
		fixture.setAmount(new Decimal2("22.00"));
		String amountOnly = fixture.getBizKey();
		fixture.setReference("R-1");
		String both = fixture.getBizKey();
		fixture.setAmount(null);
		String referenceOnly = fixture.getBizKey();
		assertAll(() -> assertEquals("Claim", empty), () -> assertEquals("Claim for 22.00", amountOnly),
					() -> assertEquals("Claim R-1 for 22.00", both), () -> assertEquals("Claim R-1", referenceOnly));
	}

	/** The categories query lists the active categories only, by name. */
	@Test
	void categoriesQueryListsOnlyActiveCategoriesByName() {
		Persistence persistence = CORE.getPersistence();
		persistence.save(category("Zebra fares", Kind.travel, "0.10000", true, true));
		persistence.save(category("Retired", Kind.travel, "0.10000", true, false));
		persistence.save(category("Aardvark pens", Kind.office, "0.10000", true, true));
		Customer customer = CORE.getCustomer();
		MetaDataQueryDefinition query = Objects.requireNonNull(customer.getModule(AgentFixture.MODULE_NAME).getMetaDataQuery("qAgentFixtureCategories"));
		List<String> names = query.constructDocumentQuery(null, null).projectedResults().stream()
								.map(row -> (String) BindUtil.get(row, AgentFixtureCategory.namePropertyName)).toList();
		assertEquals(List.of("Aardvark pens", "Zebra fares"), names);
	}

	/**
	 * Returns the number of nodes the XPath selects in the edit view's metadata.
	 *
	 * @param xpath	the expression, over the view's elements in the view namespace
	 * @return	the count
	 * @throws Exception	if the view cannot be read or the expression is invalid
	 */
	private static int count(String xpath) throws Exception {
		try (InputStream in = Objects.requireNonNull(AgentFixtureH2Test.class.getResourceAsStream("/modules/kitchensink/AgentFixture/views/edit.xml"))) {
			DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
			factory.setNamespaceAware(false);
			Document view = factory.newDocumentBuilder().parse(in);
			Node nodes = (Node) XPathFactory.newInstance().newXPath().evaluate("/view", view, XPathConstants.NODE);
			Double result = (Double) XPathFactory.newInstance().newXPath().evaluate("count(" + xpath + ")", nodes, XPathConstants.NUMBER);
			return result.intValue();
		}
	}

	/** The edit view has a deliberate case for each thing a conversation must handle. */
	@Test
	void editViewHasEachDeliberateCase() {
		String rerender = "/rerender[@clientValidation='false']";
		assertAll(
			// the lookup offers active categories of the fixture's kind, and rerenders when picked or cleared
			() -> assertEquals(1, count("//lookupDescription[@binding='category' and @query='qAgentFixtureCategories']"
											+ "/filterParameter[@filterBinding='kind' and @operator='equal' and @valueBinding='kind']"), "filter"),
			() -> assertEquals(1, count("//lookupDescription[@binding='category']/onPickedHandlers" + rerender), "picked"),
			() -> assertEquals(1, count("//lookupDescription[@binding='category']/onClearedHandlers" + rerender), "cleared"),
			// kind, locked and show notes rerender so that the conditions and the lookup filter are applied
			() -> assertEquals(1, count("//combo[@binding='kind']/onChangedHandlers" + rerender), "kind"),
			() -> assertEquals(1, count("//checkBox[@binding='locked']/onChangedHandlers" + rerender), "locked"),
			() -> assertEquals(1, count("//checkBox[@binding='showNotes']/onChangedHandlers" + rerender), "show notes"),
			// the amount rerenders on blur
			() -> assertEquals(1, count("//textField[@binding='amount']/onBlurHandlers" + rerender), "amount"),
			// conditions
			() -> assertEquals(1, count("//textField[@binding='reference' and @disabled='referenceLocked']"), "reference"),
			() -> assertEquals(1, count("//textField[@binding='notes' and @visible='showingNotes']"), "notes"),
			() -> assertEquals(1, count("/view/actions/action[@className='Approve' and @visible='approvable']"), "approve"),
			// calculated and counted fields are disabled
			() -> assertEquals(4, count("//*[(@binding='amountExTax' or @binding='amountTax' or @binding='approved' or @binding='reviewedCount') and @enabled='false']"), "disabled"),
			// server and client-only change handlers
			() -> assertEquals(1, count("//checkBox[@binding='flagged']/onChangedHandlers/server[@action='MarkReviewed']"), "flagged"),
			() -> assertEquals(1, count("/view/actions/action[@className='MarkReviewed' and @inActionPanel='false']"), "mark reviewed"),
			() -> assertEquals(1, count("//checkBox[@binding='priority']/onChangedHandlers/setDisabled[@binding='priorityTarget' and @disabled='referenceLocked']"), "priority"),
			// Internal Code is an attribute that is not on the view
			() -> assertEquals(0, count("//*[@binding='internalCode']"), "internal code"));
	}

	/**
	 * The edit view as the repository loads it: Approve asks to be confirmed, Amount has help of its own and Reference a
	 * label of its own, and Show Notes, Notes, Priority and Priority Target are in a second form titled "Notes and
	 * Priority". The guard still finds each moved field on the view (Notes hidden until Show Notes is set), and Approve is
	 * reachable once the fixture is approvable and not once it is approved.
	 */
	@Test
	void editViewCarriesTheObservationCases() {
		Customer customer = CORE.getCustomer();
		User user = CORE.getUser();
		org.skyve.metadata.model.document.Document document = customer.getModule(AgentFixture.MODULE_NAME)
																		.getDocument(customer, AgentFixture.DOCUMENT_NAME);
		ViewImpl view = (ViewImpl) document.getView(UX_UI, customer, ViewType.edit.toString());
		Map<String, FormItem> items = new LinkedHashMap<>();
		Map<String, String> formTitles = new LinkedHashMap<>();
		for (MetaData contained : view.getContained()) {
			if (contained instanceof Form form) {
				for (FormRow row : form.getRows()) {
					for (FormItem item : row.getItems()) {
						if (item.getWidget() instanceof AbstractBound bound) {
							String binding = Objects.requireNonNull(bound.getBinding());
							items.put(binding, item);
							formTitles.put(binding, form.getBorderTitle());
						}
					}
				}
			}
		}
		Action approve = view.getActions().stream()
								.filter(action -> "Approve".equals(action.getResourceName()))
								.findFirst()
								.orElseThrow();
		AgentFixture fixture = AgentFixture.newInstance();
		ViewGuard hiddenNotes = ViewGuard.guard(user, document, view, UX_UI, fixture);
		fixture.setShowNotes(Boolean.TRUE);
		fixture.setAmount(new Decimal2("22.00"));
		fixture.setCategory(category("Fares", Kind.travel, "0.10000", true, true));
		ViewGuard shownNotes = ViewGuard.guard(user, document, view, UX_UI, fixture);
		Offer approvable = ActionAvailability.directOffer(user, document, view, UX_UI, fixture, "Approve");
		fixture.setApproved(Boolean.TRUE);
		Offer approved = ActionAvailability.directOffer(user, document, view, UX_UI, fixture, "Approve");
		String notesAndPriority = "Notes and Priority";
		assertAll(() -> assertEquals("Approve this claim?", approve.getLocalisedConfirmationText()),
					() -> assertEquals("Enter the amount including tax: the tax is worked out when you leave the field.",
										items.get(AgentFixture.amountPropertyName).getLocalisedHelp()),
					() -> assertNull(items.get(AgentFixture.kindPropertyName).getLocalisedHelp(), "kind help"),
					() -> assertEquals("Claim Reference", items.get(AgentFixture.referencePropertyName).getLocalisedLabel()),
					() -> assertNull(items.get(AgentFixture.amountPropertyName).getLocalisedLabel(), "amount label"),
					() -> assertEquals("Agent Fixture", formTitles.get(AgentFixture.amountPropertyName)),
					() -> assertEquals(notesAndPriority, formTitles.get(AgentFixture.showNotesPropertyName)),
					() -> assertEquals(notesAndPriority, formTitles.get(AgentFixture.notesPropertyName)),
					() -> assertEquals(notesAndPriority, formTitles.get(AgentFixture.priorityPropertyName)),
					() -> assertEquals(notesAndPriority, formTitles.get(AgentFixture.priorityTargetPropertyName)),
					() -> assertFalse(field(hiddenNotes, AgentFixture.notesPropertyName).isVisible(), "notes hidden"),
					() -> assertTrue(field(shownNotes, AgentFixture.notesPropertyName).isVisible(), "notes shown"),
					() -> assertTrue(field(shownNotes, AgentFixture.priorityPropertyName).isEnabled(), "priority"),
					() -> assertTrue(field(shownNotes, AgentFixture.referencePropertyName).isEnabled(), "reference"),
					() -> assertEquals(Offer.ENABLED, approvable, "approve"),
					() -> assertEquals(Offer.NONE, approved, "approve once approved"));
	}

	/**
	 * Returns the guard's field for a binding, which must be on the view.
	 */
	private static ViewGuard.Field field(ViewGuard guard, String binding) {
		return Objects.requireNonNull(guard.getField(binding), binding);
	}
}
