package modules.kitchensink.AgentFixture;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.math.BigDecimal;
import java.util.List;
import java.util.Objects;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.bind.BindUtil;
import org.skyve.domain.types.Decimal5;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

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
	private static final WebContext WEB_CONTEXT = mock(WebContext.class);

	private static AgentFixtureCategory category(String name, Kind kind, String taxRate, boolean taxable, boolean active) {
		AgentFixtureCategory result = AgentFixtureCategory.newInstance();
		result.setName(name);
		result.setKind(kind);
		result.setTaxRate((taxRate == null) ? null : new Decimal5(taxRate));
		result.setTaxable(Boolean.valueOf(taxable));
		result.setActive(Boolean.valueOf(active));
		return result;
	}

	private static AgentFixture rerender(String amount, AgentFixtureCategory category, String source) throws Exception {
		AgentFixture fixture = AgentFixture.newInstance();
		fixture.setAmount((amount == null) ? null : new Decimal2(amount));
		fixture.setCategory(category);
		new AgentFixtureBizlet().preRerender(source, fixture, WEB_CONTEXT);
		return fixture;
	}

	private static void assertTax(AgentFixture fixture, String exTax, String tax) {
		assertAll(() -> assertEquals(0, new BigDecimal(exTax).compareTo(fixture.getAmountExTax().bigDecimalValue()), "ex tax " + fixture.getAmountExTax()),
					() -> assertEquals(0, new BigDecimal(tax).compareTo(fixture.getAmountTax().bigDecimalValue()), "tax " + fixture.getAmountTax()));
	}

	@Test
	void taxableCategoryTaxesAtItsRate() throws Exception {
		assertTax(rerender("22.00", category("Fares", Kind.travel, "0.10000", true, true), AgentFixture.amountPropertyName), "20.00", "2.00");
	}

	@Test
	void ratesRoundHalfUp() throws Exception {
		// 10.00 / 1.15 = 8.6956... ex tax, 1.30 tax; 0.05 / 1.5 = 0.0333... rounds to 0.03
		AgentFixture fixture = rerender("10.00", category("Fares", Kind.travel, "0.15000", true, true), AgentFixture.amountPropertyName);
		AgentFixture small = rerender("0.05", category("Bus", Kind.travel, "0.50000", true, true), AgentFixture.amountPropertyName);
		assertAll(() -> assertTax(fixture, "8.70", "1.30"), () -> assertTax(small, "0.03", "0.02"));
	}

	@Test
	void notTaxableCategoryHasNoTax() throws Exception {
		assertTax(rerender("22.00", category("Gifts", Kind.office, "0.10000", false, true), AgentFixture.amountPropertyName), "22.00", "0.00");
	}

	@Test
	void noCategoryTaxesAtTenPercent() throws Exception {
		assertTax(rerender("22.00", null, AgentFixture.amountPropertyName), "20.00", "2.00");
	}

	@Test
	void categoryWithNoRateTaxesAtTenPercent() throws Exception {
		assertTax(rerender("22.00", category("Pens", Kind.office, null, true, true), AgentFixture.amountPropertyName), "20.00", "2.00");
	}

	@Test
	void nullAmountClearsBoth() throws Exception {
		AgentFixture fixture = AgentFixture.newInstance();
		fixture.setAmountExTax(new Decimal2("1.00"));
		fixture.setAmountTax(new Decimal2("0.10"));
		new AgentFixtureBizlet().preRerender(AgentFixture.amountPropertyName, fixture, WEB_CONTEXT);
		assertAll(() -> assertNull(fixture.getAmountExTax()), () -> assertNull(fixture.getAmountTax()));
	}

	@Test
	void otherSourcesLeaveTheTaxAlone() throws Exception {
		AgentFixture fixture = rerender("22.00", null, AgentFixture.kindPropertyName);
		assertAll(() -> assertNull(fixture.getAmountExTax()), () -> assertNull(fixture.getAmountTax()));
	}

	@Test
	void approveSetsApproved() {
		AgentFixture fixture = AgentFixture.newInstance();
		assertFalse(fixture.getApproved().booleanValue());
		new Approve().execute(fixture, null);
		assertTrue(fixture.getApproved().booleanValue());
	}

	@Test
	void markReviewedCountsFromZero() {
		AgentFixture fixture = AgentFixture.newInstance();
		assertEquals(Integer.valueOf(0), fixture.getReviewedCount());
		new MarkReviewed().execute(fixture, null);
		new MarkReviewed().execute(fixture, null);
		assertEquals(Integer.valueOf(2), fixture.getReviewedCount());
	}

	@Test
	void markReviewedCountsFromNull() {
		AgentFixture fixture = AgentFixture.newInstance();
		fixture.setReviewedCount(null);
		new MarkReviewed().execute(fixture, null);
		assertEquals(Integer.valueOf(1), fixture.getReviewedCount());
	}

	@Test
	void lockedConditionFollowsLocked() {
		AgentFixture fixture = AgentFixture.newInstance();
		boolean unlocked = fixture.isReferenceLocked();
		fixture.setLocked(Boolean.TRUE);
		assertAll(() -> assertFalse(unlocked), () -> assertTrue(fixture.isReferenceLocked()));
	}

	@Test
	void showingNotesConditionFollowsShowNotes() {
		AgentFixture fixture = AgentFixture.newInstance();
		boolean hidden = fixture.isShowingNotes();
		fixture.setShowNotes(Boolean.TRUE);
		assertAll(() -> assertFalse(hidden), () -> assertTrue(fixture.isShowingNotes()));
	}

	@Test
	void approvableNeedsAPositiveAmountAndACategory() {
		AgentFixture fixture = AgentFixture.newInstance();
		boolean empty = fixture.isApprovable();
		fixture.setAmount(new Decimal2("5.00"));
		boolean noCategory = fixture.isApprovable();
		fixture.setCategory(category("Fares", Kind.travel, "0.10000", true, true));
		boolean complete = fixture.isApprovable();
		fixture.setAmount(Decimal2.ZERO);
		boolean zero = fixture.isApprovable();
		assertAll(() -> assertFalse(empty), () -> assertFalse(noCategory), () -> assertTrue(complete), () -> assertFalse(zero));
	}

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
}
