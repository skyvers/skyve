package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;

import java.util.List;
import java.util.Set;
import java.util.TreeSet;

import org.junit.jupiter.api.Test;

/**
 * Tests {@link FilteredEntities}.
 */
@SuppressWarnings("static-method")
class FilteredEntitiesTest {
	private static final Set<String> FILTER_NAMES = new TreeSet<>(Set.of("adminContactNoneFilter",
																			"adminContactCustomerFilter",
																			"acmeadminContactNoneFilter",
																			"salesforceOrderNoneFilter",
																			"salesforceLeadNoneFilter",
																			"NoneFilterThing"));

	@Test
	void aCustomersAreTheVanillaEntitiesAndItsOwn() {
		FilteredEntities entities = new FilteredEntities(FILTER_NAMES, List.of("admin", "sales"));

		assertEquals(List.of("acmeadminContact", "adminContact", "salesforceLead", "salesforceOrder"), entities.getEntityNames("acme"));
		assertEquals(List.of("adminContact", "salesforceLead", "salesforceOrder"), entities.getEntityNames("other"));
	}

	/** Customer sales with module force has the same names as module salesforce. */
	@Test
	void whatNamesCannotTellApartIsEveryCustomers() {
		FilteredEntities entities = new FilteredEntities(FILTER_NAMES, List.of("admin", "force", "salesforce"));

		assertEquals(List.of("adminContact", "salesforceLead", "salesforceOrder"), entities.getEntityNames("other"));
	}

	@Test
	void anotherCustomersAreLeftOut() {
		FilteredEntities entities = new FilteredEntities(FILTER_NAMES, List.of("admin", "force"));

		assertEquals(List.of("adminContact", "salesforceLead", "salesforceOrder"), entities.getEntityNames("sales"));
		assertEquals(List.of("adminContact"), entities.getEntityNames("other"));
	}

	@Test
	void aCustomersAreFoundOnce() {
		FilteredEntities entities = new FilteredEntities(FILTER_NAMES, List.of("admin"));

		assertSame(entities.getEntityNames("acme"), entities.getEntityNames("acme"));
	}
}
