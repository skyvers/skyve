package org.skyve.impl.persistence.hibernate;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import jakarta.annotation.Nonnull;

/**
 * The entities of a session factory that have the filters of document permission scopes.
 *
 * <p>A vanilla entity is named for its module and document, and a customer's own for the customer, its module and its
 * document. An entity that can be neither of a customer's is another customer's. What names alone cannot tell apart is
 * taken to be the customer's, as it is there to be left with no rows.
 *
 * <p>Immutable but for what it remembers of each customer, which depends only on the session factory, so is never stale:
 * a new one is made with each session factory. Thread-safe.
 */
class FilteredEntities {
	static final String NONE_FILTER = "NoneFilter";

	private final List<String> entityNames = new ArrayList<>();
	private final List<String> moduleNames;
	private final Map<String, List<String>> entityNamesByCustomer = new ConcurrentHashMap<>();

	/**
	 * Creates the entities of a session factory.
	 *
	 * @param filterNames The names of the filters that the session factory defines.
	 * @param moduleNames The names of the modules that were mapped.
	 */
	FilteredEntities(@Nonnull Set<?> filterNames, @Nonnull List<String> moduleNames) {
		for (Object filterName : filterNames) {
			String name = (String) filterName;
			if (name.endsWith(NONE_FILTER)) {
				entityNames.add(name.substring(0, name.length() - NONE_FILTER.length()));
			}
		}
		this.moduleNames = List.copyOf(moduleNames);
	}

	/**
	 * Returns the names of the entities that are vanilla or can be a customer's own.
	 *
	 * <p>Complexity: O(1), but for the first time for a customer: O(e * m) in the numbers of entities and modules.
	 *
	 * @param customerName The customer name.
	 * @return The entity names, in an unmodifiable list.
	 */
	@Nonnull List<String> getEntityNames(@Nonnull String customerName) {
		return entityNamesByCustomer.computeIfAbsent(customerName,
														key -> entityNames.stream()
																			.filter(entityName -> isVanillaOrCustomers(entityName, key))
																			.toList());
	}

	private boolean isVanillaOrCustomers(@Nonnull String entityName, @Nonnull String customerName) {
		return moduleNames.stream().anyMatch(moduleName -> entityName.startsWith(moduleName) || entityName.startsWith(customerName + moduleName));
	}
}
