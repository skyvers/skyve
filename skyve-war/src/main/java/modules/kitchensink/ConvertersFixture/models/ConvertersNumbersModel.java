package modules.kitchensink.ConvertersFixture.models;

import org.skyve.domain.Bean;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.view.model.list.DocumentQueryListModel;

import jakarta.annotation.Nonnull;

import modules.kitchensink.domain.KitchensinkQuery;

/**
 * Lists the numbers of the converters fixtures, for a menu item of a list model whose document has a default query: the
 * menu item lists this, and not {@code qConvertersFixtures}.
 * Instances are initialised per model request and retain normal query security scoping.
 */
public class ConvertersNumbersModel extends DocumentQueryListModel<Bean> {
	/**
	 * Resolves the query in both generation and runtime contexts.
	 *
	 * @param customer the active customer
	 * @param runtime whether this is a runtime request
	 */
	@Override
	public void postConstruct(@Nonnull Customer customer, boolean runtime) {
		setQuery(KitchensinkQuery.Q_CONVERTERS_NUMBERS.toQuery(customer));
		super.postConstruct(customer, runtime);
	}
}
