package org.skyve.impl.web.service.smartclient;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.snapshot.CompoundFilterOperator;
import org.skyve.impl.web.SortParameterImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.DocumentQueryListModel;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.web.SortParameter;

import modules.test.domain.AllAttributesPersistent;
import util.AbstractH2Test;

/**
 * A query column with an expression and no binding is sorted by its expression, but can't be filtered, as a filter
 * needs a binding. Its values here are Charge (row a), Payment / Credit (row b) and no value (row c).
 */
class SmartClientListServletExpressionColumnsH2Test extends AbstractH2Test {
	private static final String TEXT = AllAttributesPersistent.textPropertyName;
	private static final String NUMBER = AllAttributesPersistent.normalIntegerPropertyName;
	private static final String KIND = "kind";
	private static final String KIND_EXPRESSION = "case when bean." + NUMBER + " > 0 then 'Charge' when bean." + NUMBER +
													" < 0 then 'Payment / Credit' else null end";

	private Customer customer;
	private Module module;

	@BeforeEach
	void saveRows() {
		customer = CORE.getCustomer();
		module = customer.getModule(AllAttributesPersistent.MODULE_NAME);
		Persistence persistence = CORE.getPersistence();
		persistence.save(row("a", 5));
		persistence.save(row("b", -5));
		persistence.save(row("c", 0));
		persistence.flush();
	}

	@Test
	void sortsByTheExpression() throws Exception {
		assertEquals(List.of("a", "b"), sorted(SortDirection.ascending));
		assertEquals(List.of("b", "a"), sorted(SortDirection.descending));
	}

	/**
	 * Generate domain refuses a filterable expression column, and a filter on its name sent anyway is refused as any
	 * unknown name is, as it is not a binding.
	 */
	@Test
	void refusesAFilterOnTheExpression() {
		Document document = module.getDocument(customer, AllAttributesPersistent.DOCUMENT_NAME);
		User user = CORE.getUser();
		DocumentQueryListModel<Bean> model = model();
		List<Map<String, Object>> criteria = List.of(ListServletCriteria.criterion(KIND, "iContains", "harg"));
		assertThrows(MetaDataException.class,
						() -> SmartClientListServlet.addAdvancedFilterCriteriaToQuery(module,
																						document,
																						user,
																						CompoundFilterOperator.and,
																						criteria,
																						null,
																						model));
	}

	/** The rows with a value, as where a row with none sorts depends on the database. */
	private List<String> sorted(SortDirection direction) throws Exception {
		DocumentQueryListModel<Bean> model = model();
		SortParameterImpl sort = new SortParameterImpl();
		sort.setBy(KIND);
		sort.setDirection(direction);
		model.setSortParameters(new SortParameter[] {sort});
		return Objects.requireNonNull(model.fetch().getRows())
						.stream()
						.filter(r -> Binder.get(r, KIND) != null)
						.map(r -> (String) Binder.get(r, TEXT))
						.toList();
	}

	/**
	 * AllAttributesPersistent's default query with the expression column, sortable but not filterable, as generate
	 * domain requires. The document names no default query, so each call builds a new one to add the column to.
	 */
	private DocumentQueryListModel<Bean> model() {
		MetaDataQueryDefinitionImpl query = (MetaDataQueryDefinitionImpl) module.getDocumentDefaultQuery(customer, AllAttributesPersistent.DOCUMENT_NAME);
		MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
		column.setName(KIND);
		column.setExpression(KIND_EXPRESSION);
		column.setFilterable(false);
		query.getColumns().add(column);

		DocumentQueryListModel<Bean> result = new DocumentQueryListModel<>(query);
		result.postConstruct(customer, true);
		result.setStartRow(0);
		result.setEndRow(100);
		return result;
	}

	private static AllAttributesPersistent row(String text, int number) {
		AllAttributesPersistent result = AllAttributesPersistent.newInstance();
		result.setText(text);
		result.setNormalInteger(Integer.valueOf(number));
		return result;
	}
}
