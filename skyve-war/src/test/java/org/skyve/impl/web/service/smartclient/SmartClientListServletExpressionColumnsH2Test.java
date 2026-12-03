package org.skyve.impl.web.service.smartclient;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.snapshot.CompoundFilterOperator;
import org.skyve.impl.snapshot.SmartClientFilterOperator;
import org.skyve.impl.web.SortParameterImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.view.model.list.DocumentQueryListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.web.SortParameter;

import modules.test.domain.AllAttributesPersistent;
import util.AbstractH2Test;

/**
 * A query column with an expression and no binding is sorted and filtered by its expression, in the rows and in the
 * count. Its values here are Charge (row a), Payment / Credit (row b) and no value (row c).
 */
class SmartClientListServletExpressionColumnsH2Test extends AbstractH2Test {
	private static final String TEXT = AllAttributesPersistent.textPropertyName;
	private static final String NUMBER = AllAttributesPersistent.normalIntegerPropertyName;
	private static final String KIND = "kind";
	private static final String KIND_EXPRESSION = "case when bean." + NUMBER + " > 0 then 'Charge' when bean." + NUMBER +
													" < 0 then 'Payment / Credit' else null end";

	private Customer customer;
	private Module module;
	private Document document;

	@BeforeEach
	void saveRows() {
		customer = CORE.getCustomer();
		module = customer.getModule(AllAttributesPersistent.MODULE_NAME);
		document = module.getDocument(customer, AllAttributesPersistent.DOCUMENT_NAME);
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

	@Test
	void filtersByTheExpression() throws Exception {
		assertEquals(Set.of("a"), matching("iContains", "harg"));
		assertEquals(Set.of("b"), matching("iStartsWith", "Pay"));
		assertEquals(Set.of("b"), matching("iEndsWith", "Credit"));
		assertEquals(Set.of("a"), matching("equals", "Charge"));
		assertEquals(Set.of("a"), matching("lessThan", "D"));
		assertEquals(Set.of("a", "b"), matching("notNull", null));
		assertEquals(Set.of("c"), matching("isNull", null));
		assertEquals(Set.of(), matching("iContains", "nothing"));
	}

	/** A negative operator also matches the row with no value, as it does for a binding. */
	@Test
	void negativeFiltersKeepTheRowWithNoValue() throws Exception {
		assertEquals(Set.of("b", "c"), matching("iNotContains", "harg"));
		assertEquals(Set.of("b", "c"), matching("notEqual", "Charge"));
	}

	@Test
	void filtersByASetOfValuesAndARange() throws Exception {
		assertEquals(Set.of("a"), matching(CompoundFilterOperator.and, ListServletCriteria.criterion(KIND, "inSet", null, "Charge", "Other")));
		assertEquals(Set.of("b"), matching(CompoundFilterOperator.and, ListServletCriteria.range(KIND, "betweenInclusive", "M", "Z")));
	}

	@Test
	void combinesWithACriterionOnABinding() throws Exception {
		Map<String, Object> charge = ListServletCriteria.criterion(KIND, "iContains", "harg");
		Map<String, Object> textC = ListServletCriteria.criterion(TEXT, "equals", "c");

		assertEquals(Set.of("a", "c"), matching(CompoundFilterOperator.or, charge, textC));
		assertEquals(Set.of(), matching(CompoundFilterOperator.and, charge, textC));
		assertEquals(Set.of("b"), matching(CompoundFilterOperator.not, charge, textC));
	}

	/** A filter's value is a parameter, so quotes in it are not read as the query's. */
	@Test
	void theValueIsNotPartOfTheQuery() throws Exception {
		assertEquals(Set.of(), matching("equals", "x' or 1 = 1 or 'x' = 'x"));
	}

	@Test
	void filtersWithSimpleCriteria() throws Exception {
		DocumentQueryListModel<Bean> model = model(false);
		SmartClientListServlet.addSimpleFilterCriteriaToQuery(module,
																document,
																customer,
																SmartClientFilterOperator.substring,
																Map.of(KIND, "harg"),
																null,
																model);
		assertEquals(Set.of("a"), fetch(model));
	}

	/** An aggregate's expression cannot be in a where clause, so its name is refused as any unknown name is. */
	@Test
	void doesNotFilterAnAggregateQueryByItsExpression() {
		DocumentQueryListModel<Bean> model = model(true);
		List<Map<String, Object>> criteria = List.of(ListServletCriteria.criterion(KIND, "iContains", "harg"));
		assertThrows(MetaDataException.class, () -> filter(model, CompoundFilterOperator.and, criteria));
	}

	private Set<String> matching(String operator, String value) throws Exception {
		return matching(CompoundFilterOperator.and, ListServletCriteria.criterion(KIND, operator, value));
	}

	@SafeVarargs
	private Set<String> matching(CompoundFilterOperator operator, Map<String, Object>... criteria) throws Exception {
		DocumentQueryListModel<Bean> model = model(false);
		filter(model, operator, List.of(criteria));
		return fetch(model);
	}

	private void filter(DocumentQueryListModel<Bean> model, CompoundFilterOperator operator, List<Map<String, Object>> criteria)
	throws Exception {
		SmartClientListServlet.addAdvancedFilterCriteriaToQuery(module, document, CORE.getUser(), operator, criteria, null, model);
	}

	/** The rows fetched, having checked that the count agrees with them. */
	private static Set<String> fetch(DocumentQueryListModel<Bean> model) throws Exception {
		Page page = model.fetch();
		Set<String> result = ListServletCriteria.names(Objects.requireNonNull(page.getRows()), TEXT);
		assertEquals(result.size(), page.getTotalRows());
		return result;
	}

	/** The rows with a value, as where a row with none sorts depends on the database. */
	private List<String> sorted(SortDirection direction) throws Exception {
		DocumentQueryListModel<Bean> model = model(false);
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

	/** AllAttributesPersistent's default query with the expression column. */
	private DocumentQueryListModel<Bean> model(boolean aggregate) {
		MetaDataQueryDefinitionImpl query = (MetaDataQueryDefinitionImpl) module.getDocumentDefaultQuery(customer, AllAttributesPersistent.DOCUMENT_NAME);
		query.setAggregate(aggregate);
		MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
		column.setName(KIND);
		column.setExpression(KIND_EXPRESSION);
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
