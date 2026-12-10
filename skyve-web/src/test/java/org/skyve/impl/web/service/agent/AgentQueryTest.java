package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.Month;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Enumeration;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.UsageType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryContentColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;

/**
 * Tests what of {@link AgentQuery} no list of the H2 tests' customer reaches: a filter on an association column, which
 * compares the related record's bizId, an expression column, the values of columns with no attribute, converted by
 * their Java type, the columns an agent never sees (not projected, content, of a type it cannot convert, or bound to
 * an attribute for views only), a parameter in a column's expression, and a row whose bizKey may not be sent.
 * {@code AgentQueryH2Test} tests the tool through real lists.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentQueryTest {
	private static final String BINDING = "contact";
	private static final String FILTER_BINDING = "contact.bizId";

	@Test
	void aFilterOnAnAssociationComparesTheRelatedRecordsBizId() {
		AgentQuery.Column column = associationColumn();
		Filter equals = mock(Filter.class);
		Filter in = mock(Filter.class);
		Filter none = mock(Filter.class);
		Filter some = mock(Filter.class);

		AgentQuery.addTerm(equals, column, BINDING, FilterOp.EQUALS, "related");
		AgentQuery.addTerm(in, column, BINDING, FilterOp.IN, List.of("one", "two"));
		AgentQuery.addTerm(none, column, BINDING, FilterOp.NULL, null);
		AgentQuery.addTerm(some, column, BINDING, FilterOp.NOT_NULL, null);

		verify(equals).addEquals(FILTER_BINDING, "related");
		verify(in).addIn(FILTER_BINDING, "one", "two");
		verify(none).addNull(FILTER_BINDING);
		verify(some).addNotNull(FILTER_BINDING);
	}

	@Test
	void anAssociationTakesNoRangeAndNoTextOperator() {
		AgentQuery.Column column = associationColumn();

		AgentRefusal range = termRefusal(column, FilterOp.GREATER_THAN, "related");
		AgentRefusal text = termRefusal(column, FilterOp.CONTAINS, "related");
		AgentRefusal typed = termRefusal(column, FilterOp.EQUALS, Long.valueOf(1));
		assertAll(() -> assertEquals(AgentRefusal.BAD_REQUEST, range.getCode()),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, text.getCode()),
					() -> assertEquals(AgentRefusal.TYPE_MISMATCH, typed.getCode()));
	}

	@Test
	void aColumnWithNoAttributeIsConvertedByItsJavaType() {
		LocalDateTime moment = LocalDateTime.of(2026, Month.JANUARY, 2, 3, 4, 5);
		Enumeration enumeration = mock(Enumeration.class);
		when(enumeration.toCode()).thenReturn("code");
		Bean bean = mock(Bean.class);
		when(bean.getBizId()).thenReturn("related");
		Integer number = Integer.valueOf(7);

		assertAll(() -> assertNull(untyped(null)),
					() -> assertEquals("text", untyped("text")),
					() -> assertEquals(number, untyped(number)),
					() -> assertEquals(Boolean.TRUE, untyped(Boolean.TRUE)),
					() -> assertEquals("2026-01-02", untyped(new DateOnly(LocalDate.of(2026, Month.JANUARY, 2)))),
					() -> assertEquals("2026-01-02T03:04:05", untyped(new DateTime(moment))),
					() -> assertEquals("2026-01-02T03:04:05", untyped(new Timestamp(moment))),
					() -> assertEquals("03:04:05", untyped(new TimeOnly(3, 4, 5))),
					() -> assertEquals("code", untyped(enumeration)),
					() -> assertEquals("related", untyped(bean)),
					() -> assertEquals("other", untyped(new StringBuilder("other")), "any other type as its text"));
	}

	@Test
	void anExpressionColumnIsKeyedByItsNameSortableAndNeverFilterable() {
		MetaDataQueryProjectedColumn expression = mock(MetaDataQueryProjectedColumn.class);
		when(expression.getName()).thenReturn("total");
		doReturn(Boolean.TRUE).when(expression).isSortable();
		doReturn(Boolean.TRUE).when(expression).isFilterable();
		ListModel<Bean> model = mock(ListModel.class);
		when(model.determineColumnTitle(expression)).thenReturn("Total");

		AgentQuery.Column column = AgentQuery.column(mock(Customer.class), mock(Module.class), mock(Document.class), model, expression);

		assertNotNull(column);
		assertAll(() -> assertEquals("total", column.key()),
					() -> assertEquals("Total", column.title()),
					() -> assertNull(column.attribute()),
					() -> assertTrue(column.sortable()),
					() -> assertFalse(column.filterable(), "an expression has no binding to filter on"));
	}

	@Test
	void aColumnThatIsNotProjectedIsLeftOut() {
		Columns columns = new Columns();
		MetaDataQueryProjectedColumn notSelected = columns.bound("notSelected", AttributeType.text, null);
		doReturn(Boolean.FALSE).when(notSelected).isProjected();

		assertEquals(List.of(Columns.GOOD), columns.keys());
	}

	@Test
	void aContentColumnIsLeftOut() {
		Columns columns = new Columns();
		columns.add(mock(MetaDataQueryContentColumn.class));

		assertEquals(List.of(Columns.GOOD), columns.keys());
	}

	@Test
	void aColumnOfATypeTheAgentCannotConvertIsLeftOut() {
		Columns columns = new Columns();
		columns.bound("location", AttributeType.geometry, null);
		columns.bound("photo", AttributeType.image, null);

		assertEquals(List.of(Columns.GOOD, "location"), columns.keys(), "a geometry is listed as WKT");
	}

	@Test
	void aColumnBoundToAnAttributeForViewsOnlyIsLeftOut() {
		Columns columns = new Columns();
		columns.bound("forViews", AttributeType.text, UsageType.view);

		assertEquals(List.of(Columns.GOOD), columns.keys());
	}

	@Test
	void aParameterInAColumnsExpressionOrFilterIsUnsupported() {
		MetaDataQueryProjectedColumn expression = mock(MetaDataQueryProjectedColumn.class);
		when(expression.getExpression()).thenReturn("(select count(*) from adminContact c where c.name = :name)");
		MetaDataQueryProjectedColumn filtered = mock(MetaDataQueryProjectedColumn.class);
		when(filtered.getFilterExpression()).thenReturn(":who");
		MetaDataQueryProjectedColumn plain = mock(MetaDataQueryProjectedColumn.class);
		when(plain.getExpression()).thenReturn("(select count(*) from adminContact c)");

		assertAll(() -> assertEquals("A list that takes parameters cannot be queried", AgentQuery.unsupported(query(expression))),
					() -> assertEquals("A list that takes parameters cannot be queried", AgentQuery.unsupported(query(filtered))),
					() -> assertNull(AgentQuery.unsupported(query(plain))));
	}

	@Test
	void aRowsBizKeyIsLeftOutWhenItMayNotBeSent() {
		Map<String, Object> properties = new HashMap<>();
		properties.put(Bean.DOCUMENT_ID, "id");
		properties.put(Bean.BIZ_KEY, "key");
		Bean bean = new DynamicBean("module", "Document", properties);

		Map<String, Object> hidden = AgentQuery.row(bean, List.of(), false);
		Map<String, Object> shown = AgentQuery.row(bean, List.of(), true);

		assertAll(() -> assertEquals("id", hidden.get("bizId")),
					() -> assertFalse(hidden.containsKey("bizKey"), hidden.toString()),
					() -> assertEquals("key", shown.get("bizKey")));
	}

	/**
	 * A notEquals term ORs filters of its own, so on a list whose model has a filter but makes no new one it is refused
	 * as a bad request, by a value and by the day, and not left to fail as an internal error.
	 */
	@Test
	void aNotEqualsOnAListThatMakesNoNewFilterIsRefused() {
		ListModel<Bean> model = mock(ListModel.class);
		Filter filter = mock(Filter.class);
		when(model.getFilter()).thenReturn(filter);
		when(model.newFilter()).thenReturn(null);
		List<AgentQuery.Column> columns = List.of(typedColumn("text", AttributeType.text), typedColumn("moment", AttributeType.dateTime));
		List<Map<String, Object>> byValueTerms = List.of(Map.of("binding", "text", "op", "notEquals", "value", "x"));
		List<Map<String, Object>> byDayTerms = List.of(Map.of("binding", "moment", "op", "notEquals", "value", "2026-12-11"));

		AgentRefusal byValue = assertThrows(AgentRefusal.class, () -> AgentQuery.addFilter(model, columns, byValueTerms));
		AgentRefusal byDay = assertThrows(AgentRefusal.class, () -> AgentQuery.addFilter(model, columns, byDayTerms));

		assertAll(() -> assertEquals(AgentRefusal.BAD_REQUEST, byValue.getCode()),
					() -> assertEquals("This list cannot be filtered by notEquals", byValue.getMessage()),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, byDay.getCode()),
					() -> assertEquals("This list cannot be filtered by notEquals", byDay.getMessage()));
	}

	/**
	 * A filterable and sortable column bound to an attribute of a type.
	 */
	private static AgentQuery.Column typedColumn(String binding, AttributeType type) {
		Attribute attribute = mock(Attribute.class);
		when(attribute.getAttributeType()).thenReturn(type);
		return new AgentQuery.Column(binding, mock(MetaDataQueryProjectedColumn.class), binding, attribute, true, true);
	}

	/**
	 * A query with one column.
	 */
	private static MetaDataQueryDefinition query(MetaDataQueryColumn column) {
		MetaDataQueryDefinition result = mock(MetaDataQueryDefinition.class);
		when(result.getColumns()).thenReturn(List.of(column));
		return result;
	}

	/**
	 * The columns of a mocked list over a mocked document: one good text column, {@value #GOOD}, and those a test
	 * adds, read as {@code AgentQuery.columns} reads them.
	 */
	private static final class Columns {
		static final String GOOD = "good";

		private final Customer customer = mock(Customer.class);
		private final Module module = mock(Module.class);
		private final Document document = mock(Document.class);
		private final List<MetaDataQueryColumn> list = new ArrayList<>();

		Columns() {
			bound(GOOD, AttributeType.text, null);
		}

		/**
		 * Adds a projected column bound to a new attribute of the document, and returns it.
		 */
		MetaDataQueryProjectedColumn bound(String binding, AttributeType type, UsageType usage) {
			Attribute attribute = mock(Attribute.class);
			when(attribute.getName()).thenReturn(binding);
			when(attribute.getAttributeType()).thenReturn(type);
			when(attribute.getUsage()).thenReturn(usage);
			doReturn(String.class).when(attribute).getImplementingType();
			when(document.getAttribute(binding)).thenReturn(attribute);
			MetaDataQueryProjectedColumn result = mock(MetaDataQueryProjectedColumn.class);
			when(result.getBinding()).thenReturn(binding);
			doReturn(Boolean.TRUE).when(result).isProjected();
			list.add(result);
			return result;
		}

		/**
		 * Adds a column.
		 */
		void add(MetaDataQueryColumn column) {
			list.add(column);
		}

		/**
		 * The keys of the columns an agent sees.
		 */
		List<String> keys() {
			when(document.getOwningModuleName()).thenReturn("module");
			when(customer.getModule("module")).thenReturn(module);
			ListModel<Bean> model = mock(ListModel.class);
			when(model.getColumns()).thenReturn(list);
			List<String> result = new ArrayList<>();
			for (AgentQuery.Column column : AgentQuery.columns(customer, document, model)) {
				result.add(column.key());
			}
			return result;
		}
	}

	/**
	 * A column bound to an association.
	 */
	private static AgentQuery.Column associationColumn() {
		Attribute attribute = mock(Attribute.class);
		when(attribute.getAttributeType()).thenReturn(AttributeType.association);
		return new AgentQuery.Column(BINDING, mock(MetaDataQueryProjectedColumn.class), "Contact", attribute, true, true);
	}

	/**
	 * Adds a filter term that must be refused, and returns the refusal.
	 */
	private static AgentRefusal termRefusal(AgentQuery.Column column, FilterOp op, Object value) {
		Filter filter = mock(Filter.class);
		return assertThrows(AgentRefusal.class, () -> AgentQuery.addTerm(filter, column, BINDING, op, value));
	}

	/**
	 * Converts the value of a column with no attribute.
	 */
	private static Object untyped(Object value) {
		return AgentValues.encodeByJavaType(value);
	}
}
