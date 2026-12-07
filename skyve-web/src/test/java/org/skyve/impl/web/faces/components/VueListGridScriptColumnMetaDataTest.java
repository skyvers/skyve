package org.skyve.impl.web.faces.components;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.converters.decimal.currency.Decimal2DollarsAndCents;
import org.skyve.domain.types.converters.integer.IntegerSeparator;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.web.service.smartclient.SmartClientQueryColumnDefinition;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.util.Binder.TargetMetaData;

@SuppressWarnings({"static-method", "boxing"})
class VueListGridScriptColumnMetaDataTest {
	@Test
	void toMapUsesImplicitTypeConversionWhenAttributeMissing() throws Exception {
		MetaDataQueryColumn mdColumn = mock(MetaDataQueryColumn.class);
		when(mdColumn.isHidden()).thenReturn(true);

		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("amount");
		when(scColumn.getTitle()).thenReturn("Amount");
		when(scColumn.isCanFilter()).thenReturn(false);
		when(scColumn.getValueMap()).thenReturn(null);

		TargetMetaData tmd = new TargetMetaData(mock(Document.class), null, Integer.class);
		Map<String, Object> map = invokeToMap(mdColumn, scColumn, tmd, mock(Customer.class));

		assertEquals("amount", map.get("field"));
		assertEquals("Amount", map.get("header"));
		assertEquals("numeric", map.get("type"));
		assertEquals(Boolean.FALSE, map.get("sortable"));
		assertEquals(Boolean.FALSE, map.get("filterable"));
		assertEquals(Boolean.TRUE, map.get("hidden"));
		assertFalse(map.containsKey("enumValues"));
	}

	@Test
	void toMapPreservesRawHeaderForVueTextRendering() throws Exception {
		MetaDataQueryColumn mdColumn = mock(MetaDataQueryColumn.class);
		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("unsafe");
		when(scColumn.getTitle()).thenReturn("<img src=x onerror=alert(1)> & \"quoted\" 'single'");

		TargetMetaData tmd = new TargetMetaData(mock(Document.class), null, String.class);
		Map<String, Object> map = invokeToMap(mdColumn, scColumn, tmd, mock(Customer.class));

		assertEquals("<img src=x onerror=alert(1)> & \"quoted\" 'single'", map.get("header"));
	}

	@Test
	void toMapUsesAttributeFlatteningSortabilityAndEnumValues() throws Exception {
		MetaDataQueryProjectedColumn mdColumn = mock(MetaDataQueryProjectedColumn.class);
		when(mdColumn.isHidden()).thenReturn(false);
		when(mdColumn.isSortable()).thenReturn(true);

		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("status");
		when(scColumn.getTitle()).thenReturn("Status");
		when(scColumn.isCanFilter()).thenReturn(true);
		// SmartClient's value map is escaped for javascript - the Vue grid shouldn't use it
		Map<String, String> values = new TreeMap<>();
		values.put("A", "Active");
		values.put("I", "Isn\\'t active");
		when(scColumn.getValueMap()).thenReturn(values);

		Attribute attribute = mock(Attribute.class);
		when(attribute.getAttributeType()).thenReturn(AttributeType.text);
		when(attribute.getDomainType()).thenReturn(DomainType.constant);
		CustomerImpl customer = mock(CustomerImpl.class);
		DocumentImpl document = mock(DocumentImpl.class);
		when(document.getDomainValues(eq(customer), eq(DomainType.constant), eq(attribute), any(), eq(true)))
				.thenReturn(List.of(new DomainValue("A", "Active"), new DomainValue("I", "Isn't \"active\"")));
		TargetMetaData tmd = new TargetMetaData(document, attribute, String.class);

		Map<String, Object> map = invokeToMap(mdColumn, scColumn, tmd, customer);

		assertEquals("status", map.get("field"));
		assertEquals("Status", map.get("header"));
		assertEquals("enum", map.get("type"));
		assertEquals(Boolean.TRUE, map.get("sortable"));
		assertEquals(Boolean.TRUE, map.get("filterable"));
		assertEquals(Boolean.FALSE, map.get("hidden"));

		@SuppressWarnings("unchecked")
		var enumValues = (java.util.List<Map<String, String>>) map.get("enumValues");
		assertEquals(2, enumValues.size());
		assertEquals("A", enumValues.get(0).get("value"));
		assertEquals("Active", enumValues.get(0).get("label"));
		assertEquals("I", enumValues.get(1).get("value"));
		assertEquals("Isn't \"active\"", enumValues.get(1).get("label"));
	}

	@Test
	void toMapOmitsEnumValuesForAnEmptyValueMap() throws Exception {
		// Variant and dynamic domain columns get an empty value map; an empty enumValues would hide their converters
		MetaDataQueryColumn mdColumn = mock(MetaDataQueryColumn.class);
		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("variant");
		when(scColumn.getTitle()).thenReturn("Variant");
		when(scColumn.getValueMap()).thenReturn(Map.of());

		Attribute attribute = mock(Attribute.class);
		when(attribute.getAttributeType()).thenReturn(AttributeType.text);
		when(attribute.getDomainType()).thenReturn(DomainType.variant);
		TargetMetaData tmd = new TargetMetaData(mock(DocumentImpl.class), attribute, String.class);

		Map<String, Object> map = invokeToMap(mdColumn, scColumn, tmd, mock(CustomerImpl.class));

		assertFalse(map.containsKey("enumValues"), map::toString);
	}

	@Test
	void toMapAddsConverterNameForConvertibleField() throws Exception {
		MetaDataQueryColumn mdColumn = mock(MetaDataQueryColumn.class);
		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("code");
		when(scColumn.getTitle()).thenReturn("Code");
		when(scColumn.isCanFilter()).thenReturn(true);

		ConvertibleField attribute = mock(ConvertibleField.class);
		when(attribute.getAttributeType()).thenReturn(AttributeType.integer);
		Customer customer = mock(Customer.class);
		doReturn(new IntegerSeparator()).when(attribute).getConverterForCustomer(customer);
		TargetMetaData tmd = new TargetMetaData(mock(Document.class), attribute, Integer.class);

		Map<String, Object> map = invokeToMap(mdColumn, scColumn, tmd, customer);

		assertEquals("numeric", map.get("type"));
		assertEquals("IntegerSeparator", map.get("converter"));
		assertEquals(Boolean.TRUE, map.get("filterable"));
	}

	@Test
	void toMapAddsTheScaleOfADecimalWithNoConverter() throws Exception {
		Map<String, Object> decimal2 = invokeToMap(AttributeType.decimal2);
		Map<String, Object> decimal5 = invokeToMap(AttributeType.decimal5);
		Map<String, Object> decimal10 = invokeToMap(AttributeType.decimal10);
		Map<String, Object> integer = invokeToMap(AttributeType.integer);
		Map<String, Object> longInteger = invokeToMap(AttributeType.longInteger);

		assertAll(() -> assertEquals(Integer.valueOf(2), decimal2.get("scale")),
					() -> assertEquals(Integer.valueOf(5), decimal5.get("scale")),
					() -> assertEquals(Integer.valueOf(10), decimal10.get("scale")),
					() -> assertFalse(integer.containsKey("scale"), integer::toString),
					() -> assertFalse(longInteger.containsKey("scale"), longInteger::toString));
	}

	@Test
	void toMapOmitsTheScaleOfADecimalWithAConverter() throws Exception {
		MetaDataQueryColumn mdColumn = mock(MetaDataQueryColumn.class);
		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("amount");

		ConvertibleField attribute = mock(ConvertibleField.class);
		when(attribute.getAttributeType()).thenReturn(AttributeType.decimal2);
		Customer customer = mock(Customer.class);
		doReturn(new Decimal2DollarsAndCents()).when(attribute).getConverterForCustomer(customer);
		TargetMetaData tmd = new TargetMetaData(mock(Document.class), attribute, Decimal2.class);

		Map<String, Object> map = invokeToMap(mdColumn, scColumn, tmd, customer);

		assertEquals("Decimal2DollarsAndCents", map.get("converter"));
		assertFalse(map.containsKey("scale"), map::toString);
	}

	@Test
	void toMapOmitsTheScaleOfADecimalDomainFilteredAsText() throws Exception {
		MetaDataQueryColumn mdColumn = mock(MetaDataQueryColumn.class);
		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("rate");
		when(scColumn.getHasTextFilterOperators()).thenReturn(true);

		Attribute attribute = mock(Attribute.class);
		when(attribute.getAttributeType()).thenReturn(AttributeType.decimal2);
		when(attribute.getDomainType()).thenReturn(DomainType.variant);
		TargetMetaData tmd = new TargetMetaData(mock(DocumentImpl.class), attribute, Decimal2.class);

		Map<String, Object> map = invokeToMap(mdColumn, scColumn, tmd, mock(CustomerImpl.class));

		assertEquals("text", map.get("type"));
		assertFalse(map.containsKey("scale"), map::toString);
	}

	@Test
	void toMapDefaultsUnhandledImplicitTypeToTextAndMapsBooleanImplicitType() throws Exception {
		MetaDataQueryColumn mdColumn = mock(MetaDataQueryColumn.class);
		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("implicit");
		when(scColumn.getTitle()).thenReturn("Implicit");

		Map<String, Object> booleanMap = invokeToMap(mdColumn,
				scColumn,
				new TargetMetaData(mock(Document.class), null, Boolean.class),
				mock(Customer.class));
		Map<String, Object> objectMap = invokeToMap(mdColumn,
				scColumn,
				new TargetMetaData(mock(Document.class), null, Object.class),
				mock(Customer.class));

		assertEquals("boolean", booleanMap.get("type"));
		assertEquals("text", objectMap.get("type"));
	}

	@Test
	void toStringSummarisesResolvedColumnMetadata() throws Exception {
		MetaDataQueryProjectedColumn mdColumn = mock(MetaDataQueryProjectedColumn.class);
		when(mdColumn.isSortable()).thenReturn(true);

		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("amount");
		when(scColumn.getTitle()).thenReturn("Amount");
		when(scColumn.isCanFilter()).thenReturn(true);

		Attribute attribute = mock(Attribute.class);
		when(attribute.getAttributeType()).thenReturn(AttributeType.decimal2);
		TargetMetaData tmd = new TargetMetaData(mock(Document.class), attribute, Integer.class);

		String text = invokeToString(mdColumn, scColumn, tmd, mock(Customer.class));

		assertTrue(text.contains("binding=amount"));
		assertTrue(text.contains("title=Amount"));
		assertTrue(text.contains("type=numeric"));
		assertTrue(text.contains("sortable=true"));
		assertTrue(text.contains("filterable=true"));
	}

	/**
	 * The map of a column of an attribute of the given type, with no converter and no domain.
	 */
	private static Map<String, Object> invokeToMap(AttributeType type) throws Exception {
		SmartClientQueryColumnDefinition scColumn = mock(SmartClientQueryColumnDefinition.class);
		when(scColumn.getName()).thenReturn("number");
		Attribute attribute = mock(Attribute.class);
		when(attribute.getAttributeType()).thenReturn(type);
		TargetMetaData tmd = new TargetMetaData(mock(Document.class), attribute, Number.class);
		return invokeToMap(mock(MetaDataQueryColumn.class), scColumn, tmd, mock(Customer.class));
	}

	@SuppressWarnings("unchecked")
	private static Map<String, Object> invokeToMap(MetaDataQueryColumn mdColumn,
			SmartClientQueryColumnDefinition scColumn,
			TargetMetaData targetMetaData,
			Customer customer) throws Exception {
		Class<?> clazz = Class.forName("org.skyve.impl.web.faces.components.VueListGridScript$ColumnMetaData");
		Constructor<?> constructor = clazz.getDeclaredConstructor(MetaDataQueryColumn.class,
				SmartClientQueryColumnDefinition.class,
				TargetMetaData.class,
				Customer.class);
		constructor.setAccessible(true);
		Object columnMetaData = constructor.newInstance(mdColumn, scColumn, targetMetaData, customer);

		Method toMap = clazz.getDeclaredMethod("toMap");
		toMap.setAccessible(true);
		return (Map<String, Object>) toMap.invoke(columnMetaData);
	}

	private static String invokeToString(MetaDataQueryColumn mdColumn,
			SmartClientQueryColumnDefinition scColumn,
			TargetMetaData targetMetaData,
			Customer customer) throws Exception {
		Class<?> clazz = Class.forName("org.skyve.impl.web.faces.components.VueListGridScript$ColumnMetaData");
		Constructor<?> constructor = clazz.getDeclaredConstructor(MetaDataQueryColumn.class,
				SmartClientQueryColumnDefinition.class,
				TargetMetaData.class,
				Customer.class);
		constructor.setAccessible(true);
		Object columnMetaData = constructor.newInstance(mdColumn, scColumn, targetMetaData, customer);
		return columnMetaData.toString();
	}
}
