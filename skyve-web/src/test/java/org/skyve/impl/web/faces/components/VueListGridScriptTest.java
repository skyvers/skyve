package org.skyve.impl.web.faces.components;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.Enumeration;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.view.widget.FilterParameterImpl;
import org.skyve.impl.metadata.view.widget.bound.ParameterImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.service.smartclient.SmartClientQueryColumnDefinitionFixture;
import org.skyve.metadata.FilterOperator;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.util.Binder.TargetMetaData;

import jakarta.annotation.Nonnull;
import jakarta.el.ELContext;
import jakarta.el.ValueExpression;
import jakarta.faces.context.FacesContext;

@SuppressWarnings("static-method")
class VueListGridScriptTest {
	@Test
	void stateConstructorStoresAttributesAndToStringIncludesConfiguredState() {
		VueListGridScript script = new VueListGridScript("container",
				"admin",
				"Invoice",
				"sales",
				"Order",
				"qOrders",
				"modelOrders",
				"ctx-1",
				true,
				false,
				true,
				false,
				true,
				"onSelected");

		Map<String, Object> attributes = script.getAttributes();
		assertEquals("container", attributes.get("containerId"));
		assertEquals("admin", attributes.get("owningModuleName"));
		assertEquals("Invoice", attributes.get("owningDocumentName"));
		assertEquals("sales", attributes.get("drivingModuleName"));
		assertEquals("Order", attributes.get("drivingDocumentName"));
		assertEquals("qOrders", attributes.get("queryName"));
		assertEquals("modelOrders", attributes.get("modelName"));
		assertEquals("ctx-1", attributes.get("contextId"));
		assertEquals(Boolean.TRUE, attributes.get("showAdd"));
		assertEquals(Boolean.FALSE, attributes.get("showZoom"));
		assertEquals(Boolean.TRUE, attributes.get("showFilter"));
		assertEquals(Boolean.FALSE, attributes.get("showSummary"));
		assertEquals(Boolean.TRUE, attributes.get("showSnap"));
		assertFalse(attributes.containsKey("stickyHeaderAnchorSelector"));
		assertEquals("onSelected", attributes.get("selectedRemoteCommand"));

		String asString = script.toString();
		assertTrue(asString.contains("owningModuleName=admin"));
		assertTrue(asString.contains("owningDocumentName=Invoice"));
		assertTrue(asString.contains("queryName=qOrders"));
		assertTrue(asString.contains("modelName=modelOrders"));
		assertTrue(asString.contains("contextId=ctx-1"));
		assertTrue(asString.contains("containerId=container"));
	}

	@Test
	void stateConstructorOmitsOptionalNullAttributes() {
		VueListGridScript script = new VueListGridScript("container",
				"admin",
				"Invoice",
				"sales",
				"Order",
				null,
				null,
				null,
				false,
				false,
				false,
				false,
				false,
				null);

		Map<String, Object> attributes = script.getAttributes();
		assertFalse(attributes.containsKey("queryName"));
		assertFalse(attributes.containsKey("modelName"));
		assertFalse(attributes.containsKey("contextId"));
		assertFalse(attributes.containsKey("selectedRemoteCommand"));
		assertFalse(attributes.containsKey("stickyHeaderAnchorSelector"));
	}

	@Test
	void stickyHeaderAnchorSelectorConstructorStoresAttributesAndToStringRemainsUsable() {
		VueListGridScript script = new VueListGridScript("container",
				"admin",
				"Invoice",
				"sales",
				"Order",
				null,
				null,
				null,
				false,
				false,
				false,
				false,
				false,
				null,
				".layout-topbar,#header");

		Map<String, Object> attributes = script.getAttributes();
		assertEquals(".layout-topbar,#header", attributes.get("stickyHeaderAnchorSelector"));
		assertNotNull(script.toString());
	}

	@Test
	void grabAttributesRestoresTransientStateFromComponentAttributes() throws Exception {
		VueListGridScript script = new VueListGridScript();
		Map<String, Object> attributes = script.getAttributes();
		attributes.put("containerId", "container-a");
		attributes.put("owningModuleName", "admin");
		attributes.put("owningDocumentName", "Invoice");
		attributes.put("drivingModuleName", "sales");
		attributes.put("drivingDocumentName", "Order");
		attributes.put("queryName", "invoiceQuery");
		attributes.put("modelName", "invoiceModel");
		attributes.put("contextId", "ctx-a");
		attributes.put("showAdd", Boolean.TRUE);
		attributes.put("showZoom", Boolean.TRUE);
		attributes.put("showFilter", Boolean.FALSE);
		attributes.put("showSummary", Boolean.TRUE);
		attributes.put("showSnap", Boolean.FALSE);
		attributes.put("stickyHeaderAnchorSelector", ".layout-topbar,#header");
		attributes.put("selectedRemoteCommand", "onSelection");

		Method grabAttributes = VueListGridScript.class.getDeclaredMethod("grabAttributes", Map.class);
		grabAttributes.setAccessible(true);
		grabAttributes.invoke(script, attributes);

		String asString = script.toString();
		assertTrue(asString.contains("owningModuleName=admin"));
		assertTrue(asString.contains("owningDocumentName=Invoice"));
		assertTrue(asString.contains("queryName=invoiceQuery"));
		assertTrue(asString.contains("modelName=invoiceModel"));
		assertTrue(asString.contains("contextId=ctx-a"));
		assertTrue(asString.contains("containerId=container-a"));
	}

	@Test
	void defaultConstructorCreatesUsableComponentState() {
		VueListGridScript script = new VueListGridScript();

		assertNotNull(script.getAttributes());
		assertNotNull(script.toString());
	}

	@Test
	void setManagedBeanNameStoresAttributeWithoutRecursing() {
		VueListGridScript script = new VueListGridScript();

		// "managedBeanName" as an attribute key would make Faces call setManagedBeanName() again
		script.setManagedBeanName("skyve");
		assertEquals("skyve", script.getAttributes().get("managedBean"));

		script.setManagedBeanName(null);
		assertFalse(script.getAttributes().containsKey("managedBean"));
	}

	@Test
	@SuppressWarnings("unchecked")
	void setParametersStoresFilterParametersAndParametersLikeSmartClient() {
		FilterParameterImpl filterParameter = new FilterParameterImpl();
		filterParameter.setFilterBinding("baseOffice.name");
		filterParameter.setOperator(FilterOperator.greater);
		filterParameter.setValueBinding("bizId");
		ParameterImpl parameter = new ParameterImpl();
		parameter.setName("bizId");
		parameter.setValue("fixed");

		VueListGridScript script = new VueListGridScript();
		script.setParameters(List.of(filterParameter), List.of(parameter));

		List<Map<String, String>> params = (List<Map<String, String>>) script.getAttributes().get("params");
		assertEquals(2, params.size());
		Map<String, String> filter = params.get(0);
		assertEquals("baseOffice_name", filter.get("name"));
		assertEquals("greaterThan", filter.get("operator"));
		assertEquals("bizId", filter.get("valueBinding"));
		assertFalse(filter.containsKey("value"));
		assertEquals("baseOffice.name", filter.get("newName"));
		Map<String, String> param = params.get(1);
		assertEquals(":bizId", param.get("name"));
		assertEquals("equals", param.get("operator"));
		assertEquals("fixed", param.get("value"));
		assertFalse(param.containsKey("valueBinding"));
		assertEquals("bizId", param.get("newName"));
	}

	@Test
	void setParametersWithNothingDefinedRemovesTheAttribute() {
		VueListGridScript script = new VueListGridScript();
		ParameterImpl parameter = new ParameterImpl();
		parameter.setName("bizId");
		script.setParameters(null, List.of(parameter));
		assertTrue(script.getAttributes().containsKey("params"));

		script.setParameters(List.of(), null);

		assertFalse(script.getAttributes().containsKey("params"));
	}

	@Test
	void resolveParamValueUsesLiteralValueWhenThereIsNoBinding() {
		assertEquals("fixed", VueListGridScript.resolveParamValue(param(null, "fixed"), null));
		assertNull(VueListGridScript.resolveParamValue(param(null, null), null));
	}

	@Test
	void resolveParamValueIsNullForABindingWithoutABean() {
		assertNull(VueListGridScript.resolveParamValue(param("name", null), null));
	}

	@Test
	void resolveParamValueSerialisesBoundValues() {
		Enumeration status = mock(Enumeration.class);
		when(status.toCode()).thenReturn("inOffice");
		Map<String, Object> officeValues = new HashMap<>();
		officeValues.put(Bean.DOCUMENT_ID, "office-1");
		Map<String, Object> values = new HashMap<>();
		values.put("office", new DynamicBean("whosin", "Office", officeValues));
		values.put("status", status);
		values.put("count", Integer.valueOf(3));
		values.put("missing", null);
		DynamicBean bean = new DynamicBean("whosin", "Staff", values);

		assertEquals("office-1", VueListGridScript.resolveParamValue(param("office", null), bean));
		assertEquals("inOffice", VueListGridScript.resolveParamValue(param("status", null), bean));
		assertEquals("3", VueListGridScript.resolveParamValue(param("count", null), bean));
		assertNull(VueListGridScript.resolveParamValue(param("missing", null), bean));
	}

	private static Map<String, String> param(String valueBinding, String value) {
		Map<String, String> result = new TreeMap<>();
		result.put("name", "p");
		result.put("operator", "equals");
		if (valueBinding != null) {
			result.put("valueBinding", valueBinding);
		}
		if (value != null) {
			result.put("value", value);
		}
		return result;
	}

	@Test
	void setUxUiNameAndShowContextMenuStoreAttributes() {
		VueListGridScript script = new VueListGridScript();

		script.setUxUiName("external");
		script.setShowContextMenu(false);
		assertEquals("external", script.getAttributes().get("uxui"));
		assertEquals(Boolean.FALSE, script.getAttributes().get("contextMenu"));

		script.setUxUiName(null);
		script.setShowContextMenu(true);
		assertFalse(script.getAttributes().containsKey("uxui"));
		assertEquals(Boolean.TRUE, script.getAttributes().get("contextMenu"));
	}

	@Test
	void evaluateConditionIsTrueOnlyForATrueValueExpression() throws Exception {
		Method evaluateCondition = VueListGridScript.class.getDeclaredMethod("evaluateCondition", FacesContext.class, String.class);
		evaluateCondition.setAccessible(true);
		VueListGridScript script = new VueListGridScript();
		FacesContext context = mock(FacesContext.class);
		ELContext elContext = mock(ELContext.class);
		when(context.getELContext()).thenReturn(elContext);

		// no value expression
		assertEquals(Boolean.FALSE, evaluateCondition.invoke(script, context, VueListGridScript.DISABLE_ADD_VALUE_EXPRESSION));

		ValueExpression trueExpression = mock(ValueExpression.class);
		when(trueExpression.getValue(elContext)).thenReturn(Boolean.TRUE);
		script.setValueExpression(VueListGridScript.DISABLE_ADD_VALUE_EXPRESSION, trueExpression);
		ValueExpression falseExpression = mock(ValueExpression.class);
		when(falseExpression.getValue(elContext)).thenReturn(Boolean.FALSE);
		script.setValueExpression(VueListGridScript.DISABLE_ZOOM_VALUE_EXPRESSION, falseExpression);

		assertEquals(Boolean.TRUE, evaluateCondition.invoke(script, context, VueListGridScript.DISABLE_ADD_VALUE_EXPRESSION));
		assertEquals(Boolean.FALSE, evaluateCondition.invoke(script, context, VueListGridScript.DISABLE_ZOOM_VALUE_EXPRESSION));
		// no faces context
		assertEquals(Boolean.FALSE, evaluateCondition.invoke(script, null, VueListGridScript.DISABLE_ADD_VALUE_EXPRESSION));
	}

	@Test
	void evaluateConditionFallsBackToALiteralAttributeValue() throws Exception {
		Method evaluateCondition = VueListGridScript.class.getDeclaredMethod("evaluateCondition", FacesContext.class, String.class);
		evaluateCondition.setAccessible(true);
		VueListGridScript script = new VueListGridScript();
		script.getAttributes().put(VueListGridScript.DISABLE_ADD_VALUE_EXPRESSION, Boolean.TRUE);
		script.getAttributes().put(VueListGridScript.DISABLE_ZOOM_VALUE_EXPRESSION, "false");

		assertEquals(Boolean.TRUE, evaluateCondition.invoke(script, null, VueListGridScript.DISABLE_ADD_VALUE_EXPRESSION));
		assertEquals(Boolean.FALSE, evaluateCondition.invoke(script, null, VueListGridScript.DISABLE_ZOOM_VALUE_EXPRESSION));
	}

	@Test
	void createScriptOutputThrowsWhenTheListModelHasNoDrivingDocument() throws Exception {
		bindModelGridMetaData(null);
		try {
			VueListGridScript script = modelScript();

			IllegalStateException e = assertThrows(IllegalStateException.class, () -> invokeCreateScriptOutput(script));

			assertEquals("List model invoiceModel has no driving document", e.getMessage());
		}
		finally {
			clearThreadPersistence();
		}
	}

	@Test
	void createScriptOutputTakesTheDrivingModuleAndDocumentFromTheListModel() throws Exception {
		Document drivingDocument = mock(Document.class);
		when(drivingDocument.getName()).thenReturn("Order");
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");
		bindModelGridMetaData(drivingDocument);
		try {
			VueListGridScript script = modelScript();

			invokeCreateScriptOutput(script);

			String value = (String) script.getValue();
			assertTrue(value.contains("SKYVE.listgrid("), value);
			assertTrue(value.contains("\"drivingModule\":\"sales\""), value);
			assertTrue(value.contains("\"drivingDocument\":\"Order\""), value);
		}
		finally {
			clearThreadPersistence();
		}
	}

	/**
	 * A column with an expression has no binding, so there is no attribute behind it: it is shown as text under
	 * its name, as SmartClient shows it, instead of failing the page. It can be sorted but not filtered.
	 */
	@Test
	void createScriptOutputShowsAnExpressionColumnAsText() throws Exception {
		Document drivingDocument = mock(Document.class);
		when(drivingDocument.getName()).thenReturn("Order");
		when(drivingDocument.getOwningModuleName()).thenReturn("sales");
		MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
		column.setName("kind");
		column.setDisplayName("Kind");
		column.setExpression("case when bean.debit > 0 then 'Charge' else 'Payment' end");
		column.setSelected(true);
		column.setFilterable(false);
		column.setEscape(false);
		bindModelGridMetaData(drivingDocument, column);
		try {
			VueListGridScript script = modelScript();

			invokeCreateScriptOutput(script);

			String value = (String) script.getValue();
			assertTrue(value.contains("\"columns\":[{\"escape\":false,\"field\":\"kind\",\"filterable\":false,"
										+ "\"header\":\"Kind\",\"hidden\":false,\"sortable\":true,\"type\":\"text\"}]"),
						value);
		}
		finally {
			clearThreadPersistence();
		}
	}

	/**
	 * A variant domain column, which SmartClient filters only with iContains, tells the Vue grid so, and the grid
	 * offers it only Contains and Not Contains; a plain text column says nothing.
	 */
	@ParameterizedTest
	@ValueSource(booleans = { true, false })
	void aColumnFilteredOnlyByContainsSaysSo(boolean variantDomain) throws Exception {
		Text attribute = new Text();
		attribute.setName("issuedTo");
		attribute.setDisplayName("Issued To");
		if (variantDomain) {
			attribute.setDomainType(DomainType.variant);
		}

		Map<String, Object> column = columnMap(attribute);

		assertEquals(variantDomain ? Boolean.TRUE : null, column.get("containsOnly"));
		assertEquals("text", column.get("type"));
	}

	/**
	 * A variant or dynamic domain column is a text column, whatever its attribute type, as SmartClient filters it
	 * as text: the Vue grid gives it a text field to filter by its values' descriptions.
	 */
	@ParameterizedTest
	@CsvSource({ "association,variant", "association,dynamic", "integer,variant", "integer,dynamic" })
	void aVariantOrDynamicDomainColumnIsATextColumn(@Nonnull String attributeType, @Nonnull String domainType)
	throws Exception {
		org.skyve.metadata.model.Attribute attribute =
				SmartClientQueryColumnDefinitionFixture.domainAttribute(attributeType, DomainType.valueOf(domainType));

		Map<String, Object> column = columnMap(attribute);

		assertEquals("text", column.get("type"));
	}

	/**
	 * An enumeration with a variant or dynamic domain keeps its drop down, as SmartClient keeps it an enum column
	 * with equals operators.
	 */
	@ParameterizedTest
	@ValueSource(strings = { "variant", "dynamic" })
	void anEnumerationWithADomainStaysAnEnumColumn(@Nonnull String domainType) throws Exception {
		org.skyve.impl.metadata.model.document.field.Enumeration choice =
				new org.skyve.impl.metadata.model.document.field.Enumeration();
		choice.setName("choice");
		choice.setDisplayName("Choice");
		choice.setDomainType(DomainType.valueOf(domainType));

		Map<String, Object> column = columnMap(choice);

		assertEquals("enum", column.get("type"));
	}

	/**
	 * Binds a user whose customer resolves admin.Invoice, whose "invoiceModel" list model has the given
	 * driving document and columns.
	 */
	private static void bindModelGridMetaData(Document drivingDocument, MetaDataQueryColumn... columns) {
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		Module owningModule = mock(Module.class);
		Module drivingModule = mock(Module.class);
		Document owningDocument = mock(Document.class);
		ListModel<Bean> model = mock(ListModel.class);
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("admin")).thenReturn(owningModule);
		when(customer.getModule("sales")).thenReturn(drivingModule);
		when(owningModule.getDocument(customer, "Invoice")).thenReturn(owningDocument);
		when(owningDocument.getListModel(customer, "invoiceModel", true)).thenReturn(model);
		when(model.getDrivingDocument()).thenReturn(drivingDocument);
		when(model.getColumns()).thenReturn(List.of(columns));
		AbstractPersistence persistence = mock(AbstractPersistence.class, CALLS_REAL_METHODS);
		persistence.setUser(user);
		persistence.setForThread();
	}

	private static VueListGridScript modelScript() {
		return new VueListGridScript("container",
										"admin",
										"Invoice",
										"sales",
										"Order",
										null,
										"invoiceModel",
										null,
										true,
										true,
										true,
										false,
										false,
										null);
	}

	/**
	 * The Vue grid's column map for a list column bound to the attribute, from a real SmartClient column
	 * definition built from real metadata (SmartClientQueryColumnDefinitionFixture), so the map follows the
	 * definition's own decisions.
	 */
	@SuppressWarnings({"unchecked", "java:S3011"}) // Exercises the private column metadata without a Faces render
	private static @Nonnull Map<String, Object> columnMap(@Nonnull org.skyve.metadata.model.Attribute attribute)
	throws Exception {
		return SmartClientQueryColumnDefinitionFixture.withDefinition(attribute, (definition, customer, document) -> {
			Class<?> type = Class.forName(VueListGridScript.class.getName() + "$ColumnMetaData");
			Constructor<?> constructor = type.getDeclaredConstructors()[0];
			constructor.setAccessible(true);
			Object metaData = constructor.newInstance(mock(MetaDataQueryProjectedColumn.class),
														definition,
														new TargetMetaData(document, attribute, Object.class),
														customer);
			Method toMap = type.getDeclaredMethod("toMap");
			toMap.setAccessible(true);
			return (Map<String, Object>) Objects.requireNonNull(toMap.invoke(metaData));
		});
	}

	@SuppressWarnings("java:S3011") // Exercises the private script builder without a Faces render
	private static void invokeCreateScriptOutput(VueListGridScript script) throws Exception {
		Method method = VueListGridScript.class.getDeclaredMethod("createScriptOutput", FacesContext.class);
		method.setAccessible(true);
		try {
			method.invoke(script, (Object) null);
		}
		catch (InvocationTargetException e) {
			if (e.getCause() instanceof Exception cause) {
				throw cause;
			}
			throw e;
		}
	}

	@SuppressWarnings({"unchecked", "java:S3011"}) // Test cleanup must access the framework-owned thread-local
	private static void clearThreadPersistence() throws ReflectiveOperationException {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		((ThreadLocal<AbstractPersistence>) field.get(null)).remove();
	}
}
