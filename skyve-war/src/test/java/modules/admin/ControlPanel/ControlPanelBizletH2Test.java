package modules.admin.ControlPanel;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.notNullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Assertions;
import org.skyve.impl.sail.mock.MockWebContext;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.router.UxUi;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.inject.Inject;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.ControlPanel;
import util.AbstractH2Test;

/**
 * H2-backed tests for ControlPanelBizlet covering getConstantDomainValues,
 * getDynamicDomainValues, getVariantDomainValues, complete, preRerender and newInstance.
 */
class ControlPanelBizletH2Test extends AbstractH2Test {

	@Inject
	private ControlPanelBizlet bizlet;

	private DataBuilder db;
	private ControlPanelExtension bean;
	private MockWebContext webContext;

	@BeforeEach
	void setup() {
		db = new DataBuilder().fixture(FixtureType.crud);
		bean = db.build(AdminDocument.CONTROL_PANEL);
		webContext = new MockWebContext();
	}

	// ---- newInstance ----

	@Test
	void newInstanceSetsSailUser() throws Exception {
		ControlPanelExtension result = bizlet.newInstance(bean);
		assertNotNull(result);
		assertNotNull(result.getSailUser());
	}

	@Test
	void newInstanceSetsSailBaseUrl() throws Exception {
		ControlPanelExtension result = bizlet.newInstance(bean);
		assertNotNull(result);
		assertNotNull(result.getSailBaseUrl());
	}

	@Test
	void newInstanceSetsSessionCount() throws Exception {
		ControlPanelExtension result = bizlet.newInstance(bean);
		assertNotNull(result);
		assertNotNull(result.getSessionCount());
	}

	// ---- getConstantDomainValues: selectedCache ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getConstantDomainValuesForSelectedCacheReturnsNonEmptyList() throws Exception {
		List<DomainValue> result = bizlet.getConstantDomainValues(ControlPanel.selectedCachePropertyName);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected at least conversation cache");
	}

	// ---- getConstantDomainValues: testModuleName ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getConstantDomainValuesForTestModuleNameReturnsModules() throws Exception {
		List<DomainValue> result = bizlet.getConstantDomainValues(ControlPanel.testModuleNamePropertyName);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected at least one module");
	}

	// ---- getConstantDomainValues: unknown attribute ----

	@Test
	void getConstantDomainValuesForUnknownAttributeReturnsNull() throws Exception {
		List<DomainValue> result = bizlet.getConstantDomainValues("unknownAttribute");
		assertNull(result);
	}

	// ---- getDynamicDomainValues: testDocumentNames ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForTestDocumentNamesWithModuleSetReturnsDocuments() throws Exception {
		bean.setTestModuleName("admin");

		List<DomainValue> result = bizlet.getDynamicDomainValues(ControlPanel.testDocumentNamesPropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected persistable documents in admin module");
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForTestDocumentNamesWithNullModuleReturnsEmpty() throws Exception {
		bean.setTestModuleName(null);

		List<DomainValue> result = bizlet.getDynamicDomainValues(ControlPanel.testDocumentNamesPropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertTrue(result.isEmpty());
	}

	// ---- getVariantDomainValues: customerNameToSwapTo ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getVariantDomainValuesForCustomerNameToSwapToReturnsCustomers() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(ControlPanel.customerNameToSwapToPropertyName);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected at least one customer");
	}

	// ---- getVariantDomainValues: sailModuleName ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getVariantDomainValuesForSailModuleNameReturnsModules() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(ControlPanel.sailModuleNamePropertyName);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected at least one module");
	}

	// ---- getVariantDomainValues: sailUxUi ----

	/**
	 * The SAIL UX/UI choice lists the router's UX/UIs but the agent UX/UI, which no browser shows.
	 */
	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getVariantDomainValuesForSailUxUiReturnsUxUis() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(ControlPanel.sailUxUiPropertyName);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected at least one UX/UI");
		assertFalse(result.stream().anyMatch(value -> UxUi.AGENT_NAME.equals(value.getCode())), result::toString);
	}

	// ---- complete: testTagName ----

	@Test
	void completeForTestTagNameReturnsListWithoutException() throws Exception {
		List<String> result = bizlet.complete(ControlPanel.testTagNamePropertyName, "test", bean);
		assertThat(result, is(notNullValue()));
	}

	// ---- preRerender: push ----

	@Test
	void preRerenderPushClearsTestDocumentNames() throws Exception {
		bean.getTestDocumentNames().add(modules.admin.domain.ModuleDocument.newInstance());

		bizlet.preRerender("push", bean, webContext);

		assertTrue(bean.getTestDocumentNames().isEmpty());
	}

	@Test
	void preRerenderUnknownSourceDoesNotThrow() {
		Assertions.assertDoesNotThrow(() -> bizlet.preRerender("unknown", bean, webContext));
		// no exception expected
	}
}
