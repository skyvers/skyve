package modules.admin.Tag;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.notNullValue;
import static org.hamcrest.CoreMatchers.nullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Assertions;
import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.sail.mock.MockWebContext;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.OWASP;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Tag;
import util.AbstractH2Test;

/**
 * H2-backed tests for TagBizlet covering getDynamicDomainValues,
 * getVariantDomainValues, preExecute and preRerender.
 */
@SuppressWarnings("static-method")
class TagBizletH2Test extends AbstractH2Test {

	private static final TagBizlet bizlet = new TagBizlet();

	private DataBuilder db;
	private TagExtension bean;
	private MockWebContext webContext;

	@BeforeEach
	void setup() {
		db = new DataBuilder().fixture(FixtureType.crud);
		bean = db.build(AdminDocument.TAG);
		webContext = new MockWebContext();
	}

	// ---- getVariantDomainValues ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getVariantDomainValuesForUploadModuleNameReturnsModules() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(Tag.uploadModuleNamePropertyName);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected at least one module");
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getVariantDomainValuesForActionModuleNameReturnsModules() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues(Tag.actionModuleNamePropertyName);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected at least one module");
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getVariantDomainValuesForUnknownAttributeReturnsEmpty() throws Exception {
		List<DomainValue> result = bizlet.getVariantDomainValues("unknownAttribute");
		assertThat(result, is(notNullValue()));
		assertTrue(result.isEmpty());
	}

	// ---- getDynamicDomainValues: actionDocumentName ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForActionDocumentNameWithModuleSetReturnsDocuments() throws Exception {
		bean.setActionModuleName("admin");

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.actionDocumentNamePropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected documents in admin module");
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForActionDocumentNameWithNullModuleReturnsEmpty() throws Exception {
		bean.setActionModuleName(null);

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.actionDocumentNamePropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertTrue(result.isEmpty());
	}

	// ---- getDynamicDomainValues: uploadDocumentName ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForUploadDocumentNameWithModuleSetReturnsDocuments() throws Exception {
		bean.setUploadModuleName("admin");

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.uploadDocumentNamePropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected documents in admin module");
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForUploadDocumentNameWithNullModuleReturnsEmpty() throws Exception {
		bean.setUploadModuleName(null);

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.uploadDocumentNamePropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertTrue(result.isEmpty());
	}

	// ---- getDynamicDomainValues: attributeName ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForAttributeNameWithBothModuleAndDocumentReturnsAttributes() throws Exception {
		bean.setUploadModuleName("admin");
		bean.setUploadDocumentName("User");

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.attributeNamePropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected attributes in User document");
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForAttributeNameWithNullModuleReturnsEmpty() throws Exception {
		bean.setUploadModuleName(null);
		bean.setUploadDocumentName("User");

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.attributeNamePropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertTrue(result.isEmpty());
	}

	// ---- getDynamicDomainValues: operandTag ----

	@Test
	void getDynamicDomainValuesForOperandTagReturnsOtherTags() throws Exception {
		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.operandTagPropertyName, bean);
		assertThat(result, is(notNullValue()));
		// No other tags in test DB — may be empty, but should not throw
	}

	// ---- getDynamicDomainValues: documentAction ----

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForDocumentActionWithModuleAndDocumentReturnsActions() throws Exception {
		bean.setActionModuleName("admin");
		bean.setActionDocumentName("User");

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.documentActionPropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertFalse(result.isEmpty(), "Expected actions in User document");
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForDocumentActionWithNullDocumentReturnsEmpty() throws Exception {
		bean.setActionModuleName("admin");
		bean.setActionDocumentName(null);

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.documentActionPropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertTrue(result.isEmpty());
	}

	// ---- getDynamicDomainValues: documentCondition ----

	@Test
	void getDynamicDomainValuesForDocumentConditionWithModuleAndDocumentReturnsConditions() throws Exception {
		bean.setActionModuleName("admin");
		bean.setActionDocumentName("User");

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.documentConditionPropertyName, bean);
		assertThat(result, is(notNullValue()));
		// User document may or may not have conditions - shouldn't throw
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void getDynamicDomainValuesForDocumentConditionWithNullDocumentReturnsEmpty() throws Exception {
		bean.setActionModuleName("admin");
		bean.setActionDocumentName(null);

		List<DomainValue> result = bizlet.getDynamicDomainValues(Tag.documentConditionPropertyName, bean);
		assertThat(result, is(notNullValue()));
		assertTrue(result.isEmpty());
	}

	// ---- preExecute: Edit action ----

	@Test
	void preExecuteEditWithNullUploadModuleNameSetsDefaultModule() throws Exception {
		bean.setUploadModuleName(null);
		bean.setActionModuleName(null);
		bean.setFileHasHeaders(null);

		TagExtension result = bizlet.preExecute(ImplicitActionName.Edit, bean, null, webContext);

		assertNotNull(result);
		assertThat(result.getUploadModuleName(), is(notNullValue()));
		assertThat(result.getActionModuleName(), is(notNullValue()));
		assertThat(result.getFileHasHeaders(), is(Boolean.TRUE));
	}

	@Test
	void preExecuteEditWithExistingModuleKeepsExistingModule() throws Exception {
		bean.setUploadModuleName("admin");
		bean.setActionModuleName("admin");
		bean.setFileHasHeaders(Boolean.FALSE);

		TagExtension result = bizlet.preExecute(ImplicitActionName.Edit, bean, null, webContext);

		assertNotNull(result);
		// Upload/action module should remain "admin" since it was already set
		assertThat(result.getUploadModuleName(), is("admin"));
		assertThat(result.getActionModuleName(), is("admin"));
		// fileHasHeaders was already set, so should not be changed
		assertThat(result.getFileHasHeaders(), is(Boolean.FALSE));
	}

	@Test
	void preExecuteEditSetsCounters() throws Exception {
		bean.setUploadModuleName("admin");
		bean.setUploadDocumentName("User");
		bean.setActionModuleName("admin");
		bean.setActionDocumentName("User");
		bean.setName("Test Tag");

		TagExtension result = bizlet.preExecute(ImplicitActionName.Edit, bean, null, webContext);

		assertNotNull(result);
		assertThat(result.getTotalTagged(), is(notNullValue()));
		assertThat(result.getUploadTagged(), is(notNullValue()));
	}

	// ---- preRerender ----

	@Test
	void preRerenderUploadModuleNameClearsUploadDocumentName() throws Exception {
		bean.setUploadModuleName("admin");
		bean.setUploadDocumentName("User");
		bean.setAttributeName("userName");

		bizlet.preRerender(Tag.uploadModuleNamePropertyName, bean, webContext);

		assertThat(bean.getUploadDocumentName(), is(nullValue()));
		assertThat(bean.getAttributeName(), is(nullValue()));
	}

	@Test
	void preRerenderUploadDocumentNameClearsAttributeName() throws Exception {
		bean.setUploadModuleName("admin");
		bean.setUploadDocumentName("User");
		bean.setAttributeName("userName");

		bizlet.preRerender(Tag.uploadDocumentNamePropertyName, bean, webContext);

		assertThat(bean.getAttributeName(), is(nullValue()));
	}

	@Test
	void preRerenderActionModuleNameClearsActionDocumentName() throws Exception {
		bean.setActionModuleName("admin");
		bean.setActionDocumentName("User");
		bean.setDocumentAction("some action");

		bizlet.preRerender(Tag.actionModuleNamePropertyName, bean, webContext);

		assertThat(bean.getActionDocumentName(), is(nullValue()));
		assertThat(bean.getDocumentAction(), is(nullValue()));
	}

	@Test
	void preRerenderActionDocumentNameClearsDocumentAction() throws Exception {
		bean.setActionModuleName("admin");
		bean.setActionDocumentName("User");
		bean.setDocumentAction("some action");

		bizlet.preRerender(Tag.actionDocumentNamePropertyName, bean, webContext);

		assertThat(bean.getDocumentAction(), is(nullValue()));
	}

	@Test
	void preRerenderWithUnknownSourceDoesNotThrow() {
		Assertions.assertDoesNotThrow(() -> bizlet.preRerender("unknownSource", bean, webContext));
		// no exception expected
	}

	// ---- validate ----

	/**
	 * The condition is validated as data against the action document, or untyped without one: a named condition or a
	 * safe expression passes, and a method call on the bean or a lambda is an error on the condition, escaped.
	 */
	@Test
	void validateChecksAnInlineConditionAsData() {
		Assertions.assertAll(() -> assertNull(validate("admin", "User", null)),
								() -> assertNull(validate("admin", "User", "created")),
								() -> assertNull(validate("admin", "User", "{el:bean.userName == 'x'}")),
								() -> assertNull(validate(null, null, "{el:bean.userName == 'x'}")),
								() -> Assertions.assertEquals("Expression bean.isPersisted() is refused in text from data: [beanMethod] At line 1, column 6: an expression calls no method on a admin.User: read its attributes.",
																validate("admin", "User", "{el:bean.isPersisted()}")),
								() -> Assertions.assertEquals("Expression bean.getClass() is refused in text from data: [unknownMethod] At line 1, column 6: `getClass` is on no type&#39;s list of methods.",
																validate(null, null, "not{el:bean.getClass()}")),
								() -> Assertions.assertEquals("Expression bean.userName == &#39;&lt;b&gt;&#39; ? (f -&gt; f(f))(f -&gt; f(f)) : 1 is refused in text from data: [lambda] At line 1, column 29: `-&gt;` makes a lambda expression, which is not allowed.",
																validate("admin", "User", "{el:bean.userName == '<b>' ? (f -> f(f))(f -> f(f)) : 1}")));
	}

	/**
	 * Saving checks every form of condition the tag action evaluates, and refuses exactly what it refuses: names the
	 * document declares or that are boolean bindings pass, and a prefixed expression without braces, a class segment or
	 * text that leaves the expression is refused.
	 */
	@Test
	void validateChecksEveryFormTheActionEvaluates() {
		String leaves = "1}'${(f -> f(f))(f -> f(f))}'${1";
		String leavesRefusal = OWASP.escapeHtml("Expression " + leaves + " is refused in text from data: [strayBrace] At line 1, column 2: a `}` outside a string would end the expression early.");
		Assertions.assertAll(() -> assertNull(validate("admin", "User", "true")),
								() -> assertNull(validate("admin", "User", "false")),
								() -> assertNull(validate("admin", "User", "notCreated")),
								() -> assertNull(validate("admin", "User", "activated")),
								() -> Assertions.assertEquals("Expression bean.getClass() is refused in text from data: [unknownMethod] At line 1, column 6: `getClass` is on no type&#39;s list of methods.",
																validate("admin", "User", "el:bean.getClass()")),
								() -> Assertions.assertEquals("Expression class is refused in text from data: it uses the binding segment class",
																validate("admin", "User", "class")),
								() -> Assertions.assertEquals(leavesRefusal, validate("admin", "User", "{el:" + leaves + "}")),
								() -> Assertions.assertEquals(leavesRefusal, validate("admin", "User", "not{el:" + leaves + "}")),
								() -> Assertions.assertEquals(leavesRefusal, validate("admin", "User", "el:" + leaves)),
								() -> Assertions.assertEquals(leavesRefusal, validate(null, null, "{rtel:" + leaves + "}")));
	}

	/**
	 * Saving a tag refuses a method call in its condition, on the condition's binding (the dynamic domain is not
	 * checked on save, so the bizlet's validation is what refuses it).
	 */
	@Test
	void saveRefusesAMethodCallInTheCondition() {
		bean.setActionModuleName("admin");
		bean.setActionDocumentName("User");
		bean.setDocumentCondition("{el:bean.isPersisted()}");

		Persistence persistence = CORE.getPersistence();
		ValidationException e = Assertions.assertThrows(ValidationException.class, () -> persistence.save(bean));

		Message message = e.getMessages().get(0);
		Assertions.assertAll(() -> Assertions.assertEquals(Tag.documentConditionPropertyName, message.getBindings().iterator().next()),
								() -> Assertions.assertEquals("Expression bean.isPersisted() is refused in text from data: [beanMethod] At line 1, column 6: an expression calls no method on a admin.User: read its attributes.",
																message.getText()));
	}

	/**
	 * Validates the tag with the action document and condition.
	 *
	 * @return	the text of the condition's error, or {@code null} when there is none
	 */
	private String validate(String moduleName, String documentName, String condition) throws Exception {
		bean.setActionModuleName(moduleName);
		bean.setActionDocumentName(documentName);
		bean.setDocumentCondition(condition);
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		List<Message> messages = e.getMessages();
		if (messages.isEmpty()) {
			return null;
		}
		Message message = messages.get(0);
		Assertions.assertEquals(Tag.documentConditionPropertyName, message.getBindings().iterator().next());
		return message.getText();
	}
}
