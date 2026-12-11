package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.invoke.MethodHandles;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.Month;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.metadata.model.document.CollectionImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.el.ELContext;
import jakarta.el.ELException;
import jakarta.el.ELResolver;

/**
 * Probes the data mode of {@link ELExpressionEvaluator}, which {@link DataELResolver} restricts: each refused form is
 * refused when evaluated and when validated, each allowed form works, and the metadata mode still evaluates what the
 * data mode refuses.
 */
@SuppressWarnings({"static-method", "null"})
class DataELResolverTest {
	private static final String REFUSED = "is refused in text from data";

	/** The forms the data mode refuses, each with the member or form the refusal names. */
	private static final String[][] REFUSED_FORMS = {
		{"Runtime.getRuntime().availableProcessors()", "the static method getRuntime of java.lang.Runtime"},
		{"System.getProperty('java.version')", "the static method getProperty of java.lang.System"},
		{"bean.getClass().getName()", "the method getClass"},
		{"''.getClass().forName('java.lang.Runtime')", "the method getClass"},
		{"bean.class", "the property class"},
		{"bean.text.class.name", "the property class"},
		{"bean.class.classLoader", "the property class"},
		{"bean['class']", "the property class"},
		{"bean.level.declaringClass", "the property declaringClass"},
		{"Integer(5)", "a constructor of java.lang.Integer"},
		{"Integer.MAX_VALUE", "the static field MAX_VALUE of java.lang.Integer"},
		{"(x -> x.getClass())(bean)", "a lambda expression"},
		{"bean.text.transform(s -> s)", "a lambda expression"},
		{"bean.text = 'x'", "an assignment to text"},
		{"x = 1; x", "an assignment to x"},
		{"stash.clear()", "the method clear on "},
		{"bean.items.clear()", "the method clear on "},
		{"bean.items.stream()", "the method stream on "},
		{"bean.isChanged()", "the method isChanged on "},
		{"user.getName()", "the method getName on "},
		{"bean.text.wait()", "the method wait"},
		{"bean.text.notifyAll()", "the method notifyAll"},
		{"newDateOnly().setTime(0)", "the method setTime"},
		{"Math.max(1, 2)", "the static method max of java.lang.Math"},
		{"true.getBoolean('x')", "the static method getBoolean of java.lang.Boolean"},
		{"(1).getLong('x')", "the static method getLong of java.lang.Long"},
		{"''.valueOf(1)", "the static method valueOf of java.lang.String"},
		{"'%s'.format('%s', 1)", "the static method format of java.lang.String"},
		{"'ab'.repeat(2)", "the method repeat on "},
		{"newDecimal2(2).pow(3)", "the method pow on "},
		{"user.passwordHash", "the property passwordHash of the user"},
		{"user.sessionId", "the property sessionId of the user"}
	};

	/** A bean with text, a collection and an enumeration the expression can name as {@code Level}. */
	public static final class DataBean extends DynamicBean {
		private static final long serialVersionUID = 1L;

		/** The levels. */
		public enum Level { LOW, HIGH }

		DataBean() {
			super("test", "Data", new HashMap<>(Map.of("text", "hello",
															"items", new ArrayList<>(List.of("a", "b")),
															"level", Level.HIGH)));
		}
	}

	@BeforeEach
	void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		when(user.getName()).thenReturn("fred");
		when(user.getContactName()).thenReturn("Fred Smith");
		Customer customer = customer();
		when(user.getCustomer()).thenReturn(customer);
		SortedMap<String, Object> stash = new TreeMap<>();
		stash.put("key", "value");
		stash.put("flag", Boolean.TRUE);
		stash.put("letter", Character.valueOf('a'));
		stash.put("count", Integer.valueOf(5));
		stash.put("date", new Date(0));
		stash.put("when", LocalDate.of(2026, Month.JANUARY, 2));
		stash.put("type", String.class);
		stash.put("loader", ClassLoader.getSystemClassLoader());
		stash.put("method", Object.class.getMethods()[0]);
		stash.put("lookup", MethodHandles.publicLookup());
		stash.put("atomic", new AtomicInteger(1));
		stash.put("big", BigDecimal.TEN);
		stash.put("zone", ZoneOffset.UTC);
		when(persistence.getUser()).thenReturn(user);
		when(persistence.getStash()).thenReturn(stash);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
	}

	@AfterEach
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	@Test
	void valuesHaveTheirMethodsButReflectiveValuesNoProperties() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		assertAll(() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("stash['flag'].booleanValue()", bean)),
					() -> assertEquals(Character.valueOf('a'), evaluator.evaluateDataWithoutPrefixOrSuffix("stash['letter'].charValue()", bean)),
					() -> assertEquals(Double.valueOf(5), evaluator.evaluateDataWithoutPrefixOrSuffix("stash['count'].doubleValue()", bean)),
					() -> assertEquals(Long.valueOf(0), evaluator.evaluateDataWithoutPrefixOrSuffix("stash['date'].getTime()", bean)),
					() -> assertEquals(Integer.valueOf(2026), evaluator.evaluateDataWithoutPrefixOrSuffix("stash['when'].getYear()", bean)),
					() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("stash['zone'].getRules().isFixedOffset()", bean)),
					() -> assertEquals(BigDecimal.valueOf(20), evaluator.evaluateDataWithoutPrefixOrSuffix("stash['big'].add(stash['big'])", bean)));
		assertAll(Stream.of(new String[][] {{"stash['type'].name", "the property name of java.lang.Class"},
												{"stash['loader'].parent", "the property parent of "},
												{"stash['method'].name", "the property name of java.lang.reflect.Method"},
												{"stash['lookup'].lookupClass", "the property lookupClass of java.lang.invoke.MethodHandles$Lookup"},
												{"Level.NONE", "the static field NONE of " + DataBean.Level.class.getName()},
												{"stash['atomic'].incrementAndGet()", "the method incrementAndGet on java.util.concurrent.atomic.AtomicInteger"},
												{"stash['big'].pow(999999999)", "the method pow on java.math.BigDecimal"},
												{"stash['big'].valueOf(1)", "the static method valueOf of java.math.BigDecimal"},
												{"bean.level.name()", "the method name on " + DataBean.Level.class.getName()}})
						.map(form -> (Executable) () -> {
							String message = assertThrows(RefusedExpressionException.class,
															() -> evaluator.evaluateDataWithoutPrefixOrSuffix(form[0], bean),
															form[0]).getReason();
							assertTrue(message.contains(form[1]), message);
						}));
	}

	@Test
	void theResolverDelegatesWhatEvaluationDoesNotAskAndRefusesACallOnNothing() {
		ELResolver delegate = mock(ELResolver.class);
		ELContext context = mock(ELContext.class);
		when(Boolean.valueOf(delegate.isReadOnly(context, "base", "property"))).thenReturn(Boolean.TRUE);
		doReturn(String.class).when(delegate).getCommonPropertyType(context, "base");
		DataELResolver resolver = new DataELResolver(delegate, "x.y()", false);
		assertAll(() -> assertTrue(resolver.isReadOnly(context, "base", "property")),
					() -> assertEquals(String.class, resolver.getCommonPropertyType(context, "base")),
					() -> assertEquals(RefusedExpressionException.message("x.y()", "the method y on nothing"),
										assertThrows(RefusedExpressionException.class,
														() -> resolver.invoke(context, null, "y", null, null)).getReason()));
	}

	@Test
	void refusedFormsAreRefusedWhenEvaluated() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			String expression = form[0];
			DataBean bean = new DataBean();
			RefusedExpressionException e = assertThrows(RefusedExpressionException.class,
															() -> evaluator.evaluateDataWithoutPrefixOrSuffix(expression, bean),
															expression);
			String message = e.getReason();
			assertTrue(message.startsWith("Expression " + expression + ' ' + REFUSED), message);
			assertTrue(message.contains(form[1]), message);
		}));
	}

	@Test
	void refusedFormsAreRefusedWhenValidated() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		DocumentImpl document = document();
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			String expression = form[0];
			String error = evaluator.validateDataWithoutPrefixOrSuffix(expression, null, customer, null, document);
			assertNotNull(error, expression);
			assertTrue(error.contains(REFUSED) && error.contains(form[1]), error);
		}));
	}

	@Test
	void refusedFormsAreRefusedWhenValidatedWithoutTypes() {
		ELExpressionEvaluator rtel = new ELExpressionEvaluator(false);
		ELExpressionEvaluator el = new ELExpressionEvaluator(true);
		Customer customer = customer();
		assertAll(Stream.of(REFUSED_FORMS)
							// without a document, the bean's properties are of unknown type, so only calls on them are checked when evaluated
							.filter(form -> ! form[0].startsWith("bean.items"))
							.flatMap(form -> Stream.of(rtel, el).map(evaluator -> (Executable) () -> {
								String error = evaluator.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, null);
								assertNotNull(error, form[0]);
								assertTrue(error.contains(REFUSED) && error.contains(form[1]), error);
							})));
	}

	@Test
	void validationWithoutTypesReportsOnlySyntaxAndRefusals() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(false);
		Customer customer = customer();
		assertAll(() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.anything.toUpperCase()", null, customer, null, null)),
					() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.level == Level.HIGH", null, customer, null, null)),
					() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("user.name += stash['key']", null, customer, null, null)),
					() -> assertTrue(evaluator.validateDataWithoutPrefixOrSuffix("bean.(", null, customer, null, null).contains("is malformed")),
					() -> assertEquals(RefusedExpressionException.message("bean.getBizKey()", "the method getBizKey on a bean"),
										evaluator.validateDataWithoutPrefixOrSuffix("bean.getBizKey()", null, customer, null, null)));
	}

	@Test
	void aLambdaIsRefusedBeforeItIsParsedButAnArrowInAStringIsNot() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		Customer customer = customer();
		DocumentImpl document = document();
		String loop = "(f -> f(f))(f -> f(f))";
		String refusal = RefusedExpressionException.message(loop, "a lambda expression");
		assertAll(() -> assertEquals(refusal, assertThrows(RefusedExpressionException.class, () -> evaluator.evaluateDataWithoutPrefixOrSuffix(loop, bean)).getReason()),
					() -> assertEquals(refusal, evaluator.validateDataWithoutPrefixOrSuffix(loop, null, customer, null, document)),
					() -> assertEquals(refusal, evaluator.validateDataWithoutPrefixOrSuffix(loop, null, customer, null, null)),
					() -> assertEquals("a->b", evaluator.evaluateDataWithoutPrefixOrSuffix("'a->b'", bean)),
					() -> assertEquals("x->\"y", evaluator.evaluateDataWithoutPrefixOrSuffix("\"x->\\\"y\"", bean)),
					() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.text == 'a->b'", null, customer, null, document)),
					() -> assertNull(ELExpressionEvaluator.findOutsideStringLiterals("'it\\'s->' + \"->\"", "->")),
					() -> assertEquals("->", ELExpressionEvaluator.findOutsideStringLiterals("'\\\\'->x", "->")),
					() -> assertEquals("->", ELExpressionEvaluator.findOutsideStringLiterals("\"'\" + x -> x", "->")),
					() -> assertNull(ELExpressionEvaluator.findOutsideStringLiterals("bean.text", "->")),
					() -> assertEquals(";", ELExpressionEvaluator.findOutsideStringLiterals("x = 1; x", ";")));
	}

	/**
	 * A <code>}</code> that ends the wrapping <code>${...}</code>, or a nested <code>${</code> or <code>#{</code>,
	 * would make the rest composite literal text, whose quotes would hide a lambda from the scan: refused on every
	 * path, before anything runs, so nothing overflows the stack.
	 */
	@Test
	void textThatLeavesTheExpressionIsRefused() {
		ELExpressionEvaluator el = new ELExpressionEvaluator(true);
		ELExpressionEvaluator rtel = new ELExpressionEvaluator(false);
		DataBean bean = new DataBean();
		Customer customer = customer();
		DocumentImpl document = document();
		String[][] forms = {{"1}'${(f -> f(f))(f -> f(f))}'${1", "a } that ends the expression"},
							{"1}\"${(x -> 'LAMBDA-RAN')(0)}\"${1", "a } that ends the expression"},
							{"1}'${(g -> g(g)(16))(f -> n -> n > 0 ? f(f)(n-1) + f(f)(n-1) : 1)}'${1", "a } that ends the expression"},
							{"'a' + ${1}", "a nested ${"},
							{"'a' + #{1}", "a nested #{"}};
		assertAll(Stream.of(forms).flatMap(form -> {
			String refusal = RefusedExpressionException.message(form[0], form[1]);
			return Stream.of((Executable) () -> assertEquals(refusal, assertThrows(RefusedExpressionException.class, () -> el.evaluateDataWithoutPrefixOrSuffix(form[0], bean)).getReason()),
								() -> assertEquals(refusal, el.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, document)),
								() -> assertEquals(refusal, el.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, null)),
								() -> assertEquals(refusal, rtel.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, null)));
		}));
		assertAll(() -> assertEquals(Long.valueOf(1), el.evaluateDataWithoutPrefixOrSuffix("{'a': 1}['a']", bean)),
					() -> assertEquals("}{${#{", el.evaluateDataWithoutPrefixOrSuffix("'}{${#{'", bean)),
					() -> assertEquals("}", ELExpressionEvaluator.findOutsideStringLiterals("{1}}", "->")));
	}

	/**
	 * Completion evaluates the penultimate expression of the typed fragment as data, so a call after a statement
	 * separator runs nothing and a refusal lists nothing.
	 */
	@Test
	void completionEvaluatesThePenultimateExpressionAsData() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		Module module = mock(Module.class);
		DocumentImpl document = document();
		String property = "skyve.safeEl.completion";
		List<String> refused = evaluator.completeWithoutPrefixOrSuffix("bean.text; System.setProperty('" + property + "', 'yes').", customer, module, document);
		List<String> allowed = evaluator.completeWithoutPrefixOrSuffix("bean.text.", customer, module, document);
		assertAll(() -> assertTrue(refused.isEmpty(), refused::toString),
					() -> assertNull(System.getProperty(property)),
					() -> assertTrue(allowed.contains("bean.text.length()"), allowed::toString));
	}

	@Test
	void allowedFormsEvaluate() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		assertAll(() -> assertEquals("HELLO", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text.toUpperCase()", bean)),
					() -> assertEquals("hello world", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text += ' world'", bean)),
					() -> assertEquals(Long.valueOf(7), evaluator.evaluateDataWithoutPrefixOrSuffix("1 + 2 * 3", bean)),
					() -> assertEquals("yes", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text == 'hello' ? 'yes' : 'no'", bean)),
					() -> assertEquals(Boolean.FALSE, evaluator.evaluateDataWithoutPrefixOrSuffix("empty bean.text", bean)),
					() -> assertInstanceOf(DateOnly.class, evaluator.evaluateDataWithoutPrefixOrSuffix("newDateOnly()", bean)),
					() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("newDateOnly().getTime() > 0", bean)),
					() -> assertEquals(new Decimal2(1.5), evaluator.evaluateDataWithoutPrefixOrSuffix("newDecimal2(1.5)", bean)),
					() -> assertEquals(new Decimal2("1.5"), evaluator.evaluateDataWithoutPrefixOrSuffix("Decimal2('1.5')", bean)),
					() -> assertEquals(Decimal2.ONE, evaluator.evaluateDataWithoutPrefixOrSuffix("Decimal2.ONE", bean)),
					() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("bean.level == Level.HIGH", bean)),
					() -> assertEquals(Integer.valueOf(2), evaluator.evaluateDataWithoutPrefixOrSuffix("bean.items.size()", bean)),
					() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("bean.items.contains('a')", bean)),
					() -> assertEquals("fred", evaluator.evaluateDataWithoutPrefixOrSuffix("user.name", bean)),
					() -> assertEquals("Fred Smith", evaluator.evaluateDataWithoutPrefixOrSuffix("user.contactName", bean)),
					() -> assertEquals("value", evaluator.evaluateDataWithoutPrefixOrSuffix("stash['key']", bean)),
					() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("stash.containsKey('key') and not stash.isEmpty()", bean)));
	}

	@Test
	void allowedFormsValidate() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		DocumentImpl document = document();
		assertAll(Stream.of("bean.text.toUpperCase()",
								"bean.text += ' world'",
								"1 + 2 * 3",
								"bean.text == 'hello' ? 'yes' : 'no'",
								"empty bean.text",
								"newDecimal2(1.5)",
								"Decimal2('1.5')",
								"Decimal2.ONE",
								"bean.level == Level.HIGH",
								"bean.items.size()",
								"user.name",
								"user.contactName",
								"user.attributes['key']",
								"stash['key']")
							.map(expression -> (Executable) () -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix(expression, null, customer, null, document), expression)));
	}

	@Test
	void metadataModeStillEvaluatesWhatDataModeRefuses() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			DataBean bean = new DataBean();
			String expression = form[0];
			if (expression.endsWith(".wait()") || expression.endsWith(".notifyAll()")) {
				// called for real, without holding the monitor
				ELException e = assertThrows(ELException.class, () -> evaluator.evaluateWithoutPrefixOrSuffix(expression, bean), expression);
				assertInstanceOf(IllegalMonitorStateException.class, e.getCause(), expression);
			}
			else {
				assertDoesNotThrow(() -> evaluator.evaluateWithoutPrefixOrSuffix(expression, bean), expression);
			}
		}));
		DataBean bean = new DataBean();
		assertAll(() -> assertEquals(Integer.valueOf(Runtime.getRuntime().availableProcessors()),
										evaluator.evaluateWithoutPrefixOrSuffix("Runtime.getRuntime().availableProcessors()", bean)),
					() -> assertEquals(System.getProperty("java.version"),
										evaluator.evaluateWithoutPrefixOrSuffix("System.getProperty('java.version')", bean)),
					() -> assertEquals(DataBean.class.getName(), evaluator.evaluateWithoutPrefixOrSuffix("bean.getClass().getName()", bean)),
					() -> assertEquals(String.class.getName(), evaluator.evaluateWithoutPrefixOrSuffix("bean.text.class.name", bean)));
	}

	@Test
	void aQualifiedStaticCallResolvesInNeitherMode() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		String expression = "java.lang.Math.max(1, 2)";
		Exception data = assertThrows(Exception.class, () -> evaluator.evaluateDataWithoutPrefixOrSuffix(expression, bean));
		assertFalse(data instanceof RefusedExpressionException, data.getMessage());
		assertThrows(Exception.class, () -> evaluator.evaluateWithoutPrefixOrSuffix(expression, bean));
		Customer customer = customer();
		assertNotNull(evaluator.validateDataWithoutPrefixOrSuffix(expression, null, customer, null, document()));
	}

	@Test
	void dataValidationChecksTheReturnType() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		DocumentImpl document = document();
		assertAll(() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.text", String.class, customer, null, document)),
					() -> assertTrue(evaluator.validateDataWithoutPrefixOrSuffix("bean.text", Integer.class, customer, null, document).contains("incompatible")));
	}

	/**
	 * Builds a customer whose test module holds {@link #document()} and the child document of its collection.
	 */
	private static Customer customer() {
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		DocumentImpl child = new DocumentImpl();
		child.setOwningModuleName("test");
		child.setName("Child");
		when(customer.getModule("test")).thenReturn(module);
		when(module.getDocument(customer, "Child")).thenReturn(child);
		DocumentImpl document = document();
		when(module.getDocument(customer, "Data")).thenReturn(document);
		return customer;
	}

	/**
	 * Builds the metadata of {@link DataBean}: text, a collection of children and the Level enumeration.
	 */
	private static DocumentImpl document() {
		DocumentImpl result = new DocumentImpl();
		result.setOwningModuleName("test");
		result.setName("Data");
		Text text = new Text();
		text.setName("text");
		result.putAttribute(text);
		CollectionImpl items = new CollectionImpl();
		items.setName("items");
		items.setDocumentName("Child");
		result.putAttribute(items);
		Enumeration level = mock(Enumeration.class);
		when(level.getName()).thenReturn("level");
		when(level.toJavaIdentifier()).thenReturn("Level");
		doReturn(DataBean.Level.class).when(level).getImplementingType();
		doReturn(DataBean.Level.class).when(level).getImplementingType(any());
		result.putAttribute(level);
		return result;
	}
}
