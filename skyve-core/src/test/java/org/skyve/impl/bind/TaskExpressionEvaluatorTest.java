package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.math.BigDecimal;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.metadata.model.document.AssociationImpl;
import org.skyve.impl.metadata.model.document.CollectionImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.el.ELClass;
import jakarta.el.ELContext;
import jakarta.el.ELResolver;

/**
 * Probes the task mode of {@link TaskExpressionEvaluator}: each form the task rules refuse is refused when evaluated
 * and when typed; each allowed form evaluates to its value and types as that value; the errors that are not refusals;
 * text with parts, whose values are never evaluated; and the reading of a flat map of the view's fields by dotted
 * binding.
 */
@SuppressWarnings("static-method")
class TaskExpressionEvaluatorTest {
	private static final String REFUSED = " is refused in text from data: it uses ";
	private static final String NOT_SHOWN = "which the view does not show";
	private static final String TEST = "test";
	private static final String ROLE = "Role";
	private static final String FRED = "Fred";
	private static final String TEXT = "text";
	private static final String ITEMS = "items";
	private static final String LEVEL = "level";
	private static final String AMOUNT = "amount";
	private static final String CONTACT = "contact";
	private static final String CONTACT_NAME = "contact.name";
	private static final String COUNT = "count";
	private static final String NAME = "name";

	/**
	 * The forms the task rules refuse, each with the member or form the refusal names; each is refused when evaluated
	 * and when typed.
	 */
	private static final String[][] REFUSED_FORMS = {
		// the probe's three
		{"{el:Runtime.getRuntime().availableProcessors()}", "the class java.lang.Runtime"},
		{"{el:System.getProperty('java.version')}", "the class java.lang.System"},
		{"{el:bean.getClass().getName()}", "the method getClass on "},
		// a constructor, a static field, a bare class name
		{"{el:Integer(1)}", "the class java.lang.Integer"},
		{"{el:Integer.MAX_VALUE}", "the class java.lang.Integer"},
		{"{el:Integer}", "the class java.lang.Integer"},
		// no method call at all: on a collection, a string, a number, the data mode's harmless ones too
		{"{el:items.stream()}", "the method stream on "},
		{"{el:items.size()}", "the method size on "},
		{"{el:'a'.length()}", "the method length on java.lang.String"},
		{"{el:count.intValue()}", "the method intValue on java.lang.Long"},
		// statics through an instance (safe-el review minor 1)
		{"{el:true.getBoolean('x')}", "the method getBoolean on java.lang.Boolean"},
		{"{el:(1).getLong('x')}", "the method getLong on java.lang.Long"},
		// a value's property is a call of its getter
		{"{el:'abc'.bytes}", "the property bytes of java.lang.String"},
		{"{el:newDateOnly().time}", "the property time of org.skyve.domain.types.DateOnly"},
		{"{el:bean.class}", "the property class"},
		// assignment, lambdas, ;
		{"{el:count = 1}", "an assignment to count"},
		{"{el:(a -> a + 1)(2)}", "a lambda expression"},
		{"{el:(f -> f(f))(f -> f(f))}", "a lambda expression"},
		{"{el:1; 2}", "a ;"},
		{"{el:count; Runtime.getRuntime()}", "a ;"},
		// text that leaves the ${} that wraps the expression (safe-el re-check 1 M1)
		{"{el:'}'${(f -> f(f))(f -> f(f))}'${'}", "a nested ${"},
		{"{el:'a' + #{1}}", "a nested #{"},
		// what a task does not have
		{"{el:user.name}", "user, which a task does not have"},
		{"{el:stash['k']}", "stash, which a task does not have"},
		{"{el:newDecimal2(0.5)}", "the function newDecimal2"},
		// every prefix but el, bean, i18n and role
		{"{stash:k}", "the prefix stash"},
		{"{disp:text}", "the prefix disp"},
		{"{desc:text}", "the prefix desc"},
		{"{rtel:1}", "the prefix rtel"},
		{"{user:k}", "the prefix user"},
		// a refused part in text
		{"Total {el:Runtime.getRuntime()} so far", "the class java.lang.Runtime"}
	};

	/** The test levels. */
	public enum Level {
		/** Low. */
		LOW,
		/** High. */
		HIGH
	}

	private Customer customer;
	private DocumentImpl document;

	@BeforeEach
	void bindPersistence() throws Exception {
		customer = customer();
		document = (DocumentImpl) customer.getModule(TEST).getDocument(customer, "Data");
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		when(user.getName()).thenReturn("fred");
		when(user.getCustomer()).thenReturn(customer);
		when(Boolean.valueOf(user.isInRole(TEST, ROLE))).thenReturn(Boolean.TRUE);
		when(persistence.getUser()).thenReturn(user);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
	}

	@AfterEach
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	/**
	 * Each refused form is refused at run time, as a {@link RefusedExpressionException} naming what it uses, and
	 * nothing it names runs.
	 */
	@Test
	void refusedFormsAreRefusedWhenEvaluated() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			String reason = assertThrows(RefusedExpressionException.class,
											() -> TaskExpressionEvaluator.evaluate(form[0], variables, bean),
											form[0]).getReason();
			assertTrue(reason.contains(REFUSED + form[1]), reason);
		}));
	}

	/**
	 * Each refused form is refused when typed, inside the task mode, as a {@link RefusedExpressionException} naming
	 * what it uses.
	 */
	@Test
	void refusedFormsAreRefusedWhenTyped() {
		Map<String, Class<?>> types = types();
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			String reason = assertThrows(RefusedExpressionException.class,
											() -> TaskExpressionEvaluator.typeOf(form[0], types, customer, document),
											form[0]).getReason();
			assertTrue(reason.contains(REFUSED + form[1]), reason);
		}));
	}

	/**
	 * Fact 1: the self-applying lambda is refused before it is parsed, so it never recurses; with its {@code ->} in a
	 * string literal, and a {@code ;} in one, the text is legal.
	 */
	@Test
	void separatorsAndArrowsInStringsAreLegal() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		assertAll(() -> assertEquals("a;b", TaskExpressionEvaluator.evaluate("{el:'a;b'}", variables, bean)),
					() -> assertEquals("a->b", TaskExpressionEvaluator.evaluate("{el:\"a->b\"}", variables, bean)),
					() -> assertEquals(String.class, TaskExpressionEvaluator.typeOf("{el:'a;b' += 'c'}", types(), customer, document)));
	}

	/**
	 * Each allowed form evaluates to its value and types as that value, from metadata: this document has no generated
	 * class, so typing never reaches one.
	 */
	@Test
	void allowedFormsEvaluateAndType() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		Map<String, Class<?>> types = types();
		Object[][] forms = {
			// fact 2: decimal inputs and variables keep their scale; whole numbers too
			{"{el:x + y}", new BigDecimal("0.3"), BigDecimal.class},
			{"{el:amount * 10 / 100}", new BigDecimal("2.20"), BigDecimal.class},
			{"{el:half + half}", new BigDecimal("1.00"), BigDecimal.class},
			{"{el:Decimal2('0.1') + Decimal2('0.2')}", new BigDecimal("0.30"), BigDecimal.class},
			{"{el:Decimal2.ONE}", new BigDecimal("1.00"), BigDecimal.class},
			{"{el:bean.amount + 1}", new BigDecimal("23.00"), BigDecimal.class},
			{"{el:count * 2}", Long.valueOf(6), Long.class},
			// fact 1: the flat map's dotted walk and empty
			{"{el:bean.contact.name}", FRED, String.class},
			{"{el:bean['contact.name']}", FRED, String.class},
			{"{el:bean.contact}", "c1", String.class},
			{"{el:empty bean.items}", Boolean.FALSE, Boolean.class},
			{"{el:empty bean.text}", Boolean.FALSE, Boolean.class},
			{"{el:empty name}", Boolean.FALSE, Boolean.class},
			{"{el:bean.level == 'HIGH'}", Boolean.TRUE, Boolean.class},
			{"{el:bean.level}", "HIGH", String.class},
			{"{el:bean.bizKey}", "Data 1", String.class},
			{"{el:{'a': 1}['a']}", Long.valueOf(1), Long.class},
			{"{el:items[0]}", "a", Object.class},
			{"{el:null}", null, Object.class},
			{"{contact.name}", FRED, String.class},
			{"{bean:contact.name}", FRED, String.class},
			{"{USER}", "fred", String.class},
			{"{role:test.Role}", Boolean.TRUE, Boolean.class},
			{"{i18n:no.such.key}", "no.such.key", String.class},
			{"plain text", "plain text", String.class},
			{"", "", String.class},
			{"Hello {el:name}, {USER}", "Hello Ann, fred", String.class},
			{"a \\{b\\} {el:1 + 1} }", "a {b} 2 }", String.class}
		};
		assertAll(Stream.of(forms).flatMap(form -> {
			String expression = (String) form[0];
			return Stream.of((Executable) () -> assertEquals(form[1], TaskExpressionEvaluator.evaluate(expression, variables, bean), expression),
								() -> assertEquals(form[2], TaskExpressionEvaluator.typeOf(expression, types, customer, document), expression));
		}));
		assertAll(() -> assertInstanceOf(DateOnly.class, TaskExpressionEvaluator.evaluate("{el:newDateOnly()}", variables, bean)),
					() -> assertEquals(DateOnly.class, TaskExpressionEvaluator.typeOf("{el:newDateOnly()}", types, customer, document)),
					() -> assertInstanceOf(DateOnly.class, TaskExpressionEvaluator.evaluate("{DATE}", variables, bean)),
					() -> assertEquals(DateOnly.class, TaskExpressionEvaluator.typeOf("{DATE}", types, customer, document)),
					() -> assertEquals(Map.class, TaskExpressionEvaluator.typeOf("{el:bean}", types, customer, document)),
					() -> assertEquals(List.class, TaskExpressionEvaluator.typeOf("{el:bean.items}", types, customer, document)));
	}

	/**
	 * What cannot be evaluated or typed, and is not a refused form, is a {@link DomainException} that is not a refusal:
	 * a field the view does not show, a name that is not an attribute, an undefined name, {@code bean} with no record
	 * open, a reserved name, and malformed text.
	 */
	@Test
	void whatIsNotRefusedButFailsIsADomainException() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		Map<String, Class<?>> types = types();
		Map<String, Object> reserved = Map.of(ELExpressionEvaluator.USER_VARIABLE, "x");
		Map<String, Class<?>> reservedType = Map.of(ELExpressionEvaluator.BEAN_VARIABLE, String.class);
		String[][] evaluated = {{"{el:bean.notes}", NOT_SHOWN},
								{"{notes}", NOT_SHOWN},
								{"{el:bean.notes.x}", NOT_SHOWN},
								{"{el:missing}", "cannot be evaluated"},
								{"{el:java.lang.Math.max(1, 2)}", "cannot be evaluated"},
								{"{el:1", "no } closes"},
								{"{text", "no } closes"},
								{"{a{b}}", "inside a part"},
								{"{a{b", "inside a part"},
								{"{}", "is not a binding"},
								{"{DATE|ShortDate}", "is not a binding"},
								{"{i18n:}", "needs a key"},
								{"{i18n:a|b}", "needs a key"},
								{"{role:test}", "needs a role"},
								{"{role:test.Role|x}", "needs a role"}};
		String[][] typed = {{"{el:bean.nothing}", "which is not an attribute of test.Data"},
							{"{el:bean.contact.nothing}", "which is not an attribute of test.Child"},
							{"{el:bean['contact.nothing']}", "which is not an attribute of test.Child"},
							{"{el:bean['text.x']}", "whose x follows no reference"},
							{"{el:bean.textCondition}", "which is not an attribute of test.Data"},
							{"{role:test.}", "needs a role"}};
		assertAll(Stream.concat(Stream.of(evaluated).map(form -> (Executable) () -> assertNotRefused(form[1],
																		() -> TaskExpressionEvaluator.evaluate(form[0], variables, bean))),
								Stream.of(typed).map(form -> (Executable) () -> assertNotRefused(form[1],
																	() -> TaskExpressionEvaluator.typeOf(form[0], types, customer, document)))));
		assertAll(() -> assertNotRefused("no record is open", () -> TaskExpressionEvaluator.typeOf("{el:bean.text}", types, customer, null)),
					() -> assertNotRefused("no record is open", () -> TaskExpressionEvaluator.typeOf("{text}", types, customer, null)),
					() -> assertNotRefused("is reserved", () -> TaskExpressionEvaluator.evaluate("{el:1}", reserved, bean)),
					() -> assertNotRefused("is reserved", () -> TaskExpressionEvaluator.typeOf("{el:1}", reservedType, customer, document)));
	}

	/**
	 * A value an expression produced is text, never an expression: written into text with parts, or answered alone, it
	 * is not evaluated, so what it names does not run.
	 */
	@Test
	void aValueIsNeverEvaluated() {
		String property = "skyve.task.expression.ran";
		String code = "{el:System.setProperty('" + property + "', 'yes')}";
		Map<String, Object> variables = new HashMap<>(variables());
		variables.put(NAME, code);
		Map<String, Object> bean = new HashMap<>(bean());
		bean.put(TEXT, code);
		assertAll(() -> assertEquals("Say " + code, TaskExpressionEvaluator.evaluate("Say {el:name}", variables, bean)),
					() -> assertEquals(code, TaskExpressionEvaluator.evaluate("{el:name}", variables, bean)),
					() -> assertEquals(code + '!', TaskExpressionEvaluator.evaluate("{text}!", variables, bean)),
					() -> assertNull(System.getProperty(property)));
	}

	/**
	 * A Skyve decimal given as a variable is a {@link BigDecimal} in the expression, so EL keeps its scale; computed as
	 * EL computes a {@code Decimal2} itself, {@code 0.5 + 0.5} would be {@code 0} (fact 2).
	 */
	@Test
	void decimalVariablesAreBigDecimals() {
		Map<String, Object> variables = Map.of("half", new Decimal2("0.5"));
		assertEquals(new BigDecimal("1.00"), TaskExpressionEvaluator.evaluate("{el:half + half}", variables, Map.of()));
	}

	/**
	 * A chain of dotted names after {@code bean} becomes the longest bracketed binding the map has, and the rest of the
	 * chain reads that value; with none, the whole chain; a method ends the chain; string literals, a property called
	 * {@code bean} and the bracket form are left alone.
	 */
	@Test
	void dottedBindingsAreBracketed() {
		assertAll(() -> assertEquals("bean['contact.name']", ELExpressionEvaluator.bracketBeanBindings("bean.contact.name", Set.of(CONTACT, CONTACT_NAME))),
					() -> assertEquals("bean['contact'].name", ELExpressionEvaluator.bracketBeanBindings("bean.contact.name", Set.of(CONTACT))),
					() -> assertEquals("bean['contact.name']", ELExpressionEvaluator.bracketBeanBindings("bean.contact.name", Set.of())),
					() -> assertEquals("bean['a'] + 1", ELExpressionEvaluator.bracketBeanBindings("bean . a + 1", Set.of("a"))),
					() -> assertEquals("bean.getClass()", ELExpressionEvaluator.bracketBeanBindings("bean.getClass()", Set.of())),
					() -> assertEquals("bean['a'].b()", ELExpressionEvaluator.bracketBeanBindings("bean.a.b()", Set.of("a"))),
					() -> assertEquals("'bean.x' + x.bean.y", ELExpressionEvaluator.bracketBeanBindings("'bean.x' + x.bean.y", Set.of("x"))),
					() -> assertEquals("bean['a'].b", ELExpressionEvaluator.bracketBeanBindings("bean['a'].b", Set.of("a"))),
					() -> assertEquals("bean. ", ELExpressionEvaluator.bracketBeanBindings("bean. ", Set.of())),
					() -> assertEquals("bean.1", ELExpressionEvaluator.bracketBeanBindings("bean.1", Set.of())),
					() -> assertEquals("empty bean['lines'] and bean['x'].y > 1",
										ELExpressionEvaluator.bracketBeanBindings("empty bean.lines and bean.x.y > 1", Set.of("lines", "x"))));
	}

	/**
	 * The task mode's resolver refuses a static member of a class that is not a {@code Decimal} type, and a
	 * {@code Decimal} type's static method, even where the expression did not name the class itself (as an imported
	 * static would): a second line behind the refusal of class names.
	 */
	@Test
	void theTaskResolverRefusesStaticMembersOfAnyClass() {
		ELResolver delegate = mock(ELResolver.class);
		ELContext context = mock(ELContext.class);
		DataELResolver resolver = new DataELResolver(delegate, "x", Map.of(), null);
		ELClass integer = new ELClass(Integer.class);
		ELClass decimal = new ELClass(Decimal2.class);
		Object[] one = {Integer.valueOf(1)};
		assertAll(() -> assertEquals(RefusedExpressionException.message("x", "the static field MAX_VALUE of java.lang.Integer"),
										assertThrows(RefusedExpressionException.class, () -> resolver.getValue(context, integer, "MAX_VALUE")).getReason()),
					() -> assertEquals(RefusedExpressionException.message("x", "a constructor of java.lang.Integer"),
										assertThrows(RefusedExpressionException.class,
														() -> resolver.invoke(context, integer, "<init>", null, one)).getReason()),
					() -> assertEquals(RefusedExpressionException.message("x", "the static method valueOf of " + Decimal2.class.getName()),
										assertThrows(RefusedExpressionException.class,
														() -> resolver.invoke(context, decimal, "valueOf", null, new Object[] {"1"})).getReason()));
	}

	/**
	 * Asserts that what is run fails with a {@link DomainException} that is not a refusal, whose message says why.
	 *
	 * @param message what the message holds
	 * @param executable what fails
	 */
	private static void assertNotRefused(String message, Executable executable) {
		DomainException e = assertThrows(DomainException.class, executable, message);
		assertFalse(e instanceof RefusedExpressionException, e.getMessage());
		assertTrue(e.getMessage().contains(message), e.getMessage());
	}

	/**
	 * The task's inputs and variables, as the runner gives them.
	 */
	private static Map<String, Object> variables() {
		Map<String, Object> result = new HashMap<>();
		result.put("x", new BigDecimal("0.1"));
		result.put("y", new BigDecimal("0.2"));
		result.put(AMOUNT, new BigDecimal("22.00"));
		result.put("half", new BigDecimal("0.50"));
		result.put(COUNT, Long.valueOf(3));
		result.put(ITEMS, List.of("a", "b"));
		result.put(NAME, "Ann");
		return result;
	}

	/**
	 * The types of {@link #variables()}, as the validator gives them.
	 */
	private static Map<String, Class<?>> types() {
		Map<String, Class<?>> result = new HashMap<>();
		result.put("x", BigDecimal.class);
		result.put("y", BigDecimal.class);
		result.put(AMOUNT, Decimal2.class);
		result.put("half", Decimal2.class);
		result.put(COUNT, Long.class);
		result.put(ITEMS, List.class);
		result.put(NAME, String.class);
		return result;
	}

	/**
	 * The view's visible fields, by binding, as {@code TaskValues.viewMap} gives them for {@link #document()}.
	 */
	private static Map<String, Object> bean() {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(Bean.BIZ_KEY, "Data 1");
		result.put(TEXT, "hello");
		result.put(AMOUNT, new BigDecimal("22.00"));
		result.put(LEVEL, "HIGH");
		result.put(CONTACT, "c1");
		result.put(CONTACT_NAME, FRED);
		result.put(ITEMS, List.of(Map.of(Bean.DOCUMENT_ID, "i1")));
		return result;
	}

	/**
	 * Builds a customer whose test module holds the Data document: text, a decimal amount, the Level enumeration, a
	 * contact and a collection of items, both of the Child document, which has a name; Data has a condition too.
	 */
	private static Customer customer() {
		Customer result = mock(Customer.class);
		Module module = mock(Module.class);
		DocumentImpl child = document("Child");
		Text name = new Text();
		name.setName(NAME);
		child.putAttribute(name);
		DocumentImpl data = document("Data");
		Text text = new Text();
		text.setName(TEXT);
		data.putAttribute(text);
		org.skyve.impl.metadata.model.document.field.Decimal2 amount = new org.skyve.impl.metadata.model.document.field.Decimal2();
		amount.setName(AMOUNT);
		data.putAttribute(amount);
		Enumeration level = mock(Enumeration.class);
		when(level.getName()).thenReturn(LEVEL);
		when(level.toJavaIdentifier()).thenReturn("Level");
		doReturn(Level.class).when(level).getImplementingType();
		doReturn(Level.class).when(level).getImplementingType(any());
		data.putAttribute(level);
		AssociationImpl contact = new AssociationImpl();
		contact.setName(CONTACT);
		contact.setDocumentName(child.getName());
		data.putAttribute(contact);
		CollectionImpl items = new CollectionImpl();
		items.setName(ITEMS);
		items.setDocumentName(child.getName());
		data.putAttribute(items);
		org.skyve.impl.metadata.model.document.ConditionImpl condition = new org.skyve.impl.metadata.model.document.ConditionImpl();
		condition.setExpression("true");
		data.getConditions().put("textCondition", condition);
		when(result.getModule(TEST)).thenReturn(module);
		when(module.getDocument(result, child.getName())).thenReturn(child);
		when(module.getDocument(result, data.getName())).thenReturn(data);
		return result;
	}

	/**
	 * Builds an empty document of the test module.
	 *
	 * @param name its name
	 */
	private static DocumentImpl document(String name) {
		DocumentImpl result = new DocumentImpl();
		result.setOwningModuleName(TEST);
		result.setName(name);
		return result;
	}
}
