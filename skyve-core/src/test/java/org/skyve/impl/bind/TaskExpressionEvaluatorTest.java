package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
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
import java.math.BigInteger;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.Decimal10;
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
	private static final String REFUSED = " is refused in a task expression: it uses ";
	private static final String REFUSED_X = "Expression x" + REFUSED;
	private static final String NOT_SHOWN = "which the view does not show";
	private static final String DECIMAL_LITERAL = "a decimal literal, which EL reads as a binary double";
	private static final String BINARY = "a binary fraction (a double, or a decimal of more than 10 places), " +
											"which a division of whole numbers, a remainder of a decimal or arithmetic on text gives: " +
											"make an operand of a division a decimal, such as Decimal2(count) / 3";
	private static final String DECIMAL_BEYOND = "a Decimal2 beyond 64 digits";
	private static final String NESTING = "more than 64 levels of nesting";
	private static final String NUMBER_TEXT = "numberText";
	private static final String DATE_TEXT = "dateText";
	private static final String TEST = "test";
	private static final String ROLE = "Role";
	private static final String FRED = "Fred";
	private static final String TEXT = "text";
	private static final String ITEMS = "items";
	private static final String LEVEL = "level";
	private static final String AMOUNT = "amount";
	private static final String RATE = "rate";
	private static final String CONTACT = "contact";
	private static final String CONTACT_NAME = "contact.name";
	private static final String QUANTITY = "quantity";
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
		{"{el:quantity.intValue()}", "the method intValue on java.lang.Long"},
		// statics through an instance (safe-el review minor 1)
		{"{el:true.getBoolean('x')}", "the method getBoolean on java.lang.Boolean"},
		{"{el:(1).getLong('x')}", "the method getLong on java.lang.Long"},
		// a value's property is a call of its getter
		{"{el:'abc'.bytes}", "the property bytes of java.lang.String"},
		{"{el:newDateOnly().time}", "the property time of org.skyve.domain.types.DateOnly"},
		{"{el:bean.class}", "the property class"},
		// assignment, lambdas, ;
		{"{el:quantity = 1}", "an assignment to quantity"},
		{"{el:(a -> a + 1)(2)}", "a lambda expression"},
		{"{el:(f -> f(f))(f -> f(f))}", "a lambda expression"},
		{"{el:1; 2}", "a ;"},
		{"{el:quantity; Runtime.getRuntime()}", "a ;"},
		// text that leaves the ${} that wraps the expression (safe-el re-check 1 M1)
		{"{el:'}'${(f -> f(f))(f -> f(f))}'${'}", "a nested ${"},
		{"{el:'a' + #{1}}", "a nested #{"},
		// what a task does not have
		{"{el:user.name}", "user, which a task does not have"},
		{"{el:stash['k']}", "stash, which a task does not have"},
		{"{el:newDecimal2FromString('0.5')}", "the function newDecimal2FromString"},
		// decimal literals, which EL reads as binary doubles
		{"{el:quantity * 1.5}", DECIMAL_LITERAL},
		{"{el:.5}", DECIMAL_LITERAL},
		{"{el:1e3}", DECIMAL_LITERAL},
		{"{el:1e-3}", DECIMAL_LITERAL},
		{"{el:2E+3}", DECIMAL_LITERAL},
		{"{el:1.eq 1}", DECIMAL_LITERAL},
		{"{el:Decimal2(0.5)}", DECIMAL_LITERAL},
		// a binary fraction as the value or a Decimal's argument: a whole-number division, a decimal's remainder and
		// arithmetic on text give a Double, and its expansion in decimal arithmetic more than 10 places (D-G)
		{"{el:quantity / 2}", BINARY},
		{"{el:amount mod 3}", BINARY},
		{"{el:quantity / 7 * amount}", BINARY},
		{"{el:amount * (1 / 10)}", BINARY},
		{"{el:amount * ('0.1' + 0)}", BINARY},
		{"{el:Decimal2(quantity / 7)}", BINARY},
		{"{el:Decimal5(1 / 3)}", BINARY},
		{"{el:Decimal2(quantity / 7 * amount)}", BINARY},
		// an exact product of more than 10 places, typed at its operands' scales: a Decimal type's, an input's or
		// variable's type's, and an attribute's
		{"{el:Decimal10('1.5') * amount}", BINARY},
		{"{el:rate * amount}", BINARY},
		{"{el:bean.amount * rate}", BINARY},
		{"{el:Decimal5(rate) * Decimal5(rate) * amount}", BINARY},
		// what cannot be bounded: a decimal's size, the text's length and its nesting
		{"{el:Decimal2('1e9999999')}", DECIMAL_BEYOND},
		{"{el:Decimal2('1e-9999999')}", DECIMAL_BEYOND},
		{"{el:Decimal2('" + "9".repeat(1000) + "')}", DECIMAL_BEYOND},
		{"{el:" + "1 + ".repeat(1100) + "1}", "more than 4096 characters"},
		{"{el:" + "(".repeat(65) + "1" + ")".repeat(65) + "}", NESTING},
		{"{el:" + "[".repeat(65) + "1" + "]".repeat(65) + "}", NESTING},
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
			{"{el:quantity * 2}", Long.valueOf(6), Long.class},
			// a Decimal of a whole number, of a whole-number variable and of a text input, and a division made decimal
			{"{el:Decimal2(1)}", new BigDecimal("1.00"), BigDecimal.class},
			{"{el:Decimal5(quantity)}", new BigDecimal("3.00000"), BigDecimal.class},
			{"{el:Decimal2(numberText)}", new BigDecimal("12.50"), BigDecimal.class},
			{"{el:Decimal2(quantity) / 2}", new BigDecimal("1.50"), BigDecimal.class},
			{"{el:Decimal2(quantity) / 3 * amount}", new BigDecimal("22.0000"), BigDecimal.class},
			{"{el:Decimal10('1.5')}", new BigDecimal("1.5000000000"), BigDecimal.class},
			{"{el:Decimal5(Decimal10('1.5')) * amount}", new BigDecimal("33.0000000"), BigDecimal.class},
			// typed at their operands' scales, a division keeps the dividend's, and a sum the larger
			{"{el:rate / 3}", new BigDecimal("0.5000000000"), BigDecimal.class},
			{"{el:rate / amount * quantity}", new BigDecimal("0.2045454546"), BigDecimal.class},
			{"{el:rate + amount - bean.amount}", new BigDecimal("1.5000000000"), BigDecimal.class},
			{"{el:Decimal5(rate) * Decimal5(rate)}", new BigDecimal("2.2500000000"), BigDecimal.class},
			{"{el:quantity mod 2}", Long.valueOf(1), Long.class},
			{"{el:Decimal2(amount * 10 / 100)}", new BigDecimal("2.20"), BigDecimal.class},
			{"{el:quantity / 2 > 1}", Boolean.TRUE, Boolean.class},
			// a row of a data grid
			{"{el:bean.items[0]}", Map.of(Bean.DOCUMENT_ID, "i1"), Map.class},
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
					() -> assertEquals(List.class, TaskExpressionEvaluator.typeOf("{el:bean.items}", types, customer, document)),
					() -> assertEquals(String.class, TaskExpressionEvaluator.typeOf("{el:bean.items[0].name}", types, customer, document)),
					() -> assertInstanceOf(DateOnly.class,
											TaskExpressionEvaluator.evaluate("{el:newDateOnlyFromSerializedForm(dateText)}", variables, bean)),
					() -> assertEquals(DateOnly.class,
										TaskExpressionEvaluator.typeOf("{el:newDateOnlyFromSerializedForm(dateText)}", types, customer, document)));
	}

	/**
	 * What cannot be evaluated or typed, and is not a refused form, is a {@link DomainException} that is not a refusal:
	 * a field the view does not show, a name that is not an attribute, an undefined name, {@code bean} with no record
	 * open, a reserved name (when typed, {@code bean}, {@code user} and {@code stash} are the validator's to report,
	 * and are left out, so that they shadow nothing), and malformed text.
	 */
	@Test
	void whatIsNotRefusedButFailsIsADomainException() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		Map<String, Class<?>> types = types();
		Map<String, Object> reserved = Map.of(ELExpressionEvaluator.USER_VARIABLE, "x");
		Map<String, Class<?>> reservedType = Map.of(ELExpressionEvaluator.BEAN_VARIABLE, String.class);
		Map<String, Object> function = Map.of("newDecimal2", BigDecimal.ONE);
		Map<String, Class<?>> functionType = Map.of("newDateOnly", String.class);
		String[][] evaluated = {{"{el:bean.notes}", NOT_SHOWN},
								{"{notes}", NOT_SHOWN},
								{"{el:bean.notes.x}", NOT_SHOWN},
								{"{el:missing}", "cannot be evaluated"},
								{"{el:java.lang.Math.max(1, 2)}", "cannot be evaluated"},
								{"{el:Decimal2(name)}", "from Ann, which is not a number"},
								{"{el:Decimal2(1, 2)}", "from other than one value"},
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
							{"{role:test.}", "needs a role"},
							{"{el:newDateOnly(1)}", "specifies 0 params, but 1 were supplied"},
							{"{el:newDateOnly}", "names a function without calling it"}};
		assertAll(Stream.concat(Stream.of(evaluated).map(form -> (Executable) () -> assertNotRefused(form[1],
																		() -> TaskExpressionEvaluator.evaluate(form[0], variables, bean))),
								Stream.of(typed).map(form -> (Executable) () -> assertNotRefused(form[1],
																	() -> TaskExpressionEvaluator.typeOf(form[0], types, customer, document)))));
		assertAll(() -> assertNotRefused("no record is open", () -> TaskExpressionEvaluator.typeOf("{el:bean.text}", types, customer, null)),
					() -> assertNotRefused("no record is open", () -> TaskExpressionEvaluator.typeOf("{text}", types, customer, null)),
					() -> assertNotRefused("is reserved", () -> TaskExpressionEvaluator.evaluate("{el:1}", reserved, bean)),
					() -> assertEquals(Map.class, TaskExpressionEvaluator.typeOf("{el:bean}", reservedType, customer, document)),
					() -> assertNotRefused("The name newDecimal2 is reserved", () -> TaskExpressionEvaluator.evaluate("{el:1}", function, bean)),
					// typing leaves a variable named like a fixed function out, as the validator reports it at its declaration
					() -> assertEquals(DateOnly.class, TaskExpressionEvaluator.typeOf("{el:newDateOnly()}", functionType, customer, document)));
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
	 * Literal text needs no user, and a part does: the gate types it against the user's customer, and a task always runs
	 * as a user, so without one it fails loudly (replaces 3a's literalTextNeedsNoUser, where a single part needed none).
	 *
	 * @throws Exception if the persistence cannot be cleared
	 */
	@Test
	void literalTextNeedsNoUserButAPartDoes() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
		Map<String, Object> none = Map.of();
		assertAll(() -> assertEquals("plain text", TaskExpressionEvaluator.evaluate("plain text", none, none)),
					() -> assertEquals("a {b}", TaskExpressionEvaluator.evaluate("a \\{b\\}", none, none)),
					() -> assertEquals("Expression {el:1 + 1} cannot be evaluated: a task expression is typed against its user's customer, and there is no user",
										assertThrows(DomainException.class, () -> TaskExpressionEvaluator.evaluate("{el:1 + 1}", none, none)).getMessage()));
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
	 * chain reads that value when it is a map; with none, or past a value that is not a map, the whole chain; a method
	 * ends the chain; string literals, a property called {@code bean} and the bracket form are left alone.
	 */
	@Test
	void dottedBindingsAreBracketed() {
		Map<String, Object> row = Map.of(CONTACT, Map.of(NAME, FRED));
		assertAll(() -> assertEquals("bean['contact.name']", TaskExpressionText.bracketBeanBindings("bean.contact.name", fields(CONTACT, CONTACT_NAME))),
					() -> assertEquals("bean['contact.name']", TaskExpressionText.bracketBeanBindings("bean.contact.name", fields(CONTACT))),
					() -> assertEquals("bean['contact'].name", TaskExpressionText.bracketBeanBindings("bean.contact.name", row)),
					() -> assertEquals("bean['contact.name']", TaskExpressionText.bracketBeanBindings("bean.contact.name", fields())),
					() -> assertEquals("bean['a'] + 1", TaskExpressionText.bracketBeanBindings("bean . a + 1", fields("a"))),
					() -> assertEquals("bean.getClass()", TaskExpressionText.bracketBeanBindings("bean.getClass()", fields())),
					() -> assertEquals("bean['a'].b()", TaskExpressionText.bracketBeanBindings("bean.a.b()", fields("a"))),
					() -> assertEquals("'bean.x' + x.bean.y", TaskExpressionText.bracketBeanBindings("'bean.x' + x.bean.y", fields("x"))),
					() -> assertEquals("bean['a'].b", TaskExpressionText.bracketBeanBindings("bean['a'].b", fields("a"))),
					() -> assertEquals("bean. ", TaskExpressionText.bracketBeanBindings("bean. ", fields())),
					() -> assertEquals("bean.1", TaskExpressionText.bracketBeanBindings("bean.1", fields())),
					() -> assertEquals("empty bean['lines'] and bean['x.y'] > 1",
										TaskExpressionText.bracketBeanBindings("empty bean.lines and bean.x.y > 1", fields("lines", "x"))));
	}

	/**
	 * A dotted read past a field the view shows as one value, such as {@code bean.contact.name} when the view shows the
	 * contact but not its name, fails as a field the view does not show, not as a refused property of a string; past a
	 * value that is a map, it reads the map (Opus NIT 3).
	 */
	@Test
	void aChainPastAShownValueIsAFieldTheViewDoesNotShow() {
		Map<String, Object> variables = variables();
		assertAll(() -> assertNotRefused("Expression bean.contact.name reads bean.contact.name, which the view does not show",
											() -> TaskExpressionEvaluator.evaluate("{el:bean.contact.name}", variables, Map.of(CONTACT, "c1"))),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:bean.contact.name}", variables, Map.of(CONTACT, Map.of(NAME, FRED)))));
	}

	/**
	 * Builds a view's map of bindings, each to a value that is not a map.
	 *
	 * @param bindings the bindings
	 * @return the map
	 */
	private static Map<String, Object> fields(String... bindings) {
		Map<String, Object> result = new HashMap<>();
		for (String binding : bindings) {
			result.put(binding, TEXT);
		}
		return result;
	}

	/**
	 * The scan refuses a <code>}</code> that would end the <code>${...}</code> wrapping the text, which a task's part
	 * scanner never passes on (it ends the part there) but the scan does not rely on; a brace it opened may close.
	 */
	@Test
	void theScanRefusesABraceThatEndsTheWrapper() {
		assertAll(() -> assertEquals("Expression 1 } + 1 is refused in a task expression: it uses a } that ends the expression",
										assertThrows(RefusedExpressionException.class, () -> TaskExpressionText.refuse("1 } + 1")).getReason()),
					() -> assertDoesNotThrow(() -> TaskExpressionText.refuse("{'a': '}'}['a']")));
	}

	/**
	 * A chain as long as an expression may be is bracketed right whichever key it finds: the shortest, a longer one, one
	 * whose value is not a map, or none. The rewrite is one pass, comparing a chain with the keys only while it is no longer than the longest.
	 */
	@Test
	void aLongChainIsBracketedInOnePass() {
		String chain = "bean" + ".a".repeat(2000);
		Map<String, Object> map = Map.of();
		assertAll(() -> assertEquals("bean['a']" + ".a".repeat(1999), TaskExpressionText.bracketBeanBindings(chain, Map.of("a", map))),
					() -> assertEquals("bean['a.a']" + ".a".repeat(1998), TaskExpressionText.bracketBeanBindings(chain, Map.of("a", map, "a.a", map))),
					() -> assertEquals("bean['" + "a.".repeat(1999) + "a']", TaskExpressionText.bracketBeanBindings(chain, fields("a"))),
					() -> assertEquals("bean['" + "a.".repeat(1999) + "a']", TaskExpressionText.bracketBeanBindings(chain, fields("b"))));
	}

	/**
	 * Decimals compare by value with {@code lt}, {@code gt}, {@code le} and {@code ge}, but {@code ==} and {@code !=}
	 * compare a {@link BigDecimal}'s scale too, so {@code 0.00 == 0} is false; both sides made one {@code Decimal} type
	 * have one scale. Pinned so that it is not changed unknowingly: the release note tells task authors.
	 */
	@Test
	void decimalEqualityComparesScale() {
		Map<String, Object> bean = Map.of(AMOUNT, new BigDecimal("0.00"));
		Map<String, Object> variables = Map.of();
		assertAll(() -> assertEquals(Boolean.FALSE, TaskExpressionEvaluator.evaluate("{el:bean.amount == 0}", variables, bean)),
					() -> assertEquals(Boolean.TRUE, TaskExpressionEvaluator.evaluate("{el:bean.amount != 0}", variables, bean)),
					() -> assertEquals(Boolean.TRUE, TaskExpressionEvaluator.evaluate("{el:bean.amount ge 0 and bean.amount le 0}", variables, bean)),
					() -> assertEquals(Boolean.TRUE, TaskExpressionEvaluator.evaluate("{el:Decimal2(bean.amount) == Decimal2(0)}", variables, bean)),
					() -> assertEquals(Boolean.FALSE, TaskExpressionEvaluator.evaluate("{el:Decimal5(bean.amount) == Decimal2(0)}", variables, bean)));
	}

	/**
	 * A binary fraction is refused at run, and an exact product of more than 10 places when typed too, as typing's
	 * placeholders have their types' scales (round an operand, such as {@code Decimal5(rate) * amount}). A {@code double}
	 * given as a value, or as a {@code Decimal}'s argument, is refused at run. A comparison over a binary fraction gives
	 * a boolean, which the check of the value cannot see: pinned, as the release note says so (D-G). A decimal of no
	 * known scale, such as a variable set from an expression, types at scale 0, so typing refuses no more than a run.
	 */
	@Test
	void binaryFractionsAreRefusedAtRun() {
		Map<String, Object> variables = new HashMap<>(variables());
		variables.put("ratio", Double.valueOf(0.5));
		Map<String, Object> bean = bean();
		Map<String, Class<?>> types = types();
		String product = "{el:Decimal10('1.5') * amount}";
		assertAll(() -> assertRefused(BINARY, () -> TaskExpressionEvaluator.typeOf(product, types, customer, document)),
					() -> assertRefused(BINARY, () -> TaskExpressionEvaluator.evaluate(product, variables, bean)),
					() -> assertEquals(BigDecimal.class, TaskExpressionEvaluator.typeOf("{el:x * y * x * y * x * y * x * y * x * y * x}", types, customer, document)),
					() -> assertRefused(BINARY, () -> TaskExpressionEvaluator.evaluate("{el:ratio}", variables, bean)),
					() -> assertRefused(BINARY, () -> TaskExpressionEvaluator.evaluate("{el:Decimal2(ratio)}", variables, bean)),
					() -> assertEquals(Boolean.TRUE, TaskExpressionEvaluator.evaluate("{el:amount * (1 / 10) gt Decimal2('2.2')}", variables, bean)));
	}

	/**
	 * Decimal division rounds half up to the scale of the dividend, as EL divides a {@link BigDecimal}: pinned, as the
	 * release note says so (Opus NIT 5).
	 */
	@Test
	void decimalDivisionRoundsHalfUpToTheDividendsScale() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		assertAll(() -> assertEquals(new BigDecimal("3.14"), TaskExpressionEvaluator.evaluate("{el:amount / 7}", variables, bean)),
					() -> assertEquals(new BigDecimal("0.03"), TaskExpressionEvaluator.evaluate("{el:Decimal2('0.05') / 2}", variables, bean)),
					() -> assertEquals(new BigDecimal("3.14286"), TaskExpressionEvaluator.evaluate("{el:Decimal5(amount) / 7}", variables, bean)));
	}

	/**
	 * Whole numbers are {@code long}s, whose arithmetic wraps past {@link Long#MAX_VALUE} as EL computes it: pinned, as
	 * the release note says so (Opus NIT 2); a decimal does not wrap.
	 */
	@Test
	void wholeArithmeticWrapsPastTheLongRange() {
		Map<String, Object> variables = Map.of("big", Long.valueOf(4_000_000_000L));
		Map<String, Object> bean = Map.of();
		assertAll(() -> assertEquals(Long.valueOf(-2_446_744_073_709_551_616L), TaskExpressionEvaluator.evaluate("{el:big * big}", variables, bean)),
					() -> assertEquals(new BigDecimal("16000000000000000000.00"), TaskExpressionEvaluator.evaluate("{el:Decimal2(big) * big}", variables, bean)));
	}

	/**
	 * A {@code Decimal} takes any number a caller may give as a value: a Skyve decimal or a {@link BigInteger} as well
	 * as a whole number, a decimal or a string.
	 */
	@Test
	void aDecimalTakesEveryExactNumberType() {
		Map<String, Object> variables = Map.of("huge", BigInteger.TEN.pow(20));
		Map<String, Object> bean = Map.of(AMOUNT, new Decimal2("1.5"));
		assertAll(() -> assertEquals(new BigDecimal("100000000000000000000.00"), TaskExpressionEvaluator.evaluate("{el:Decimal2(huge)}", variables, bean)),
					() -> assertEquals(new BigDecimal("1.50000"), TaskExpressionEvaluator.evaluate("{el:Decimal5(bean.amount)}", variables, bean)));
	}

	/**
	 * A fixed function's placeholder gives its type however EL invokes it, with or without a context.
	 *
	 * @throws NoSuchMethodException if the method is not there
	 */
	@Test
	void aTypedFunctionGivesItsPlaceholder() throws NoSuchMethodException {
		DataELResolver.TypedFunction function = new DataELResolver.TypedFunction(Object.class.getMethod("toString"));
		Object placeholder = DataELResolver.placeholder(String.class);
		assertAll(() -> assertEquals(placeholder, function.invoke()),
					() -> assertEquals(placeholder, function.invoke((ELContext) null)));
	}

	/**
	 * Asserts that something is refused for a reason.
	 *
	 * @param reason what the reason holds after the refusal's wording
	 * @param executable what is refused
	 */
	private static void assertRefused(String reason, Executable executable) {
		String actual = assertThrows(RefusedExpressionException.class, executable).getReason();
		assertTrue(actual.contains(REFUSED + reason), actual);
	}

	/**
	 * An expression within the limits that still overflows the stack, here on a thread with a small one, is refused at
	 * run and when typed, and never leaves the evaluator as a {@link StackOverflowError}.
	 *
	 * @throws InterruptedException if the test is interrupted
	 */
	@Test
	void aStackOverflowIsRefused() throws InterruptedException {
		String expression = "{el:" + "- ".repeat(2000) + "1}";
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		Map<String, Class<?>> types = types();
		Throwable[] thrown = new Throwable[2];
		Thread thread = new Thread(null, () -> {
			thrown[0] = thrown(() -> TaskExpressionEvaluator.evaluate(expression, variables, bean));
			thrown[1] = thrown(() -> TaskExpressionEvaluator.typeOf(expression, types, customer, document));
		}, "small stack", 128L * 1024L);
		thread.start();
		thread.join();
		assertAll(Stream.of(thrown).map(t -> (Executable) () -> {
			RefusedExpressionException refusal = assertInstanceOf(RefusedExpressionException.class, t);
			assertTrue(refusal.getReason().contains("more nesting than the stack can evaluate"), refusal.getReason());
		}));
	}

	/**
	 * Runs something and returns what it throws.
	 *
	 * @param executable what to run
	 * @return what it threw, or {@code null}
	 */
	@SuppressWarnings("java:S1181") // a test of what escapes, an Error included
	private static Throwable thrown(Executable executable) {
		try {
			executable.execute();
			return null;
		}
		catch (Throwable t) {
			return t;
		}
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
		assertAll(() -> assertEquals(REFUSED_X + "the static field MAX_VALUE of java.lang.Integer",
										assertThrows(RefusedExpressionException.class, () -> resolver.getValue(context, integer, "MAX_VALUE")).getReason()),
					() -> assertEquals(REFUSED_X + "a constructor of java.lang.Integer",
										assertThrows(RefusedExpressionException.class,
														() -> resolver.invoke(context, integer, "<init>", null, one)).getReason()),
					() -> assertEquals(REFUSED_X + "the static method valueOf of " + Decimal2.class.getName(),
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
		result.put(RATE, new BigDecimal("1.5000000000"));
		result.put("half", new BigDecimal("0.50"));
		result.put(QUANTITY, Long.valueOf(3));
		result.put(ITEMS, List.of("a", "b"));
		result.put(NAME, "Ann");
		result.put(NUMBER_TEXT, "12.5");
		result.put(DATE_TEXT, "2026-12-11");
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
		result.put(RATE, Decimal10.class);
		result.put("half", Decimal2.class);
		result.put(QUANTITY, Long.class);
		result.put(ITEMS, List.class);
		result.put(NAME, String.class);
		result.put(NUMBER_TEXT, String.class);
		result.put(DATE_TEXT, String.class);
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
