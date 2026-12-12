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
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateFunctions;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.model.document.AssociationImpl;
import org.skyve.impl.metadata.model.document.CollectionImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.el.ELClass;
import jakarta.el.ELContext;
import jakarta.el.ELProcessor;
import jakarta.el.ELResolver;

/**
 * Probes the task mode of {@link TaskExpressionEvaluator} behind the EL gate: each form the gate refuses is refused
 * when evaluated and when typed; each allowed form evaluates to its value and types as the gate's type; the errors
 * that are not refusals; text with parts, whose values are never evaluated; the reading of a flat map of the view's
 * fields by dotted binding; and what the evaluator still refuses or bounds at run time behind the gate.
 */
@SuppressWarnings("static-method")
class TaskExpressionEvaluatorTest {
	private static final String REFUSED = " is refused in a task expression: ";
	private static final String REFUSED_X = "Expression x" + REFUSED + "it uses ";
	private static final String NOT_SHOWN = "which the view does not show";
	private static final String DECIMAL_LITERAL = "a decimal literal is a binary fraction in EL";
	private static final String WHOLE_DIVISION = "`/` of two whole numbers gives a binary double in EL";
	private static final String NO_CLASS_NAMES = "names nothing the expression has (class names are refused)";
	private static final String NESTED = "starts an expression inside the expression, which is not allowed";
	private static final String LAMBDA = "makes a lambda expression, which is not allowed";
	private static final String STATEMENTS = "`;` separates statements in EL";
	private static final String NO_METHODS = "has no methods in an expression";
	private static final String NOT_A_FUNCTION = "is not one of the functions an expression may call";
	private static final String STRING_LITERAL = "takes a string literal";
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
	private static final String PROBE_ZERO = "0.5";

	/**
	 * The forms the gate refuses in the task mode, each with what the refusal holds when evaluated and, where typing
	 * by declared types words it otherwise, when typed (else {@code null}).
	 */
	private static final String[][] REFUSED_FORMS = {
		// the probe's three
		{"{el:Runtime.getRuntime().availableProcessors()}", "`Runtime` " + NO_CLASS_NAMES, null},
		{"{el:System.getProperty('java.version')}", "`System` " + NO_CLASS_NAMES, null},
		{"{el:bean.getClass().getName()}", "an expression calls no method on the view's fields", null},
		// a constructor, a static field, a bare class name
		{"{el:Integer(1)}", "`Integer` " + NOT_A_FUNCTION, null},
		{"{el:Integer.MAX_VALUE}", "`Integer` " + NO_CLASS_NAMES, null},
		{"{el:Integer}", "`Integer` " + NO_CLASS_NAMES, null},
		// a method no type lists: on a collection, a number, a boolean, statics through an instance
		{"{el:items.stream()}", "`stream` is on no type's list of methods", "List " + NO_METHODS},
		{"{el:items.size()}", "`size` is on no type's list of methods", "List " + NO_METHODS},
		{"{el:quantity.intValue()}", "whole number " + NO_METHODS, null},
		{"{el:true.getBoolean('x')}", "boolean " + NO_METHODS, null},
		{"{el:(1).getLong('x')}", "whole number " + NO_METHODS, null},
		// a value's property is a call of its getter
		{"{el:'abc'.bytes}", "text has no properties in an expression", null},
		{"{el:bean.class}", "the view does not show `class`", "test.Data has no attribute `class`"},
		// assignment, lambdas, ;
		{"{el:quantity = 1}", "`=` assigns a value in EL, which is not allowed", null},
		{"{el:(a -> a + 1)(2)}", LAMBDA, null},
		{"{el:(f -> f(f))(f -> f(f))}", LAMBDA, null},
		{"{el:1; 2}", STATEMENTS, null},
		{"{el:quantity; Runtime.getRuntime()}", STATEMENTS, null},
		// text that leaves the ${} that wraps the expression
		{"{el:'}'${(f -> f(f))(f -> f(f))}'${'}", "`${` " + NESTED, null},
		{"{el:'a' + #{1}}", "`#{` " + NESTED, null},
		// what a task does not have
		{"{el:user.name}", "a task has no `user`", null},
		{"{el:stash['k']}", "a task has no `stash`", null},
		// decimal literals, which EL reads as binary doubles
		{"{el:.5}", DECIMAL_LITERAL, null},
		{"{el:1e3}", DECIMAL_LITERAL, null},
		{"{el:1e-3}", DECIMAL_LITERAL, null},
		{"{el:2E+3}", DECIMAL_LITERAL, null},
		{"{el:1.eq 1}", DECIMAL_LITERAL, null},
		{"{el:Decimal2(0.5)}", DECIMAL_LITERAL, null},
		// a division of whole numbers, which gives a binary double, and a decimal's operators
		{"{el:quantity / 2}", WHOLE_DIVISION, null},
		{"{el:Decimal5(1 / 3)}", WHOLE_DIVISION, null},
		{"{el:quantity / 7 * amount}", WHOLE_DIVISION, null},
		{"{el:quantity * 1.5}", "`*` with a `decimal2` side gives a wrong answer in EL", null},
		{"{el:amount mod 3}", "`mod` with a `decimal2` side gives a wrong answer in EL, and a decimal has no remainder method", null},
		{"{el:amount * (1 / 10)}", "`*` with a `decimal2` side gives a wrong answer in EL", null},
		{"{el:amount * ('0.1' + 0)}", "`+` on text: text has no arithmetic", null},
		{"{el:Decimal10('1.5') * amount}", "`*` with a `decimal10` side gives a wrong answer in EL", null},
		{"{el:rate * amount}", "`*` with a `decimal10` side gives a wrong answer in EL", null},
		{"{el:bean.amount * rate}", "`*` with a `decimal", null},
		{"{el:half + half}", "`+` with a `decimal2` side gives a wrong answer in EL", null},
		{"{el:bean.amount == 0}", "`==` with a `decimal2` side compares wrongly in EL", null},
		{"{el:amount lt 0}", "`lt` with a `decimal2` side truncates in EL", null},
		// a Decimal constructor takes a string literal
		{"{el:Decimal2(quantity / 7)}", "`Decimal2` " + STRING_LITERAL, null},
		{"{el:Decimal5(rate) * Decimal5(rate) * amount}", "`Decimal5` " + STRING_LITERAL, null},
		{"{el:Decimal2(name)}", "`Decimal2` " + STRING_LITERAL, null},
		{"{el:Decimal2(1, 2)}", "`Decimal2` takes one string literal", null},
		// what cannot be bounded: a decimal's size, the text's length and its nesting
		{"{el:Decimal2('1e9999999')}", "`Decimal2` needs a decimal in plain notation", null},
		{"{el:Decimal2('1e-9999999')}", "`Decimal2` needs a decimal in plain notation", null},
		{"{el:Decimal2('" + "9".repeat(1000) + "')}", "at most 64 digits before and after the point", null},
		{"{el:newDecimal2FromString('1e999999')}", "at most 64 digits before and after the point", null},
		{"{el:" + "1 + ".repeat(1100) + "1}", "4096", null},
		{"{el:" + "(".repeat(65) + "1" + ")".repeat(65) + "}", "nests more than 64 levels deep", null},
		{"{el:" + "[".repeat(65) + "1" + "]".repeat(65) + "}", "`[` starts a list literal here, which is not allowed", null},
		// names that are nothing, and functions there are not
		{"{el:missing}", "`missing` " + NO_CLASS_NAMES, null},
		{"{el:java.lang.Math.max(1, 2)}", "`java` " + NO_CLASS_NAMES, null},
		{"{el:newDateOnly()}", "`newDateOnly` " + NOT_A_FUNCTION, null},
		// a field the view does not show, which typing words as an attribute the document does not have
		{"{el:bean.notes}", "the view does not show `notes`", "test.Data has no attribute `notes`"},
		// every prefix but el, bean, i18n and role
		{"{stash:k}", "it uses the prefix stash", null},
		{"{disp:text}", "it uses the prefix disp", null},
		{"{desc:text}", "it uses the prefix desc", null},
		{"{rtel:1}", "it uses the prefix rtel", null},
		{"{user:k}", "it uses the prefix user", null},
		// a refused part in text
		{"Total {el:Runtime.getRuntime()} so far", "`Runtime` " + NO_CLASS_NAMES, null}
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
	 * Each refused form is refused at run time by the gate, as a {@link RefusedExpressionException} whose reason says
	 * what it uses, and nothing it names runs.
	 */
	@Test
	void refusedFormsAreRefusedWhenEvaluated() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			String reason = assertThrows(RefusedExpressionException.class,
											() -> TaskExpressionEvaluator.evaluate(form[0], variables, bean),
											form[0]).getReason();
			assertTrue(reason.contains(REFUSED) && reason.contains(form[1]), reason);
		}));
	}

	/**
	 * Each refused form is refused when typed, with the declared types, as a {@link RefusedExpressionException} whose
	 * reason says what it uses.
	 */
	@Test
	void refusedFormsAreRefusedWhenTyped() {
		Map<String, Class<?>> types = types();
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			String reason = assertThrows(RefusedExpressionException.class,
											() -> TaskExpressionEvaluator.typeOf(form[0], types, customer, document),
											form[0]).getReason();
			String typed = form[2];
			assertTrue(reason.contains(REFUSED) && reason.contains((typed == null) ? form[1] : typed), reason);
		}));
	}

	/**
	 * Fact 1: the self-applying lambda is refused before it runs; with its {@code ->} in a string literal, and a
	 * {@code ;} in one, the text is legal.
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
	 * Each allowed form evaluates to its value and types as the class of the gate's type, from metadata: a decimal is a
	 * Skyve decimal of its type's scale, computed by its methods; a method the gate allows on a value runs in the
	 * task mode as it does in the data mode.
	 */
	@Test
	void allowedFormsEvaluateAndType() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		Map<String, Class<?>> types = types();
		Object[][] forms = {
			// fact 2: decimal inputs and variables keep their type and scale; whole numbers too
			{"{el:x.add(y)}", new Decimal2("0.30"), Decimal2.class},
			{"{el:amount.multiply(newDecimal2(10)).divide(newDecimal2(100))}", new Decimal2("2.20"), Decimal2.class},
			{"{el:half.add(half)}", new Decimal2("1.00"), Decimal2.class},
			{"{el:Decimal2('0.1').add(Decimal2('0.2'))}", new Decimal2("0.30"), Decimal2.class},
			{"{el:Decimal2.ONE}", new Decimal2("1.00"), Decimal2.class},
			{"{el:bean.amount.add(newDecimal2(1))}", new Decimal2("23.00"), Decimal2.class},
			{"{el:quantity * 2}", Long.valueOf(6), Long.class},
			// a decimal of a whole number, of a whole-number variable and of a text input, and a division made decimal
			{"{el:newDecimal2(1)}", new Decimal2("1.00"), Decimal2.class},
			{"{el:newDecimal5(quantity)}", new Decimal5("3.00000"), Decimal5.class},
			{"{el:newDecimal2FromString(numberText)}", new Decimal2("12.50"), Decimal2.class},
			{"{el:newDecimal2FromString('" + PROBE_ZERO + "')}", new Decimal2("0.50"), Decimal2.class},
			{"{el:newDecimal2(quantity).divide(newDecimal2(2))}", new Decimal2("1.50"), Decimal2.class},
			{"{el:Decimal10('1.5')}", new Decimal10("1.5000000000"), Decimal10.class},
			{"{el:rate.divide(newDecimal10(3))}", new Decimal10("0.5000000000"), Decimal10.class},
			{"{el:quantity mod 2}", Long.valueOf(1), Long.class},
			// comparison by method, as NewAgentFixture's claim task does, with a decimal's compareTo of a number
			{"{el:amount.lessThan(0)}", Boolean.FALSE, Boolean.class},
			{"{el:bean.amount.compareTo(22) == 0}", Boolean.TRUE, Boolean.class},
			// a text method the gate allows
			{"{el:'abc'.length()}", Integer.valueOf(3), Integer.class},
			{"{el:bean.text.toUpperCase()}", "HELLO", String.class},
			// a row of a data grid
			{"{el:bean.items[0]}", Map.of(Bean.DOCUMENT_ID, "i1"), Map.class},
			// fact 1: the flat map's dotted walk and empty
			{"{el:bean.contact.name}", FRED, String.class},
			{"{el:bean.contact}", "c1", String.class},
			{"{el:empty bean.items}", Boolean.FALSE, Boolean.class},
			{"{el:empty bean.text}", Boolean.FALSE, Boolean.class},
			{"{el:empty name}", Boolean.FALSE, Boolean.class},
			{"{el:bean.level == 'HIGH'}", Boolean.TRUE, Boolean.class},
			{"{el:bean.level}", "HIGH", String.class},
			{"{el:bean.bizKey}", "Data 1", String.class},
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
		assertAll(() -> assertInstanceOf(DateOnly.class, TaskExpressionEvaluator.evaluate("{DATE}", variables, bean)),
					() -> assertEquals(DateOnly.class, TaskExpressionEvaluator.typeOf("{DATE}", types, customer, document)),
					() -> assertEquals(Map.class, TaskExpressionEvaluator.typeOf("{el:bean}", types, customer, document)),
					() -> assertEquals(List.class, TaskExpressionEvaluator.typeOf("{el:bean.items}", types, customer, document)),
					() -> assertEquals(String.class, TaskExpressionEvaluator.typeOf("{el:bean.items[0].name}", types, customer, document)),
					// the flat map reads a dotted key in brackets at run time, which typing by the document does not have
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:bean['contact.name']}", variables, bean)));
	}

	/**
	 * What cannot be evaluated or typed, and is not refused, is a {@link DomainException} that is not a refusal: a
	 * field the view does not show, read as a binding part; {@code bean} with no record open; a reserved name (when
	 * typed, {@code bean}, {@code user} and {@code stash} are the validator's to report, and are left out, so that they
	 * shadow nothing); and malformed text.
	 */
	@Test
	void whatIsNotRefusedButFailsIsADomainException() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		Map<String, Class<?>> types = types();
		Map<String, Object> reserved = Map.of(ELExpressionEvaluator.USER_VARIABLE, "x");
		Map<String, Class<?>> reservedType = Map.of(ELExpressionEvaluator.BEAN_VARIABLE, String.class);
		Map<String, Object> function = Map.of("newDecimal2", new Decimal2("1"));
		Map<String, Class<?>> functionType = Map.of("newDecimal2", String.class);
		String[][] evaluated = {{"{notes}", NOT_SHOWN},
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
		assertAll(Stream.of(evaluated).map(form -> (Executable) () -> assertNotRefused(form[1],
																		() -> TaskExpressionEvaluator.evaluate(form[0], variables, bean))));
		assertAll(() -> assertNotRefused("needs a role", () -> TaskExpressionEvaluator.typeOf("{role:test.}", types, customer, document)),
					() -> assertNotRefused("is reserved", () -> TaskExpressionEvaluator.evaluate("{el:1}", reserved, bean)),
					() -> assertEquals(Map.class, TaskExpressionEvaluator.typeOf("{el:bean}", reservedType, customer, document)),
					() -> assertNotRefused("The name newDecimal2 is reserved", () -> TaskExpressionEvaluator.evaluate("{el:1}", function, bean)),
					// typing leaves a variable named like a fixed function out, as the validator reports it at its declaration
					() -> assertEquals(Decimal2.class, TaskExpressionEvaluator.typeOf("{el:newDecimal2(1)}", functionType, customer, document)));
	}

	/**
	 * A run types a list or map variable once, by identity, and anything else each time; it keeps at most
	 * {@value TaskExpressionEvaluator.ValueTypes#MAX_ENTRIES} values, and starts again beyond that.
	 */
	@Test
	void aRunTypesEachListOrMapValueOnce() {
		TaskExpressionEvaluator.ValueTypes types = new TaskExpressionEvaluator.ValueTypes();
		Map<String, Object> variables = Map.of(ITEMS, List.of(Map.of(NAME, FRED)), "count", Long.valueOf(2));
		Map<String, Object> bean = bean();
		Object first = TaskExpressionEvaluator.evaluate("{el:items[0].name}", variables, bean, types);
		Object again = TaskExpressionEvaluator.evaluate("{el:items[0].name}", variables, bean, types);
		int kept = types.size();
		for (int i = 1; i < TaskExpressionEvaluator.ValueTypes.MAX_ENTRIES; i++) {
			types.typeOf(new ArrayList<>());
		}
		int full = types.size();
		types.typeOf(new ArrayList<>());
		assertAll(() -> assertEquals(FRED, first),
					() -> assertEquals(FRED, again),
					() -> assertEquals(1, kept, "the list typed once; the number not kept"),
					() -> assertEquals(TaskExpressionEvaluator.ValueTypes.MAX_ENTRIES, full),
					() -> assertEquals(1, types.size(), "started again beyond the most kept"));
	}

	/**
	 * A failure that is not a refusal says what failed: typing for validation, or evaluation at run time.
	 */
	@Test
	void aFailureSaysWhetherTypingOrEvaluationFailed() {
		ExpressionGate gate = ExpressionGate.get();
		ExpressionGate broken = new ExpressionGate() {
			@Override
			public GateResult check(String text, GateContext context) {
				throw new IllegalStateException("the gate broke");
			}

			@Override
			public List<String> members(GateType receiver, GateContext context) {
				return gate.members(receiver, context);
			}

			@Override
			public java.util.Set<String> functions() {
				return gate.functions();
			}
		};
		Map<String, Class<?>> types = types();
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		assertAll(() -> assertEquals("Expression {el:1} cannot be typed: the gate broke",
										assertThrows(DomainException.class, () -> TaskExpressionEvaluator.typeOf(broken, "{el:1}", types, customer, document)).getMessage()),
					() -> assertEquals("Expression {el:1} cannot be evaluated: the gate broke",
										assertThrows(DomainException.class, () -> TaskExpressionEvaluator.evaluate(broken, "{el:1}", variables, bean)).getMessage()));
	}

	/**
	 * With no record open, {@code bean} is not a name the gate knows, so a part that reads it is refused when typed.
	 */
	@Test
	void noRecordOpenLeavesNoBean() {
		Map<String, Class<?>> types = types();
		assertAll(() -> assertTrue(assertThrows(RefusedExpressionException.class,
														() -> TaskExpressionEvaluator.typeOf("{el:bean.text}", types, customer, null)).getReason().contains("`bean`")),
					() -> assertTrue(assertThrows(RefusedExpressionException.class,
														() -> TaskExpressionEvaluator.typeOf("{text}", types, customer, null)).getReason().contains("`bean`")));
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
	 * as a user, so without one it fails loudly.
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
	 * A Skyve decimal given to a task as a variable stays one, so the gate refuses EL's operators on it, which would
	 * coerce it to a whole number, and names the method that replaces each; the method gives the right answer.
	 */
	@Test
	void decimalOperatorsAreRefusedForTheirMethods() {
		Map<String, Object> variables = Map.of("half", new Decimal2("0.5"), "tax", new Decimal2("2.00"));
		Map<String, Object> bean = Map.of();
		assertAll(() -> assertRefused("Write `half.add(half)`", () -> TaskExpressionEvaluator.evaluate("{el:half + half}", variables, bean)),
					() -> assertRefused("Write `tax.lessThan(0)`", () -> TaskExpressionEvaluator.evaluate("{el:tax lt 0}", variables, bean)),
					() -> assertEquals(new Decimal2("1.00"), TaskExpressionEvaluator.evaluate("{el:half.add(half)}", variables, bean)),
					() -> assertEquals(Boolean.FALSE, TaskExpressionEvaluator.evaluate("{el:tax.lessThan(0)}", variables, bean)));
	}

	/**
	 * A dotted read past a field the view shows as one value, such as {@code bean.contact.name} when the view shows the
	 * contact but not its name, is refused as a property of text; past a value that is a map, it reads the map.
	 */
	@Test
	void aChainPastAShownValueIsRefused() {
		Map<String, Object> variables = variables();
		assertAll(() -> assertRefused("text has no properties in an expression",
										() -> TaskExpressionEvaluator.evaluate("{el:bean.contact.name}", variables, Map.of(CONTACT, "c1"))),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:bean.contact.name}", variables, Map.of(CONTACT, Map.of(NAME, FRED)))));
	}

	/**
	 * Each chain of names after {@code bean} that the gate reads as one binding becomes that binding in brackets; a
	 * method ends the chain; string literals, a property called {@code bean} and the bracket form are left alone; a row
	 * of a grid reads its own bindings.
	 */
	@Test
	void theGatesBeanChainsAreBracketed() {
		Map<String, Object> fields = new LinkedHashMap<>();
		fields.put(CONTACT, "c1");
		fields.put(CONTACT_NAME, FRED);
		fields.put(TEXT, "hello");
		fields.put("x", Map.of("y", Long.valueOf(2)));
		fields.put(ITEMS, List.of(Map.of(CONTACT_NAME, FRED)));
		GateContext context = context(fields);
		assertAll(() -> assertEquals("bean['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("bean.contact.name", context)),
					// one name EL reads as the map's key itself
					() -> assertEquals("bean.contact", TaskExpressionEvaluator.bracketBeanBindings("bean.contact", context)),
					() -> assertEquals("bean.text.length()", TaskExpressionEvaluator.bracketBeanBindings("bean.text.length()", context)),
					() -> assertEquals("bean.x.y", TaskExpressionEvaluator.bracketBeanBindings("bean.x.y", context)),
					() -> assertEquals("'bean.contact.name' += bean['contact.name']",
										TaskExpressionEvaluator.bracketBeanBindings("'bean.contact.name' += bean.contact.name", context)),
					() -> assertEquals("bean['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("bean['contact.name']", context)),
					() -> assertEquals("bean.items[0]['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("bean.items[0].contact.name", context)),
					() -> assertEquals("empty bean.items and bean['contact.name'] == 'a'",
										TaskExpressionEvaluator.bracketBeanBindings("empty bean.items and bean.contact.name == 'a'", context)),
					() -> assertEquals("1 + 1", TaskExpressionEvaluator.bracketBeanBindings("1 + 1", context)));
	}

	/**
	 * A chain through parentheses keeps them closed before its key, and runs: <code>(bean.contact).name</code> and
	 * <code>(bean).contact.name</code> become <code>(bean)['contact.name']</code>, whether the chain's text is taken
	 * from after {@code bean} or from the outermost parenthesis; white space between the names goes. A chain whose text
	 * does not end with the binding's names fails loudly.
	 */
	@Test
	void aChainThroughParenthesesIsBracketed() {
		Map<String, Object> fields = new LinkedHashMap<>();
		fields.put(CONTACT, "c1");
		fields.put(CONTACT_NAME, FRED);
		GateContext context = context(fields);
		String inner = "(bean.contact).name";
		assertAll(() -> assertEquals("(bean)['contact.name']", TaskExpressionEvaluator.bracketBeanBindings(inner, context)),
					() -> assertEquals("(bean)['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("(bean).contact.name", context)),
					() -> assertEquals("((bean))['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("((bean).contact).name", context)),
					() -> assertEquals("bean ['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("bean . contact . name", context)),
					() -> assertEquals("(bean)['contact.name']", TaskExpressionEvaluator.bracketedChain(inner, 0, inner.length(), CONTACT_NAME)),
					() -> assertEquals(")['contact.name']", TaskExpressionEvaluator.bracketedChain(inner, 5, inner.length(), CONTACT_NAME)),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:" + inner + "}", Map.of(), fields)),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:(bean).contact.name}", Map.of(), fields)),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:((bean).contact).name}", Map.of(), fields)),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:bean . contact . name}", Map.of(), fields)),
					() -> assertTrue(assertThrows(IllegalStateException.class, () -> TaskExpressionEvaluator.bracketedChain("bean.x", 0, 6, CONTACT_NAME))
										.getMessage().contains("does not end with its names")),
					() -> assertTrue(assertThrows(IllegalStateException.class, () -> TaskExpressionEvaluator.bracketedChain("contact.name", 0, 12, CONTACT_NAME))
										.getMessage().contains("has no dot before contact")));
	}

	/**
	 * The rewrite of {@code bean.a.b} as <code>bean['a.b']</code> reads what Expressly reads: for chains
	 * of names with {@code $}, {@code _}, digits and letters beyond ASCII, Expressly evaluates the original over nested
	 * maps and the rewrite over the flat map to the same value. A keyword, or {@code #}, in a chain is no name to
	 * Expressly or the gate: both refuse it, so it never reaches the rewrite. A binding's {@code '} and {@code \} are
	 * escaped as Expressly reads a string literal.
	 */
	@Test
	void theRewriteReadsWhatExpresslyReads() {
		String[] chains = {"a", "a.b", "a$b.c1", "$x.y", "_y._z", "x1.y2.z3", "\u00e9.\u00fc", "\u65e5\u672c.\u8a9e", "bean.bean", "a.class2"};
		List<Executable> checks = new ArrayList<>();
		for (String chain : chains) {
			Map<String, Object> flat = Map.of(chain, "value of " + chain);
			String original = "bean." + chain;
			String rewritten = TaskExpressionEvaluator.bracketBeanBindings(original, context(flat));
			checks.add(() -> assertEquals("value of " + chain, expressly(original, nested(chain)), original + " over nested maps"));
			checks.add(() -> assertEquals("value of " + chain, expressly(rewritten, flat), rewritten + " over the flat map"));
		}
		for (String keyword : new String[] {"and", "or", "not", "eq", "ne", "lt", "gt", "le", "ge", "true", "false", "null",
											"instanceof", "empty", "div", "mod", "a#b"}) {
			String original = "bean.a." + keyword;
			checks.add(() -> assertThrows(RuntimeException.class, () -> expressly(original, Map.of()), original + " in Expressly"));
			checks.add(() -> assertFalse(ELExpressionEvaluator.GATE.check(original, context(Map.of("a", "x"))).problems().isEmpty(),
											original + " in the gate"));
		}
		for (String key : new String[] {"it's", "back\\slash", "both\\'", "${x}", "#{x}"}) {
			checks.add(() -> assertEquals("value", expressly("bean" + TaskExpressionEvaluator.bracketed(key), Map.of(key, "value")), key));
		}
		assertAll(checks);
	}

	/**
	 * Evaluates an expression in Expressly itself, with {@code bean} as a map.
	 *
	 * @param expression the expression
	 * @param bean the map
	 * @return the value
	 */
	private static Object expressly(String expression, Map<String, Object> bean) {
		ELProcessor processor = new ELProcessor();
		processor.defineBean(ELExpressionEvaluator.BEAN_VARIABLE, bean);
		return processor.eval(expression);
	}

	/**
	 * Builds nested maps along a dotted chain, ending in the chain's value.
	 *
	 * @param chain the chain
	 * @return the outermost map
	 */
	private static Map<String, Object> nested(String chain) {
		String[] names = chain.split("\\.");
		Object result = "value of " + chain;
		for (int i = names.length - 1; i >= 0; i--) {
			result = Map.of(names[i], result);
		}
		@SuppressWarnings("unchecked")
		Map<String, Object> map = (Map<String, Object>) result;
		return map;
	}

	/**
	 * Builds the task context of {@code bean} as the view's fields, typed by their values, for the current user's
	 * customer.
	 *
	 * @param fields the fields
	 * @return the context
	 */
	private GateContext context(Map<String, Object> fields) {
		return GateContext.task(customer, Map.of(ELExpressionEvaluator.BEAN_VARIABLE, TaskExpressionEvaluator.valueType(fields)), null);
	}

	/**
	 * A <code>}</code> that would end the <code>${...}</code> wrapping the text is refused by the gate, and one inside a
	 * string literal is text.
	 */
	@Test
	void aBraceThatEndsTheWrapperIsRefused() {
		Map<String, Object> names = Map.of(ELExpressionEvaluator.BEAN_VARIABLE, Map.of());
		assertAll(() -> assertThrows(RefusedExpressionException.class,
										() -> TaskExpressionEvaluator.evaluateEL(ELExpressionEvaluator.GATE, "1 } + 1", names)),
					() -> assertEquals("}", TaskExpressionEvaluator.evaluateEL(ELExpressionEvaluator.GATE, "'}'", names)));
	}

	/**
	 * A chain as long as the gate's limits allow is bracketed right whichever binding the gate finds: the shortest, a
	 * longer one, or the whole chain. A chain of 200 names is higher than the gate allows, so it is refused before any
	 * rewrite.
	 */
	@Test
	void aLongChainIsBracketed() {
		String chain = "bean" + ".a".repeat(60);
		Map<String, Object> innermost = Map.of("a.a", "end");
		Map<String, Object> whole = new HashMap<>();
		whole.put(String.join(".", java.util.Collections.nCopies(60, "a")), "end");
		assertAll(() -> assertEquals("bean['" + "a.".repeat(59) + "a']", TaskExpressionEvaluator.bracketBeanBindings(chain, context(whole))),
					() -> assertEquals("bean.a['a.a']", TaskExpressionEvaluator.bracketBeanBindings("bean.a.a.a", context(Map.of("a", innermost)))),
					() -> assertRefused("levels deep", () -> TaskExpressionEvaluator.evaluate("{el:bean" + ".a".repeat(200) + "}", Map.of(), whole)));
	}

	/**
	 * A decimal's {@code equals} compares its value and scale, and its {@code compareTo} by value: a task compares
	 * decimals by method, since the gate refuses {@code ==}.
	 */
	@Test
	void decimalEqualityIsByMethod() {
		Map<String, Object> bean = Map.of(AMOUNT, new Decimal2("0.00"));
		Map<String, Object> variables = Map.of();
		assertAll(() -> assertRefused("`==` with a `decimal2` side compares wrongly in EL", () -> TaskExpressionEvaluator.evaluate("{el:bean.amount == 0}", variables, bean)),
					() -> assertEquals(Boolean.TRUE, TaskExpressionEvaluator.evaluate("{el:bean.amount.compareTo(0) == 0}", variables, bean)),
					() -> assertEquals(Boolean.FALSE, TaskExpressionEvaluator.evaluate("{el:bean.amount.lessThan(0)}", variables, bean)));
	}

	/**
	 * Decimal division keeps the dividend's type and rounds half up to its scale: pinned, as the release note says so.
	 */
	@Test
	void decimalDivisionRoundsHalfUpToTheDividendsScale() {
		Map<String, Object> variables = variables();
		Map<String, Object> bean = bean();
		assertAll(() -> assertEquals(new Decimal2("3.14"), TaskExpressionEvaluator.evaluate("{el:amount.divide(newDecimal2(7))}", variables, bean)),
					() -> assertEquals(new Decimal2("0.03"), TaskExpressionEvaluator.evaluate("{el:newDecimal2FromString('0.05').divide(newDecimal2(2))}", variables, bean)),
					() -> assertEquals(new Decimal5("3.14286"), TaskExpressionEvaluator.evaluate("{el:newDecimal5FromDecimal(amount).divide(newDecimal5(7))}", variables, bean)));
	}

	/**
	 * Whole numbers are {@code long}s, whose arithmetic wraps past {@link Long#MAX_VALUE} as EL computes it: pinned, as
	 * the release note says so; a decimal does not wrap.
	 */
	@Test
	void wholeArithmeticWrapsPastTheLongRange() {
		Map<String, Object> variables = Map.of("big", Long.valueOf(4_000_000_000L));
		Map<String, Object> bean = Map.of();
		assertAll(() -> assertEquals(Long.valueOf(-2_446_744_073_709_551_616L), TaskExpressionEvaluator.evaluate("{el:big * big}", variables, bean)),
					() -> assertEquals(new Decimal2("16000000000000000000.00"),
										TaskExpressionEvaluator.evaluate("{el:newDecimal2(big).multiply(newDecimal2(big))}", variables, bean)));
	}

	/**
	 * A decimal is made from a Skyve decimal of another scale and from text, each to its own type's scale; a task gives
	 * no BigInteger or BigDecimal values.
	 */
	@Test
	void aDecimalTakesOtherDecimalsAndText() {
		Map<String, Object> variables = Map.of("text", "100000000000000000000");
		Map<String, Object> bean = Map.of(AMOUNT, new Decimal2("1.5"));
		assertAll(() -> assertEquals(new Decimal2("100000000000000000000.00"), TaskExpressionEvaluator.evaluate("{el:newDecimal2FromString(text)}", variables, bean)),
					() -> assertEquals(new Decimal5("1.50000"), TaskExpressionEvaluator.evaluate("{el:newDecimal5FromDecimal(bean.amount)}", variables, bean)));
	}

	/**
	 * The decimal functions are bounded in the task mode as in the data mode (DataDecimalFunctions): with a gate that
	 * accepts everything, text or a big decimal beyond 64 digits is still refused, and one within gives a Skyve decimal
	 * of the function's type; a function with a prefix is not one of them, and EL does not find it.
	 */
	@Test
	void theDecimalFunctionsAreBoundedBehindTheGate() {
		ExpressionGate accepting = accepting();
		Map<String, Object> variables = Map.of("huge", new BigDecimal("1e999999"), "half", new BigDecimal("1.5"));
		Map<String, Object> bean = Map.of();
		assertAll(() -> assertRefused("beyond 64 digits", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal2FromString('1e999999')}", variables, bean)),
					() -> assertRefused("beyond 64 digits",
										() -> TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal10FromString('" + "9".repeat(65) + "')}", variables, bean)),
					() -> assertEquals(new Decimal5("1.50000"), TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal5FromString('1.5')}", variables, bean)),
					() -> assertEquals(new Decimal10("1.5000000000"), TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal10FromString('1.5')}", variables, bean)),
					() -> assertRefused("beyond 64 digits", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal2FromBigDecimal(huge)}", variables, bean)),
					() -> assertRefused("beyond 64 digits", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal10FromBigDecimal(huge)}", variables, bean)),
					() -> assertEquals(new Decimal2("1.50"), TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal2FromBigDecimal(half)}", variables, bean)),
					() -> assertEquals(new Decimal10("1.5000000000"), TaskExpressionEvaluator.evaluate(accepting, "{el:newDecimal10FromBigDecimal(half)}", variables, bean)),
					() -> assertNotRefused("cannot be evaluated", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:a:newDecimal2FromString('1.5')}", variables, bean)));
	}

	/**
	 * An argument of an {@code int} parameter, or an index, whose value is beyond the {@code int} range is refused at
	 * run time, before EL coerces it to a wrong one: {@code substring(4294967296 + 2)} would run as
	 * {@code substring(2)}.
	 */
	@Test
	void aWholeNumberBeyondTheIntRangeIsRefused() {
		Map<String, Object> variables = Map.of("big", Long.valueOf(4_294_967_296L), ITEMS, List.of(Map.of(NAME, FRED)));
		Map<String, Object> bean = Map.of(TEXT, "abcdef", ITEMS, List.of(Map.of(NAME, FRED)));
		assertAll(() -> assertRefused("the argument 4294967298 of substring, beyond the range of its int parameter",
										() -> TaskExpressionEvaluator.evaluate("{el:bean.text.substring(4294967296 + 2)}", variables, bean)),
					() -> assertRefused("the index 4294967296, beyond the range of a whole number EL can index with",
										() -> TaskExpressionEvaluator.evaluate("{el:bean.items[big]}", variables, bean)),
					() -> assertEquals("cdef", TaskExpressionEvaluator.evaluate("{el:bean.text.substring(2)}", variables, bean)));
	}

	/**
	 * Behind a gate that accepts everything, the second layer refuses an int argument or index of any number type
	 * beyond the {@code int} range or not whole (a big integer, a big decimal, a Skyve decimal, a double, a float), and
	 * takes one that is whole and within it, and text, which EL coerces itself.
	 */
	@Test
	void everyNumberTypeBeyondTheIntRangeIsRefused() {
		ExpressionGate accepting = accepting();
		Map<String, Object> variables = Map.of("bigInteger", BigInteger.valueOf(4_294_967_296L),
												"bigDecimal", new BigDecimal("4294967296"),
												"fraction", new BigDecimal("2.5"),
												"decimal", new Decimal2("4294967296"),
												"wholeDecimal", new Decimal2("2"),
												"aDouble", Double.valueOf(2.5),
												"aFloat", Float.valueOf(4.294967296E9f),
												"notANumber", Double.valueOf(Double.NaN),
												"two", "2",
												ITEMS, List.of(Map.of(NAME, FRED)));
		Map<String, Object> bean = Map.of(TEXT, "abcdef", ITEMS, List.of(Map.of(NAME, FRED)));
		assertAll(() -> assertRefused("the argument 4294967296 of substring", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(bigInteger)}", variables, bean)),
					() -> assertRefused("the argument 4294967296 of substring", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(bigDecimal)}", variables, bean)),
					() -> assertRefused("the argument 2.5 of substring", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(fraction)}", variables, bean)),
					() -> assertRefused("of substring, beyond the range", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(decimal)}", variables, bean)),
					() -> assertRefused("the argument 2.5 of substring", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(aDouble)}", variables, bean)),
					() -> assertRefused("of substring, beyond the range", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(aFloat)}", variables, bean)),
					() -> assertRefused("the index NaN", () -> TaskExpressionEvaluator.evaluate(accepting, "{el:bean.items[notANumber]}", variables, bean)),
					() -> assertEquals("cdef", TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(wholeDecimal)}", variables, bean)),
					() -> assertEquals("cdef", TaskExpressionEvaluator.evaluate(accepting, "{el:bean.text.substring(two)}", variables, bean), "text is no number beyond"));
	}

	/**
	 * A method the application allows on a bean class ({@link AllowedMethods}) is not called in the task mode, which has
	 * no beans, even behind a gate that accepts the call: the second layer refuses it.
	 */
	@Test
	void aMethodTheApplicationAllowsIsNotCalledInATask() {
		DataELResolverTest.allowGreeterMethods();
		Map<String, Object> variables = Map.of("greeter", new DataELResolverTest.Greeter());
		Map<String, Object> bean = Map.of();
		assertRefused("the method greet on ", () -> TaskExpressionEvaluator.evaluate(accepting(), "{el:greeter.greet()}", variables, bean));
	}

	/**
	 * A refusal inside a function, such as of {@code count}'s condition, which EL wraps, leaves the evaluator as the
	 * refusal itself, even behind a gate that accepts the outer expression.
	 */
	@Test
	void aRefusalInsideAFunctionIsTheRefusal() {
		Map<String, Object> bean = Map.of(ITEMS, List.of(Map.of(NAME, FRED)));
		assertRefused("is refused", () -> TaskExpressionEvaluator.evaluate(accepting(), "{el:count(bean.items, 'bean.getClass() != null')}", Map.of(), bean));
	}

	/**
	 * A run-time failure of a gated expression is a {@link DomainException} naming the expression, never a raw
	 * exception: {@code +=} with a {@code null} side throws a NullPointerException in Expressly.
	 */
	@Test
	void aFailureNamesTheExpression() {
		Map<String, Object> bean = new HashMap<>();
		bean.put(TEXT, null);
		Map<String, Object> variables = Map.of();
		assertAll(() -> assertNotRefused("Expression 'a' += bean.text cannot be evaluated: a value it uses is null",
											() -> TaskExpressionEvaluator.evaluate("{el:'a' += bean.text}", variables, bean)),
					() -> assertNotRefused("Expression bean.text += 'a' cannot be evaluated: a value it uses is null",
											() -> TaskExpressionEvaluator.evaluate("{el:bean.text += 'a'}", variables, bean)));
	}

	/**
	 * The functions an input or variable may be named like, such as {@code count}, are not reserved: an input named
	 * {@code count} and a call of {@code count(...)} work in one expression, as EL resolves a call through its functions
	 * and a name through its names. Every function of the gate is reserved exactly when it is a conversion, whose name
	 * starts {@code new}; the other fixed functions, such as {@code newDateOnly}, are all conversions too.
	 */
	@Test
	void anInputNamedLikeAFunctionWorksWithTheFunction() {
		Map<String, Object> variables = Map.of("count", Long.valueOf(2));
		Map<String, Object> bean = Map.of(ITEMS, List.of(Map.of(NAME, FRED), Map.of(NAME, "Ann")));
		assertAll(GateFunctions.names().stream()
						.map(name -> (Executable) () -> assertEquals(Boolean.valueOf(name.startsWith("new")), Boolean.valueOf(TaskExpressionEvaluator.isFunctionName(name)), name)));
		assertAll(() -> assertFalse(TaskExpressionEvaluator.isFunctionName("count")),
					() -> assertTrue(TaskExpressionEvaluator.isFunctionName("newDecimal2")),
					() -> assertTrue(TaskExpressionEvaluator.isFunctionName("newDateOnly")),
					() -> assertEquals(Long.valueOf(3), TaskExpressionEvaluator.evaluate("{el:count + count(bean.items, 'bean.name == \\'Fred\\'')}", variables, bean)),
					() -> assertEquals(Long.class, TaskExpressionEvaluator.typeOf("{el:count + 1}", Map.of("count", Long.class), customer, document)));
	}

	/**
	 * Every gate type has a class in a task (each of {@link GateType}'s permitted kinds is covered), and each attribute
	 * type of a value its class.
	 */
	@Test
	void everyGateTypeHasAClass() {
		Map<Class<?>, GateType> kinds = Map.of(GateType.Value.class, new GateType.Value(AttributeType.decimal5, null),
												GateType.Java.class, GateType.of(String.class),
												GateType.Beans.class, new GateType.Beans(document, true),
												GateType.Fields.class, new GateType.Fields(Map.of(), null, false),
												GateType.Statics.class, new GateType.Statics("Decimal2", Decimal2.class, null),
												GateType.Untyped.class, new GateType.Untyped(),
												GateType.Unknown.class, GateType.UNKNOWN,
												GateType.Null.class, new GateType.Null());
		Map<AttributeType, Class<?>> values = Map.ofEntries(Map.entry(AttributeType.decimal2, Decimal2.class),
															Map.entry(AttributeType.decimal5, Decimal5.class),
															Map.entry(AttributeType.decimal10, Decimal10.class),
															Map.entry(AttributeType.integer, Integer.class),
															Map.entry(AttributeType.longInteger, Long.class),
															Map.entry(AttributeType.bool, Boolean.class),
															Map.entry(AttributeType.date, DateOnly.class),
															Map.entry(AttributeType.dateTime, DateTime.class),
															Map.entry(AttributeType.time, TimeOnly.class),
															Map.entry(AttributeType.timestamp, Timestamp.class),
															Map.entry(AttributeType.geometry, Geometry.class),
															Map.entry(AttributeType.collection, List.class),
															Map.entry(AttributeType.inverseMany, List.class),
															Map.entry(AttributeType.inverseOne, Map.class));
		List<Executable> checks = new ArrayList<>();
		for (Class<?> kind : GateType.class.getPermittedSubclasses()) {
			checks.add(() -> assertTrue(kinds.containsKey(kind), kind + " is covered"));
		}
		checks.add(() -> assertEquals(Decimal5.class, TaskExpressionEvaluator.classOf(kinds.get(GateType.Value.class))));
		checks.add(() -> assertEquals(String.class, TaskExpressionEvaluator.classOf(kinds.get(GateType.Java.class))));
		checks.add(() -> assertEquals(List.class, TaskExpressionEvaluator.classOf(kinds.get(GateType.Beans.class))));
		checks.add(() -> assertEquals(Map.class, TaskExpressionEvaluator.classOf(new GateType.Beans(document, false))));
		checks.add(() -> assertEquals(Map.class, TaskExpressionEvaluator.classOf(kinds.get(GateType.Fields.class))));
		checks.add(() -> assertEquals(List.class, TaskExpressionEvaluator.classOf(new GateType.Fields(Map.of(), null, true))));
		for (Class<?> kind : List.of(GateType.Statics.class, GateType.Untyped.class, GateType.Unknown.class, GateType.Null.class)) {
			checks.add(() -> assertEquals(Object.class, TaskExpressionEvaluator.classOf(kinds.get(kind)), kind.getSimpleName()));
		}
		for (AttributeType type : AttributeType.values()) {
			Class<?> expected = values.getOrDefault(type, String.class);
			checks.add(() -> assertEquals(expected, TaskExpressionEvaluator.classOf(new GateType.Value(type, null)), type.name()));
		}
		assertAll(checks);
	}

	/**
	 * Returns a gate that accepts every text as of no known type.
	 *
	 * @return the gate
	 */
	private static ExpressionGate accepting() {
		ExpressionGate gate = ExpressionGate.get();
		return new ExpressionGate() {
			@Override
			public GateResult check(String text, GateContext context) {
				return GateResult.accept(GateType.UNKNOWN);
			}

			@Override
			public List<String> members(GateType receiver, GateContext context) {
				return gate.members(receiver, context);
			}

			@Override
			public java.util.Set<String> functions() {
				return gate.functions();
			}
		};
	}

	/**
	 * A task's {@code replace} is bounded as in the data mode: the chains of five calls 313 and 443 characters long are
	 * refused within a second, before the call that would grow text past {@link DataELResolver#MAX_TEXT_LENGTH}
	 * characters, and a replace within the bound runs.
	 */
	@Test
	void textGrowthIsBoundedInTasks() {
		Map<String, Object> bean = Map.of();
		String grows = "the method replace on text of ";
		assertAll(() -> DataELResolverTest.assertRefusedWithinASecond(grows + "97336 characters",
																		() -> TaskExpressionEvaluator.evaluate("{el:" + DataELResolverTest.replaceChain(46) + "}", Map.of(), bean)),
					() -> DataELResolverTest.assertRefusedWithinASecond(grows + "373248 characters",
																		() -> TaskExpressionEvaluator.evaluate("{el:" + DataELResolverTest.replaceChain(72) + "}", Map.of(), bean)),
					() -> assertEquals("xxaxxbxxcxx", TaskExpressionEvaluator.evaluate("{el:'abc'.replace('', 'xx')}", Map.of(), bean)));
	}

	/**
	 * Asserts that something is refused for a reason.
	 *
	 * @param reason what the reason holds
	 * @param executable what is refused
	 */
	private static void assertRefused(String reason, Executable executable) {
		String actual = assertThrows(RefusedExpressionException.class, executable).getReason();
		assertTrue(actual.contains(reason), actual);
	}

	/**
	 * An expression that would nest deeper than a small stack can evaluate is refused by the gate's limits when
	 * evaluated and when typed, and never leaves the evaluator as a {@link StackOverflowError}.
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
		AbstractPersistence persistence = AbstractPersistence.get();
		Thread thread = new Thread(null, () -> {
			// the thread's own persistence, with the user a task runs as
			thrown[0] = thrown(() -> {
				ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
				TaskExpressionEvaluator.evaluate(expression, variables, bean);
			});
			thrown[1] = thrown(() -> TaskExpressionEvaluator.typeOf(expression, types, customer, document));
		}, "small stack", 128L * 1024L);
		thread.start();
		thread.join();
		assertAll(Stream.of(thrown).map(t -> (Executable) () -> {
			RefusedExpressionException refusal = assertInstanceOf(RefusedExpressionException.class, t, String.valueOf(t));
			assertTrue(refusal.getReason().contains("levels deep"), refusal.getReason());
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
	 * static would): a second line behind the gate's refusal of class names.
	 */
	@Test
	void theTaskResolverRefusesStaticMembersOfAnyClass() {
		ELResolver delegate = mock(ELResolver.class);
		ELContext context = mock(ELContext.class);
		DataELResolver resolver = new DataELResolver(delegate, "x", Map.of());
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
	 * The task's inputs and variables, as the runner gives them: a decimal as its declared Skyve type.
	 */
	private static Map<String, Object> variables() {
		Map<String, Object> result = new HashMap<>();
		result.put("x", new Decimal2("0.1"));
		result.put("y", new Decimal2("0.2"));
		result.put(AMOUNT, new Decimal2("22.00"));
		result.put(RATE, new Decimal10("1.5"));
		result.put("half", new Decimal2("0.50"));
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
		result.put("x", Decimal2.class);
		result.put("y", Decimal2.class);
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
	 * The view's visible fields, by binding, as {@code TaskValues.viewMap} gives them for the Data document.
	 */
	private static Map<String, Object> bean() {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(Bean.BIZ_KEY, "Data 1");
		result.put(TEXT, "hello");
		result.put(AMOUNT, new Decimal2("22.00"));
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
		when(level.getAttributeType()).thenReturn(AttributeType.enumeration);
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
