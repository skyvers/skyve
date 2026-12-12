package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import jakarta.el.ELException;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.bind.gate.ExpressionTyper;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.bind.gate.ExpressionParser;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Enumeration.EnumeratedValue;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Integer;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;

/**
 * Checklist 3: each wrong answer of the plan's "What EL does today" has its gate fix pinned, and the fix, run through
 * full EL with real Skyve decimals read through the binding resolver, gives the right answer. The bean is
 * {@link MetadataDecimalBehaviourTest}'s: {@code h} is a {@code Decimal2} of 0.50.
 *
 * <p>The fixes that compare a decimal with a whole number, such as {@code bean.h.greaterThan(0)}, run on G3's
 * {@code Decimal.compareTo(Number)} (decision 141).
 */
class GateRightAnswerTest {
	/** A gate that accepts every text, so that what Expressly does with it shows. */
	private static final org.skyve.impl.bind.gate.ExpressionGate ACCEPTING = new org.skyve.impl.bind.gate.ExpressionGate() {
		@Override
		public GateResult check(String text, GateContext context) {
			return GateResult.accept(GateType.UNKNOWN);
		}

		@Override
		public List<String> members(GateType receiver, GateContext context) {
			return List.of();
		}

		@Override
		public java.util.Set<String> functions() {
			return java.util.Set.of();
		}
	};

	private Customer customer;
	private DocumentImpl document;

	@BeforeEach
	void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		customer = mock(Customer.class);
		Module module = mock(Module.class);
		document = new DocumentImpl();
		document.setOwningModuleName("test");
		document.setName("Amounts");
		for (String name : List.of("h", "h2", "half", "one", "ten", "three", "none")) {
			document.putAttribute(field(new org.skyve.impl.metadata.model.document.field.Decimal2(), name));
		}
		document.putAttribute(field(new org.skyve.impl.metadata.model.document.field.Decimal5(), "rate"));
		document.putAttribute(field(new Integer(), "count"));
		Enumeration status = new Enumeration();
		status.setName("status");
		status.setOwningDocument(document);
		status.getXmlValues().add(value("O", "Open"));
		status.getXmlValues().add(value("C", "Closed"));
		document.putAttribute(status);
		when(customer.getModule("test")).thenReturn(module);
		when(module.getDocument(customer, "Amounts")).thenReturn(document);
		when(user.getCustomer()).thenReturn(customer);
		when(persistence.getUser()).thenReturn(user);
		when(persistence.getStash()).thenReturn(new TreeMap<>());
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
	}

	@AfterEach
	@SuppressWarnings("static-method") // JUnit calls instance methods
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	private static <T extends Field> T field(T field, String name) {
		field.setName(name);
		return field;
	}

	private static EnumeratedValue value(String code, String description) {
		EnumeratedValue result = new EnumeratedValue();
		result.setCode(code);
		result.setDescription(description);
		return result;
	}

	/**
	 * Returns the whole expression the gate's messages say to write instead.
	 *
	 * @param text the expression
	 * @return the corrected expression
	 */
	private @Nonnull String fix(@Nonnull String text) {
		GateResult result = ExpressionTyper.type(text, ExpressionParser.parse(text), data());
		List<GateProblem> problems = result.problems();
		String message = problems.get(0).message();
		int write = message.lastIndexOf("Write `");
		return message.substring(write + 7, message.length() - 2);
	}

	private static Object eval(@Nonnull String expression) {
		return ELExpressionEvaluator.newSkyveEvaluationProcessor(amounts()).eval(expression);
	}

	/**
	 * Returns {@link MetadataDecimalBehaviourTest}'s bean.
	 *
	 * @return the bean
	 */
	private static @Nonnull DynamicBean amounts() {
		Map<String, Object> values = new HashMap<>();
		values.put("h", new Decimal2("0.50"));
		values.put("h2", new Decimal2("1.50"));
		values.put("half", new Decimal2("0.50"));
		values.put("one", new Decimal2("1.00"));
		values.put("ten", new Decimal2("10.00"));
		values.put("three", new Decimal2("3.00"));
		values.put("rate", new Decimal5("0.12345"));
		values.put("none", null);
		values.put("count", java.lang.Integer.valueOf(7));
		values.put("status", MetadataDecimalBehaviourTest.Amounts.Status.open);
		return new DynamicBean("test", "Amounts", values);
	}

	private Executable pins(String wrong, String fix, Object right) {
		return () -> {
			String fixed = fix(wrong);
			assertAll(wrong, () -> assertEquals(fix, fixed, wrong), () -> assertEquals(right, eval(fixed), fixed));
		};
	}

	/** The operator table's wrong answers, fixed. */
	@Test
	void operators() {
		assertAll(pins("bean.h + bean.h", "bean.h.add(bean.h)", new Decimal2("1.00")),
					pins("bean.h * 3", "bean.h.multiply(newDecimal2(3))", new Decimal2("1.50")),
					pins("-bean.h", "bean.h.negate()", new Decimal2("-0.50")),
					pins("bean.h / 2", "bean.h.divide(newDecimal2(2))", new Decimal2("0.25")),
					pins("bean.ten / bean.three", "bean.ten.divide(bean.three)", new Decimal2("3.33")),
					pins("7 / 2", "newDecimal2(7).divide(newDecimal2(2))", new Decimal2("3.50")),
					pins("7 div 2", "newDecimal2(7).divide(newDecimal2(2))", new Decimal2("3.50")),
					pins("bean.count / 2", "newDecimal2(bean.count).divide(newDecimal2(2))", new Decimal2("3.50")),
					pins("0.1 + 0.2", "newDecimal2FromString('0.1').add(newDecimal2FromString('0.2'))", new Decimal2("0.30")),
					pins("bean.status == 'Open'", "bean.status == 'open'", Boolean.TRUE),
					pins("bean.h == bean.half", "bean.h.compareTo(bean.half) == 0", Boolean.TRUE),
					pins("bean.h2 != bean.one", "bean.h2.compareTo(bean.one) != 0", Boolean.TRUE),
					pins("bean.h > Decimal2.ZERO", "bean.h.greaterThan(Decimal2.ZERO)", Boolean.TRUE),
					pins("bean.h > 0", "bean.h.greaterThan(0)", Boolean.TRUE),
					pins("bean.one == 1", "bean.one.compareTo(1) == 0", Boolean.TRUE),
					pins("bean.h2 == 1", "bean.h2.compareTo(1) == 0", Boolean.FALSE));
	}

	/** The decimal methods' wrong answers and refusals, fixed. */
	@Test
	void methods() {
		assertAll(pins("bean.h.add(bean.rate)", "bean.h.add(newDecimal2FromDecimal(bean.rate))", new Decimal2("0.62")),
					pins("bean.h.add(1)", "bean.h.add(newDecimal2(1))", new Decimal2("1.50")),
					pins("Decimal2(1)", "newDecimal2FromString('1')", new Decimal2("1.00")),
					pins("bean.h.multiply(0.5)", "bean.h.multiply(newDecimal2FromString('0.5'))", new Decimal2("0.25")));
	}

	/**
	 * Asserts that EL throws on a {@code Decimal} constructor beside a function, that the gate refuses it, and that the
	 * gate's fix gives the right answer. Should EL stop throwing, the gate can accept the constructor there again.
	 *
	 * @param wrong text written by hand
	 * @param fix the gate's whole fix
	 * @param right the fix's value
	 * @return the assertion, named by the text
	 */
	private Executable throwsAndPins(String wrong, String fix, Object right) {
		return () -> assertAll(wrong,
								() -> assertThrows(NullPointerException.class, () -> eval(wrong), wrong),
								() -> assertEquals(GateRules.CONSTRUCTOR_WITH_FUNCTION, problems(wrong, data()).get(0).rule(), wrong),
								pins(wrong, fix, right));
	}

	/**
	 * Lists an expression's problems in a context.
	 *
	 * @param text the expression
	 * @param context the context
	 * @return the problems
	 */
	private static @Nonnull List<GateProblem> problems(@Nonnull String text, @Nonnull GateContext context) {
		return ExpressionTyper.type(text, ExpressionParser.parse(text), context).problems();
	}

	/**
	 * The data mode's context, typing {@code bean} as the amounts document.
	 *
	 * @return the context
	 */
	private @Nonnull GateContext data() {
		return GateContext.data(customer, document, null);
	}

	/**
	 * What the decimal operators' messages say of null, run through full EL with {@code none} a null decimal: EL's
	 * arithmetic takes null as 0, where the method fix gives null for a null decimal and throws for a null argument; a
	 * comparison fix throws for a null argument, where EL compares null as false.
	 */
	@Test
	void nullDecimals() {
		String arithmetic = "the method gives null for a null decimal and throws for a null argument, where EL takes null as 0";
		String negate = "the method gives null for a null decimal, where EL takes null as 0";
		String comparison = "the method throws for a null argument:";
		assertAll(() -> assertEquals(Long.valueOf(1), eval("bean.none + 1")),
					() -> assertEquals("bean.none.add(newDecimal2(1))", fix("bean.none + 1")),
					() -> assertNull(eval("bean.none.add(newDecimal2(1))")),
					() -> assertThrowsNull("bean.one.add(bean.none)"),
					() -> assertEquals(Long.valueOf(0), eval("-bean.none")),
					() -> assertEquals("bean.none.negate()", fix("-bean.none")),
					() -> assertNull(eval("bean.none.negate()")),
					() -> assertEquals(Boolean.FALSE, eval("bean.none > bean.one")),
					() -> assertEquals("bean.none.greaterThan(bean.one)", fix("bean.none > bean.one")),
					() -> assertThrowsNull("bean.one.greaterThan(bean.none)"),
					() -> assertThrowsNull("bean.one.compareTo(bean.none) == 0"),
					() -> assertMessage("bean.none + 1", arithmetic),
					() -> assertMessage("-bean.none", negate),
					() -> assertMessage("bean.none > bean.one", comparison),
					() -> assertMessage("bean.none == bean.one", comparison));
	}

	/**
	 * Asserts that an expression throws in EL for a null value: a {@code NullPointerException} in the method EL calls,
	 * which EL wraps.
	 *
	 * @param text the expression
	 */
	private static void assertThrowsNull(@Nonnull String text) {
		ELException e = assertThrows(ELException.class, () -> eval(text), text);
		assertEquals(NullPointerException.class, e.getCause().getClass(), text);
	}

	/**
	 * Asserts that an expression's first problem's message says something.
	 *
	 * @param text the expression
	 * @param said what the message says
	 */
	private void assertMessage(@Nonnull String text, @Nonnull String said) {
		String message = problems(text, data()).get(0).message();
		assertEquals(Boolean.TRUE, Boolean.valueOf(message.contains(said)), message);
	}

	/**
	 * A {@code Decimal} constructor beside a function, which throws a {@code NullPointerException} in Expressly: it
	 * captures the functions an expression calls when it parses it, and looks the constructor up among them. The gate's
	 * own fixes use {@code newDecimal2FromString} and run; text written by hand is refused, in the data mode with that
	 * fix and in the task mode with none, so the evaluators, which the gate now guards, refuse it before it runs (and
	 * behind a gate that accepts everything, the failure names the expression); a constructor with no function beside
	 * it still runs, a Skyve decimal in the task mode too (D33).
	 */
	@Test
	void constructorsBesideFunctions() {
		DynamicBean bean = amounts();
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		String task = "size(rows) == 1 ? Decimal2('1.5') : Decimal2('0')";
		Map<String, Object> rows = Map.of("rows", List.of("x"));
		assertAll(pins("bean.count * 0.5", "newDecimal2(bean.count).multiply(newDecimal2FromString('0.5'))", new Decimal2("3.50")),
					pins("1.5 + 1", "newDecimal2FromString('1.5').add(newDecimal2(1))", new Decimal2("2.50")),
					throwsAndPins("newDecimal2(bean.count).add(Decimal2('0.1'))", "newDecimal2(bean.count).add(newDecimal2FromString('0.1'))", new Decimal2("7.10")),
					throwsAndPins("newDecimal2(1).compareTo(Decimal2('1')) == 0", "newDecimal2(1).compareTo(newDecimal2FromString('1')) == 0", Boolean.TRUE),
					() -> assertThrows(RefusedExpressionException.class,
										() -> evaluator.evaluateDataWithoutPrefixOrSuffix("newDecimal2(bean.count).add(Decimal2('0.1'))", bean)),
					() -> assertEquals("Expression newDecimal2(bean.count).add(Decimal2('0.1')) cannot be evaluated: a value it uses is null",
										assertThrows(org.skyve.domain.messages.DomainException.class,
														() -> ELExpressionEvaluator.evaluateData(ACCEPTING, "newDecimal2(bean.count).add(Decimal2('0.1'))", bean)).getMessage()),
					() -> assertEquals(new Decimal2("7.10"),
										evaluator.evaluateDataWithoutPrefixOrSuffix("newDecimal2(bean.count).add(newDecimal2FromString('0.1'))", bean)),
					() -> assertThrows(RefusedExpressionException.class, () -> ELExpressionEvaluator.evaluateTask(task, rows)),
					() -> assertEquals(List.of(GateRules.CONSTRUCTOR_WITH_FUNCTION, GateRules.CONSTRUCTOR_WITH_FUNCTION),
										problems(task, GateContext.task(customer, Map.of("rows", new GateType.Fields(Map.of(), null, true)), null)).stream().map(GateProblem::rule).toList()),
					() -> assertEquals(new Decimal2("0.60"), eval("Decimal2('0.5').add(Decimal5('0.1'))")),
					() -> assertEquals(new Decimal2("1.50"), ELExpressionEvaluator.evaluateTask("true ? Decimal2('1.5') : Decimal2('0')", Map.of())));
	}

	/**
	 * A {@code Decimal} constructor's text runs in each form {@code new BigDecimal(String)} reads in plain notation, as
	 * the gate accepts them; with a space, which the gate refuses, it throws.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void plainNotation() {
		assertAll(() -> assertEquals(new Decimal2("0.50"), eval("Decimal2('.5')")),
					() -> assertEquals(new Decimal2("1.50"), eval("Decimal2('+1.5')")),
					() -> assertEquals(new Decimal2("1.00"), eval("Decimal2('1.')")),
					() -> assertEquals(new Decimal2("-0.50"), eval("newDecimal2FromString('-.5')")),
					() -> assertThrows(RuntimeException.class, () -> eval("Decimal2(' 1.5')")));
	}
}
