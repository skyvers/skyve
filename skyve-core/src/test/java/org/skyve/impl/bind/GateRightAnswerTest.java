package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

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
 * <p>The fixes {@code bean.h.greaterThan(0)} and {@code bean.one.compareTo(1) == 0} answer only once G3's
 * {@code Decimal.compareTo} change takes whole numbers (decision 141); until then their run-time answers are G3's to pin,
 * and this test pins their text and the same comparison with a decimal argument.
 */
class GateRightAnswerTest {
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
		for (String name : List.of("h", "h2", "half", "one", "ten", "three")) {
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
		GateResult result = ExpressionTyper.type(text, ExpressionParser.parse(text), GateContext.data(customer, document, null));
		List<GateProblem> problems = result.problems();
		String message = problems.get(0).message();
		int write = message.lastIndexOf("Write `");
		return message.substring(write + 7, message.length() - 2);
	}

	private static Object eval(@Nonnull String expression) {
		Map<String, Object> values = new HashMap<>();
		values.put("h", new Decimal2("0.50"));
		values.put("h2", new Decimal2("1.50"));
		values.put("half", new Decimal2("0.50"));
		values.put("one", new Decimal2("1.00"));
		values.put("ten", new Decimal2("10.00"));
		values.put("three", new Decimal2("3.00"));
		values.put("rate", new Decimal5("0.12345"));
		values.put("count", java.lang.Integer.valueOf(7));
		values.put("status", MetadataDecimalBehaviourTest.Amounts.Status.open);
		return ELExpressionEvaluator.newSkyveEvaluationProcessor(new DynamicBean("test", "Amounts", values)).eval(expression);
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
					pins("0.1 + 0.2", "Decimal2('0.1').add(Decimal2('0.2'))", new Decimal2("0.30")),
					pins("bean.status == 'Open'", "bean.status == 'open'", Boolean.TRUE),
					pins("bean.h == bean.half", "bean.h.compareTo(bean.half) == 0", Boolean.TRUE),
					pins("bean.h2 != bean.one", "bean.h2.compareTo(bean.one) != 0", Boolean.TRUE),
					pins("bean.h > Decimal2.ZERO", "bean.h.greaterThan(Decimal2.ZERO)", Boolean.TRUE),
					() -> assertEquals("bean.h.greaterThan(0)", fix("bean.h > 0")),
					() -> assertEquals("bean.one.compareTo(1) == 0", fix("bean.one == 1")),
					() -> assertEquals("bean.h2.compareTo(1) == 0", fix("bean.h2 == 1")));
	}

	/** The decimal methods' wrong answers and refusals, fixed. */
	@Test
	void methods() {
		assertAll(pins("bean.h.add(bean.rate)", "bean.h.add(newDecimal2FromDecimal(bean.rate))", new Decimal2("0.62")),
					pins("bean.h.add(1)", "bean.h.add(newDecimal2(1))", new Decimal2("1.50")),
					pins("Decimal2(1)", "Decimal2('1')", new Decimal2("1.00")),
					pins("bean.h.multiply(0.5)", "bean.h.multiply(Decimal2('0.5'))", new Decimal2("0.25")));
	}
}
