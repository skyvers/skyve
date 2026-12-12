package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.math.BigDecimal;
import java.util.HashMap;
import java.util.Map;
import java.util.TreeMap;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.el.ELException;
import jakarta.el.MethodNotFoundException;

/**
 * Pins what metadata EL gives today with real Skyve decimals read through {@link BindingELResolver}: every row of the
 * EL gate plan's operator table and decimal-methods table ("What EL does today", step 0 fact 1). Metadata keeps full EL
 * and its results (decisions 140 and 141 as revised), so these results must not change, apart from the one row that
 * decision 141's {@code Decimal.compareTo} fix changes on purpose ({@link #aComparisonMethodTakesAWholeNumberOrADouble()}).
 * The gate's own tests pin the right answers the methods give.
 */
@SuppressWarnings("static-method")
class MetadataDecimalBehaviourTest {
	/** A bean with Skyve decimals, a {@code BigDecimal}, a whole number and an enumeration, as metadata sees them. */
	public static final class Amounts extends DynamicBean {
		private static final long serialVersionUID = 1L;

		/** A generated enumeration's shape: the constant's name differs from its code ("Open"). */
		@SuppressWarnings("java:S115") // the shape of a generated enumeration's constants
		public enum Status { open, closed }

		Amounts() {
			super("test", "Amounts", values());
		}

		private static @Nonnull Map<String, Object> values() {
			Map<String, Object> result = new HashMap<>(Map.of("h", new Decimal2("0.50"),
															"h2", new Decimal2("1.50"),
															"half", new Decimal2("0.50"),
															"one", new Decimal2("1.00"),
															"ten", new Decimal2("10.00"),
															"three", new Decimal2("3.00"),
															"rate", new Decimal5("0.12345"),
															"bd", new BigDecimal("7.5"),
															"count", Integer.valueOf(7),
															"status", Status.open));
			result.put("nothing", null);
			return result;
		}
	}

	@BeforeEach
	void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		DocumentImpl document = new DocumentImpl();
		document.setOwningModuleName("test");
		document.setName("Amounts");
		when(customer.getModule("test")).thenReturn(module);
		when(module.getDocument(customer, "Amounts")).thenReturn(document);
		when(user.getCustomer()).thenReturn(customer);
		when(persistence.getUser()).thenReturn(user);
		when(persistence.getStash()).thenReturn(new TreeMap<>());
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
	}

	@AfterEach
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	/**
	 * Evaluates an expression as metadata does: full EL, {@code bean} read through the binding resolver.
	 *
	 * @param expression the expression without <code>${}</code>
	 * @return the value
	 */
	private static Object eval(@Nonnull String expression) {
		return ELExpressionEvaluator.newSkyveEvaluationProcessor(new Amounts()).eval(expression);
	}

	/**
	 * The operator table: a Skyve decimal is a {@code Number} that is not a {@code BigDecimal}, so EL coerces it to a
	 * {@code Long} in arithmetic and comparisons, divides as {@code Double}, and decimal literals are binary fractions.
	 */
	@Test
	void operatorsOnSkyveDecimalsGiveTheWrongAnswerToday() {
		assertAll(() -> assertEquals(Long.valueOf(0), eval("bean.h + bean.h"), "h + h"),
					() -> assertEquals(Long.valueOf(0), eval("bean.h * 3"), "h * 3"),
					() -> assertEquals(Long.valueOf(0), eval("-bean.h"), "-h"),
					() -> assertEquals(Boolean.FALSE, eval("bean.h > 0"), "h > 0"),
					() -> assertEquals(Boolean.FALSE, eval("bean.h gt 0"), "h gt 0"),
					() -> assertEquals(Double.valueOf(0.25), eval("bean.h / 2"), "h / 2"),
					() -> assertEquals(Boolean.TRUE, eval("bean.one == 1"), "1.00 == 1"),
					() -> assertEquals(Boolean.TRUE, eval("bean.h2 == 1"), "1.50 == 1"),
					() -> assertEquals(Double.valueOf(3.5), eval("7 / 2"), "7 / 2"),
					() -> assertEquals(Double.valueOf(3.5), eval("7 div 2"), "7 div 2"),
					() -> assertEquals(Double.valueOf(3.5), eval("bean.count / 2"), "count / 2"),
					() -> assertEquals(Long.valueOf(1), eval("7 mod 2"), "7 mod 2"),
					() -> assertEquals(Double.valueOf(1.5), eval("bean.bd mod 2"), "bd mod 2"),
					() -> assertEquals(Double.valueOf(0.30000000000000004), eval("0.1 + 0.2"), "0.1 + 0.2"));
	}

	/**
	 * Two Skyve decimals compare by {@code equals}, which is right when both have the same scale.
	 */
	@Test
	void twoSkyveDecimalsOfOneScaleCompareRightToday() {
		assertAll(() -> assertEquals(Boolean.FALSE, eval("bean.h == bean.h2"), "0.50 == 1.50"),
					() -> assertEquals(Boolean.TRUE, eval("bean.h == bean.half"), "0.50 == 0.50"));
	}

	/**
	 * An enumeration compared with a string is coerced by {@code Enum.valueOf}: the constant's name works, its code
	 * fails only when the expression runs.
	 */
	@Test
	void anEnumComparedWithItsCodeFailsWhenRunToday() {
		assertEquals(Boolean.TRUE, eval("bean.status == 'open'"));
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> eval("bean.status == 'Open'"));
		assertEquals("No enum constant " + Amounts.Status.class.getCanonicalName() + ".Open", e.getMessage());
	}

	/**
	 * The decimal methods keep the receiver's type and scale, rounding the argument to it.
	 */
	@Test
	void decimalMethodsKeepTheReceiversTypeAndScale() {
		assertAll(() -> assertEquals(new Decimal2("1.00"), eval("bean.h.add(bean.h)"), "h.add(h)"),
					() -> assertEquals(new Decimal2("0.06"), eval("bean.h.multiply(bean.rate)"), "h.multiply(rate)"),
					() -> assertEquals(new Decimal2("3.33"), eval("bean.ten.divide(bean.three)"), "ten.divide(three)"),
					() -> assertEquals(new Decimal2("0.62"), eval("bean.h.add(bean.rate)"), "h.add(rate)"),
					() -> assertEquals(new Decimal5("0.62345"), eval("bean.rate.add(bean.h)"), "rate.add(h)"),
					() -> assertInstanceOf(Decimal2.class, eval("bean.h.add(bean.rate)"), "h.add(rate) type"),
					() -> assertInstanceOf(Decimal5.class, eval("bean.rate.add(bean.h)"), "rate.add(h) type"),
					() -> assertEquals(Boolean.TRUE, eval("bean.h.greaterThan(Decimal2.ZERO)"), "h.greaterThan(Decimal2.ZERO)"),
					() -> assertEquals(new Decimal2("1"), eval("Decimal2('1')"), "Decimal2('1')"),
					() -> assertEquals(new Decimal2("1"), eval("newDecimal2(1)"), "newDecimal2(1)"));
	}

	/**
	 * Decision 141's {@code Decimal.compareTo} fix (and 152's): the comparison methods take a whole number exactly and a
	 * double as its shortest decimal, where they threw before, so {@code h.greaterThan(0)} is true. This is the one row
	 * of these tables that the EL gate run changes on purpose. NaN still throws.
	 */
	@Test
	void aComparisonMethodTakesAWholeNumberOrADouble() {
		assertAll(() -> assertEquals(Boolean.TRUE, eval("bean.h.greaterThan(0)"), "h.greaterThan(0)"),
					() -> assertEquals(Boolean.TRUE, eval("bean.h.lessThan(1)"), "h.lessThan(1)"),
					() -> assertEquals(Boolean.FALSE, eval("bean.h2.lessThanOrEqual(bean.count / 7)"), "1.50 <= 7 / 7"),
					() -> assertEquals(Boolean.TRUE, eval("bean.one.greaterThanOrEqual(bean.count / 7)"), "1.00 >= 7 / 7"),
					() -> assertEquals(Integer.valueOf(0), eval("bean.h.compareTo(0.5)"), "h.compareTo(0.5)"),
					() -> assertEquals(Boolean.TRUE, eval("bean.h.greaterThan(bean.count - 7)"), "h.greaterThan(count - 7)"),
					() -> assertInstanceOf(IllegalArgumentException.class,
											rootCause(assertThrows(ELException.class, () -> eval("bean.h.greaterThan(0 / 0)"))),
											"h.greaterThan(0 / 0), NaN"));
	}

	/**
	 * What does not resolve: a whole-number argument to a decimal method, an ambiguous constructor, a null argument and
	 * a null receiver.
	 */
	@Test
	void wholeNumbersAndNullsAtTheMethodsToday() {
		assertAll(() -> assertThrows(MethodNotFoundException.class, () -> eval("bean.h.add(1)"), "h.add(1)"),
					() -> assertThrows(MethodNotFoundException.class, () -> eval("Decimal2(1)"), "Decimal2(1)"),
					() -> assertInstanceOf(NullPointerException.class,
											rootCause(assertThrows(ELException.class, () -> eval("bean.h.add(null)"))),
											"h.add(null)"),
					() -> assertNull(eval("bean.nothing.add(bean.h)"), "null.add(h)"));
	}

	/**
	 * Decimal is the common type of the Skyve decimals, so the pins above hold for {@code Decimal10} too.
	 */
	@Test
	void theSkyveDecimalsAreNumbersButNotBigDecimals() {
		assertAll(() -> assertInstanceOf(Decimal.class, eval("bean.h"), "h is a Decimal"),
					() -> assertEquals(Boolean.FALSE, Boolean.valueOf(BigDecimal.class.isInstance(eval("bean.h"))), "h is no BigDecimal"));
	}

	private static Throwable rootCause(@Nonnull Throwable t) {
		Throwable result = t;
		Throwable cause = t.getCause();
		while (cause != null) {
			result = cause;
			cause = cause.getCause();
		}
		return result;
	}
}
