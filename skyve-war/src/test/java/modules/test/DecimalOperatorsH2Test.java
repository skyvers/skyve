package modules.test;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.bind.RefusedExpressionException;
import org.skyve.impl.bind.TaskExpressionEvaluator;
import org.skyve.util.ExpressionEvaluator;

import modules.test.domain.AllAttributesPersistent;

/**
 * Checklist 3: through a real {@code decimal2} attribute, every EL operator with a decimal side is refused in the data
 * mode and in the task mode, as EL would coerce the decimal to a whole number or compare it by scale; the refusal names
 * the method that replaces it, and that method gives the right answer when it runs, in the same mode. Only a remainder,
 * which a decimal has no method for, has no replacement.
 */
class DecimalOperatorsH2Test extends AbstractSkyveTest {
	private static final Pattern FIX = Pattern.compile("Write `(.+)`\\.\\s*$");
	private static final BigDecimal VALUE = new BigDecimal("2.50");
	private static final BigDecimal TWO = new BigDecimal("2");

	/**
	 * Each operator with the right answer for {@code 2.50 op 2} (or {@code op 2.50}), or {@code null} when the decimal
	 * has no method for it.
	 */
	private static final Object[][] OPERATORS = {
		{"bean.decimal2 + 2", VALUE.add(TWO)},
		{"bean.decimal2 - 2", VALUE.subtract(TWO)},
		{"bean.decimal2 * 2", VALUE.multiply(TWO)},
		{"bean.decimal2 / 2", new BigDecimal("1.25")},
		{"bean.decimal2 div 2", new BigDecimal("1.25")},
		{"bean.decimal2 % 2", null},
		{"bean.decimal2 mod 2", null},
		{"- bean.decimal2", VALUE.negate()},
		{"bean.decimal2 == 2", Boolean.FALSE},
		{"bean.decimal2 eq 2", Boolean.FALSE},
		{"bean.decimal2 != 2", Boolean.TRUE},
		{"bean.decimal2 ne 2", Boolean.TRUE},
		{"bean.decimal2 < 2", Boolean.FALSE},
		{"bean.decimal2 lt 2", Boolean.FALSE},
		{"bean.decimal2 > 2", Boolean.TRUE},
		{"bean.decimal2 gt 2", Boolean.TRUE},
		{"bean.decimal2 <= 2", Boolean.FALSE},
		{"bean.decimal2 le 2", Boolean.FALSE},
		{"bean.decimal2 >= 2", Boolean.TRUE},
		{"bean.decimal2 ge 2", Boolean.TRUE}
	};

	/**
	 * In the data mode, against a real bean: each operator is refused, and its replacement, evaluated in the data
	 * mode, gives the right answer.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void dataModeRefusesEachOperatorForItsMethod() {
		AllAttributesPersistent bean = AllAttributesPersistent.newInstance();
		bean.setDecimal2(new Decimal2(VALUE));
		List<Executable> checks = new ArrayList<>();
		for (Object[] operator : OPERATORS) {
			String text = (String) operator[0];
			Object expected = operator[1];
			checks.add(() -> {
				String reason = assertThrows(RefusedExpressionException.class, () -> ExpressionEvaluator.evaluateData("{el:" + text + '}', bean), text).getReason();
				assertTrue(reason.contains("`decimal2` side"), reason);
				String fix = fix(reason);
				if (expected == null) {
					assertTrue(reason.contains("a decimal has no remainder method"), reason);
				}
				else {
					assertNotNull(fix, reason);
					assertRight(expected, ExpressionEvaluator.evaluateData("{el:" + fix + '}', bean), fix);
				}
			});
		}
		assertAll(checks);
	}

	/**
	 * In the task mode, typed against the real document and evaluated against the view's fields as the runner gives
	 * them (a {@code Decimal2}): each operator is refused both ways, and its replacement, evaluated in the task mode,
	 * gives the right answer.
	 */
	@Test
	void taskModeRefusesEachOperatorForItsMethod() {
		Map<String, Object> view = Map.of(AllAttributesPersistent.decimal2PropertyName, new Decimal2(VALUE));
		Map<String, Object> none = Map.of();
		List<Executable> checks = new ArrayList<>();
		for (Object[] operator : OPERATORS) {
			String text = (String) operator[0];
			Object expected = operator[1];
			String part = "{el:" + text + '}';
			checks.add(() -> {
				String typed = assertThrows(RefusedExpressionException.class, () -> TaskExpressionEvaluator.typeOf(part, Map.of(), c, aapd), text).getReason();
				String reason = assertThrows(RefusedExpressionException.class, () -> TaskExpressionEvaluator.evaluate(part, none, view), text).getReason();
				assertTrue(typed.contains("`decimal2` side") && reason.contains("`decimal2` side"), typed + " / " + reason);
				String fix = fix(reason);
				if (expected != null) {
					assertNotNull(fix, reason);
					assertRight(expected, TaskExpressionEvaluator.evaluate("{el:" + fix + '}', none, view), fix);
				}
			});
		}
		assertAll(checks);
	}

	/**
	 * Returns the whole corrected expression a refusal offers.
	 *
	 * @param reason the refusal's reason
	 * @return the corrected expression, or {@code null} when none is offered
	 */
	private static String fix(String reason) {
		Matcher matcher = FIX.matcher(reason);
		return matcher.find() ? matcher.group(1) : null;
	}

	/**
	 * Asserts a replacement's value is the right answer: a decimal by value, a boolean exactly.
	 *
	 * @param expected the right answer
	 * @param actual the value
	 * @param fix the replacement, for the message
	 */
	private static void assertRight(Object expected, Object actual, String fix) {
		if (expected instanceof BigDecimal decimal) {
			Decimal value = assertInstanceOf(Decimal.class, actual, fix);
			assertEquals(0, decimal.compareTo(value.bigDecimalValue()), fix + " gave " + value);
		}
		else {
			assertEquals(expected, actual, fix);
		}
	}
}
