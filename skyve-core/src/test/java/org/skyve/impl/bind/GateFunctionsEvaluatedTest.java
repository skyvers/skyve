package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.Month;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.function.Consumer;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.gate.GateFunctions;
import org.skyve.impl.metadata.model.document.CollectionImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Date;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Integer;
import org.skyve.impl.metadata.model.document.field.Time;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Every function the gate offers ({@link GateFunctions#names()}), evaluated through a real EL expression with a known
 * answer three ways: through the data evaluator (gated, on a bean of a document), through the task evaluator (gated,
 * on the view's fields as a map) and through full metadata EL (ungated). Each function's null or empty case is
 * evaluated too where it has one.
 */
class GateFunctionsEvaluatedTest {
	private static final DateOnly START = new DateOnly(LocalDate.of(2023, Month.JANUARY, 2));
	private static final DateOnly END = new DateOnly(LocalDate.of(2024, Month.MARCH, 5));
	private static final LocalDateTime AT = LocalDateTime.of(2024, Month.JANUARY, 2, 8, 30);
	private static final LocalDateTime UNTIL = LocalDateTime.of(2024, Month.JANUARY, 3, 10, 45);
	private static final String NOT_NULL = "takes two values, not null";

	/**
	 * A function's expression and the check of its value.
	 *
	 * @param function the function the expression calls
	 * @param text the expression, without its <code>{el:</code> and <code>}</code>
	 * @param check checks the value
	 */
	private record Case(@Nonnull String function, @Nonnull String text, @Nonnull Consumer<Object> check) {
	}

	/** The three ways an expression is evaluated, by name. */
	private final Map<String, Function<String, Object>> evaluators = new HashMap<>();

	@BeforeEach
	void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		DocumentImpl line = document("Line", field(new org.skyve.impl.metadata.model.document.field.Decimal2(), "amount"),
										field(new Integer(), "quantity"));
		CollectionImpl lines = new CollectionImpl();
		lines.setName("lines");
		lines.setDocumentName("Line");
		CollectionImpl nothing = new CollectionImpl();
		nothing.setName("nothing");
		nothing.setDocumentName("Line");
		DocumentImpl order = document("Order", field(new Date(), "start"), field(new Date(), "end"), field(new Date(), "none"),
										field(new org.skyve.impl.metadata.model.document.field.DateTime(), "at"),
										field(new org.skyve.impl.metadata.model.document.field.DateTime(), "until"),
										field(new org.skyve.impl.metadata.model.document.field.DateTime(), "never"),
										field(new Time(), "time"),
										field(new org.skyve.impl.metadata.model.document.field.Decimal2(), "amount"),
										field(new org.skyve.impl.metadata.model.document.field.Decimal5(), "rate"),
										field(new Integer(), "quantity"));
		order.putAttribute(lines);
		order.putAttribute(nothing);
		when(customer.getModule("test")).thenReturn(module);
		when(module.getDocument(customer, "Line")).thenReturn(line);
		when(module.getDocument(customer, "Order")).thenReturn(order);
		when(user.getCustomer()).thenReturn(customer);
		when(user.getLocale()).thenReturn(Locale.ENGLISH);
		when(persistence.getUser()).thenReturn(user);
		when(persistence.getStash()).thenReturn(new TreeMap<>());
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);

		Map<String, Object> values = scalars();
		values.put("lines", List.<Bean> of(line(new Decimal2("0.10"), 2), line(null, 7), line(new Decimal2("0.40"), 9)));
		values.put("nothing", new ArrayList<>());
		Bean bean = new DynamicBean("test", "Order", values);
		Map<String, Object> fields = scalars();
		fields.put("lines", List.of(row(new Decimal2("0.10"), 2), row(null, 7), row(new Decimal2("0.40"), 9)));
		fields.put("nothing", new ArrayList<>());
		evaluators.put("data", text -> ExpressionEvaluator.evaluateData("{el:" + text + "}", bean));
		evaluators.put("task", text -> TaskExpressionEvaluator.evaluate("{el:" + text + "}", Map.of(), fields));
		evaluators.put("full EL", text -> ExpressionEvaluator.evaluate("{el:" + text + "}", bean));
	}

	@AfterEach
	@SuppressWarnings("static-method") // JUnit calls instance methods
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	/**
	 * Every function the gate offers is in the cases, and each case gives its known answer through the data
	 * evaluator, the task evaluator and full EL.
	 */
	@Test
	void everyFunctionEvaluates() {
		List<Case> cases = cases();
		TreeSet<String> covered = new TreeSet<>();
		List<Executable> checks = new ArrayList<>();
		checks.add(() -> assertEquals(new TreeSet<>(GateFunctions.names()), covered));
		for (Case c : cases) {
			covered.add(c.function());
			for (Map.Entry<String, Function<String, Object>> evaluator : evaluators.entrySet()) {
				String text = c.text();
				String where = evaluator.getKey() + ": " + text;
				checks.add(() -> {
					Object value;
					try {
						value = evaluator.getValue().apply(text);
					}
					catch (RuntimeException e) {
						throw new AssertionError(where + " threw " + messages(e), e);
					}
					try {
						c.check().accept(value);
					}
					catch (AssertionError e) {
						throw new AssertionError(where + ": " + e.getMessage(), e);
					}
				});
			}
		}
		assertAll(checks);
	}

	/**
	 * The time functions throw for a null value, through each evaluator, saying so.
	 */
	@Test
	void timeFunctionsRefuseNull() {
		List<Executable> checks = new ArrayList<>();
		for (String function : List.of("daysBetween", "weeksBetween", "monthsBetween", "yearsBetween")) {
			addThrows(checks, function + "(bean.none, bean.end)");
		}
		for (String function : List.of("hoursBetween", "minutesBetween")) {
			addThrows(checks, function + "(bean.at, bean.never)");
		}
		assertAll(checks);
	}

	/**
	 * Adds the checks that a text throws for a null value through each evaluator.
	 *
	 * @param checks the checks to add to
	 * @param text the expression
	 */
	private void addThrows(@Nonnull List<Executable> checks, @Nonnull String text) {
		for (Map.Entry<String, Function<String, Object>> evaluator : evaluators.entrySet()) {
			String where = evaluator.getKey() + ": " + text;
			Function<String, Object> evaluate = evaluator.getValue();
			checks.add(() -> {
				String messages = messages(assertThrows(RuntimeException.class, () -> evaluate.apply(text), where));
				assertTrue(messages.contains(NOT_NULL), where + ": " + messages);
			});
		}
	}

	/**
	 * Returns the cases: at least one per function, with its null or empty case where it has one.
	 *
	 * @return the cases
	 */
	private static @Nonnull List<Case> cases() {
		List<Case> result = new ArrayList<>();
		result.add(new Case("today", "today()", value -> {
			LocalDate date = assertInstanceOf(DateOnly.class, value).toLocalDate();
			LocalDate now = LocalDate.now();
			// today() ran just before now() here, so it is today, or yesterday when midnight passed in between
			assertTrue(date.equals(now) || date.equals(now.minusDays(1)), date + " is not today");
		}));
		result.add(new Case("now", "now()", value -> {
			long millis = assertInstanceOf(DateTime.class, value).getTime();
			long now = System.currentTimeMillis();
			assertTrue((millis <= now) && (millis > now - 60_000L), value + " is not now");
		}));
		result.add(new Case("format", "format(bean.start, 'yyyy-MM-dd')", is("2023-01-02")));
		result.add(new Case("format", "format(bean.amount, '#,##0.00')", is("1,234.50")));
		result.add(new Case("format", "format(bean.none, 'yyyy')", is("")));
		result.add(new Case("daysBetween", "daysBetween(bean.start, bean.end)", is(Long.valueOf(428))));
		result.add(new Case("daysBetween", "daysBetween(bean.end, bean.start)", is(Long.valueOf(-428))));
		result.add(new Case("weeksBetween", "weeksBetween(bean.start, bean.end)", is(Long.valueOf(61))));
		result.add(new Case("monthsBetween", "monthsBetween(bean.start, bean.end)", is(Long.valueOf(14))));
		result.add(new Case("yearsBetween", "yearsBetween(bean.start, bean.end)", is(Long.valueOf(1))));
		result.add(new Case("hoursBetween", "hoursBetween(bean.at, bean.until)", is(Long.valueOf(26))));
		result.add(new Case("minutesBetween", "minutesBetween(bean.at, bean.until)", is(Long.valueOf(1575))));
		result.add(new Case("size", "size(bean.lines)", is(Long.valueOf(3))));
		result.add(new Case("size", "size(bean.nothing)", is(Long.valueOf(0))));
		result.add(new Case("sum", "sum(bean.lines, 'amount')", is(new Decimal2("0.50"))));
		result.add(new Case("sum", "sum(bean.lines, 'quantity')", is(Long.valueOf(18))));
		result.add(new Case("sum", "sum(bean.nothing, 'amount')", is(null)));
		result.add(new Case("min", "min(bean.lines, 'amount')", is(new Decimal2("0.10"))));
		result.add(new Case("min", "min(bean.nothing, 'amount')", is(null)));
		result.add(new Case("max", "max(bean.lines, 'amount')", is(new Decimal2("0.40"))));
		result.add(new Case("max", "max(bean.nothing, 'amount')", is(null)));
		result.add(new Case("count", "count(bean.lines, 'bean.quantity > 5')", is(Long.valueOf(2))));
		result.add(new Case("count", "count(bean.nothing, 'bean.quantity > 5')", is(Long.valueOf(0))));
		result.add(new Case("newDecimal2", "newDecimal2(bean.quantity)", is(new Decimal2("42"))));
		result.add(new Case("newDecimal5", "newDecimal5(bean.quantity)", is(new Decimal5("42"))));
		result.add(new Case("newDecimal10", "newDecimal10(bean.quantity)", is(new Decimal10("42"))));
		result.add(new Case("newDecimal2FromString", "newDecimal2FromString('2.5')", is(new Decimal2("2.50"))));
		result.add(new Case("newDecimal5FromString", "newDecimal5FromString('2.5')", is(new Decimal5("2.50000"))));
		result.add(new Case("newDecimal10FromString", "newDecimal10FromString('0.1234567891')", is(new Decimal10("0.1234567891"))));
		result.add(new Case("newDecimal2FromDecimal", "newDecimal2FromDecimal(bean.rate)", is(new Decimal2("1.24"))));
		result.add(new Case("newDecimal5FromDecimal", "newDecimal5FromDecimal(bean.amount)", is(new Decimal5("1234.50000"))));
		result.add(new Case("newDecimal10FromDecimal", "newDecimal10FromDecimal(bean.rate)", is(new Decimal10("1.2355600000"))));
		result.add(new Case("newDateOnlyFromLocalDate", "newDateOnlyFromLocalDate(bean.start.toLocalDate())", is(START)));
		result.add(new Case("newDateOnlyFromLocalDateTime", "newDateOnlyFromLocalDateTime(bean.at.toLocalDateTime())",
								is(new DateOnly(AT.toLocalDate()))));
		result.add(new Case("newDateTimeFromLocalDate", "newDateTimeFromLocalDate(bean.start.toLocalDate())",
								is(new DateTime(LocalDate.of(2023, Month.JANUARY, 2)))));
		result.add(new Case("newDateTimeFromLocalDateTime", "newDateTimeFromLocalDateTime(bean.at.toLocalDateTime())", is(new DateTime(AT))));
		result.add(new Case("newTimestampFromLocalDate", "newTimestampFromLocalDate(bean.start.toLocalDate())",
								is(new Timestamp(LocalDate.of(2023, Month.JANUARY, 2)))));
		result.add(new Case("newTimestampFromLocalDateTime", "newTimestampFromLocalDateTime(bean.at.toLocalDateTime())", is(new Timestamp(AT))));
		result.add(new Case("newTimeOnlyFromLocalTime", "newTimeOnlyFromLocalTime(bean.time.toLocalTime())", is(new TimeOnly(9, 15, 0))));
		result.add(new Case("newTimeOnlyFromLocalDateTime", "newTimeOnlyFromLocalDateTime(bean.at.toLocalDateTime())", is(new TimeOnly(8, 30, 0))));
		return result;
	}

	/**
	 * Checks a value is the expected one, of the expected class.
	 *
	 * @param expected the value, or {@code null}
	 * @return the check
	 */
	private static @Nonnull Consumer<Object> is(@Nullable Object expected) {
		return value -> {
			if (expected != null) {
				assertInstanceOf(expected.getClass(), value);
			}
			assertEquals(expected, value);
		};
	}

	/**
	 * Returns the messages of an exception and its causes, for what a failure says.
	 *
	 * @param e the exception
	 * @return the messages
	 */
	private static @Nonnull String messages(@Nonnull Throwable e) {
		StringBuilder result = new StringBuilder();
		for (Throwable t = e; t != null; t = t.getCause()) {
			result.append(t.getClass().getSimpleName()).append(": ").append(t.getMessage()).append(" / ");
		}
		return result.toString();
	}

	/**
	 * Returns the values the bean and the view's fields have besides their lists.
	 *
	 * @return a new modifiable map
	 */
	private static @Nonnull Map<String, Object> scalars() {
		Map<String, Object> result = new HashMap<>();
		result.put("start", START);
		result.put("end", END);
		result.put("none", null);
		result.put("never", null);
		result.put("at", new DateTime(AT));
		result.put("until", new DateTime(UNTIL));
		result.put("time", new TimeOnly(9, 15, 0));
		result.put("amount", new Decimal2("1234.50"));
		result.put("rate", new Decimal5("1.23556"));
		result.put("quantity", java.lang.Integer.valueOf(42));
		return result;
	}

	private static @Nonnull Bean line(@Nullable Decimal2 amount, int quantity) {
		return new DynamicBean("test", "Line", row(amount, quantity));
	}

	private static @Nonnull Map<String, Object> row(@Nullable Decimal2 amount, int quantity) {
		Map<String, Object> result = new HashMap<>();
		result.put("amount", amount);
		result.put("quantity", java.lang.Integer.valueOf(quantity));
		return result;
	}

	private static @Nonnull DocumentImpl document(@Nonnull String name, @Nonnull Field... fields) {
		DocumentImpl result = new DocumentImpl();
		result.setOwningModuleName("test");
		result.setName(name);
		for (Field field : fields) {
			result.putAttribute(field);
		}
		return result;
	}

	private static @Nonnull <T extends Field> T field(@Nonnull T field, @Nonnull String name) {
		field.setName(name);
		return field;
	}
}
