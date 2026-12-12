package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.text.DecimalFormat;
import java.text.DecimalFormatSymbols;
import java.time.DateTimeException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.Month;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TreeMap;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

/**
 * The EL gate's functions on {@link ELFunctions}: {@code today}, {@code now}, {@code format}, the time functions and the
 * list functions, with their null handling and the types they take (seam rule 8).
 */
class ELFunctionsGateTest {
	private User user;

	@BeforeEach
	void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		user = mock(User.class);
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		DocumentImpl document = new DocumentImpl();
		document.setOwningModuleName("test");
		document.setName("Line");
		// the gate types count's condition against the line's attributes
		org.skyve.impl.metadata.model.document.field.Integer quantity = new org.skyve.impl.metadata.model.document.field.Integer();
		quantity.setName("quantity");
		document.putAttribute(quantity);
		when(customer.getModule("test")).thenReturn(module);
		when(module.getDocument(customer, "Line")).thenReturn(document);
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

	private static Bean line(Object amount, Object quantity) {
		Map<String, Object> values = new HashMap<>();
		values.put("amount", amount);
		values.put("quantity", quantity);
		return new DynamicBean("test", "Line", values);
	}

	private static Map<String, Object> row(Object amount) {
		Map<String, Object> result = new HashMap<>();
		result.put("amount", amount);
		return result;
	}

	/** {@code today()} and {@code now()} are a Skyve date and date-time of the clock. */
	@Test
	@SuppressWarnings("static-method")
	void todayAndNow() {
		assertAll(() -> assertEquals(LocalDate.now(), ELFunctions.today().toLocalDate()),
					() -> assertInstanceOf(DateTime.class, ELFunctions.now()));
	}

	/** {@code format} by pattern, in the user's locale; a null value gives the empty string. */
	@Test
	void format() {
		when(user.getLocale()).thenReturn(Locale.GERMANY);
		Double binary = Double.valueOf(1.5);
		LocalDate leapDay = LocalDate.of(2024, Month.FEBRUARY, 29);
		assertAll(() -> assertEquals("", ELFunctions.format(null, "yyyy")),
					() -> assertEquals("2024-02-29", ELFunctions.format(new DateOnly(LocalDate.of(2024, Month.FEBRUARY, 29)), "yyyy-MM-dd")),
					() -> assertEquals("Feb.", ELFunctions.format(LocalDate.of(2024, Month.FEBRUARY, 29), "MMM")),
					() -> assertEquals("13:45", ELFunctions.format(new TimeOnly(13, 45, 0), "HH:mm")),
					() -> assertEquals("29.02.2024 13:45", ELFunctions.format(new DateTime(LocalDateTime.of(2024, Month.FEBRUARY, 29, 13, 45)), "dd.MM.yyyy HH:mm")),
					() -> assertEquals("2024", ELFunctions.format(new Timestamp(LocalDateTime.of(2024, Month.FEBRUARY, 29, 13, 45)), "yyyy")),
					() -> assertEquals("13", ELFunctions.format(LocalTime.of(13, 0), "HH")),
					() -> assertEquals("1.234,57", ELFunctions.format(new Decimal5("1234.565"), "#,##0.00")),
					() -> assertEquals("0,13", ELFunctions.format(new BigDecimal("0.125"), "0.00")),
					() -> assertEquals("1.234", ELFunctions.format(Integer.valueOf(1234), "#,##0")),
					() -> assertEquals("12", ELFunctions.format(BigInteger.valueOf(12), "0")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.format("x", "0")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.format(binary, "0")),
					() -> assertThrows(DateTimeException.class, () -> ELFunctions.format(leapDay, "HH")));
	}

	/** With no user locale, the default locale. */
	@Test
	@SuppressWarnings("static-method")
	void formatDefaultLocale() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
		String expected = new DecimalFormat("#,##0.00", DecimalFormatSymbols.getInstance(Locale.getDefault())).format(new BigDecimal("1234.5"));
		assertEquals(expected, ELFunctions.format(new Decimal2("1234.50"), "#,##0.00"));
	}

	/** The time functions: whole units between two values of one temporal type. */
	@Test
	@SuppressWarnings("static-method")
	void between() {
		DateOnly first = new DateOnly(LocalDate.of(2024, Month.JANUARY, 31));
		DateOnly second = new DateOnly(LocalDate.of(2025, Month.MARCH, 1));
		DateTime morning = new DateTime(LocalDateTime.of(2024, Month.JANUARY, 1, 8, 0));
		DateTime evening = new DateTime(LocalDateTime.of(2024, Month.JANUARY, 2, 20, 30));
		TimeOnly one = new TimeOnly(1, 0, 0);
		TimeOnly two = new TimeOnly(2, 0, 0);
		assertAll(() -> assertEquals(395, ELFunctions.daysBetween(first, second)),
					() -> assertEquals(-395, ELFunctions.daysBetween(second, first)),
					() -> assertEquals(56, ELFunctions.weeksBetween(first, second)),
					() -> assertEquals(13, ELFunctions.monthsBetween(first, second)),
					() -> assertEquals(1, ELFunctions.yearsBetween(first, second)),
					() -> assertEquals(36, ELFunctions.hoursBetween(morning, evening)),
					() -> assertEquals(2190, ELFunctions.minutesBetween(morning, evening)),
					() -> assertEquals(1, ELFunctions.daysBetween(morning, evening)),
					() -> assertEquals(90, ELFunctions.minutesBetween(new TimeOnly(8, 0, 0), new TimeOnly(9, 30, 0))),
					() -> assertEquals(36, ELFunctions.hoursBetween(new Timestamp(LocalDateTime.of(2024, Month.JANUARY, 1, 8, 0)), new Timestamp(LocalDateTime.of(2024, Month.JANUARY, 2, 20, 0)))),
					() -> assertEquals(2, ELFunctions.daysBetween(LocalDate.of(2024, Month.JANUARY, 1), LocalDate.of(2024, Month.JANUARY, 3))),
					() -> assertEquals(3, ELFunctions.hoursBetween(LocalTime.of(1, 0), LocalTime.of(4, 0))),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.daysBetween(null, second)),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.daysBetween(first, null)),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.daysBetween(first, morning)),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.hoursBetween(first, second)),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.daysBetween(one, two)),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.daysBetween("a", "b")));
	}

	/** {@code size} of beans or rows; 0 for none. */
	@Test
	@SuppressWarnings("static-method")
	void size() {
		assertAll(() -> assertEquals(0, ELFunctions.size(null)),
					() -> assertEquals(2, ELFunctions.size(List.of(row("1"), row("2")))));
	}

	/** {@code sum}: decimals with {@code add} in the first value's type, whole numbers as a {@code Long}, nulls skipped. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void sum() {
		List<Bean> lines = Arrays.asList(line(new Decimal2("0.10"), Integer.valueOf(2)), null, line(null, Integer.valueOf(3)),
											line(new Decimal2("0.20"), null));
		List<Map<String, Object>> rows = List.of(row(new BigDecimal("1.5")), row(new BigDecimal("2.25")));
		List<Bean> overflowing = List.of(line(null, Long.valueOf(Long.MAX_VALUE)), line(null, Integer.valueOf(1)));
		List<Map<String, Object>> text = List.of(row("1"));
		List<Map<String, Object>> letters = List.of(row("x"));
		List<Map<String, Object>> mixed = List.of(row(Integer.valueOf(1)), row(new BigDecimal("1")));
		assertAll(() -> assertEquals(new Decimal2("0.30"), ELFunctions.sum(lines, "amount")),
					() -> assertEquals(Long.valueOf(5), ELFunctions.sum(lines.subList(0, 3), "quantity")),
					() -> assertThrows(ArithmeticException.class, () -> ELFunctions.sum(overflowing, "quantity")),
					() -> assertEquals(new BigDecimal("3.75"), ELFunctions.sum(rows, "amount")),
					() -> assertNull(ELFunctions.sum(null, "amount")),
					() -> assertNull(ELFunctions.sum(List.of(), "amount")),
					() -> assertNull(ELFunctions.sum(List.of(line(null, null)), "amount")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.sum(lines, " ")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.sum(text, "missing")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.sum(letters, "amount")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.sum(mixed, "amount")));
	}

	/** {@code min} and {@code max} in the attribute's own type, nulls skipped. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void minAndMax() {
		List<Bean> lines = Arrays.asList(line(new Decimal2("0.50"), Integer.valueOf(2)), line(null, null), line(new Decimal2("0.20"), Integer.valueOf(7)));
		List<Map<String, Object>> rows = List.of(row(LocalDate.of(2024, Month.JANUARY, 2)), row(LocalDate.of(2023, Month.MAY, 1)));
		List<Object> unordered = new ArrayList<>();
		unordered.add(row(new Object()));
		unordered.add(row(new Object()));
		assertAll(() -> assertEquals(new Decimal2("0.20"), ELFunctions.min(lines, "amount")),
					() -> assertEquals(new Decimal2("0.50"), ELFunctions.max(lines, "amount")),
					() -> assertEquals(Integer.valueOf(7), ELFunctions.max(lines, "quantity")),
					() -> assertEquals(LocalDate.of(2023, Month.MAY, 1), ELFunctions.min(rows, "amount")),
					() -> assertNull(ELFunctions.max(List.of(), "amount")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.min(unordered, "amount")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.max(lines, "")));
	}

	/** {@code count}: the condition in the data mode for beans and the task mode for rows. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void count() {
		List<Bean> lines = Arrays.asList(line(null, Integer.valueOf(2)), null, line(null, Integer.valueOf(7)), line(null, null));
		List<Map<String, Object>> rows = List.of(row(Long.valueOf(1)), row(Long.valueOf(5)));
		List<String> strings = List.of("x");
		assertAll(() -> assertEquals(1, ELFunctions.count(lines, "bean.quantity > 5")),
					() -> assertEquals(1, ELFunctions.count(rows, "bean.amount > 2")),
					() -> assertEquals(0, ELFunctions.count(null, "true")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.count(lines, " ")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.count(lines, "bean.quantity")),
					() -> assertThrows(IllegalArgumentException.class, () -> ELFunctions.count(strings, "true")));
	}
}
