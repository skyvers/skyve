package org.skyve.sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.util.List;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;

import util.AbstractH2Test;

/**
 * Tests the edge cases of {@link DisplayText}, the conversion of a SAIL script's text to the agent tools' values and
 * back, on the Kitchen Sink's Converters Fixture (an attribute per converter): rounding, empty text, mistyped text, and
 * the day a date-only column's filter names. The converters scripts are its test vectors for every converter
 * (sail.engine.ConvertersEngineH2Test).
 */
class DisplayTextH2Test extends AbstractH2Test {
	/** The customer. */
	private Customer customer;
	/** The Converters Fixture document. */
	private Document fixture;

	@BeforeEach
	void fixture() {
		customer = CORE.getUser().getCustomer();
		fixture = customer.getModule("kitchensink").getDocument(customer, "ConvertersFixture");
	}

	/**
	 * Returns an attribute of the fixture.
	 *
	 * @param name the attribute's name
	 * @return the attribute
	 */
	private Attribute attribute(String name) {
		Attribute result = fixture.getAttribute(name);
		if (result == null) {
			throw new IllegalArgumentException("ConvertersFixture has no attribute " + name);
		}
		return result;
	}

	/**
	 * Converts typed text as a field's data entry, to the JSON value's text.
	 *
	 * @param name the attribute
	 * @param text the text typed
	 * @return the value's text, or {@code null} for no value
	 */
	private String entered(String name, String text) {
		Object result = DisplayText.toJson(customer, attribute(name), name, text);
		return (result == null) ? null : result.toString();
	}

	/**
	 * Converts typed text as a list column's filter, to the JSON value's text.
	 *
	 * @param name the attribute
	 * @param text the text typed
	 * @return the value's text, or {@code null} for no value
	 */
	private String filtered(String name, String text) {
		Object result = DisplayText.toFilterJson(customer, attribute(name), name, text);
		return (result == null) ? null : result.toString();
	}

	/**
	 * Shows a JSON value as the field shows it.
	 *
	 * @param name the attribute
	 * @param json the JSON value
	 * @return the display text
	 */
	private String shown(String name, Object json) {
		return DisplayText.toDisplay(customer, attribute(name), name, json);
	}

	/**
	 * A number typed with more places than its field shows is stored as shown, as a browser saves what a field shows;
	 * a filter compares the number as typed.
	 */
	@Test
	void dataEntryIsStoredAsShownAndAFilterAsTyped() {
		assertAll(() -> assertEquals("3.00", entered("decimal2Integer", "2.5")),
					() -> assertEquals("2.50", filtered("decimal2Integer", "2.5")),
					() -> assertEquals("2.35000", entered("decimal5TwoDecimalPlaces", "2.345")),
					() -> assertEquals("2.34500", filtered("decimal5TwoDecimalPlaces", "2.345")),
					() -> assertEquals("1234.50", entered("decimal2DollarsAndCents", "1,234.5")),
					() -> assertEquals("7.50", entered("decimal2DollarsAndCentsAbsolute", "-7.50")),
					() -> assertEquals("-7.50", filtered("decimal2DollarsAndCentsAbsolute", "-7.50")),
					() -> assertEquals("2.25000", entered("decimal5TimeDuration", "1:75")));
	}

	/**
	 * Each value shows as its converter writes it, rounded half up, and reads back to the same value.
	 */
	@Test
	void aValueShowsAsItsConverterWritesIt() {
		assertAll(() -> assertEquals("3", shown("decimal2Integer", new BigDecimal("2.50"))),
					() -> assertEquals("1.01", shown("decimal5DollarsAndCents", new BigDecimal("1.00500"))),
					() -> assertEquals("7.50", shown("decimal2DollarsAndCentsAbsolute", new BigDecimal("-7.50"))),
					() -> assertEquals("0:29", shown("decimal5TimeDuration", new BigDecimal("0.49166"))),
					() -> assertEquals("05/06/2026", shown("ddMmYyyy", "2026-06-05")),
					() -> assertEquals("06/05/2026", shown("mmDdYyyy", "2026-06-05")),
					() -> assertEquals("05-Jun-2026 02:47 PM", shown("ddMmmYyyyHhMi", "2026-06-05T14:47:00")),
					() -> assertEquals("05/06/2026", shown("ddMmYyyy", entered("ddMmYyyy", "05/06/2026"))),
					() -> assertEquals("2026-06-05", entered("ddMmYyyy", "05/06/2026")),
					() -> assertEquals("2026-05-06", entered("mmDdYyyy", "05/06/2026")),
					() -> assertEquals("", shown("ddMmYyyy", null)));
	}

	/**
	 * Empty text clears a field, and filters by no value.
	 */
	@Test
	void emptyTextIsNoValue() {
		assertAll(() -> assertNull(entered("decimal2Integer", "")),
					() -> assertNull(entered("decimal2Integer", null)),
					() -> assertNull(filtered("ddMmYyyy", "")));
	}

	/**
	 * Text that is not a value of the attribute's type is refused, saying why.
	 */
	@Test
	void mistypedTextIsRefused() {
		IllegalArgumentException number = assertThrows(IllegalArgumentException.class, () -> entered("decimal2Integer", "abc"));
		IllegalArgumentException date = assertThrows(IllegalArgumentException.class, () -> filtered("ddMmYyyy", "5 June"));
		IllegalArgumentException duration = assertThrows(IllegalArgumentException.class, () -> entered("decimal5TimeDuration", "1.5"));
		assertAll(() -> assertTrue(number.getMessage().startsWith("'abc' is not a decimal2 for [decimal2Integer]: "), number.getMessage()),
					() -> assertTrue(date.getMessage().startsWith("'5 June' is not a date for [ddMmYyyy]: "), date.getMessage()),
					() -> assertTrue(duration.getMessage().startsWith("'1.5' is not a decimal5 for [decimal5TimeDuration]: "), duration.getMessage()));
	}

	/**
	 * A date time or timestamp is filtered by the day when its converter shows no hours, and the day runs from its
	 * start to the next day's start.
	 */
	@Test
	void aColumnShownAsADateIsFilteredByTheDay() {
		assertAll(() -> assertTrue(DisplayText.showsOnlyTheDay(customer, attribute("ddMmYyyyDateTime"))),
					() -> assertTrue(DisplayText.showsOnlyTheDay(customer, attribute("ddMmYyyyTimestamp"))),
					() -> assertFalse(DisplayText.showsOnlyTheDay(customer, attribute("ddMmYyyyHhMi"))),
					() -> assertFalse(DisplayText.showsOnlyTheDay(customer, attribute("ddMmYyyyHh24MiSs"))),
					() -> assertFalse(DisplayText.showsOnlyTheDay(customer, attribute("ddMmYyyy"))),
					() -> assertEquals(List.of("2021-06-15T00:00:00", "2021-06-16T00:00:00"), DisplayText.day("2021-06-15T12:30:00")),
					() -> assertEquals(List.of("2021-12-31T00:00:00", "2022-01-01T00:00:00"), DisplayText.day("2021-12-31T00:00:00")));
	}

	/**
	 * A filter's text names an option by its label, else by its code; any other text is refused with the options.
	 */
	@Test
	@SuppressWarnings("static-method") // a JUnit test method cannot be static
	void aFilterNamesAnOptionByItsLabelElseItsCode() {
		List<DomainValue> options = List.of(new DomainValue("one", "One"), new DomainValue("two", "one"), new DomainValue("three", "Three"));
		List<DomainValue> twice = List.of(new DomainValue("a", "Same"), new DomainValue("b", "Same"));
		IllegalArgumentException none = assertThrows(IllegalArgumentException.class, () -> DisplayText.optionCode(options, "c", "Four"));
		IllegalArgumentException ambiguous = assertThrows(IllegalArgumentException.class, () -> DisplayText.optionCode(twice, "c", "Same"));
		assertAll(() -> assertEquals("one", DisplayText.optionCode(options, "c", "One")),
					() -> assertEquals("two", DisplayText.optionCode(options, "c", "one"), "a label before a code"),
					() -> assertEquals("three", DisplayText.optionCode(options, "c", "three")),
					() -> assertEquals("'Four' names no option of column [c]; its options are [one=One, two=one, three=Three]", none.getMessage()),
					() -> assertEquals("'Same' names more than one option of column [c]; its options are [a=Same, b=Same]", ambiguous.getMessage()));
	}
}
