package org.skyve.impl.web.service.conversation;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.Communication.ActionType;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.DomainType;

/**
 * Tests the value checks of {@link ConversationEngine} on widgets and domain values built in code: a spinner's or
 * slider's range, how domain codes match a value, a dynamic domain with no owning bean, and growls as text.
 */
class ConversationEngineTest {
	private static final String BINDING = "b";

	/**
	 * A spinner or slider takes a whole or decimal number from its minimum to its maximum, inclusive; a missing bound
	 * leaves that side open, and other widgets take any number.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aSpinnerOrSliderTakesOnlyNumbersInItsRange() {
		Spinner spinner = spinner(Double.valueOf(1), Double.valueOf(10));
		Slider slider = slider(Double.valueOf(0.5), Double.valueOf(2.5));
		Spinner minimumOnly = spinner(Double.valueOf(0), null);
		Slider maximumOnly = slider(null, Double.valueOf(100));
		Spinner unbounded = spinner(null, null);
		assertAll(() -> assertOutOfRange(spinner, Long.valueOf(0)),
					() -> assertOutOfRange(spinner, Integer.valueOf(11)),
					() -> assertInRange(spinner, Long.valueOf(1)),
					() -> assertInRange(spinner, Integer.valueOf(10)),
					() -> assertOutOfRange(slider, new Decimal2("0.49")),
					() -> assertOutOfRange(slider, new Decimal2("2.51")),
					() -> assertInRange(slider, new Decimal2("0.50")),
					() -> assertInRange(slider, new Decimal5("2.5")),
					() -> assertOutOfRange(minimumOnly, Long.valueOf(-1)),
					() -> assertInRange(minimumOnly, Long.valueOf(Long.MAX_VALUE)),
					() -> assertOutOfRange(maximumOnly, Long.valueOf(101)),
					() -> assertInRange(maximumOnly, Long.valueOf(Long.MIN_VALUE)),
					() -> assertInRange(unbounded, Long.valueOf(Long.MIN_VALUE)),
					() -> assertInRange(unbounded, Long.valueOf(Long.MAX_VALUE)),
					() -> assertInRange(new TextField(), Long.valueOf(-1)));
	}

	/**
	 * A decimal matches a domain code that is the same number at any scale, and nothing that is not a number; other
	 * values match a code equal to their text, or an enumeration's code.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void domainCodesMatchADecimalByNumberAndOtherValuesByText() {
		List<DomainValue> decimals = List.of(new DomainValue("not a number"), new DomainValue("1.5"), new DomainValue("2"));
		ActionType action = ActionType.values()[0];
		List<DomainValue> codes = List.of(new DomainValue("1.5"), new DomainValue(action.toCode()));
		assertAll(() -> assertTrue(ConversationEngine.offers(decimals, new Decimal2("1.50")), "trailing zero"),
					() -> assertTrue(ConversationEngine.offers(decimals, new Decimal5("2.00000")), "whole number"),
					() -> assertFalse(ConversationEngine.offers(decimals, new Decimal2("1.51")), "a different number"),
					() -> assertFalse(ConversationEngine.offers(List.of(new DomainValue("not a number")), new Decimal2("1.50")), "no number"),
					() -> assertTrue(ConversationEngine.offers(codes, "1.5"), "the same text"),
					() -> assertFalse(ConversationEngine.offers(codes, "1.50"), "text is not a number"),
					() -> assertTrue(ConversationEngine.offers(codes, action), "an enumeration's code"));
	}

	/**
	 * A dynamic domain whose owning bean is not set offers nothing, without asking the bizlet; any other domain, or a
	 * dynamic one with an owner, is obtained from the owning document.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aDynamicDomainWithNoOwnerOffersNothing() {
		CustomerImpl customer = mock(CustomerImpl.class);
		DocumentImpl unasked = mock(DocumentImpl.class);
		Attribute dynamic = attribute(DomainType.dynamic);
		ConversationRefusal refusal = assertThrows(ConversationRefusal.class,
													() -> ConversationEngine.domainValues(customer, unasked, dynamic, null, BINDING));

		Attribute constant = attribute(DomainType.constant);
		Bean owner = mock(Bean.class);
		DocumentImpl document = mock(DocumentImpl.class);
		List<DomainValue> constantValues = List.of(new DomainValue("c"));
		List<DomainValue> dynamicValues = List.of(new DomainValue("d"));
		when(document.getDomainValues(customer, DomainType.constant, constant, null, true)).thenReturn(constantValues);
		when(document.getDomainValues(customer, DomainType.dynamic, dynamic, owner, true)).thenReturn(dynamicValues);
		assertAll(() -> assertEquals(ConversationEngine.NOT_OFFERED, refusal.getCode()),
					() -> verifyNoInteractions(unasked),
					() -> assertSame(constantValues, ConversationEngine.domainValues(customer, document, constant, null, BINDING)),
					() -> assertSame(dynamicValues, ConversationEngine.domainValues(customer, document, dynamic, owner, BINDING)));
	}

	/**
	 * Growls and messages, which the web context holds as markup, are observed as their plain text, with their
	 * severity.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void growlsAndMessagesAreObservedAsPlainText() {
		List<Map<String, String>> result = new ArrayList<>();
		ConversationEngine.addTexts(result, List.of(Map.of("severity", "info", "summary", "Tom &amp; Jerry<br/><b>said</b> a &lt; b")));
		ConversationEngine.addTexts(result, null);
		ConversationEngine.addTexts(result, List.of(Map.of("severity", "warning")));
		assertEquals(List.of(Map.of("severity", "info", "summary", "Tom & Jerry\nsaid a < b"), Map.of("severity", "warning")), result);
	}

	private static Spinner spinner(Double min, Double max) {
		Spinner result = new Spinner();
		result.setMin(min);
		result.setMax(max);
		return result;
	}

	private static Slider slider(Double min, Double max) {
		Slider result = new Slider();
		result.setMin(min);
		result.setMax(max);
		return result;
	}

	private static Attribute attribute(DomainType domainType) {
		Attribute result = mock(Attribute.class);
		when(result.getDomainType()).thenReturn(domainType);
		return result;
	}

	private static void assertOutOfRange(InputWidget widget, Object value) {
		String name = value.toString();
		Executable check = () -> ConversationEngine.refuseOutOfRange(widget, BINDING, value);
		ConversationRefusal refusal = assertThrows(ConversationRefusal.class, check, name);
		assertEquals(ConversationEngine.OUT_OF_RANGE, refusal.getCode(), name);
	}

	private static void assertInRange(InputWidget widget, Object value) {
		assertDoesNotThrow(() -> ConversationEngine.refuseOutOfRange(widget, BINDING, value), value.toString());
	}
}
