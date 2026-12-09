package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.Communication.ActionType;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.util.Binder.TargetMetaData;

/**
 * Tests the value checks of {@link ConversationEngine} on widgets and domain values built in code: a spinner's or
 * slider's range, how domain codes match a value, a dynamic domain with no owning bean, and growls as text; and the
 * label fallback of {@code bizOrdinal} and the lookup search's columns and fields.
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
	 * A field with no label or help of its own is described by its bound attribute; one bound to {@code bizOrdinal},
	 * which names no attribute, by the implicit ordinal attribute, as the renderers describe it; any other implicit
	 * binding by none.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aFieldIsDescribedByItsAttributeOrTheImplicitOrdinal() {
		Attribute attribute = mock(Attribute.class);
		Attribute ordinal = DocumentImpl.getBizOrdinalAttribute();
		assertAll(() -> assertSame(attribute, ConversationEngine.described(attribute, BINDING)),
					() -> assertSame(attribute, ConversationEngine.described(attribute, Bean.ORDINAL_NAME)),
					() -> assertSame(ordinal, ConversationEngine.described(null, Bean.ORDINAL_NAME)),
					() -> assertSame(ordinal, ConversationEngine.described(null, "child." + Bean.ORDINAL_NAME)),
					() -> assertNull(ConversationEngine.described(null, Bean.BIZ_KEY)));
	}

	/**
	 * A lookup's search looks in a drop-down column as PrimeFaces' does: as the drop-down column says; when it says
	 * nothing, in a filterable list column bound to text, memo, markup or colour with no domain, or to a variant domain,
	 * and in no other.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aLookupSearchesTheDropDownColumnsPrimeFacesSearches() {
		Attribute text = attribute(AttributeType.text, null);
		AgentQuery.Column filterableText = column(text, true);
		AgentQuery.Column unfilterableText = column(text, false);
		assertAll(() -> assertTrue(ConversationEngine.searched(unfilterableText, Boolean.TRUE), "the drop-down says so"),
					() -> assertFalse(ConversationEngine.searched(filterableText, Boolean.FALSE), "the drop-down says not"),
					() -> assertTrue(ConversationEngine.searched(filterableText, null)),
					() -> assertFalse(ConversationEngine.searched(unfilterableText, null)),
					() -> assertFalse(ConversationEngine.searched(column(null, true), null), "an implicit or expression column"),
					() -> assertTrue(ConversationEngine.searched(column(attribute(AttributeType.memo, null), true), null)),
					() -> assertTrue(ConversationEngine.searched(column(attribute(AttributeType.markup, null), true), null)),
					() -> assertTrue(ConversationEngine.searched(column(attribute(AttributeType.colour, null), true), null)),
					() -> assertTrue(ConversationEngine.searched(column(attribute(AttributeType.integer, DomainType.variant), true), null)),
					() -> assertFalse(ConversationEngine.searched(column(attribute(AttributeType.text, DomainType.constant), true), null)),
					() -> assertFalse(ConversationEngine.searched(column(attribute(AttributeType.enumeration, null), true), null)),
					() -> assertFalse(ConversationEngine.searched(column(attribute(AttributeType.integer, null), true), null)));
	}

	/**
	 * A searched field that is not of a variant domain, or an expression column with no binding, contains the text.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aSearchedFieldContainsTheText() {
		Filter expression = mock(Filter.class);
		Filter bound = mock(Filter.class);
		Filter implicit = mock(Filter.class);
		Document document = mock(Document.class);
		ConversationEngine.addSearchField(expression, null, "total", "12");
		ConversationEngine.addSearchField(bound, new TargetMetaData(document, attribute(AttributeType.text, null), String.class), BINDING, "ab");
		ConversationEngine.addSearchField(implicit, new TargetMetaData(document, null, String.class), Bean.DOCUMENT_ID, "cd");
		assertAll(() -> verify(expression).addContains("total", "12"),
					() -> verify(bound).addContains(BINDING, "ab"),
					() -> verify(implicit).addContains(Bean.DOCUMENT_ID, "cd"));
	}

	/**
	 * A searched column of a variant domain is searched as PrimeFaces' lookup searches it: by the codes whose
	 * descriptions contain the text, whatever its case.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aVariantDomainIsSearchedByItsDescriptions() throws Exception {
		CustomerImpl customer = mock(CustomerImpl.class);
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		// the variant domain's values are those of the thread's user's customer
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		when(persistence.getUser()).thenReturn(user);
		Attribute attribute = attribute(AttributeType.text, DomainType.variant);
		doReturn(String.class).when(attribute).getImplementingType();
		DocumentImpl document = mock(DocumentImpl.class);
		when(document.getDomainValues(customer, DomainType.variant, attribute, null, true))
			.thenReturn(List.of(new DomainValue("t", "Travel"), new DomainValue("o", "Office"), new DomainValue("x", "Taxi")));
		TargetMetaData target = new TargetMetaData(document, attribute, String.class);
		Filter filter = mock(Filter.class);
		// final, so the mock binds itself as the real method does
		persistence.setForThread();
		try {
			ConversationEngine.addSearchField(filter, target, "kind", "TRA");
		}
		finally {
			clearThreadPersistence();
		}
		verify(filter).addIn("kind", new Object[] {"t"});
	}

	/**
	 * A combo's or radio group's options are its domain values, codes and descriptions as plain text, at most
	 * {@value ConversationEngine#MAX_OPTIONS}, beyond which the field says its options are truncated.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void optionsAreTheDomainValuesUpToTheMaximum() {
		List<DomainValue> many = new ArrayList<>();
		for (int i = 0; i <= ConversationEngine.MAX_OPTIONS; i++) {
			many.add(new DomainValue("c" + i, "Value " + i));
		}
		Map<String, Object> truncated = new LinkedHashMap<>();
		Map<String, Object> few = new LinkedHashMap<>();
		ConversationEngine.putDomainValues(truncated, many);
		ConversationEngine.putDomainValues(few, List.of(new DomainValue("t", "Tom &amp; Jerry")));
		assertAll(() -> assertEquals(ConversationEngine.MAX_OPTIONS, ((List<?>) truncated.get("options")).size()),
					() -> assertEquals(Boolean.TRUE, truncated.get("optionsTruncated")),
					() -> assertEquals(List.of(Map.of(AgentTools.CODE_KEY, "t", AgentTools.DESCRIPTION_KEY, "Tom & Jerry")), few.get("options")),
					() -> assertFalse(few.containsKey("optionsTruncated")),
					() -> assertEquals(List.of(), optionsOf(List.of()), "a dynamic domain with no owning bean offers none"));
	}

	/**
	 * A lookup's list must have a driving document and a filter for an agent to page and search it, else the lookup is
	 * unsupported.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aLookupListThatCannotBeFilteredIsUnsupported() {
		Document document = mock(Document.class);
		Filter filter = mock(Filter.class);
		ListModel<Bean> filterable = mock(ListModel.class);
		when(filterable.getDrivingDocument()).thenReturn(document);
		when(filterable.getFilter()).thenReturn(filter);
		ListModel<Bean> undriven = mock(ListModel.class);
		when(undriven.getFilter()).thenReturn(filter);
		ListModel<Bean> unfiltered = mock(ListModel.class);
		when(unfiltered.getDrivingDocument()).thenReturn(document);
		AgentRefusal noDocument = assertThrows(AgentRefusal.class, () -> ConversationEngine.filterable(undriven, BINDING));
		AgentRefusal noFilter = assertThrows(AgentRefusal.class, () -> ConversationEngine.filterable(unfiltered, BINDING));
		assertAll(() -> assertEquals(new ConversationEngine.LookupList(filterable, document, filter), ConversationEngine.filterable(filterable, BINDING)),
					() -> assertEquals(AgentRefusal.UNSUPPORTED, noDocument.getCode()),
					() -> assertEquals(AgentRefusal.UNSUPPORTED, noFilter.getCode()));
	}

	/**
	 * A lookup searched by its description, when an agent may not see the description, is refused as if the
	 * description were not on the view, and its list is left unsearched, so a search cannot tell what a secret holds.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aDescriptionAnAgentMayNotSeeIsNotSearched() {
		CustomerImpl customer = mock(CustomerImpl.class);
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		AgentWebContext context = new AgentWebContext(UUID.randomUUID().toString(), "token:x");
		ConversationEngine engine = new ConversationEngine(user, context, mock(AbstractPersistence.class), Set.of());
		ListModel<Bean> model = mock(ListModel.class);
		Filter filter = mock(Filter.class);
		ConversationEngine.LookupList list = new ConversationEngine.LookupList(model, mock(Document.class), filter);
		LookupDescription lookup = new LookupDescription();
		List<AgentQuery.Column> columns = List.of();
		AgentRefusal refusal = assertThrows(AgentRefusal.class,
												() -> engine.addSearch(list, lookup, columns, "secret", false, "a"));
		assertAll(() -> assertEquals(Refusal.NOT_ON_VIEW.getCode(), refusal.getCode()),
					() -> assertEquals("secret is not on the view", refusal.getMessage()),
					() -> verifyNoInteractions(model, filter));
	}

	/**
	 * A view whose Delete has a confirmation text of its own asks that, as plain text, rather than Skyve's default.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aDeleteWithItsOwnConfirmationTextAsksThat() {
		Action save = mock(Action.class);
		when(save.getImplicitName()).thenReturn(ImplicitActionName.Save);
		Action delete = mock(Action.class);
		when(delete.getImplicitName()).thenReturn(ImplicitActionName.Delete);
		when(delete.getLocalisedConfirmationText()).thenReturn("Really delete <b>this</b> claim?");
		View view = mock(View.class);
		when(view.getActions()).thenReturn(List.of(save, delete));
		assertEquals("Really delete this claim?", ConversationEngine.deleteConfirmation(mock(Document.class), view));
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
	 * A dynamic domain whose owning bean is not set offers nothing (no domain values, so a set of it is refused
	 * {@code notOffered}), without asking the bizlet; any other domain, or a dynamic one with an owner, is obtained
	 * from the owning document.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aDynamicDomainWithNoOwnerOffersNothing() {
		CustomerImpl customer = mock(CustomerImpl.class);
		DocumentImpl unasked = mock(DocumentImpl.class);
		Attribute dynamic = attribute(DomainType.dynamic);
		List<DomainValue> none = ConversationEngine.domainValues(customer, unasked, dynamic, null);

		Attribute constant = attribute(DomainType.constant);
		Bean owner = mock(Bean.class);
		DocumentImpl document = mock(DocumentImpl.class);
		List<DomainValue> constantValues = List.of(new DomainValue("c"));
		List<DomainValue> dynamicValues = List.of(new DomainValue("d"));
		when(document.getDomainValues(customer, DomainType.constant, constant, null, true)).thenReturn(constantValues);
		when(document.getDomainValues(customer, DomainType.dynamic, dynamic, owner, true)).thenReturn(dynamicValues);
		assertAll(() -> assertNull(none),
					() -> verifyNoInteractions(unasked),
					() -> assertSame(constantValues, ConversationEngine.domainValues(customer, document, constant, null)),
					() -> assertSame(dynamicValues, ConversationEngine.domainValues(customer, document, dynamic, owner)));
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
		AgentRefusal refusal = assertThrows(AgentRefusal.class, check, name);
		assertEquals(AgentRefusal.OUT_OF_RANGE, refusal.getCode(), name);
	}

	private static void assertInRange(InputWidget widget, Object value) {
		assertDoesNotThrow(() -> ConversationEngine.refuseOutOfRange(widget, BINDING, value), value.toString());
	}

	/** Mocks an attribute of a type and domain. */
	private static Attribute attribute(AttributeType type, DomainType domain) {
		Attribute result = mock(Attribute.class);
		when(result.getAttributeType()).thenReturn(type);
		when(result.getDomainType()).thenReturn(domain);
		return result;
	}

	/** Makes a list column bound to an attribute, or to none, filterable or not in its list. */
	private static AgentQuery.Column column(Attribute attribute, boolean filterable) {
		MetaDataQueryProjectedColumn column = mock(MetaDataQueryProjectedColumn.class);
		when(Boolean.valueOf(column.isFilterable())).thenReturn(Boolean.valueOf(filterable));
		return new AgentQuery.Column(BINDING, column, BINDING, attribute, false, filterable);
	}

	/** Returns the options a field is given for domain values. */
	private static Object optionsOf(List<DomainValue> domainValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		ConversationEngine.putDomainValues(result, domainValues);
		return result.get(AgentTools.OPTIONS_KEY);
	}

	/** Unbinds the thread's persistence, which has no public way to be unbound but committing it. */
	@SuppressWarnings("unchecked")
	private static void clearThreadPersistence() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		((ThreadLocal<AbstractPersistence>) field.get(null)).remove();
	}
}
