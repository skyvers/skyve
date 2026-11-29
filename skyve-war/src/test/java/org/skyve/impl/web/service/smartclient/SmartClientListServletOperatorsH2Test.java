package org.skyve.impl.web.service.smartclient;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.skyve.impl.web.service.smartclient.ListServletCriteria.criterion;
import static org.skyve.impl.web.service.smartclient.ListServletCriteria.group;
import static org.skyve.impl.web.service.smartclient.ListServletCriteria.range;

import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.snapshot.CompoundFilterOperator;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.persistence.Persistence;

import modules.kitchensink.domain.ListAttributes;
import util.AbstractH2Test;

/**
 * SmartClient's range, blank and variant domain operators in a list grid's advanced criteria, as SmartClient documents
 * them (OperatorId): {@code between} and {@code iBetween} are greaterThan and lessThan (exclusive at both ends),
 * {@code betweenInclusive} and {@code iBetweenInclusive} greaterOrEqual and lessOrEqual; under Match None each is
 * negated (outside the range), {@code notBlank} becomes blank, and a variant domain's description filter is negated
 * and combined with its siblings like any other criterion, under and, or and not, and at depth.
 */
class SmartClientListServletOperatorsH2Test extends AbstractH2Test {
	private static final String TEXT = ListAttributes.textPropertyName;
	private static final String NUMBER = ListAttributes.normalIntegerPropertyName;
	private static final String MEMO = ListAttributes.memoPropertyName;
	private static final String VARIANT = ListAttributes.variantDomainPropertyName;

	private Module module;
	private Document document;

	/**
	 * Three list attributes: "OP a" (1, no memo, variant one), "OP b" (5, memo "x", variant two) and "OP c" (10, memo
	 * "y", variant three).
	 */
	@BeforeEach
	void makeRows() {
		Customer customer = CORE.getCustomer();
		module = customer.getModule(ListAttributes.MODULE_NAME);
		document = module.getDocument(customer, ListAttributes.DOCUMENT_NAME);
		Persistence persistence = CORE.getPersistence();
		persistence.save(row("OP a", Integer.valueOf(1), null, "one"));
		persistence.save(row("OP b", Integer.valueOf(5), "x", "two"));
		persistence.save(row("OP c", Integer.valueOf(10), "y", "three"));
		persistence.flush();
	}

	@Test
	void betweenIsExclusive() throws Exception {
		assertEquals(Set.of("OP b"), fetch(CompoundFilterOperator.and, List.of(range(NUMBER, "between", "1", "10"))));
	}

	@Test
	void iBetweenIsExclusive() throws Exception {
		assertEquals(Set.of("OP b"), fetch(CompoundFilterOperator.and, List.of(range(NUMBER, "iBetween", "1", "10"))));
	}

	@Test
	void betweenInclusiveIsInclusive() throws Exception {
		assertEquals(Set.of("OP a", "OP b", "OP c"), fetch(CompoundFilterOperator.and, List.of(range(NUMBER, "betweenInclusive", "1", "10"))));
	}

	@Test
	void betweenWithOneEndIsOpen() throws Exception {
		assertEquals(Set.of("OP c"), fetch(CompoundFilterOperator.and, List.of(range(NUMBER, "between", "1", null), range(NUMBER, "iBetween", "5", null))));
	}

	@Test
	void notBetweenInclusiveIsOutsideTheRange() throws Exception {
		assertEquals(Set.of("OP c"), fetch(CompoundFilterOperator.not, List.of(range(NUMBER, "betweenInclusive", "1", "5"))));
	}

	@Test
	void notIBetweenInclusiveIsOutsideTheRange() throws Exception {
		assertEquals(Set.of("OP a"), fetch(CompoundFilterOperator.not, List.of(range(NUMBER, "iBetweenInclusive", "5", "10"))));
	}

	@Test
	void notBetweenIncludesItsEnds() throws Exception {
		assertEquals(Set.of("OP a", "OP c"), fetch(CompoundFilterOperator.not, List.of(range(NUMBER, "between", "1", "10"))));
	}

	@Test
	void notIBetweenIncludesItsEnds() throws Exception {
		assertEquals(Set.of("OP a", "OP c"), fetch(CompoundFilterOperator.not, List.of(range(NUMBER, "iBetween", "1", "10"))));
	}

	@Test
	void notBetweenInclusiveWithOneEnd() throws Exception {
		assertEquals(Set.of("OP a"), fetch(CompoundFilterOperator.not, List.of(range(NUMBER, "betweenInclusive", "5", null))));
		assertEquals(Set.of("OP c"), fetch(CompoundFilterOperator.not, List.of(range(NUMBER, "betweenInclusive", null, "5"))));
	}

	@Test
	void notNotBlankIsBlank() throws Exception {
		assertEquals(Set.of("OP a"), fetch(CompoundFilterOperator.not, List.of(criterion(MEMO, "notBlank", null))));
	}

	@Test
	void notIsBlankIsNotBlank() throws Exception {
		assertEquals(Set.of("OP b", "OP c"), fetch(CompoundFilterOperator.not, List.of(criterion(MEMO, "isBlank", null))));
	}

	@Test
	void aVariantDomainFilterIsNegatedUnderNot() throws Exception {
		assertEquals(Set.of("OP a", "OP c"), fetch(CompoundFilterOperator.not, List.of(criterion(VARIANT, "iContains", "Two"))));
	}

	@Test
	void aVariantDomainFilterIsOredUnderOr() throws Exception {
		assertEquals(Set.of("OP a", "OP c"),
						fetch(CompoundFilterOperator.or, List.of(criterion(TEXT, "iContains", "OP a"), criterion(VARIANT, "iContains", "Three"))));
	}

	@Test
	void aVariantDomainFilterIsAndedUnderAnd() throws Exception {
		assertEquals(Set.of("OP b"),
						fetch(CompoundFilterOperator.and, List.of(criterion(TEXT, "iContains", "OP"), criterion(VARIANT, "iContains", "Two"))));
	}

	/** A variant's iNotContains that no description matches is every row (not in an empty set). */
	@Test
	void aVariantDomainNotContainsWithNoMatchIsEveryRow() throws Exception {
		assertEquals(Set.of("OP a", "OP b", "OP c"), fetch(CompoundFilterOperator.and, List.of(criterion(VARIANT, "iNotContains", "zzz"))));
	}

	/** Match None on a variant's iContains that no description matches is every row. */
	@Test
	void matchNoneOfAVariantDomainContainsWithNoMatchIsEveryRow() throws Exception {
		assertEquals(Set.of("OP a", "OP b", "OP c"), fetch(CompoundFilterOperator.not, List.of(criterion(VARIANT, "iContains", "zzz"))));
	}

	/** Match Any on [contains OP a] or [a variant's iNotContains that matches nothing]: every row. */
	@Test
	void aVariantDomainNotContainsWithNoMatchUnderOrIsEveryRow() throws Exception {
		assertEquals(Set.of("OP a", "OP b", "OP c"),
						fetch(CompoundFilterOperator.or, List.of(criterion(TEXT, "iContains", "OP a"), criterion(VARIANT, "iNotContains", "zzz"))));
	}

	/** A variant's notEqual is the codes whose descriptions do not match (notInSet). */
	@Test
	void aVariantDomainNotEqualIsNotInTheSet() throws Exception {
		assertEquals(Set.of("OP a", "OP c"), fetch(CompoundFilterOperator.and, List.of(criterion(VARIANT, "notEqual", "Two"))));
	}

	/**
	 * A row with no number and no variant under Match None: like SmartClient's own evaluation, a negation matches it
	 * (see SmartClientListServletNullsH2Test).
	 */
	@Test
	void aRowWithNoValueIsMatchedByTheNegations() throws Exception {
		Persistence persistence = CORE.getPersistence();
		persistence.save(row("OP n", null, null, null));
		persistence.flush();
		assertEquals(Set.of("OP c", "OP n"), fetch(CompoundFilterOperator.not, List.of(range(NUMBER, "betweenInclusive", "1", "5"))));
		assertEquals(Set.of("OP a", "OP c", "OP n"), fetch(CompoundFilterOperator.not, List.of(criterion(VARIANT, "iContains", "Two"))));
	}

	/** Match None on [and: betweenInclusive 1 to 5, notBlank memo]: not b, so a and c. */
	@Test
	void aGroupOfRangeAndBlankUnderNotIsNegatedAsAWhole() throws Exception {
		assertEquals(Set.of("OP a", "OP c"),
						fetch(CompoundFilterOperator.not, List.of(group("and", range(NUMBER, "betweenInclusive", "1", "5"), criterion(MEMO, "notBlank", null)))));
	}

	/** Match All on [contains OP] and [not: [or: between 1 and 10, variant One]]: not (b or a), so c. */
	@Test
	void aNotGroupOfAnOrGroupAtDepth() throws Exception {
		assertEquals(Set.of("OP c"),
						fetch(CompoundFilterOperator.and,
								List.of(criterion(TEXT, "iContains", "OP"),
										group("not", group("or", range(NUMBER, "between", "1", "10"), criterion(VARIANT, "iContains", "One"))))));
	}

	/** Match Any on [between 1 and 10] or [variant One]: b or a. */
	@Test
	void betweenAndAVariantUnderOr() throws Exception {
		assertEquals(Set.of("OP a", "OP b"),
						fetch(CompoundFilterOperator.or, List.of(range(NUMBER, "between", "1", "10"), criterion(VARIANT, "iContains", "One"))));
	}

	/** Field comparisons and patterns add nothing, whatever the column's type: their values aren't the column's. */
	@Test
	void fieldComparisonsAndPatternsAddNothingUnderAnd() throws Exception {
		assertUnsupportedAddNothing(CompoundFilterOperator.and);
	}

	@Test
	void fieldComparisonsAndPatternsAddNothingUnderOr() throws Exception {
		assertUnsupportedAddNothing(CompoundFilterOperator.or);
	}

	@Test
	void fieldComparisonsAndPatternsAddNothingUnderNot() throws Exception {
		assertUnsupportedAddNothing(CompoundFilterOperator.not);
	}

	private void assertUnsupportedAddNothing(CompoundFilterOperator operator) throws Exception {
		for (String column : List.of(TEXT, NUMBER, MEMO, VARIANT, ListAttributes.datePropertyName, ListAttributes.booleanFlagPropertyName,
										ListAttributes.constantEnumPropertyName)) {
			assertEquals(Set.of("OP a", "OP b", "OP c"), fetch(operator, List.of(criterion(column, "greaterThanField", TEXT))), column);
			assertEquals(Set.of("OP a", "OP b", "OP c"), fetch(operator, List.of(criterion(column, "iContainsPattern", "O*a"))), column);
		}
	}

	/** An unsupported criterion leaves the ones it is with as they are, under and, or and not, and in a group. */
	@Test
	void fieldComparisonsAndPatternsLeaveTheOtherCriteria() throws Exception {
		Map<String, Object> one = criterion(NUMBER, "equals", "1");
		Map<String, Object> field = criterion(ListAttributes.datePropertyName, "lessThanField", ListAttributes.dateTimePropertyName);
		Map<String, Object> pattern = criterion(NUMBER, "matchesPattern", "1*");

		assertEquals(Set.of("OP a"), fetch(CompoundFilterOperator.and, List.of(field, one, pattern)));
		assertEquals(Set.of("OP a"), fetch(CompoundFilterOperator.or, List.of(field, one, pattern)));
		assertEquals(Set.of("OP b", "OP c"), fetch(CompoundFilterOperator.not, List.of(field, one, pattern)));
		assertEquals(Set.of("OP a"), fetch(CompoundFilterOperator.or, List.of(group("and", field, pattern), one)));
	}

	/** An unsupported criterion's field isn't resolved, so one that isn't a field is skipped too. */
	@Test
	void anUnsupportedCriterionOnAnUnknownFieldAddsNothing() throws Exception {
		assertEquals(Set.of("OP a", "OP b", "OP c"), fetch(CompoundFilterOperator.and, List.of(criterion("noSuchField", "equalsField", TEXT))));
	}

	/** A regular expression on a column that isn't text is equals. */
	@Test
	void aRegularExpressionOnANumberIsEquals() throws Exception {
		assertEquals(Set.of("OP a"), fetch(CompoundFilterOperator.and, List.of(criterion(NUMBER, "iregexp", "1"))));
	}

	/** A value that can't be read as the column's type is refused for an operator that is supported. */
	@Test
	void anUnreadableValueOfASupportedOperatorIsRefused() {
		for (String operator : List.of("greaterThan", "iregexp")) {
			List<Map<String, Object>> criteria = List.of(criterion(NUMBER, operator, "1*"));

			ValidationException e = assertThrows(ValidationException.class, () -> fetch(CompoundFilterOperator.and, criteria), operator);
			Message message = e.getMessages().get(0);
			assertEquals("Please enter a properly formatted value", message.getText(), operator);
			assertEquals(NUMBER, message.getBindings().iterator().next(), operator);
		}
	}

	/** Field comparisons, patterns and regular expressions are refused for an action on all rows, at any depth. */
	@Test
	void unsupportedCriteriaAreRefusedByName() {
		Customer customer = CORE.getCustomer();
		for (String operator : List.of("equalsField", "greaterThanField", "matchesPattern", "regexp", "iregexp")) {
			List<Map<String, Object>> criteria = List.of(criterion(TEXT, "iContains", "OP"),
															group("or", group("not", criterion(NUMBER, operator, MEMO))));

			ValidationException e = assertThrows(ValidationException.class,
					() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.and, criteria),
					operator);
			assertEquals("The filter on Integer isn't supported. Remove it and try again.", e.getMessages().get(0).getText(), operator);
		}
	}

	/** A field without metadata is named as it is in the criterion. */
	@Test
	void anUnsupportedCriterionOnAnUnknownFieldIsRefusedByItsFieldName() {
		Customer customer = CORE.getCustomer();
		List<Map<String, Object>> criteria = List.of(criterion("<a>unknown</a>", "equalsField", TEXT));

		ValidationException e = assertThrows(ValidationException.class,
				() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.and, criteria));
		assertEquals("The filter on &lt;a&gt;unknown&lt;/a&gt; isn't supported. Remove it and try again.", e.getMessages().get(0).getText());
	}

	/** Geometry operators are refused where Match None negates them, at any depth, and not where it's negated again. */
	@Test
	void negatedGeometryCriteriaAreRefused() {
		Customer customer = CORE.getCustomer();
		Map<String, Object> within = criterion(ListAttributes.geometryPropertyName, "geoWithin", "POINT(1 1)");

		for (List<Map<String, Object>> criteria : List.of(List.of(within), List.of(group("or", within)))) {
			ValidationException e = assertThrows(ValidationException.class,
					() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.not, criteria));
			assertEquals("The filter on Geometry isn't supported. Remove it and try again.", e.getMessages().get(0).getText());
			assertDoesNotThrow(() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.and, criteria));
		}
		List<Map<String, Object>> none = List.of(group("not", within));
		assertThrows(ValidationException.class,
				() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.and, none));
		assertDoesNotThrow(() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.not, none));
	}

	/** Supported criteria, and a parameter whatever its operator, are not refused. */
	@Test
	void supportedCriteriaAndParametersAreNotRefused() {
		Customer customer = CORE.getCustomer();
		List<Map<String, Object>> criteria = List.of(group("and", criterion(TEXT, "iContains", "OP"), range(NUMBER, "between", "1", "5")),
														criterion(":param", "equalsField", TEXT));

		assertDoesNotThrow(() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.and, criteria));
		assertDoesNotThrow(() -> SmartClientListServlet.refuseUnsupportedCriteria(customer, module, document, CompoundFilterOperator.and, null));
	}

	private Set<String> fetch(CompoundFilterOperator operator, List<Map<String, Object>> criteria) throws Exception {
		return ListServletCriteria.fetch(module, document, "qListGridFixtureVueAttributes", TEXT, operator, criteria);
	}

	private static ListAttributes row(String text, Integer number, String memo, String variant) {
		ListAttributes result = ListAttributes.newInstance();
		result.setText(text);
		result.setNormalInteger(number);
		result.setMemo(memo);
		result.setVariantDomain(variant);
		return result;
	}
}
