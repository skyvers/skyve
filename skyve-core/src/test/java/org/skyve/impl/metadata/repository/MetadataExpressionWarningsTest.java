package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateContext.Mode;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.generate.DomainGenerator;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.repository.ProvidedRepository;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The EL gate's metadata warnings, with a gate the test gives the answers of: which expressions are checked, in what
 * context, how each warning and the count read, that a warning is counted once, that nothing is checked with no
 * collection started, that collections nest, and that a validation that throws stops its collection.
 */
@SuppressWarnings("static-method")
class MetadataExpressionWarningsTest {
	/** The customer the expressions are checked for. */
	private final Customer customer = mock(Customer.class);
	/** The document that types {@code bean}. */
	private final Document document = mock(Document.class);

	/**
	 * A gate that records what it is asked, and answers as told.
	 */
	private static final class AnsweringGate implements ExpressionGate {
		/** The texts it was asked to check, in order. */
		private final List<String> texts = new ArrayList<>();
		/** The contexts it was asked to check with, in order. */
		private final List<GateContext> contexts = new ArrayList<>();
		/** Its answer for a text. */
		private final Function<String, GateResult> answer;

		/**
		 * Creates a gate.
		 *
		 * @param answer its answer for a text
		 */
		AnsweringGate(@Nonnull Function<String, GateResult> answer) {
			this.answer = answer;
		}

		@Override
		public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
			texts.add(text);
			contexts.add(context);
			return answer.apply(text);
		}

		@Override
		public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
			return List.of();
		}

		@Override
		public @Nonnull Set<String> functions() {
			return Set.of();
		}
	}

	/**
	 * Makes a problem as the gate reports one.
	 *
	 * @param offset where it starts in the text
	 * @param length its length
	 * @param rule its rule
	 * @param replacement its replacement, or {@code null}
	 * @param message its message
	 * @return the problem
	 */
	private static @Nonnull GateProblem problem(int offset, int length, @Nonnull String rule, @Nullable String replacement, @Nonnull String message) {
		return new GateProblem(offset, length, 1, offset + 1, rule, "found", "expected", replacement, message);
	}

	/**
	 * Each test stops every collection it starts.
	 */
	@AfterEach
	void nothingIsLeftCollecting() {
		assertNull(MetadataExpressionWarnings.current(), "a collection is left started");
	}

	/**
	 * The body of an {@code el} or {@code rtel} expression is what the evaluator gets: prefix, braces and format suffix
	 * off, trimmed; any other expression has none.
	 */
	@Test
	void anElOrRtelExpressionsBodyIsWhatTheEvaluatorGets() {
		assertAll(() -> assertEquals("bean.total > 0", MetadataExpressionWarnings.elBody("{el:bean.total > 0}"), "el"),
					() -> assertEquals("bean.total > 0", MetadataExpressionWarnings.elBody("{rtel: bean.total > 0 }"), "rtel, spaced"),
					() -> assertEquals("bean.total", MetadataExpressionWarnings.elBody("{ el :bean.total|Decimal2}"), "a format suffix"),
					() -> assertEquals("a ? 'b:c' : d", MetadataExpressionWarnings.elBody("{el:a ? 'b:c' : d}"), "colons in the body"),
					() -> assertNull(MetadataExpressionWarnings.elBody("{bean.total}"), "a binding"),
					() -> assertNull(MetadataExpressionWarnings.elBody("{i18n:some.key}"), "another prefix"),
					() -> assertNull(MetadataExpressionWarnings.elBody("{bean.total|Decimal2}"), "a formatted binding"));
	}

	/**
	 * A message's expressions are its parts from each unescaped opening brace to the next closing one, as the
	 * validation reads them.
	 */
	@Test
	void aMessagesExpressionsAreItsBracedParts() {
		assertAll(() -> assertEquals(List.of("{el:bean.a}", "{bean.b}"), MetadataExpressionWarnings.messageParts("Total {el:bean.a} of {bean.b}."), "two parts"),
					() -> assertEquals(List.of("{el:bean.a}"), MetadataExpressionWarnings.messageParts("{el:bean.a}"), "the whole message"),
					() -> assertEquals(List.of("{el:b}"), MetadataExpressionWarnings.messageParts("\\{el:a} {el:b}"), "an escaped brace"),
					() -> assertEquals(List.of("{el:a}"), MetadataExpressionWarnings.messageParts("{el:a} {el:b"), "an unclosed last part"),
					() -> assertEquals(List.of("{el:a{b}", "{b}"), MetadataExpressionWarnings.messageParts("{el:a{b}}"), "a brace inside a part"),
					() -> assertEquals(List.of(), MetadataExpressionWarnings.messageParts("No expression"), "none"));
	}

	/**
	 * A warning names its rule, the customer, where the expression is, the expression and the gate's message, with the
	 * replacement when the message does not already give it.
	 */
	@Test
	void aWarningNamesWhereTheExpressionAndTheMessage() {
		String body = "bean.total > 0";
		GateProblem given = problem(0, 14, GateRules.DECIMAL_OPERATOR, "bean.total.greaterThan(0)", "Write bean.total.greaterThan(0).");
		GateProblem notGiven = problem(11, 1, GateRules.DECIMAL_OPERATOR, ".greaterThan(", "> with a decimal2 side.");
		GateProblem none = problem(11, 1, GateRules.DECIMAL_OPERATOR, null, "> with a decimal2 side.");
		String start = "EL gate warning [decimalOperator] in customer c, document m.D, condition c: {el:bean.total > 0}: ";
		assertAll(() -> assertEquals(start + "Write bean.total.greaterThan(0).",
										MetadataExpressionWarnings.warning("c", "document m.D, condition c", "{el:bean.total > 0}", body, given),
										"the message gives the replacement"),
					() -> assertEquals(start + "> with a decimal2 side. (replace > with .greaterThan()",
										MetadataExpressionWarnings.warning("c", "document m.D, condition c", "{el:bean.total > 0}", body, notGiven),
										"the replacement added"),
					() -> assertEquals(start + "> with a decimal2 side.",
										MetadataExpressionWarnings.warning("c", "document m.D, condition c", "{el:bean.total > 0}", body, none),
										"no replacement"));
	}

	/**
	 * The count names every rule with its number of warnings, sorted, and the expressions checked; with no warning it says
	 * none.
	 */
	@Test
	void theCountNamesEachRuleSorted() {
		Map<String, Integer> counts = new TreeMap<>(Map.of(GateRules.WHOLE_DIVISION, Integer.valueOf(1), GateRules.DECIMAL_OPERATOR, Integer.valueOf(2)));
		assertAll(() -> assertEquals("EL gate warnings in customer c: 3 (decimalOperator 2, wholeDivision 1) in 9 metadata expressions checked",
										MetadataExpressionWarnings.summary("c", counts, 9),
										"warnings"),
					() -> assertEquals("EL gate warnings in customer c: none in 4 metadata expressions checked",
										MetadataExpressionWarnings.summary("c", Map.of(), 4),
										"none"));
	}

	/**
	 * A started collection checks each {@code el} and {@code rtel} expression in the metadata mode, with its customer,
	 * document and target, and keeps the gate's warnings, each once, then the count; other expressions never reach the
	 * gate.
	 */
	@Test
	void aStartedCollectionChecksElExpressionsInTheMetadataMode() {
		AnsweringGate gate = new AnsweringGate(text -> text.startsWith("bad") ?
															GateResult.refuse(List.of(problem(0, 3, GateRules.WHOLE_DIVISION, null, "Divides " + text))) :
															GateResult.accept(GateType.UNKNOWN));
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c", gate);
		warnings.start();
		try {
			MetadataExpressionWarnings.checkExpression("condition a", "{el:bad / 2}", customer, document, GateType.BOOLEAN);
			MetadataExpressionWarnings.checkExpression("condition a", "{el:bad / 2}", customer, document, GateType.BOOLEAN);
			MetadataExpressionWarnings.checkExpression("condition b", "{el:good}", customer, document, GateType.BOOLEAN);
			MetadataExpressionWarnings.checkExpression("condition c", "{bean.binding}", customer, document, GateType.BOOLEAN);
			MetadataExpressionWarnings.checkMessage("label", "{rtel:bad + 1} and {i18n:key} and {el:good}", customer, document);
		}
		finally {
			warnings.stop();
		}
		MetadataExpressionWarnings.checkExpression("condition d", "{el:bad after stop}", customer, document, null);

		GateContext condition = new GateContext(Mode.METADATA, customer, document, Map.of(), GateType.BOOLEAN);
		GateContext message = new GateContext(Mode.METADATA, customer, document, Map.of(), null);
		assertAll(() -> assertEquals(List.of("bad / 2", "good", "bad + 1", "good"), gate.texts, "the texts checked, once each where they are"),
					() -> assertEquals(List.of(condition, condition, message, message), gate.contexts, "the contexts"),
					() -> assertEquals(List.of("EL gate warning [wholeDivision] in customer c, condition a: {el:bad / 2}: Divides bad / 2",
												"EL gate warning [wholeDivision] in customer c, label: {rtel:bad + 1}: Divides bad + 1",
												"EL gate warnings in customer c: 2 (wholeDivision 2) in 4 metadata expressions checked"),
										warnings.lines(),
										"the warnings, then the count"));
	}

	/**
	 * A behaviour action file's expressions are checked with the variables of its {@code forEach}es, each the bean of its
	 * element document, and named by the file and their path.
	 */
	@Test
	void aBehaviourExpressionIsCheckedWithItsVariablesInItsFile() {
		AnsweringGate gate = new AnsweringGate(text -> GateResult.refuse(List.of(problem(0, 1, GateRules.DECIMAL_OPERATOR, null, "Warned"))));
		Document element = mock(Document.class);
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c", gate);
		warnings.start();
		try {
			MetadataExpressionWarnings.file("Action m.D.A");
			MetadataExpressionWarnings.checkBehaviour("statements[0].forEach[0].if@condition", "{el:line.amount lt 0}", customer, element, Map.of("line", element), Boolean.class);
			MetadataExpressionWarnings.file(null);
			MetadataExpressionWarnings.checkBehaviour("statements[1].set@expression", "{el:bean.count / 4}", customer, document, Map.of(), null);
		}
		finally {
			warnings.stop();
		}

		assertAll(() -> assertEquals(List.of(new GateContext(Mode.METADATA, customer, element, Map.of("line", new GateType.Beans(element, false)), GateType.BOOLEAN),
												new GateContext(Mode.METADATA, customer, document, Map.of(), null)),
										gate.contexts,
										"the contexts"),
					() -> assertEquals(List.of("EL gate warning [decimalOperator] in customer c, Action m.D.A, statements[0].forEach[0].if@condition: {el:line.amount lt 0}: Warned",
												"EL gate warning [decimalOperator] in customer c, statements[1].set@expression: {el:bean.count / 4}: Warned",
												"EL gate warnings in customer c: 2 (decimalOperator 2) in 2 metadata expressions checked"),
										warnings.lines(),
										"the warnings, then the count"));
	}

	/**
	 * With no collection started, as outside {@code generateDomain}'s validation, nothing is checked.
	 */
	@Test
	void nothingIsCheckedWithNoCollectionStarted() {
		AnsweringGate gate = new AnsweringGate(text -> GateResult.accept(GateType.UNKNOWN));
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c", gate);
		MetadataExpressionWarnings.file("Action m.D.A");
		MetadataExpressionWarnings.checkExpression("condition a", "{el:a}", customer, document, GateType.BOOLEAN);
		MetadataExpressionWarnings.checkMessage("label", "{el:a}", customer, document);
		MetadataExpressionWarnings.checkBehaviour("statements[0].set@expression", "{el:a}", customer, document, Map.of(), null);
		assertAll(() -> assertEquals(List.of(), gate.texts, "nothing checked"),
					() -> assertEquals(List.of("EL gate warnings in customer c: none in 0 metadata expressions checked"), warnings.lines(), "only the count"));
	}

	/**
	 * A gate that throws, which its contract says it never does, is a warning naming the exception: a warning never fails
	 * the validation.
	 */
	@Test
	void aGateThatThrowsIsAWarningNotAFailure() {
		AnsweringGate gate = new AnsweringGate(text -> {
			throw new IllegalStateException("broken");
		});
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c", gate);
		warnings.start();
		try {
			MetadataExpressionWarnings.checkExpression("condition a", "{el:a > 0}", customer, document, GateType.BOOLEAN);
		}
		finally {
			warnings.stop();
		}
		List<String> lines = warnings.lines();
		assertAll(() -> assertEquals("EL gate warning [gateFailure] in customer c, condition a: {el:a > 0}: The EL gate could not check this expression: java.lang.IllegalStateException: broken",
										lines.get(0),
										"the warning"),
					() -> assertTrue(lines.get(1).startsWith("EL gate warnings in customer c: 1 (gateFailure 1)"), lines.get(1)));
	}

	/**
	 * A collection started inside another on the same thread, as a dev-mode reload's validation inside a validation,
	 * collects its own checks, and once it stops the outer one collects again, so the outer count stays whole.
	 */
	@Test
	void anInnerCollectionPutsTheOuterOneBackWhenItStops() {
		AnsweringGate gate = new AnsweringGate(text -> GateResult.refuse(List.of(problem(0, 1, GateRules.WHOLE_DIVISION, null, "Divides"))));
		MetadataExpressionWarnings outer = new MetadataExpressionWarnings("outer", gate);
		MetadataExpressionWarnings inner = new MetadataExpressionWarnings("inner", gate);
		outer.start();
		try {
			MetadataExpressionWarnings.checkExpression("condition a", "{el:a / 2}", customer, document, GateType.BOOLEAN);
			inner.start();
			try {
				MetadataExpressionWarnings.checkExpression("condition b", "{el:b / 2}", customer, document, GateType.BOOLEAN);
			}
			finally {
				inner.stop();
			}
			MetadataExpressionWarnings.checkExpression("condition c", "{el:c / 2}", customer, document, GateType.BOOLEAN);
		}
		finally {
			outer.stop();
		}
		MetadataExpressionWarnings.checkExpression("condition d", "{el:d / 2}", customer, document, GateType.BOOLEAN);

		assertAll(() -> assertEquals(List.of("EL gate warning [wholeDivision] in customer outer, condition a: {el:a / 2}: Divides",
												"EL gate warning [wholeDivision] in customer outer, condition c: {el:c / 2}: Divides",
												"EL gate warnings in customer outer: 2 (wholeDivision 2) in 2 metadata expressions checked"),
										outer.lines(),
										"the outer collection, before and after the inner one"),
					() -> assertEquals(List.of("EL gate warning [wholeDivision] in customer inner, condition b: {el:b / 2}: Divides",
												"EL gate warnings in customer inner: 1 (wholeDivision 1) in 1 metadata expressions checked"),
										inner.lines(),
										"the inner collection"),
					() -> assertEquals(List.of("a / 2", "b / 2", "c / 2"), gate.texts, "nothing checked once both stopped"));
	}

	/**
	 * A validation that throws, such as one for a customer that does not exist, stops its collection: with none started
	 * before, nothing is left collecting, and with one started before, that one collects again.
	 */
	@Test
	void aValidationThatThrowsStopsItsCollection() {
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
		try {
			assertThrows(MetaDataException.class, () -> DomainGenerator.validate("missing"), "no such customer");
			assertNull(MetadataExpressionWarnings.current(), "nothing left collecting");

			AnsweringGate gate = new AnsweringGate(text -> GateResult.accept(GateType.UNKNOWN));
			MetadataExpressionWarnings outer = new MetadataExpressionWarnings("outer", gate);
			outer.start();
			try {
				assertThrows(MetaDataException.class, () -> DomainGenerator.validate("missing"), "no such customer");
				assertEquals(outer, MetadataExpressionWarnings.current(), "the outer collection is back");
			}
			finally {
				outer.stop();
			}
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * With the real gate, a collection keeps the metadata mode's warnings: a wrong answer, and a {@code Decimal}
	 * constructor beside a function call, which always fails; an expression written as the gate steers gives none.
	 * (A metadata expression that always fails also fails the validation's own evaluation, so in metadata this warning
	 * is a second voice; it is kept in case the validation ever stops evaluating.)
	 */
	@Test
	void theRealGateWarnsAboutAWrongAnswerAndAConstructorBesideAFunction() {
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c");
		warnings.start();
		try {
			MetadataExpressionWarnings.checkExpression("default a", "{el:Decimal2('1').add(newDecimal2(1))}", customer, document, null);
			MetadataExpressionWarnings.checkExpression("default b", "{el:7 / 2}", customer, document, null);
			MetadataExpressionWarnings.checkExpression("default c", "{el:newDecimal2(7).divide(newDecimal2(2))}", customer, document, null);
		}
		finally {
			warnings.stop();
		}
		List<String> lines = warnings.lines();
		assertAll(() -> assertEquals(3, lines.size(), "two warnings, then the count: " + lines),
					() -> assertTrue(lines.get(0).startsWith("EL gate warning [constructorWithFunction] in customer c, default a: {el:Decimal2('1').add(newDecimal2(1))}: At line 1, column "),
										lines.get(0)),
					() -> assertTrue(lines.get(1).startsWith("EL gate warning [wholeDivision] in customer c, default b: {el:7 / 2}: At line 1, column "),
										lines.get(1)),
					() -> assertEquals("EL gate warnings in customer c: 2 (constructorWithFunction 1, wholeDivision 1) in 3 metadata expressions checked",
										lines.get(lines.size() - 1),
										"the count"));
	}

	/**
	 * A problem the gate reports twice for one expression is one warning, counted once.
	 */
	@Test
	void aProblemReportedTwiceIsOneWarning() {
		GateProblem twice = problem(0, 1, GateRules.WHOLE_DIVISION, null, "Divides");
		AnsweringGate gate = new AnsweringGate(text -> GateResult.refuse(List.of(twice, twice)));
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c", gate);
		warnings.start();
		try {
			MetadataExpressionWarnings.checkExpression("condition a", "{el:a / 2}", customer, document, GateType.BOOLEAN);
		}
		finally {
			warnings.stop();
		}
		assertEquals(List.of("EL gate warning [wholeDivision] in customer c, condition a: {el:a / 2}: Divides",
								"EL gate warnings in customer c: 1 (wholeDivision 1) in 1 metadata expressions checked"),
						warnings.lines());
	}

	/**
	 * A validation error gets what the collection's gate says about each {@code el} and {@code rtel} expression, in
	 * the metadata context of where it is; no error stays no error, with no check.
	 */
	@Test
	void aValidationErrorGetsTheGatesAdvice() {
		AnsweringGate gate = new AnsweringGate(text -> text.startsWith("bad") ?
															GateResult.refuse(List.of(problem(0, 3, GateRules.WHOLE_DIVISION, null, "Divides " + text + ". Write `fixed`."))) :
															GateResult.accept(GateType.UNKNOWN));
		Document element = mock(Document.class);
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c", gate);
		List<String> advised = new ArrayList<>();
		warnings.start();
		try {
			advised.add(MetadataExpressionWarnings.advise("Error a", "{el:bad / 2}", customer, document, Boolean.class));
			advised.add(MetadataExpressionWarnings.advise("Error b", "{el:good}", customer, document, null));
			advised.add(MetadataExpressionWarnings.adviseMessage("Error c", "{el:bad + 1} and {i18n:key} and {rtel:bad - 1}", customer, document));
			advised.add(MetadataExpressionWarnings.adviseBehaviour("Error d", "{el:bad.amount}", customer, document, Map.of("line", element), null));
			advised.add(MetadataExpressionWarnings.advise(null, "{el:bad / 2}", customer, document, Boolean.class));
			advised.add(MetadataExpressionWarnings.adviseMessage(null, "{el:bad / 2}", customer, document));
			advised.add(MetadataExpressionWarnings.adviseBehaviour(null, "{el:bad / 2}", customer, document, Map.of(), null));
		}
		finally {
			warnings.stop();
		}
		assertAll(() -> assertEquals(Arrays.asList("Error a (EL gate [wholeDivision] on {el:bad / 2}: Divides bad / 2. Write `fixed`.)",
														"Error b",
														"Error c (EL gate [wholeDivision] on {el:bad + 1}: Divides bad + 1. Write `fixed`.) (EL gate [wholeDivision] on {rtel:bad - 1}: Divides bad - 1. Write `fixed`.)",
														"Error d (EL gate [wholeDivision] on {el:bad.amount}: Divides bad.amount. Write `fixed`.)",
														null,
														null,
														null),
										advised,
										"the errors, advised"),
					() -> assertEquals(List.of(GateContext.metadata(customer, document, GateType.BOOLEAN),
												GateContext.metadata(customer, document, null),
												GateContext.metadata(customer, document, null),
												GateContext.metadata(customer, document, null),
												new GateContext(Mode.METADATA, customer, document, Map.of("line", new GateType.Beans(element, false)), null)),
										gate.contexts,
										"the contexts, and no check with no error"),
					() -> assertEquals(List.of("EL gate warnings in customer c: none in 0 metadata expressions checked"), warnings.lines(), "advice is no warning"));
	}

	/**
	 * A gate that throws gives no advice: the validation's error stands as it is.
	 */
	@Test
	void aGateThatThrowsGivesNoAdvice() {
		AnsweringGate gate = new AnsweringGate(text -> {
			throw new IllegalStateException("broken");
		});
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings("c", gate);
		String advised;
		warnings.start();
		try {
			advised = MetadataExpressionWarnings.advise("Error a", "{el:a / 2}", customer, document, null);
		}
		finally {
			warnings.stop();
		}
		assertEquals("Error a", advised);
	}

	/**
	 * With no collection started, as for a validation outside {@code generateDomain}'s, the advice is the real gate's:
	 * a {@code Decimal2(...)} constructor beside a function call gets its explanation and fix.
	 */
	@Test
	void theRealGateAdvisesAConstructorBesideAFunction() {
		String advised = Objects.requireNonNull(MetadataExpressionWarnings.advise("Error a", "{el:Decimal2('1').add(newDecimal2(1))}", customer, document, null),
												"an error stays an error");
		assertAll(() -> assertTrue(advised.startsWith("Error a (EL gate [constructorWithFunction] on {el:Decimal2('1').add(newDecimal2(1))}: At line 1, column 1: "), advised),
					() -> assertTrue(advised.endsWith("Write `newDecimal2FromString('1').add(newDecimal2(1))`.)"), advised));
	}
}
