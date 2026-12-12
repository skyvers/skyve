package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * Every rule code of {@link GateRules} has an expression the typer refuses for it, in the data mode (the task mode for
 * the rules only it has), so that a rule added without a refusal test fails here.
 */
class RuleCoverageTest {
	private final GateFixture fixture = new GateFixture();

	/**
	 * Lists every rule code, from the public static final strings of {@link GateRules}.
	 *
	 * @return the codes, sorted
	 */
	static Set<String> codes() {
		Set<String> result = new TreeSet<>();
		for (Field field : GateRules.class.getFields()) {
			int modifiers = field.getModifiers();
			if (Modifier.isStatic(modifiers) && Modifier.isFinal(modifiers) && String.class.equals(field.getType())) {
				try {
					result.add((String) field.get(null));
				}
				catch (IllegalAccessException e) {
					throw new IllegalStateException(e);
				}
			}
		}
		return result;
	}

	/**
	 * An expression the typer refuses for each rule, by the rule's code, in the data mode with no target (with a
	 * condition's target for {@link GateRules#RESULT_TYPE}).
	 *
	 * @return the expressions
	 */
	private static Map<String, String> refusals() {
		Map<String, String> result = new LinkedHashMap<>();
		result.put(GateRules.DECIMAL_OPERATOR, "bean.amount + 1");
		result.put(GateRules.DECIMAL_LITERAL, "0.1");
		result.put(GateRules.WHOLE_DIVISION, "7 / 2");
		result.put(GateRules.ENUM_STRING, "bean.status == 'Open'");
		result.put(GateRules.NARROWING_SCALE, "bean.amount.add(bean.rate)");
		result.put(GateRules.UNKNOWN_NAME, "foo");
		result.put(GateRules.UNKNOWN_ATTRIBUTE, "bean.nmae");
		result.put(GateRules.SUBTYPE_ATTRIBUTE, "bean.extra");
		result.put(GateRules.VALUE_PROPERTY, "bean.name.length");
		result.put(GateRules.UNKNOWN_METHOD, "bean.name.foo()");
		result.put(GateRules.REFUSED_METHOD, "bean.name.repeat(9)");
		result.put(GateRules.MUTATOR, "bean.due.setTime(0)");
		result.put(GateRules.BEAN_METHOD, "bean.contact.getName()");
		result.put(GateRules.ENUM_METHOD, "bean.status.name()");
		result.put(GateRules.UNKNOWN_FUNCTION, "foo(1)");
		result.put(GateRules.ARGUMENT_TYPE, "bean.amount.add(1)");
		result.put(GateRules.FUNCTION_LITERAL, "Decimal2(1)");
		result.put(GateRules.STATIC_ACCESS, "Decimal2");
		result.put(GateRules.ENUM_CONSTANT, "Status.opne");
		result.put(GateRules.UNTYPED_VALUE, "stash['x'] + 1");
		result.put(GateRules.TEXT_ARITHMETIC, "bean.name - 1");
		result.put(GateRules.BOOLEAN_ARITHMETIC, "bean.paid * 2");
		result.put(GateRules.TEMPORAL_OPERATOR, "bean.due + 1");
		result.put(GateRules.BEAN_OPERATOR, "bean.contact == bean.contact");
		result.put(GateRules.COLLECTION_OPERATOR, "bean.lines * 2");
		result.put(GateRules.INDEX_TYPE, "bean.lines[bean.name]");
		result.put(GateRules.CONTENT_OPERATOR, "bean.file += 'x'");
		result.put(GateRules.GEOMETRY_OPERATOR, "bean.shape - bean.shape");
		result.put(GateRules.MEASURE_OPERATOR, "bean.shape.getArea() * 2");
		result.put(GateRules.OPERAND_TYPE, "bean.name == 1");
		result.put(GateRules.CONDITION_TYPE, "not bean.name");
		result.put(GateRules.BRANCH_TYPES, "(bean.paid ? 1 : 'x') == 'x'");
		result.put(GateRules.RESULT_TYPE, "bean.amount");
		result.put(GateRules.LITERAL_SCALE, "Decimal2('0.125')");
		result.put(GateRules.LOSSY_ARGUMENT, "bean.name.substring(bean.total)");
		result.put(GateRules.CONSTRUCTOR_WITH_FUNCTION, "Decimal2('1').add(newDecimal2(1))");
		return result;
	}

	/**
	 * An expression the parser refuses for each syntax rule, by the rule's code; the parser's own tests pin their
	 * messages.
	 *
	 * @return the expressions
	 */
	private static Map<String, String> syntaxRefusals() {
		Map<String, String> result = new LinkedHashMap<>();
		result.put(GateRules.SYNTAX, "1 +");
		result.put(GateRules.TRAILING_TEXT, "1 2");
		result.put(GateRules.ILLEGAL_CHARACTER, "1 @ 2");
		result.put(GateRules.STRING_ESCAPE, "'a\\qb'");
		result.put(GateRules.UNTERMINATED_STRING, "'abc");
		result.put(GateRules.WHOLE_LITERAL_RANGE, "99999999999999999999");
		result.put(GateRules.RESERVED_WORD, "bean.empty");
		result.put(GateRules.INSTANCEOF, "bean instanceof x");
		result.put(GateRules.SEMICOLON, "1; 2");
		result.put(GateRules.ASSIGNMENT, "x = 1");
		result.put(GateRules.LAMBDA, "x -> x");
		result.put(GateRules.COLLECTION_LITERAL, "{1, 2}");
		result.put(GateRules.NAMESPACED_FUNCTION, "fn:length(x)");
		result.put(GateRules.REPEATED_CALL, "f(1)(2)");
		result.put(GateRules.BRACKET_CALL, "a['b'](c)");
		result.put(GateRules.NESTED_EXPRESSION, "${x}");
		result.put(GateRules.STRAY_BRACE, "1 }");
		result.put(GateRules.TOO_LONG, "1" + " ".repeat(4096));
		result.put(GateRules.TOO_DEEP, "(".repeat(70) + '1' + ")".repeat(70));
		return result;
	}

	/**
	 * Every rule code has a refusal, and each refusal gives its rule: the typer's through the typer, the parser's
	 * through the gate.
	 */
	@Test
	void everyRuleHasARefusal() {
		Map<String, String> refusals = refusals();
		Map<String, String> syntax = syntaxRefusals();
		Set<String> covered = new TreeSet<>(refusals.keySet());
		covered.addAll(syntax.keySet());
		covered.add(GateRules.NESTED_AGGREGATE);
		covered.add(GateRules.STACK_OVERFLOW);
		GateContext data = fixture.data(null);
		GateContext condition = fixture.data(GateType.BOOLEAN);
		List<Executable> checks = new ArrayList<>();
		checks.add(() -> assertEquals(codes(), covered, "the rules with a refusal"));
		for (Map.Entry<String, String> entry : refusals.entrySet()) {
			String rule = entry.getKey();
			String text = entry.getValue();
			checks.add(() -> {
				List<String> rules = new ArrayList<>();
				GateContext context = GateRules.RESULT_TYPE.equals(rule) ? condition : data;
				for (GateProblem problem : Typing.check(text, context).problems()) {
					rules.add(problem.rule());
				}
				assertTrue(rules.contains(rule), rule + " for " + text + " but " + rules);
			});
		}
		for (Map.Entry<String, String> entry : syntax.entrySet()) {
			String rule = entry.getKey();
			String text = entry.getValue();
			checks.add(() -> {
				List<GateProblem> problems = ExpressionGate.get().check(text, data).problems();
				assertEquals(rule, problems.isEmpty() ? "accepted" : problems.get(0).rule(), text);
			});
		}
		assertAll(checks);
	}

	/** An aggregate in a list function's attribute or condition gives {@link GateRules#NESTED_AGGREGATE}. */
	@Test
	void nestedAggregate() {
		String text = "count(bean.lines, 'x')";
		GateResult result = ExpressionTyper.nested(text, ExpressionParser.parse(text), fixture.data(GateType.BOOLEAN)).result();
		assertEquals(GateRules.NESTED_AGGREGATE, result.problems().get(0).rule());
	}

	/** A tree deeper than the typer's stack gives {@link GateRules#STACK_OVERFLOW}, never an error. */
	@Test
	void stackOverflow() throws InterruptedException {
		Node node = new Node.Identifier(0, 1, 0, "x");
		for (int i = 0; i < 100_000; i++) {
			node = new Node.Unary(0, 1, 0, "-", node);
		}
		Node root = node;
		AtomicReference<GateResult> result = new AtomicReference<>();
		Thread thread = new Thread(null, () -> result.set(ExpressionTyper.type("x", root, fixture.data(null))), "small stack", 256 * 1024);
		thread.start();
		thread.join();
		GateResult typed = result.get();
		assertNotNull(typed);
		assertAll(() -> assertEquals(GateType.UNKNOWN, typed.type()),
					() -> assertEquals(List.of(GateRules.STACK_OVERFLOW + ": At line 1, column 1: the expression nests too deeply to type."),
										Typing.messages(typed)));
	}

	/**
	 * A left-nested chain as long as the parser allows (4,095 characters, 2,047 levels) types without the stack the
	 * chain's depth would need: on a 512 KB stack it is accepted, never {@link GateRules#STACK_OVERFLOW}.
	 */
	@Test
	void longChain() throws InterruptedException {
		StringBuilder text = new StringBuilder("1");
		Node node = new Node.WholeLiteral(0, 1, 0, "1");
		for (int i = 1; i < 2048; i++) {
			int plus = text.length();
			text.append("+1");
			Node one = new Node.WholeLiteral(plus + 1, plus + 2, plus + 1, "1");
			node = new Node.Binary(0, plus + 2, plus, "+", node, one);
		}
		String chain = text.toString();
		Node root = node;
		AtomicReference<GateResult> result = new AtomicReference<>();
		Thread thread = new Thread(null, () -> result.set(ExpressionTyper.type(chain, root, fixture.data(null))), "chain", 512 * 1024);
		thread.start();
		thread.join();
		GateResult typed = result.get();
		assertNotNull(typed);
		assertAll(() -> assertEquals(4095, chain.length()),
					() -> assertEquals(List.of(), Typing.messages(typed)),
					() -> assertEquals(GateType.LONG, typed.type()));
	}

	/**
	 * A tree as high as the parser allows ({@value ExpressionParser#MAX_HEIGHT} levels) at its nesting limit
	 * ({@value ExpressionParser#MAX_DEPTH} levels), of {@code not (...)} around a chain of names, indexes and calls,
	 * types on a 256 KB stack: half the 512 KB a gate thread is given, so with a margin of 2. Measured cold (interpreted,
	 * {@code -Xint}), the typer takes under 0.5 KB a level, and 256 KB types 312 levels of {@code not} and 470 of the
	 * chain.
	 */
	@Test
	void highChain() throws InterruptedException {
		String chain = "(bean" + ".lines[0].parent".repeat(31) + ".contact.name.isEmpty())";
		String high = "not (".repeat(31) + chain + ")".repeat(31);
		Node root = ExpressionParser.parse(high);
		AtomicReference<GateResult> result = new AtomicReference<>();
		Thread thread = new Thread(null, () -> result.set(ExpressionTyper.type(high, root, fixture.data(null))), "high", 256 * 1024);
		thread.start();
		thread.join();
		GateResult typed = result.get();
		assertNotNull(typed);
		String higher = "not (".repeat(31) + chain.replace("(bean", "(bean.lines[0].parent") + ")".repeat(31);
		String deeper = "not (".repeat(32) + chain + ")".repeat(32);
		assertAll(() -> assertEquals(List.of(), Typing.messages(typed)),
					() -> assertEquals(GateType.BOOLEAN, typed.type()),
					() -> assertEquals(GateRules.TOO_DEEP, assertThrows(GateSyntaxException.class, () -> ExpressionParser.parse(higher)).getProblem().rule()),
					() -> assertEquals(GateRules.TOO_DEEP, assertThrows(GateSyntaxException.class, () -> ExpressionParser.parse(deeper)).getProblem().rule()));
	}

	/** A rule's refusal in a context the fixture has no other way to make: an enumeration's ambiguous name. */
	@Test
	void contextNamesComeFirst() {
		GateContext named = new GateContext(GateContext.Mode.DATA, fixture.customer, fixture.order,
											Map.of("Status", GateFixture.value(AttributeType.text)), null);
		assertEquals(List.of(), Typing.messages(Typing.check("Status += 'x'", named)));
	}
}
