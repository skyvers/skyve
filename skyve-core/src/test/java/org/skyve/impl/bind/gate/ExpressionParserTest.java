package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.IntFunction;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.impl.bind.gate.ExpresslyShape.Reading;

import jakarta.el.ELProcessor;

/**
 * Tests {@link ExpressionParser} and {@link ExpressionTokenizer}: the tree, its spans and offsets, Expressly's
 * precedence, every syntax rule's refusal with its position and message, the length and nesting limits, and the
 * characters Expressly accepts, each checked against Expressly's own parser.
 */
@SuppressWarnings("static-method")
class ExpressionParserTest {
	/**
	 * The syntax rules' codes, each refused by a case of {@link #refusesEachFormOutsideTheSubset()}.
	 */
	private static final Set<String> SYNTAX_RULES = Set.of(GateRules.SYNTAX,
															GateRules.TRAILING_TEXT,
															GateRules.ILLEGAL_CHARACTER,
															GateRules.STRING_ESCAPE,
															GateRules.UNTERMINATED_STRING,
															GateRules.WHOLE_LITERAL_RANGE,
															GateRules.RESERVED_WORD,
															GateRules.INSTANCEOF,
															GateRules.SEMICOLON,
															GateRules.ASSIGNMENT,
															GateRules.LAMBDA,
															GateRules.COLLECTION_LITERAL,
															GateRules.NAMESPACED_FUNCTION,
															GateRules.REPEATED_CALL,
															GateRules.BRACKET_CALL,
															GateRules.NESTED_EXPRESSION,
															GateRules.STRAY_BRACE,
															GateRules.TOO_LONG,
															GateRules.TOO_DEEP);

	/** A stack well under the JVM's default of 1 MB, on which the deepest text the gate accepts must still run. */
	private static final long SMALL_STACK = 512L * 1024L;

	/** Half of {@link #SMALL_STACK}, on which the records' methods must work on a tree of any height. */
	private static final long HALF_SMALL_STACK = SMALL_STACK / 2L;

	/**
	 * Parses an expression the gate must accept.
	 *
	 * @param text the expression
	 * @return the tree
	 */
	private static Node parse(String text) {
		return ExpressionParser.parse(text);
	}

	/**
	 * Parses an expression the gate must refuse.
	 *
	 * @param text the expression
	 * @return the problem
	 */
	private static GateProblem refuse(String text) {
		return assertThrows(GateSyntaxException.class, () -> ExpressionParser.parse(text), text).getProblem();
	}

	@Test
	void buildsTheTreeWithSpansAndOffsets() {
		Node.Identifier bean = new Node.Identifier(0, 4, 0, "bean");
		Node.Property bracketed = new Node.Property(0, 11, 4, bean, "a.b", true);
		Node.Index index = new Node.Index(0, 14, 11, bracketed, new Node.WholeLiteral(12, 13, 12, "0"));
		assertAll(() -> assertEquals(new Node.Property(0, 8, 7, new Node.Property(0, 6, 5, bean, "a", false), "b", false), parse("bean.a.b")),
					() -> assertEquals(new Node.Binary(0, 12, 8, "*",
														new Node.Binary(1, 6, 3, "+", new Node.Identifier(1, 2, 1, "a"), new Node.Identifier(5, 6, 5, "b")),
														new Node.Unary(10, 12, 10, "-", new Node.Identifier(11, 12, 11, "c"))),
										parse("(a + b) * -c")),
					() -> assertEquals(new Node.Conditional(0, 19, 2,
															new Node.Identifier(0, 1, 0, "x"),
															new Node.StringLiteral(4, 7, 4, "y"),
															new Node.FunctionCall(10, 19, 10, "f",
																					List.of(new Node.WholeLiteral(12, 13, 12, "1"),
																							new Node.DecimalLiteral(15, 18, 15, "2.5")))),
										parse("x ? 'y' : f(1, 2.5)")),
					() -> assertEquals(new Node.MethodCall(0, 21, 15, index, "size", List.of()), parse("bean['a.b'][0].size()")),
					() -> assertEquals(new Node.Binary(0, 22, 15, "or",
														new Node.Unary(0, 14, 0, "not",
																		new Node.Unary(4, 14, 4, "empty", new Node.BooleanLiteral(10, 14, 10, true))),
														new Node.NullLiteral(18, 22, 18)),
										parse("not empty true or null")),
					() -> assertEquals(new Node.Property(0, 5, 4, new Node.Identifier(1, 2, 1, "a"), "b", false), parse("(a).b")),
					() -> assertEquals(new Node.BooleanLiteral(2, 7, 2, false), parse(" (false) ")),
					() -> assertEquals(new Node.Property(0, 10, 5, new Node.FunctionCall(0, 4, 0, "f", List.of()), "x", true), parse("f () [\"x\"]")),
					() -> assertEquals(new Node.Binary(0, 9, 4, "gt", new Node.Identifier(0, 1, 0, "a"),
														new Node.Unary(7, 9, 7, "-", new Node.WholeLiteral(8, 9, 8, "1"))),
										parse("a\n\t gt -1")));
	}

	@Test
	void resolvesStringEscapesAsExpresslyDoes() {
		assertAll(() -> assertEquals("a'b", ((Node.StringLiteral) parse("'a\\'b'")).value()),
					() -> assertEquals("a\"b", ((Node.StringLiteral) parse("\"a\\\"b\"")).value()),
					() -> assertEquals("a\\b", ((Node.StringLiteral) parse("'a\\\\b'")).value()),
					() -> assertEquals("a\"b", ((Node.StringLiteral) parse("'a\"b'")).value()),
					() -> assertEquals("a\nb", ((Node.StringLiteral) parse("'a\nb'")).value()),
					() -> assertEquals("${x}", ((Node.StringLiteral) parse("'${x}'")).value()),
					() -> assertEquals("", ((Node.StringLiteral) parse("\"\"")).value()));
	}

	@Test
	void producesEveryKindOfNode() {
		Set<Class<?>> produced = new HashSet<>();
		for (String text : List.of("'a'.length() + 1 * -2.5 ? true : null", "f(a.b[0], c['d'])")) {
			collect(parse(text), produced);
		}
		assertEquals(Set.of(Node.class.getPermittedSubclasses()), produced);
	}

	/**
	 * Collects the classes of a tree's nodes.
	 *
	 * @param node the tree
	 * @param classes the classes so far
	 */
	private static void collect(Node node, Set<Class<?>> classes) {
		classes.add(node.getClass());
		for (Node child : children(node)) {
			collect(child, classes);
		}
	}

	/**
	 * Returns a node's children.
	 *
	 * @param node the node
	 * @return the children, in source order
	 */
	static List<Node> children(Node node) {
		List<Node> result = new ArrayList<>();
		if (node instanceof Node.Property property) {
			result.add(property.target());
		}
		else if (node instanceof Node.Index index) {
			result.add(index.target());
			result.add(index.index());
		}
		else if (node instanceof Node.MethodCall call) {
			result.add(call.target());
			result.addAll(call.arguments());
		}
		else if (node instanceof Node.FunctionCall call) {
			result.addAll(call.arguments());
		}
		else if (node instanceof Node.Unary unary) {
			result.add(unary.operand());
		}
		else if (node instanceof Node.Binary binary) {
			result.add(binary.left());
			result.add(binary.right());
		}
		else if (node instanceof Node.Conditional conditional) {
			result.add(conditional.condition());
			result.add(conditional.whenTrue());
			result.add(conditional.whenFalse());
		}
		return result;
	}

	@Test
	void groupsAsExpresslyDoes() {
		// the shapes Expressly 6.0.0's own parser gives
		String[][] cases = {{"a+=b==c", "Equal(Concat(Identifier[a] Identifier[b]) Identifier[c])"},
							{"a < b+=c", "LessThan(Identifier[a] Concat(Identifier[b] Identifier[c]))"},
							{"a+b+=c", "Concat(Plus(Identifier[a] Identifier[b]) Identifier[c])"},
							{"a+=b+c", "Concat(Identifier[a] Plus(Identifier[b] Identifier[c]))"},
							{"a+=b+=c", "Concat(Concat(Identifier[a] Identifier[b]) Identifier[c])"},
							{"a==b<c", "Equal(Identifier[a] LessThan(Identifier[b] Identifier[c]))"},
							{"a==b==c", "Equal(Equal(Identifier[a] Identifier[b]) Identifier[c])"},
							{"a<b<c", "LessThan(LessThan(Identifier[a] Identifier[b]) Identifier[c])"},
							{"a ne b le c", "NotEqual(Identifier[a] LessThanEqual(Identifier[b] Identifier[c]))"},
							{"a ge b gt c", "GreaterThan(GreaterThanEqual(Identifier[a] Identifier[b]) Identifier[c])"},
							{"-a*b", "Mult(Negative(Identifier[a]) Identifier[b])"},
							{"not a == b", "Equal(Not(Identifier[a]) Identifier[b])"},
							{"empty a + b", "Plus(Empty(Identifier[a]) Identifier[b])"},
							{"-a mod b", "Mod(Negative(Identifier[a]) Identifier[b])"},
							{"a/b*c", "Mult(Div(Identifier[a] Identifier[b]) Identifier[c])"},
							{"a div b % c", "Mod(Div(Identifier[a] Identifier[b]) Identifier[c])"},
							{"a - - b", "Minus(Identifier[a] Negative(Identifier[b]))"},
							{"a-1", "Minus(Identifier[a] Integer[1])"},
							{"a+-b", "Plus(Identifier[a] Negative(Identifier[b]))"},
							{"a * -b", "Mult(Identifier[a] Negative(Identifier[b]))"},
							{"a eq not b", "Equal(Identifier[a] Not(Identifier[b]))"},
							{"a<-b", "LessThan(Identifier[a] Negative(Identifier[b]))"},
							{"a ? b : c ? d : e", "Choice(Identifier[a] Identifier[b] Choice(Identifier[c] Identifier[d] Identifier[e]))"},
							{"a ? b ? c : d : e", "Choice(Identifier[a] Choice(Identifier[b] Identifier[c] Identifier[d]) Identifier[e])"},
							{"a == b ? c : d", "Choice(Equal(Identifier[a] Identifier[b]) Identifier[c] Identifier[d])"},
							{"a || b && c", "Or(Identifier[a] And(Identifier[b] Identifier[c]))"},
							{"a and b or c and d", "Or(And(Identifier[a] Identifier[b]) And(Identifier[c] Identifier[d]))"},
							{"!not a", "Not(Not(Identifier[a]))"},
							{"empty empty a", "Empty(Empty(Identifier[a]))"},
							{"-a.b", "Negative(Value(Identifier[a] DotSuffix[b]))"},
							{"- a . b ( 1 )", "Negative(Value(Identifier[a] DotSuffix[b](MethodArguments(Integer[1]))))"},
							{"(a.b).c", "Value(Value(Identifier[a] DotSuffix[b]) DotSuffix[c])"},
							{"((a))", "Identifier[a]"},
							{"1.eq 2", "Equal(FloatingPoint[1.] Integer[2])"},
							{"f(1).x", "Value(Function[f](MethodArguments(Integer[1])) DotSuffix[x])"},
							{"'a'.length()", "Value(String[a] DotSuffix[length](MethodArguments))"},
							{"true.x", "Value(True DotSuffix[x])"},
							{"a[b.c]", "Value(Identifier[a] BracketSuffix(Value(Identifier[b] DotSuffix[c])))"},
							{"a ? b : c.d(1)", "Choice(Identifier[a] Identifier[b] Value(Identifier[c] DotSuffix[d](MethodArguments(Integer[1]))))"},
							{"a ? (b) : c(1)", "Choice(Identifier[a] Identifier[b] Function[c](MethodArguments(Integer[1])))"},
							{"#a.$b._c", "Value(Identifier[#a] DotSuffix[$b] DotSuffix[_c])"},
							{"andy or ltx", "Or(Identifier[andy] Identifier[ltx])"},
							{"TRUE", "Identifier[TRUE]"},
							{"007", "Integer[007]"},
							{".5e1 + 1E+2", "Plus(FloatingPoint[.5e1] FloatingPoint[1E+2])"},
							{"a and(b)", "And(Identifier[a] Identifier[b])"}};
		List<Executable> checks = new ArrayList<>(cases.length);
		for (String[] c : cases) {
			String text = c[0];
			String expected = c[1];
			checks.add(() -> {
				Reading reading = ExpresslyShape.expressly(text);
				assertAll(() -> assertEquals(expected, ExpresslyShape.shape(parse(text)).toString(), text),
							() -> assertEquals(expected, String.valueOf(reading.shape()), "Expressly " + text));
			});
		}
		assertAll(checks);
	}

	/**
	 * A refusal: the text, the rule, the offset and length of the span, the replacement, and whether Expressly parses
	 * the text (when it does, the form must be one the gate refuses on purpose).
	 *
	 * @param text the expression
	 * @param rule the rule's code
	 * @param offset the offset
	 * @param length the length
	 * @param replacement the replacement, or {@code null}
	 * @param elParses whether Expressly parses the text
	 */
	private record Refusal(String text, String rule, int offset, int length, String replacement, boolean elParses) {
	}

	@Test
	@SuppressWarnings("java:S5961") // one case per refused form
	void refusesEachFormOutsideTheSubset() {
		List<Refusal> refusals = List.of(new Refusal("a; b", GateRules.SEMICOLON, 1, 1, null, true),
											new Refusal("f(a;b)", GateRules.SEMICOLON, 3, 1, null, true),
											new Refusal("a[b;c]", GateRules.SEMICOLON, 3, 1, null, true),
											new Refusal("a = b", GateRules.ASSIGNMENT, 2, 1, null, true),
											new Refusal("f(a=b)", GateRules.ASSIGNMENT, 3, 1, null, true),
											new Refusal("a[b=c]", GateRules.ASSIGNMENT, 3, 1, null, true),
											new Refusal("a => b", GateRules.ASSIGNMENT, 2, 1, null, false),
											new Refusal("a =< b", GateRules.ASSIGNMENT, 2, 1, null, false),
											new Refusal("x -> x", GateRules.LAMBDA, 2, 2, null, true),
											new Refusal("a.b(x->x)", GateRules.LAMBDA, 5, 2, null, true),
											new Refusal("a[x->x]", GateRules.LAMBDA, 3, 2, null, true),
											new Refusal("(a, b) -> a", GateRules.LAMBDA, 7, 2, null, true),
											new Refusal("{1, 2}", GateRules.COLLECTION_LITERAL, 0, 1, null, true),
											new Refusal("{'a': 1}", GateRules.COLLECTION_LITERAL, 0, 1, null, true),
											new Refusal("[1, 2]", GateRules.COLLECTION_LITERAL, 0, 1, null, true),
											new Refusal("f([1])", GateRules.COLLECTION_LITERAL, 2, 1, null, true),
											new Refusal("a[[1]]", GateRules.COLLECTION_LITERAL, 2, 1, null, true),
											new Refusal("ns:f(1)", GateRules.NAMESPACED_FUNCTION, 0, 4, null, true),
											new Refusal("x + fn : f (1)", GateRules.NAMESPACED_FUNCTION, 4, 6, null, true),
											new Refusal("a ? b : c(1)", GateRules.NAMESPACED_FUNCTION, 4, 1, "(b)", false),
											new Refusal("a ? -b:c(1)", GateRules.NAMESPACED_FUNCTION, 5, 1, "(b)", false),
											// a replacement only when the gate accepts the corrected text
											new Refusal("a ? b : c(1) : d", GateRules.NAMESPACED_FUNCTION, 4, 1, null, true),
											new Refusal("a ? b : c(1)(2)", GateRules.NAMESPACED_FUNCTION, 4, 1, null, false),
											new Refusal("a ? b : c(1) ? d : e(2)", GateRules.NAMESPACED_FUNCTION, 4, 1, null, false),
											new Refusal("a ? b : c(1) ? (d) : e(2)", GateRules.NAMESPACED_FUNCTION, 4, 1, "(b)", false),
											new Refusal("x ? a ? y : b : c(1)", GateRules.NAMESPACED_FUNCTION, 12, 1, "(b)", false),
											new Refusal("x ? f(b : c(1)) : d", GateRules.NAMESPACED_FUNCTION, 6, 5, null, true),
											new Refusal("f(1)(2)", GateRules.REPEATED_CALL, 4, 1, null, true),
											new Refusal("a.b(1)(2)", GateRules.REPEATED_CALL, 6, 1, null, false),
											new Refusal("a['b'](c)", GateRules.BRACKET_CALL, 6, 1, null, true),
											new Refusal("a[0] (c)", GateRules.BRACKET_CALL, 5, 1, null, true),
											new Refusal("bean.empty", GateRules.RESERVED_WORD, 4, 6, "['empty']", false),
											new Refusal("bean . not", GateRules.RESERVED_WORD, 5, 5, "['not']", false),
											new Refusal("bean.instanceof", GateRules.RESERVED_WORD, 4, 11, "['instanceof']", false),
											new Refusal("bean.true", GateRules.RESERVED_WORD, 4, 5, "['true']", false),
											new Refusal("a.empty()", GateRules.RESERVED_WORD, 1, 6, null, false),
											new Refusal("a.b.not(x)", GateRules.RESERVED_WORD, 3, 4, null, false),
											new Refusal("a . empty ( )", GateRules.RESERVED_WORD, 2, 7, null, false),
											new Refusal("a.empty b", GateRules.RESERVED_WORD, 1, 6, null, false),
											// the replacement would make the text longer than the limit
											new Refusal("a.empty" + " ".repeat(4089), GateRules.RESERVED_WORD, 1, 6, null, false),
											new Refusal("a instanceof b", GateRules.INSTANCEOF, 2, 10, null, false),
											new Refusal("instanceof", GateRules.INSTANCEOF, 0, 10, null, false),
											new Refusal("9223372036854775808", GateRules.WHOLE_LITERAL_RANGE, 0, 19, null, true),
											new Refusal("-9223372036854775808", GateRules.WHOLE_LITERAL_RANGE, 1, 19, null, true),
											new Refusal("a + 000099999999999999999999", GateRules.WHOLE_LITERAL_RANGE, 4, 24, null, true),
											new Refusal("'a\\n'", GateRules.STRING_ESCAPE, 2, 2, null, false),
											new Refusal("'a\\\"b'", GateRules.STRING_ESCAPE, 2, 2, null, false),
											new Refusal("\"a\\'b\"", GateRules.STRING_ESCAPE, 2, 2, null, false),
											new Refusal("'a\\u0041'", GateRules.STRING_ESCAPE, 2, 2, null, false),
											new Refusal("x + 'abc", GateRules.UNTERMINATED_STRING, 4, 4, null, false),
											new Refusal("'a\\'", GateRules.UNTERMINATED_STRING, 0, 4, null, false),
											new Refusal("a & b", GateRules.ILLEGAL_CHARACTER, 2, 1, null, false),
											new Refusal("a | b", GateRules.ILLEGAL_CHARACTER, 2, 1, null, false),
											new Refusal("a @ b", GateRules.ILLEGAL_CHARACTER, 2, 1, null, false),
											new Refusal("a\u00a0+ b", GateRules.ILLEGAL_CHARACTER, 1, 1, null, false),
											new Refusal("a\f+ b", GateRules.ILLEGAL_CHARACTER, 1, 1, null, false),
											new Refusal("a\\b", GateRules.ILLEGAL_CHARACTER, 1, 1, null, false),
											new Refusal("price€", GateRules.ILLEGAL_CHARACTER, 5, 1, null, false),
											new Refusal("a + \ud83d\ude00", GateRules.ILLEGAL_CHARACTER, 4, 2, null, false),
											new Refusal("a ${b}", GateRules.NESTED_EXPRESSION, 2, 2, null, false),
											new Refusal("a$ {b}", GateRules.COLLECTION_LITERAL, 3, 1, null, false),
											new Refusal("'x' + #{b}", GateRules.NESTED_EXPRESSION, 6, 2, null, false),
											new Refusal("a }", GateRules.STRAY_BRACE, 2, 1, null, true),
											new Refusal("'}' } + '{'", GateRules.STRAY_BRACE, 4, 1, null, true),
											new Refusal("a b", GateRules.TRAILING_TEXT, 2, 1, null, false),
											new Refusal("a)", GateRules.TRAILING_TEXT, 1, 1, null, false),
											new Refusal("'a' 'b'", GateRules.TRAILING_TEXT, 4, 3, null, false),
											new Refusal("a.1", GateRules.TRAILING_TEXT, 1, 2, null, false),
											new Refusal("(x)(y)", GateRules.TRAILING_TEXT, 3, 1, null, false),
											new Refusal("a +", GateRules.SYNTAX, 3, 0, null, false),
											new Refusal("(a", GateRules.SYNTAX, 2, 0, null, false),
											new Refusal("f(,)", GateRules.SYNTAX, 2, 1, null, false),
											new Refusal("f(a,)", GateRules.SYNTAX, 4, 1, null, false),
											new Refusal("a.", GateRules.SYNTAX, 2, 0, null, false),
											new Refusal("a..b", GateRules.SYNTAX, 2, 1, null, false),
											new Refusal("a.(b)", GateRules.SYNTAX, 2, 1, null, false),
											new Refusal("a[]", GateRules.SYNTAX, 2, 1, null, false),
											new Refusal("+a", GateRules.SYNTAX, 0, 1, null, false),
											new Refusal("empty", GateRules.SYNTAX, 5, 0, null, false),
											new Refusal("a ? b", GateRules.SYNTAX, 5, 0, null, false),
											new Refusal("", GateRules.SYNTAX, 0, 0, null, false),
											new Refusal(" \t\r\n", GateRules.SYNTAX, 4, 0, null, false),
											new Refusal("a".repeat(4097), GateRules.TOO_LONG, 0, 4097, null, true),
											new Refusal("(".repeat(65) + 'a' + ")".repeat(65), GateRules.TOO_DEEP, 64, 1, null, true),
											new Refusal("1" + "+1".repeat(128), GateRules.TOO_DEEP, 255, 1, null, true),
											new Refusal("a" + ".a".repeat(128), GateRules.TOO_DEEP, 256, 1, null, true));
		List<Executable> checks = new ArrayList<>(refusals.size() + 1);
		Set<String> rules = new HashSet<>();
		for (Refusal refusal : refusals) {
			String text = refusal.text();
			String rule = refusal.rule();
			rules.add(rule);
			checks.add(() -> {
				GateProblem problem = refuse(text);
				String message = problem.message();
				String label = text.length() > 40 ? text.substring(0, 40) + "..." : text;
				assertAll(() -> assertEquals(rule, problem.rule(), label),
							() -> assertEquals(refusal.offset(), problem.offset(), "offset " + label),
							() -> assertEquals(refusal.length(), problem.length(), "length " + label),
							() -> assertEquals(refusal.replacement(), problem.replacement(), "replacement " + label),
							() -> assertEquals(Boolean.valueOf(refusal.elParses()), Boolean.valueOf(ExpresslyShape.expressly(text).parses()),
												"Expressly parses " + label),
							() -> assertTrue(message.startsWith("At line " + problem.line() + ", column " + problem.column() + ": "), message),
							() -> assertFalse(problem.found().isEmpty(), "found " + label),
							() -> assertFalse(problem.expected().isEmpty(), "expected " + label));
			});
		}
		checks.add(() -> assertEquals(SYNTAX_RULES, rules, "every syntax rule has a refusal"));
		assertAll(checks);
	}

	@Test
	void givesThePositionAndTheWholeReplacementInTheMessage() {
		GateProblem choice = refuse("a ? b : c(1)");
		GateProblem reserved = refuse("bean.lines[0].empty");
		GateProblem multiLine = refuse("bean.a +\n  bean.b ;");
		GateProblem end = refuse("f(1,");
		assertAll(() -> assertEquals("At line 1, column 5: EL reads `b : c(` as the function `c` of the namespace `b`, not as the end of the " +
										"middle of `?:`. Put the middle in parentheses. Write `a ? (b) : c(1)`.",
										choice.message()),
					() -> assertEquals("At line 1, column 14: `empty` is a reserved word in EL, so it cannot follow a dot; brackets read the " +
										"property. Write `bean.lines[0]['empty']`.",
										reserved.message()),
					() -> assertEquals(2, multiLine.line()),
					() -> assertEquals(10, multiLine.column()),
					() -> assertEquals("At line 2, column 10: `;` separates statements in EL, and an expression is one statement.", multiLine.message()),
					() -> assertEquals(GateSyntaxException.END, end.found()),
					() -> assertEquals("a value", end.expected()),
					() -> assertEquals("At line 1, column 5: the expression ends where a value was expected.", end.message()));
	}

	@Test
	void offersAReplacementOnlyWhenTheGateAcceptsIt() {
		GateProblem call = refuse("a.empty()");
		GateProblem chained = refuse("a ? b : c(1) : d");
		GateProblem greater = refuse("a => b");
		GateProblem less = refuse("a =< b");
		GateProblem equal = refuse("a = b");
		assertAll(() -> assertEquals("At line 1, column 2: `empty` is a reserved word in EL, so it cannot follow a dot, and no expression can " +
										"call a method with that name.",
										call.message()),
					() -> assertEquals("a method name that is not a reserved word", call.expected()),
					() -> assertEquals("At line 1, column 5: EL reads `b : c(` as the function `c` of the namespace `b`, not as the end of the " +
										"middle of `?:`. Put the middle in parentheses.",
										chained.message()),
					() -> assertEquals("At line 1, column 3: `=` assigns a value in EL, which is not allowed. To compare, `>=` and `<=` are " +
										"written with the `=` second.",
										greater.message()),
					() -> assertEquals(greater.message(), less.message().replace("=<", "=>")),
					() -> assertEquals(">= or <= to compare", less.expected()),
					() -> assertEquals("At line 1, column 3: `=` assigns a value in EL, which is not allowed. To compare, use `==`.",
										equal.message()));
	}

	@Test
	void escapesAndCutsWhatTheMessageEchoes() {
		String longName = "n".repeat(100);
		GateProblem bell = refuse("a\u0007b");
		GateProblem format = refuse("a '\u202e' c");
		GateProblem escape = refuse("'a\\\nb'");
		GateProblem trailing = refuse("a " + longName);
		GateProblem number = refuse("1".repeat(200));
		GateProblem corrected = refuse("x ? b : c('\u0007\n')");
		String cut = "n".repeat(GateSyntaxException.MAX_SHOWN) + "\u2026";
		assertAll(() -> assertEquals("At line 1, column 2: EL does not accept the character U+0007 here.", bell.message()),
					() -> assertEquals("<U+0007>", bell.found()),
					() -> assertEquals("At line 1, column 3: found `'<U+202E>'` where an operator or the end of the expression was expected.",
										format.message()),
					() -> assertEquals("'<U+202E>'", format.found()),
					() -> assertTrue(escape.message().startsWith("At line 1, column 3: `\\<U+000A>` is not an escape EL accepts"), escape.message()),
					() -> assertEquals(cut, trailing.found()),
					() -> assertEquals("At line 1, column 3: found `" + cut + "` where an operator or the end of the expression was expected.",
										trailing.message()),
					() -> assertEquals(GateSyntaxException.MAX_SHOWN + 1, number.found().length()),
					() -> assertEquals("(b)", corrected.replacement()),
					() -> assertTrue(corrected.message().endsWith(" Write `x ? (b) : c('<U+0007><U+000A>')`."), corrected.message()),
					() -> assertEquals("a\ud83d\ude00", GateSyntaxException.shown("a\ud83d\ude00")),
					() -> assertEquals("<U+D83D>", GateSyntaxException.shown("\ud83d")),
					() -> assertEquals("n".repeat(GateSyntaxException.MAX_SHOWN - 1) + "\u2026",
										GateSyntaxException.shown("n".repeat(GateSyntaxException.MAX_SHOWN - 1) + "\ud83d\ude00x")),
					() -> assertEquals("n".repeat(GateSyntaxException.MAX_SHOWN), GateSyntaxException.shown("n".repeat(GateSyntaxException.MAX_SHOWN))));
	}

	@Test
	void refusesWithoutAStackTrace() {
		String deep = "(".repeat(70);
		GateSyntaxException refusal = assertThrows(GateSyntaxException.class, () -> ExpressionParser.parse(deep));
		assertAll(() -> assertEquals(0, refusal.getStackTrace().length),
					() -> assertEquals(refusal.getProblem().message(), refusal.getMessage()));
	}

	@Test
	void limitsTheLength() {
		String longest = "'" + "x".repeat(ExpressionTokenizer.MAX_LENGTH - 2) + "'";
		assertAll(() -> assertEquals(ExpressionTokenizer.MAX_LENGTH, longest.length()),
					() -> assertEquals(new Node.StringLiteral(0, 4096, 0, "x".repeat(4094)), parse(longest)),
					() -> assertEquals(GateRules.TOO_LONG, refuse(longest + ' ').rule()),
					() -> assertEquals("At line 1, column 1: the expression has 4097 characters, and at most 4096 are allowed.",
										refuse(longest + ' ').message()));
	}

	/**
	 * The shapes that nest, each of a given depth and evaluable by EL with {@code a} a list holding {@code 0L}.
	 *
	 * @return the shapes by name
	 */
	private static Map<String, IntFunction<String>> nestingShapes() {
		return Map.of("parentheses", n -> "(".repeat(n) + "1" + ")".repeat(n),
						"brackets", n -> "a[".repeat(n) + "0" + "]".repeat(n),
						"method calls", n -> "''.concat(".repeat(n) + "''" + ")".repeat(n),
						"minus", n -> "-".repeat(n) + "1",
						"not", n -> "! not ".repeat(n / 2) + "!".repeat(n % 2) + "true",
						"empty", n -> "empty ".repeat(n) + "a",
						"conditional middles", n -> "true ? ".repeat(n) + "1" + " : 2".repeat(n),
						"conditional chains", n -> "false ? 0 : ".repeat(n) + "1",
						"mixed", n -> "(-a[".repeat(n / 3) + "-".repeat(n % 3) + "0" + "])".repeat(n / 3));
	}

	/**
	 * The chains the parser builds by iteration, each of a given height, evaluable by EL with {@code m} a map whose
	 * {@code a} and {@code 0} are itself, {@code l} a list holding itself, and {@code s} a string.
	 *
	 * @return the shapes by name
	 */
	private static Map<String, IntFunction<String>> chainShapes() {
		String parentheses = "(".repeat(ExpressionParser.MAX_DEPTH);
		String closing = ")".repeat(ExpressionParser.MAX_DEPTH);
		int enclosing = ExpressionParser.MAX_DEPTH - 1; // the chained calls' argument lists are the deepest level
		String calls = "''.concat(".repeat(enclosing);
		String[] links = {".a", "['a']", "[0]", ".get('a')"};
		return Map.of("binary", n -> "1" + "+1".repeat(n - 1),
						"concatenation", n -> "1" + "+=1".repeat(n - 1),
						"property", n -> "m" + ".a".repeat(n - 1),
						"index", n -> "l" + "[0]".repeat(n - 1),
						"method calls", n -> "s" + ".trim()".repeat(n - 1),
						"mixed suffixes", n -> {
							StringBuilder result = new StringBuilder("m");
							for (int i = 1; i < n; i++) {
								result.append(links[i % links.length]);
							}
							return result.toString();
						},
						"binary in the deepest parentheses", n -> parentheses + "1" + "+1".repeat(n - 1) + closing,
						"calls chained in the deepest calls", n -> calls + "''" + ".concat('')".repeat(n - 1 - enclosing) + ")".repeat(enclosing));
	}

	@Test
	void limitsTheHeightOfEveryChain() {
		List<Executable> checks = new ArrayList<>();
		chainShapes().forEach((name, shape) -> {
			String highest = shape.apply(ExpressionParser.MAX_HEIGHT);
			String over = shape.apply(ExpressionParser.MAX_HEIGHT + 1);
			checks.add(() -> assertNotNull(parse(highest), name));
			checks.add(() -> {
				GateProblem problem = refuse(over);
				String message = problem.message();
				assertAll(() -> assertEquals(GateRules.TOO_DEEP, problem.rule(), name),
							() -> assertTrue(message.contains("more than 128 levels deep at `"), message));
			});
		});
		// the first node too high, in the order the parser builds them: the 128th `+` of a chain, wherever the chain ends
		String chain = "1" + "+1".repeat(300);
		checks.add(() -> assertEquals(1 + 2 * 127, refuse(chain).offset()));
		checks.add(() -> assertEquals("At line 1, column 256: the expression is more than 128 levels deep at `+`: each operator, `.name`, call, " +
										"`[...]`, prefix operator and `?:` adds a level to what it applies to.",
										refuse(chain).message()));
		// siblings do not add up: a chain on each side of `?:`
		String half = "1" + "+1".repeat(ExpressionParser.MAX_HEIGHT - 2);
		checks.add(() -> assertNotNull(parse("true ? " + half + " : " + half)));
		assertAll(checks);
	}

	@Test
	void computesTheRecordMethodsAsRecordsDo() {
		Node tree = parse("f(a.b['c'][0].m(1, -x), y ? 'p' : null) + 2.5 == true");
		Node again = parse("f(a.b['c'][0].m(1, -x), y ? 'p' : null) + 2.5 == true");
		Node deepChange = parse("f(a.b['c'][0].m(1, -z), y ? 'p' : null) + 2.5 == true");
		Node.Identifier a = new Node.Identifier(0, 1, 0, "a");
		Node.Property dotted = new Node.Property(0, 3, 2, a, "b", false);
		Node.FunctionCall one = new Node.FunctionCall(0, 4, 0, "f", List.of(a));
		Node.FunctionCall two = new Node.FunctionCall(0, 4, 0, "f", List.of(a, a));
		Node.Index index = new Node.Index(0, 3, 2, a, a);
		String small = "Unary[start=0, end=4, offset=0, operator=-, operand=Property[start=1, end=4, offset=3, target=Identifier[start=1, end=2, " +
						"offset=1, name=a], name=b, bracketed=false]]";
		assertAll(() -> assertEquals(recordText(tree), tree.toString()),
					() -> assertEquals(small, parse("-a.b").toString()),
					() -> assertEquals("FunctionCall[start=0, end=4, offset=0, name=f, arguments=[Identifier[start=0, end=1, offset=0, name=a], " +
										"Identifier[start=0, end=1, offset=0, name=a]]]",
										two.toString()),
					() -> assertEquals("FunctionCall[start=0, end=3, offset=0, name=f, arguments=[]]",
										new Node.FunctionCall(0, 3, 0, "f", List.of()).toString()),
					() -> assertEquals(tree, again),
					() -> assertEquals(tree.hashCode(), again.hashCode()),
					() -> assertTrue(NodeMethods.sameTree(tree, tree)),
					() -> assertNotEquals(tree, deepChange),
					() -> assertNotEquals(dotted, new Node.Property(0, 3, 2, a, "b", true)),
					() -> assertNotEquals(dotted, new Node.Property(0, 3, 2, a, "c", false)),
					() -> assertNotEquals(dotted, new Node.Property(1, 3, 2, a, "b", false)),
					() -> assertNotEquals(one, two),
					() -> assertNotEquals(two, one),
					() -> assertNotEquals(index, new Node.Index(0, 3, 2, a, new Node.Identifier(0, 1, 0, "b"))),
					() -> assertFalse(NodeMethods.sameTree(index, new Node.Binary(0, 3, 2, "+", a, a))),
					() -> assertFalse(NodeMethods.sameTree(dotted, null)),
					() -> assertFalse(NodeMethods.sameTree(dotted, "a.b")),
					() -> assertEquals(new java.util.HashSet<>(List.of(tree)), new java.util.HashSet<>(List.of(again))),
					() -> assertEquals(sameKinds(a), sameKinds(new Node.Identifier(0, 1, 0, "a"))));
	}

	/**
	 * Makes one node of every kind that holds others, and returns their hash codes.
	 *
	 * @param leaf the node they hold
	 * @return the hash codes, in a fixed order
	 */
	private static List<Integer> sameKinds(Node leaf) {
		List<Node> nodes = List.of(new Node.Property(0, 3, 2, leaf, "b", false),
									new Node.Index(0, 3, 1, leaf, leaf),
									new Node.MethodCall(0, 5, 2, leaf, "m", List.of(leaf)),
									new Node.FunctionCall(0, 4, 0, "f", List.of(leaf)),
									new Node.Unary(0, 2, 0, "-", leaf),
									new Node.Binary(0, 3, 1, "+", leaf, leaf),
									new Node.Conditional(0, 5, 1, leaf, leaf, leaf));
		List<Integer> result = new ArrayList<>(nodes.size());
		for (Node node : nodes) {
			result.add(Integer.valueOf(node.hashCode()));
		}
		return result;
	}

	/**
	 * Returns an object's text as a record's own {@code toString} gives it, by recursion over the components.
	 *
	 * @param value a record, a list or a value
	 * @return the text
	 */
	private static String recordText(Object value) {
		if (value instanceof Record node) {
			Class<?> type = node.getClass();
			StringBuilder result = new StringBuilder(type.getSimpleName()).append('[');
			java.lang.reflect.RecordComponent[] components = type.getRecordComponents();
			for (int i = 0; i < components.length; i++) {
				java.lang.reflect.RecordComponent component = components[i];
				try {
					result.append((i == 0) ? "" : ", ").append(component.getName()).append('=').append(recordText(component.getAccessor().invoke(node)));
				}
				catch (ReflectiveOperationException e) {
					throw new IllegalStateException(e);
				}
			}
			return result.append(']').toString();
		}
		if (value instanceof List<?> list) {
			StringBuilder result = new StringBuilder("[");
			for (int i = 0; i < list.size(); i++) {
				result.append((i == 0) ? "" : ", ").append(recordText(list.get(i)));
			}
			return result.append(']').toString();
		}
		return String.valueOf(value);
	}

	@Test
	void printsComparesAndHashesATreeOfAnyHeightOnHalfTheSmallStack() throws InterruptedException {
		// far higher than the parser allows: the records' methods must not depend on the height
		int height = 100_000;
		Node.Identifier leaf = new Node.Identifier(0, 1, 0, "a");
		Node first = tree(height, leaf);
		Node second = tree(height, leaf);
		Node different = tree(height, new Node.Identifier(0, 1, 0, "b"));
		String[] outcome = new String[1];
		Thread thread = new Thread(null, () -> {
			try {
				String text = first.toString();
				boolean right = first.equals(second) && (first.hashCode() == second.hashCode()) && text.equals(second.toString()) &&
									(! first.equals(different)) && text.startsWith(first.getClass().getSimpleName() + "[") && text.endsWith("name=a]]]");
				outcome[0] = right ? "ok" : "wrong";
			}
			catch (StackOverflowError e) {
				outcome[0] = e.toString();
			}
		}, "half small stack", HALF_SMALL_STACK);
		thread.start();
		thread.join();
		assertEquals("ok", outcome[0]);
	}

	/**
	 * Builds a tree of a given height from every kind of node that holds others, in turn.
	 *
	 * @param height the height
	 * @param leaf the deepest node
	 * @return the tree
	 */
	private static Node tree(int height, Node leaf) {
		Node result = leaf;
		for (int i = 1; i < height; i++) {
			int kind = i % 7;
			if (kind == 0) {
				result = new Node.Binary(0, 1, 0, "+", result, leaf);
			}
			else if (kind == 1) {
				result = new Node.Unary(0, 1, 0, "-", result);
			}
			else if (kind == 2) {
				result = new Node.Property(0, 1, 0, result, "p", (i % 2) == 0);
			}
			else if (kind == 3) {
				result = new Node.Index(0, 1, 0, result, leaf);
			}
			else if (kind == 4) {
				result = new Node.MethodCall(0, 1, 0, result, "m", List.of(leaf));
			}
			else if (kind == 5) {
				result = new Node.FunctionCall(0, 1, 0, "f", List.of(result));
			}
			else {
				result = new Node.Conditional(0, 1, 0, leaf, result, leaf);
			}
		}
		return result;
	}

	@Test
	void limitsTheNestingOfEveryConstructThatRecurses() {
		List<Executable> checks = new ArrayList<>();
		nestingShapes().forEach((name, shape) -> {
			String deepest = shape.apply(ExpressionParser.MAX_DEPTH);
			String over = shape.apply(ExpressionParser.MAX_DEPTH + 1);
			checks.add(() -> assertNotNull(parse(deepest), name));
			checks.add(() -> {
				GateProblem problem = refuse(over);
				String message = problem.message();
				assertAll(() -> assertEquals(GateRules.TOO_DEEP, problem.rule(), name),
							() -> assertTrue(message.contains("more than 64 levels"), message));
			});
		});
		checks.add(() -> assertNotNull(parse("f(".repeat(64) + "1" + ")".repeat(64))));
		checks.add(() -> assertEquals(GateRules.TOO_DEEP, refuse("f(".repeat(65) + "1" + ")".repeat(65)).rule()));
		// siblings do not add up: only the levels open at once count
		checks.add(() -> assertNotNull(parse(("(".repeat(64) + "1" + ")".repeat(64) + "+").repeat(10) + "1")));
		assertAll(checks);
	}

	@Test
	void runsTheDeepestAcceptedTextOnHalfTheDefaultStack() throws InterruptedException {
		// Expressly parses and evaluates by recursion and throws StackOverflowError on deep text (about 800
		// parentheses on an 8 MB main thread), and the typer recurses on the tree. What the gate
		// accepts must run on a 512 KB thread: the deepest text of each nesting shape and the highest of each chain parse in
		// the gate and in Expressly and evaluate in EL, and the highest trees print, compare and hash.
		Map<String, String> texts = new java.util.TreeMap<>();
		nestingShapes().forEach((name, shape) -> texts.put(name, shape.apply(ExpressionParser.MAX_DEPTH)));
		chainShapes().forEach((name, shape) -> texts.put(name + " chain", shape.apply(ExpressionParser.MAX_HEIGHT)));
		Map<String, String> outcomes = new java.util.TreeMap<>();
		Thread thread = new Thread(null, () -> texts.forEach((name, text) -> outcomes.put(name, run(text) + ", " + records(text))), "small stack", SMALL_STACK);
		thread.start();
		thread.join();
		List<Executable> checks = new ArrayList<>();
		texts.forEach((name, text) -> checks.add(() -> assertEquals("ok, ok", outcomes.get(name), name + " (" + text.length() + " characters)")));
		checks.add(() -> assertEquals(17, texts.size()));
		assertAll(checks);
	}

	/**
	 * Parses a text with the gate and with Expressly, and evaluates it with EL, where {@code a} is a list holding
	 * {@code 0L}, {@code m} a map whose {@code a} and {@code 0} are itself, {@code l} a list holding itself, and
	 * {@code s} a string.
	 *
	 * @param text the expression
	 * @return {@code ok}, or what failed
	 */
	@SuppressWarnings("java:S1181") // a StackOverflowError is what the test looks for
	private static String run(String text) {
		try {
			ExpressionParser.parse(text);
			org.glassfish.expressly.parser.ELParser.parse("${" + text + '}');
			Map<Object, Object> map = new java.util.HashMap<>();
			map.put("a", map);
			map.put(Long.valueOf(0), map);
			List<Object> list = new ArrayList<>();
			list.add(list);
			ELProcessor processor = new ELProcessor();
			processor.defineBean("a", List.of(Long.valueOf(0)));
			processor.defineBean("m", map);
			processor.defineBean("l", list);
			processor.defineBean("s", "x");
			processor.eval(text);
			return "ok";
		}
		catch (Throwable t) {
			return t.toString();
		}
	}

	/**
	 * Parses a text twice and prints, compares and hashes the two trees, whose records recurse on their children.
	 *
	 * @param text the expression
	 * @return {@code ok}, or what failed
	 */
	@SuppressWarnings("java:S1181") // a StackOverflowError is what the test looks for
	private static String records(String text) {
		try {
			Node first = ExpressionParser.parse(text);
			Node second = ExpressionParser.parse(text);
			boolean same = first.equals(second) && (first.hashCode() == second.hashCode()) && first.toString().equals(second.toString());
			return same ? "ok" : "the two trees differ";
		}
		catch (Throwable t) {
			return t.toString();
		}
	}

	@Test
	void acceptsTheCharactersExpresslyAcceptsInEveryPosition() {
		// every character of the BMP alone, between two names and after a backslash in a string; the first 1024 after a
		// name, after a dot, after a number, in strings and after a backslash in a double-quoted string
		String[] templates = {"%s", "a%sb", "'\\%s'", "a%s", "a.%s", "1%s", "'%s'", "\"%s\"", "\"\\%s\""};
		List<String> differences = new ArrayList<>();
		for (int t = 0; t < templates.length; t++) {
			String template = templates[t];
			for (int c = 0, last = (t < 3) ? 0xFFFF : 0x3FF; c <= last; c++) {
				String text = template.replace("%s", String.valueOf((char) c));
				String difference = compare(text);
				if (difference != null) {
					differences.add(String.format("U+%04X in %s: %s", Integer.valueOf(c), template, difference));
				}
			}
		}
		assertEquals(List.of(), differences.subList(0, Math.min(20, differences.size())), differences.size() + " differences");
	}

	/**
	 * Compares the gate's reading of a text with Expressly's.
	 *
	 * @param text the expression
	 * @return {@code null} when they agree, otherwise both readings
	 */
	static String compare(String text) {
		Reading reading = ExpresslyShape.expressly(text);
		try {
			String gate = ExpresslyShape.shape(ExpressionParser.parse(text)).toString();
			String el = String.valueOf(reading.shape());
			return gate.equals(el) ? null : "gate " + gate + ", Expressly " + el;
		}
		catch (GateSyntaxException e) {
			String rule = e.getProblem().rule();
			return (reading.parses() && (! ExpressionParserCorpusTest.REFUSED_FORMS.contains(rule))) ?
					"gate refuses (" + rule + "), Expressly " + (reading.composite() ? "parses more than one expression" : reading.shape()) :
					null;
		}
	}

	@Test
	void readsNumbersAsExpresslyDoes() {
		assertAll(() -> assertEquals(new Node.WholeLiteral(0, 19, 0, "9223372036854775807"), parse("9223372036854775807")),
					() -> assertEquals(new Node.WholeLiteral(0, 20, 0, "09223372036854775807"), parse("09223372036854775807")),
					() -> assertEquals(new Node.WholeLiteral(0, 1, 0, "0"), parse("0")),
					() -> assertEquals(new Node.DecimalLiteral(0, 4, 0, "1.e2"), parse("1.e2")),
					() -> assertEquals(new Node.DecimalLiteral(0, 2, 0, "5."), parse("5.")),
					() -> assertEquals(GateRules.TRAILING_TEXT, refuse("1e").rule()),
					() -> assertEquals(GateRules.TRAILING_TEXT, refuse("1e+").rule()),
					() -> assertEquals(GateRules.TRAILING_TEXT, refuse("1_000").rule()),
					() -> assertEquals(GateRules.TRAILING_TEXT, refuse("0x10").rule()),
					() -> assertEquals(GateRules.TRAILING_TEXT, refuse("1L").rule()),
					() -> assertNull(compare("1..2")),
					() -> assertNull(compare("1.5.x")),
					() -> assertNull(compare("1 .eq 2")));
	}

	@Test
	void keepsKeywordsFromNames() {
		List<Executable> checks = new ArrayList<>();
		for (String keyword : List.of("and", "or", "not", "eq", "ne", "lt", "gt", "le", "ge", "div", "mod", "empty", "instanceof", "true",
										"false", "null")) {
			for (String text : List.of(keyword, "a." + keyword, "a. " + keyword + "()", keyword + "(1)", "a['" + keyword + "']", keyword + "x",
										"x" + keyword, "a." + keyword + "x", "#" + keyword)) {
				checks.add(() -> assertNull(compare(text), text));
			}
			checks.add(() -> {
				Node.Property property = (Node.Property) parse("a['" + keyword + "']");
				assertEquals(keyword, property.name());
			});
		}
		assertAll(checks);
	}

	@Test
	void refusesBrokenTextOnlyWithGateSyntaxException() {
		// a parser fault would show as another exception
		List<Executable> checks = new ArrayList<>();
		for (String text : List.of("'", "\"", "\\", "a.", "a[", "a(", "f(", "?", ":", "#{", "${", "a ?", "a ? b :", "-", "!", "empty", "'\\")) {
			checks.add(() -> assertNotNull(assertThrows(GateSyntaxException.class, () -> ExpressionParser.parse(text), text).getProblem(), text));
		}
		assertAll(checks);
	}
}
