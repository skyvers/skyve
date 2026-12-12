package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.Set;
import java.util.stream.Stream;

import javax.xml.XMLConstants;
import javax.xml.parsers.DocumentBuilder;
import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.w3c.dom.NamedNodeMap;

/**
 * The EL gate's corpus test: every text of the corpus that the gate's parser accepts
 * parses in Expressly, the EL implementation Skyve ships, to the same tree shape, and every text it refuses either
 * fails to parse in Expressly or uses a form the gate refuses on purpose ({@link #REFUSED_FORMS}). Each accepted tree's
 * spans and offsets are checked too: each node's span parses by itself to the same shape.
 *
 * <p>The corpus is read when the test runs:
 * <ul>
 * <li>this class's own hostile cases ({@link #ownCases()});</li>
 * <li>every probe of Expressly 6.0.0 run while the gate was built, kept in {@code expressly-probes.txt}
 * 		({@code <NL>}, {@code <TAB>} and {@code <0x0c>} stand for a new line, a tab and a form feed);</li>
 * <li>every Java string literal of the expression tests in {@code src/test/java/org/skyve/impl/bind} and below (the
 * 		gate's tests included), and every <code>{el:}</code> and <code>{rtel:}</code> body in them;</li>
 * <li>every <code>{el:}</code> and <code>{rtel:}</code> body of skyve-war's metadata, read from
 * 		{@code ../skyve-war/src/main/java}.</li>
 * </ul>
 * A source the test cannot read fails it, and each source must give at least as many texts as it gave when the test was
 * written, so that a moved folder cannot pass for an empty one.
 */
@SuppressWarnings("static-method")
class ExpressionParserCorpusTest {
	/**
	 * The rules for forms Expressly parses that the gate refuses all the same: statements, assignment, lambdas,
	 * collection literals, functions from a namespace, repeated calls, calls on brackets, nested and stray braces, a
	 * whole literal EL fails on only when it runs, and the limits.
	 */
	static final Set<String> REFUSED_FORMS = Set.of(GateRules.SEMICOLON,
													GateRules.ASSIGNMENT,
													GateRules.LAMBDA,
													GateRules.COLLECTION_LITERAL,
													GateRules.NAMESPACED_FUNCTION,
													GateRules.REPEATED_CALL,
													GateRules.BRACKET_CALL,
													GateRules.NESTED_EXPRESSION,
													GateRules.STRAY_BRACE,
													GateRules.WHOLE_LITERAL_RANGE,
													GateRules.TOO_LONG,
													GateRules.TOO_DEEP);

	/** The expression tests, whose string literals are in the corpus. */
	private static final Path EXPRESSION_TESTS = Path.of("src/test/java/org/skyve/impl/bind");

	/** skyve-war's metadata, whose expressions are in the corpus. */
	private static final Path SKYVE_WAR = Path.of("../skyve-war/src/main/java");

	/** The prefixes of the expressions in metadata and test literals. */
	private static final List<String> PREFIXES = List.of("{el:", "{rtel:");

	/** The names the generators use. */
	private static final String[] NAMES = {"a", "b", "bean", "x1", "$", "#a", "_b", "é", "日本", "a٣", "TRUE", "andy", "emptyx", "Decimal2"};

	/** The tokens the random generator strings together, hostile ones included. */
	private static final String[] TOKENS = {"a", "b", "f", "bean", "x1", "$", "#", "#a", "_", "é", "日", "٣", "true", "false", "null", "empty",
											"not", "and", "or", "eq", "ne", "lt", "gt", "le", "ge", "div", "mod", "instanceof", "0", "1", "42",
											"007", "9223372036854775807", "9223372036854775808", "1.5", "1.", ".5", "1e3", "1E+2", "1e", "'s'",
											"\"d\"", "'a\\'b'", "'a\\\\'", "'a\\nb'", "'}'", "'${a}'", "''", ".", "(", ")", "[", "]", ":", ",", "?",
											"+", "-", "*", "/", "%", "+=", "==", "!=", "<", ">", "<=", ">=", "&&", "||", "!", "=", "->", ";", "{",
											"}", "${", "#{", "&", "|", "@", "\\", "`", " ", "\t", "\n", "\r", "\f", " ", "€", "ª", "😀"};

	/** The binary operators, every spelling. */
	private static final String[] BINARY = {"+", "-", "*", "/", "div", "%", "mod", "+=", "==", "eq", "!=", "ne", "<", "lt", ">", "gt", "<=",
											"le", ">=", "ge", "&&", "and", "||", "or"};

	/** The prefix operators, every spelling. */
	private static final String[] UNARY = {"-", "!", "not", "empty"};

	/** Whitespace between generated tokens. */
	private static final String[] SPACE = {" ", " ", "  ", "\t", "\n", "\r\n"};

	@Test
	void everyCorpusTextParsesAsExpresslyDoes() throws Exception {
		Map<String, String> corpus = new LinkedHashMap<>(); // text -> where it came from
		List<String> own = ownCases();
		List<String> probes = probes();
		add(corpus, own, "own case");
		add(corpus, probes, "Expressly probe");
		List<String> literals = new ArrayList<>();
		try (Stream<Path> files = Files.walk(EXPRESSION_TESTS)) {
			for (Path file : files.filter(f -> f.toString().endsWith(".java")).toList()) {
				for (String literal : javaStringLiterals(Files.readString(file))) {
					literals.add(literal);
					literals.addAll(expressions(literal));
				}
			}
		}
		add(corpus, literals, "test literal");
		List<String> metadata = new ArrayList<>();
		try (Stream<Path> files = Files.walk(SKYVE_WAR)) {
			DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
			factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_DTD, "");
			factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_SCHEMA, "");
			DocumentBuilder builder = factory.newDocumentBuilder();
			for (Path file : files.filter(f -> f.toString().endsWith(".xml")).toList()) {
				collectExpressions(builder.parse(file.toFile()), metadata);
			}
		}
		add(corpus, metadata, "skyve-war metadata");

		List<Executable> checks = new ArrayList<>(corpus.size() + 4);
		checks.add(() -> assertTrue(own.size() >= 500, own.size() + " own cases"));
		checks.add(() -> assertEquals(518, probes.size(), "Expressly probes"));
		checks.add(() -> assertTrue(literals.size() >= 1500, literals.size() + " test literals"));
		checks.add(() -> assertTrue(metadata.size() >= 480, metadata.size() + " skyve-war expressions (492 when the test was written)"));
		corpus.forEach((text, source) -> checks.add(() -> assertNull(check(text), () -> source + ": " + text)));
		assertAll(checks);
	}

	@Test
	void fuzzedTextParsesAsExpresslyDoes() {
		// random and mutated text through both parsers: the gate must never accept what Expressly refuses or reads
		// differently, nor refuse for a reason other than the refused list what Expressly parses
		List<String> seeds = new ArrayList<>(probes());
		seeds.addAll(ownCases());
		Random random = new Random(20261212L);
		int cases = 30_000;
		int accepted = 0;
		int grammarAccepted = 0;
		List<String> differences = new ArrayList<>();
		for (int i = 0; i < cases; i++) {
			int kind = i % 3;
			String text = switch (kind) {
				case 0 -> randomTokens(random);
				case 1 -> mutate(seeds.get(random.nextInt(seeds.size())), random);
				default -> generate(random, 0);
			};
			String difference = check(text);
			if (difference != null) {
				differences.add(text + " => " + difference);
			}
			else if (ExpresslyShape.expressly(text).shape() != null) {
				accepted++;
				if (kind == 2) {
					grammarAccepted++;
				}
			}
		}
		int all = accepted;
		int grammar = grammarAccepted;
		assertAll(() -> assertEquals(List.of(), differences.subList(0, Math.min(20, differences.size())), differences.size() + " differences"),
					() -> assertTrue(all >= cases / 5, all + " of " + cases + " parsed by Expressly"),
					() -> assertTrue(grammar >= cases / 6, grammar + " generated expressions parsed by Expressly"));
	}

	/**
	 * Checks one text: the gate and Expressly agree, and an accepted tree's spans are right.
	 *
	 * @param text the expression
	 * @return {@code null} when the text passes, otherwise why not
	 */
	@SuppressWarnings("java:S1181") // a parser fault of any kind is a finding
	static String check(String text) {
		try {
			String result = ExpressionParserTest.compare(text);
			if (result != null) {
				return result;
			}
			Node tree;
			try {
				tree = ExpressionParser.parse(text);
			}
			catch (GateSyntaxException e) {
				return problemPosition(text, e.getProblem());
			}
			return spans(text, tree);
		}
		catch (Throwable t) {
			return "the gate threw " + t;
		}
	}

	/**
	 * Checks a refusal's position.
	 *
	 * @param text the expression
	 * @param problem the refusal
	 * @return {@code null} when it is within the text, otherwise why not
	 */
	private static String problemPosition(String text, GateProblem problem) {
		int offset = problem.offset();
		int length = problem.length();
		boolean inside = (offset >= 0) && (length >= 0) && (offset + length <= text.length()) &&
							(problem.line() == GateProblem.line(text, offset)) && (problem.column() == GateProblem.column(text, offset));
		return inside ? null : "problem outside the text: " + problem;
	}

	/**
	 * Checks the spans and offsets of a tree: each node's span holds its children's, its offset points at its token, and
	 * its span's text parses by itself to the same shape.
	 *
	 * @param text the expression
	 * @param node the tree
	 * @return {@code null} when they are right, otherwise the first wrong node
	 */
	private static String spans(String text, Node node) {
		int start = node.start();
		int end = node.end();
		int offset = node.offset();
		if ((start < 0) || (start > offset) || (offset >= end) || (end > text.length()) || (! token(text, node))) {
			return "wrong span or offset: " + node;
		}
		Node alone;
		try {
			alone = ExpressionParser.parse(text.substring(start, end));
		}
		catch (GateSyntaxException e) {
			return "the span of " + node + " does not parse alone: " + e.getMessage();
		}
		if (! ExpresslyShape.shape(alone).equals(ExpresslyShape.shape(node))) {
			return "the span of " + node + " parses alone to " + alone;
		}
		for (Node child : ExpressionParserTest.children(node)) {
			if ((child.start() < start) || (child.end() > end)) {
				return "a child outside its parent: " + child + " in " + node;
			}
			String result = spans(text, child);
			if (result != null) {
				return result;
			}
		}
		return null;
	}

	/**
	 * Tests whether a node's offset points at its token.
	 *
	 * @param text the expression
	 * @param node the node
	 * @return {@code true} when it does
	 */
	private static boolean token(String text, Node node) {
		int offset = node.offset();
		if (node instanceof Node.StringLiteral) {
			char quote = text.charAt(offset);
			return ((quote == '\'') || (quote == '"')) && (text.charAt(node.end() - 1) == quote) && (offset == node.start());
		}
		String token;
		if (node instanceof Node.WholeLiteral whole) {
			token = whole.text();
		}
		else if (node instanceof Node.DecimalLiteral decimal) {
			token = decimal.text();
		}
		else if (node instanceof Node.BooleanLiteral bool) {
			token = String.valueOf(bool.value());
		}
		else if (node instanceof Node.NullLiteral) {
			token = "null";
		}
		else if (node instanceof Node.Identifier identifier) {
			token = identifier.name();
		}
		else if (node instanceof Node.Property property) {
			token = property.bracketed() ? "[" : property.name();
		}
		else if (node instanceof Node.Index) {
			token = "[";
		}
		else if (node instanceof Node.MethodCall call) {
			token = call.name();
		}
		else if (node instanceof Node.FunctionCall call) {
			token = call.name();
		}
		else if (node instanceof Node.Unary unary) {
			token = unary.operator();
		}
		else if (node instanceof Node.Binary binary) {
			token = binary.operator();
		}
		else {
			token = "?";
		}
		return text.startsWith(token, offset);
	}

	/**
	 * Adds texts to the corpus.
	 *
	 * @param corpus the corpus
	 * @param texts the texts
	 * @param source where they came from
	 */
	private static void add(Map<String, String> corpus, List<String> texts, String source) {
		for (String text : texts) {
			corpus.putIfAbsent(text, source);
		}
	}

	/**
	 * Returns the Expressly probes.
	 *
	 * @return the probes' texts
	 */
	static List<String> probes() {
		try (InputStream in = ExpressionParserCorpusTest.class.getResourceAsStream("expressly-probes.txt")) {
			String all = new String(in.readAllBytes(), StandardCharsets.UTF_8);
			List<String> result = new ArrayList<>();
			for (String line : all.split("\n", -1)) {
				result.add(line.replace("<NL>", "\n").replace("<TAB>", "\t").replace("<0x0c>", "\f"));
			}
			if (result.get(result.size() - 1).isEmpty()) {
				result.remove(result.size() - 1); // after the last new line
			}
			return result;
		}
		catch (IOException e) {
			throw new IllegalStateException(e);
		}
	}

	/**
	 * Returns this class's own cases: hostile text of every kind the gate refuses, and text at the limits.
	 *
	 * @return the cases
	 */
	static List<String> ownCases() {
		List<String> result = new ArrayList<>(List.of(
				// comment-like text
				"/* a */ b", "a /* b */", "// a", "a // b", "<!-- a -->", "-- a", "# a", "'/*' + b + '*/'", "a/*b*/c", "a//b",
				// quotes
				"\"it's\"", "'say \"hi\"'", "'a\"b'", "\"a'b\"", "'a''b'", "\"a\"\"b\"", "'a' + \"b\"", "'\\''", "\"\\\"\"", "'\\\\'",
				"'\\\\\\''", "'a\\\\\\\\b'", "'", "\"", "'''", "''''", "'\\", "'a\\'", "'a\\\\", "\"a\\\"",
				// expressions and braces in strings
				"'${a}'", "'#{a}'", "'}'", "'{'", "\"${a}\" + '}'", "'a}' + b", "'${' + a + '}'", "'\\${a}'", "a + '}' + '{'",
				// braces outside strings
				"a}", "}a", "a{", "{a}", "{}", "${a}", "#{a}", "a + ${b}", "a$ {b}", "${", "#{", "$${a}",
				// whitespace
				"a\u000b+b", "a +b", "a +b", "a　+b", "a﻿+b", "a\u0085+b", "a\r+\rb", "\ta\t.\tb\t", "\na\n", "a\n.b",
				"a.\nb", "f\n(1)", "a .b (1)",
				// names
				"é.ü", "日本.名", "a٣", "٣a", "ǅ", "#", "#a", "#a.#b", "a#b", "$", "$$", "_", "a$b_c", "Ⅷ", "ℓ", "한", "ﬁ", "Ａ", "˂",
				"̀a", "à", "῿", " ", "぀", "㆏", "㆐", "㌀", "㍿", "㎀", "㐀", "㴭",
				"㴮", "一", "鿿", "ꀀ", "豈", "﫿", "ﬀ", "×", "÷", "ÀÖØöø",
				"𝒜",
				// keywords as names
				"bean.empty", "bean.not", "bean.and", "bean.or", "bean.eq", "bean.ne", "bean.lt", "bean.gt", "bean.le", "bean.ge",
				"bean.div", "bean.mod", "bean.true", "bean.false", "bean.null", "bean.instanceof", "bean['empty']", "bean.nonempty",
				"bean.class", "bean.new", "empty(1)", "not(a)", "div(1)", "a.empty()", "empty.x", "null.x", "true.false",
				// numbers
				"0", "00", "007", "9223372036854775807", "9223372036854775808", "-9223372036854775807", "-9223372036854775808",
				"09223372036854775807", "0009223372036854775808", "99999999999999999999999999999999", "1.", ".1", "1.e2", "1e999",
				"1e-999", "1E+2", "1e", "1e+", "1.eq 2", "1 .eq 2", "1..2", "1.2.3", "a.1", "a .1", "1a", "1_000", "0x1F", "1L", "1d",
				"1f", "1.5f", "-1", "- 1", "--1", "-(-1)", "a-1", "a- -1", "a--b", "a+ +b", "a+-b",
				// calls and the ternary trap
				"a ? b : c(1)", "a ? b : c (1)", "a?b:c(1)", "a ? b : c(1) : d", "a ? (b) : c(1)", "a ? b : (c(1))", "a ? 'x' : f(1)",
				"a ? b.c : d.e(1)", "a ? b : c.d(1)", "a ? b[0] : c(1)", "a ? -b : c(1)", "a ? b + c : d(1)", "a ? b : c ? d : e(1)",
				"a ? b ? c : d : e(1)", "f(a ? b : c(1))", "[a ? b : c(1)]", "a:f(1)", "a : f(1)", "a:f", "a:b:c(1)", "a.b:c(1)",
				"f(1)(2)", "f(1)(2)(3)", "f()()", "a.b(c)(d)", "a['b'](c)", "a[0](1)", "(a)(b)", "f(1).x", "f(1)[0]", "f(1)['x'](2)",
				"f", "f()", "f ()", "f(,)", "f(a,)", "f(,a)", "a.b(1 2)", "a.b(1", "f(f(f(1)))", "'a'.length()", "(a).b(1)",
				// operators
				"a & b", "a | b", "a ** b", "a %% b", "a === b", "a =< b", "a => b", "a ! = b", "a not b", "a instanceof b", "a + + b",
				"a? .b", "a?.b", "a+=b", "a += b", "a + = b", "a+=", "a=b", "a==b", "a=b=c", "a = = b", "not not a", "!!a", "!not a",
				"empty empty a", "!empty a", "empty !a", "a<-b", "a->b", "a - > b", "a ? b", "a ? : c", "a ?b: c", "a;b", "f(a;b)",
				"a[b;c]", "a;", "; a", "a b", "(a", "a)", "()", "(,)", "a ~ b", "a ^ b", "a << b", "a >> b", "a >>> b", "a <> b",
				// containers
				"{1}", "{1,2}", "{'a':1}", "{a:b}", "{{}}", "[]", "[1,2]", "[[1],[2]]", "{'a':1,}", "[1,]", "empty []", "empty {}",
				"{1}.x", "[1][0]", "{'a':1}['a']", "a[[1]]", "f([1])", "f({1})",
				// brackets
				"a['b']", "a[\"b\"]", "a[('b')]", "a['b' += 'c']", "a[0]", "a[-1]", "a[1+1]", "a[b.c]", "a[b?c:d]", "a[]", "a[b][c]",
				"a['b'].c[0].d()", "a[ 'b' ]", "a [0]",
				// the subset's own forms
				"Decimal2('0.1')", "Decimal2.ZERO", "newDecimal2(1)", "bean.total.multiply(Decimal2('0.1'))", "bean.amount.greaterThan(0)",
				"empty bean.tax ? bean.amount : bean.amount.add(bean.tax)", "bean.status == 'OPEN'", "count(bean.lines, 'bean.qty gt 0')",
				"sum(bean.lines, 'amount')", "daysBetween(bean.start, today())", "format(now(), 'yyyy-MM-dd')", "bean.contact.bizId == x",
				"size(bean.lines) > 0", "(bean.allowCount + 1).intValue()", "bean.text eq 'x'", "not empty bean.text and bean.longInteger < 0",
				"bean.failed ? 'Failed' : 'Successful'", "bean['a.b'] += ' ' += bean.c", "user.name += stash['key']",
				"bean.lines[0].amount.add(bean.lines[1].amount)", "bean.when.toLocalDate().plusDays(3).isBefore(today().toLocalDate())"));
		// every character after a backslash in a string, both quotes
		for (char c = ' '; c <= '~'; c++) {
			result.add("'a\\" + c + "b'");
			result.add("\"a\\" + c + "b\"");
		}
		// the limits
		result.add("a".repeat(ExpressionTokenizer.MAX_LENGTH));
		result.add("a".repeat(ExpressionTokenizer.MAX_LENGTH + 1));
		result.add("'" + "x".repeat(10_000) + "'");
		for (int depth : new int[] {ExpressionParser.MAX_DEPTH - 1, ExpressionParser.MAX_DEPTH, ExpressionParser.MAX_DEPTH + 1, 1_000}) {
			result.add("(".repeat(depth) + "a" + ")".repeat(depth));
			result.add("a[".repeat(depth) + "0" + "]".repeat(depth));
			result.add("f(".repeat(depth) + "1" + ")".repeat(depth));
			result.add("-".repeat(depth) + "1");
			result.add("not ".repeat(depth) + "a");
			result.add("a ? ".repeat(depth) + "b" + " : c".repeat(depth));
			result.add("a ? b : ".repeat(depth) + "c");
		}
		result.add("1" + "+1".repeat(2_047));
		return result;
	}

	/**
	 * Returns the Java string literals of a source file, with their escapes resolved. Text blocks, comments and
	 * character literals are skipped.
	 *
	 * @param source the source
	 * @return the literals
	 */
	static List<String> javaStringLiterals(String source) {
		List<String> result = new ArrayList<>();
		int length = source.length();
		int i = 0;
		while (i < length) {
			char c = source.charAt(i);
			if (source.startsWith("//", i)) {
				int end = source.indexOf('\n', i);
				i = (end < 0) ? length : end;
			}
			else if (source.startsWith("/*", i)) {
				int end = source.indexOf("*/", i + 2);
				i = (end < 0) ? length : end + 2;
			}
			else if (source.startsWith("\"\"\"", i)) {
				int end = source.indexOf("\"\"\"", i + 3);
				i = (end < 0) ? length : end + 3;
			}
			else if ((c == '"') || (c == '\'')) {
				StringBuilder literal = new StringBuilder();
				i = javaLiteral(source, i, literal);
				if (c == '"') {
					result.add(literal.toString());
				}
			}
			else {
				i++;
			}
		}
		return result;
	}

	/**
	 * Reads a Java string or character literal.
	 *
	 * @param source the source
	 * @param start the offset of the opening quote
	 * @param literal receives the literal's value
	 * @return the offset just after the closing quote
	 */
	private static int javaLiteral(String source, int start, StringBuilder literal) {
		char quote = source.charAt(start);
		int i = start + 1;
		int length = source.length();
		while (i < length) {
			char c = source.charAt(i);
			if (c == quote) {
				return i + 1;
			}
			if (c != '\\') {
				literal.append(c);
				i++;
				continue;
			}
			char e = source.charAt(i + 1);
			i += 2;
			switch (e) {
				case 'b' -> literal.append('\b');
				case 't' -> literal.append('\t');
				case 'n' -> literal.append('\n');
				case 'f' -> literal.append('\f');
				case 'r' -> literal.append('\r');
				case 's' -> literal.append(' ');
				case 'u' -> {
					while (source.charAt(i) == 'u') {
						i++;
					}
					literal.append((char) Integer.parseInt(source.substring(i, i + 4), 16));
					i += 4;
				}
				default -> {
					if ((e >= '0') && (e <= '7')) {
						int end = i;
						while ((end < Math.min(i + 2, length)) && (source.charAt(end) >= '0') && (source.charAt(end) <= '7')) {
							end++;
						}
						literal.append((char) Integer.parseInt(source.substring(i - 1, end), 8));
						i = end;
					}
					else {
						literal.append(e);
					}
				}
			}
		}
		return length;
	}

	/**
	 * Collects the bodies of the <code>{el:}</code> and <code>{rtel:}</code> expressions in an XML node's attributes and
	 * text, and its children's.
	 *
	 * @param node the node
	 * @param result receives the bodies
	 */
	private static void collectExpressions(org.w3c.dom.Node node, List<String> result) {
		NamedNodeMap attributes = node.getAttributes();
		if (attributes != null) {
			for (int i = 0, l = attributes.getLength(); i < l; i++) {
				result.addAll(expressions(attributes.item(i).getNodeValue()));
			}
		}
		short type = node.getNodeType();
		if ((type == org.w3c.dom.Node.TEXT_NODE) || (type == org.w3c.dom.Node.CDATA_SECTION_NODE)) {
			result.addAll(expressions(node.getNodeValue()));
		}
		for (org.w3c.dom.Node child = node.getFirstChild(); child != null; child = child.getNextSibling()) {
			collectExpressions(child, result);
		}
	}

	/**
	 * Returns the bodies of the <code>{el:}</code> and <code>{rtel:}</code> expressions in a text. A body ends at the
	 * first <code>}</code> outside an EL string literal, or at the end of the text.
	 *
	 * @param text the text
	 * @return the bodies
	 */
	static List<String> expressions(String text) {
		List<String> result = new ArrayList<>();
		for (String prefix : PREFIXES) {
			int start = text.indexOf(prefix);
			while (start >= 0) {
				int from = start + prefix.length();
				int end = bodyEnd(text, from);
				result.add(text.substring(from, end));
				start = text.indexOf(prefix, end);
			}
		}
		return result;
	}

	/**
	 * Finds the end of an expression's body: the first <code>}</code> outside an EL string literal.
	 *
	 * @param text the text
	 * @param from the offset of the body
	 * @return the offset of the <code>}</code>, or the text's length
	 */
	private static int bodyEnd(String text, int from) {
		char quote = 0;
		int length = text.length();
		int i = from;
		while (i < length) {
			char c = text.charAt(i);
			if (quote != 0) {
				if (c == '\\') {
					i++;
				}
				else if (c == quote) {
					quote = 0;
				}
			}
			else if ((c == '\'') || (c == '"')) {
				quote = c;
			}
			else if (c == '}') {
				return i;
			}
			i++;
		}
		return length;
	}

	/**
	 * Strings random tokens together, hostile ones included.
	 *
	 * @param random the source of randomness
	 * @return the text
	 */
	static String randomTokens(Random random) {
		StringBuilder result = new StringBuilder();
		for (int i = 0, l = 1 + random.nextInt(12); i < l; i++) {
			result.append(TOKENS[random.nextInt(TOKENS.length)]);
			if (random.nextInt(3) == 0) {
				result.append(' ');
			}
		}
		return result.toString();
	}

	/**
	 * Mutates a text: deletes, inserts or replaces a few characters or tokens.
	 *
	 * @param seed the text
	 * @param random the source of randomness
	 * @return the mutated text
	 */
	static String mutate(String seed, Random random) {
		StringBuilder result = new StringBuilder(seed);
		for (int i = 0, l = 1 + random.nextInt(3); i < l; i++) {
			int length = result.length();
			int at = random.nextInt(length + 1);
			int operation = random.nextInt(3);
			if ((operation == 0) && (at < length)) {
				result.deleteCharAt(at);
			}
			else if ((operation == 1) || (at == length)) {
				result.insert(at, TOKENS[random.nextInt(TOKENS.length)]);
			}
			else {
				result.setCharAt(at, (char) (random.nextBoolean() ? ' ' + random.nextInt(95) : random.nextInt(0x10000)));
			}
		}
		return result.toString();
	}

	/**
	 * Generates an expression of the subset, mostly well formed, with random whitespace between its tokens.
	 *
	 * @param random the source of randomness
	 * @param depth the depth so far
	 * @return the expression
	 */
	static String generate(Random random, int depth) {
		int choice = random.nextInt((depth > 4) ? 4 : 13);
		String space = SPACE[random.nextInt(SPACE.length)];
		return switch (choice) {
			case 0 -> String.valueOf(random.nextInt(1000));
			case 1 -> NAMES[random.nextInt(NAMES.length)];
			case 2 -> random.nextBoolean() ? "'it\\'s \\\\ \"}${'" : "\"\\\"#{x}\"";
			case 3 -> List.of("true", "false", "null", "1.5", ".5e2").get(random.nextInt(5));
			case 4 -> generate(random, depth + 1) + space + '.' + space + NAMES[random.nextInt(NAMES.length)];
			case 5 -> generate(random, depth + 1) + space + '[' + generate(random, depth + 1) + ']';
			case 6 -> generate(random, depth + 1) + '.' + NAMES[random.nextInt(NAMES.length)] + '(' + arguments(random, depth) + ')';
			case 7 -> NAMES[random.nextInt(NAMES.length)] + space + '(' + arguments(random, depth) + ')';
			case 8 -> UNARY[random.nextInt(UNARY.length)] + ' ' + generate(random, depth + 1);
			case 9, 10 -> generate(random, depth + 1) + space + BINARY[random.nextInt(BINARY.length)] + space + generate(random, depth + 1);
			case 11 -> generate(random, depth + 1) + space + '?' + space + generate(random, depth + 1) + space + ':' + space +
						generate(random, depth + 1);
			default -> '(' + generate(random, depth + 1) + ')';
		};
	}

	/**
	 * Generates an argument list's contents.
	 *
	 * @param random the source of randomness
	 * @param depth the depth so far
	 * @return the arguments, separated by commas
	 */
	private static String arguments(Random random, int depth) {
		StringBuilder result = new StringBuilder();
		for (int i = 0, l = random.nextInt(3); i < l; i++) {
			if (i > 0) {
				result.append(", ");
			}
			result.append(generate(random, depth + 1));
		}
		return result.toString();
	}
}
