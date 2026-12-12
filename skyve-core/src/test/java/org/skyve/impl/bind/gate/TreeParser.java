package org.skyve.impl.bind.gate;

import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import jakarta.annotation.Nonnull;

/**
 * Builds {@link Node} trees from text for the typer's tests, until the syntax stream's {@link ExpressionParser} merges:
 * a small recursive-descent parser of the gate's subset with EL's precedence, recording each node's span (enclosing
 * parentheses excluded) and the offset of its token as the seam's {@code Node} contract says. It checks nothing the
 * real parser refuses; a text it cannot read fails the test with an {@link IllegalArgumentException}.
 */
public final class TreeParser {
	private static final Set<String> WORD_OPERATORS = Set.of("and", "or", "not", "empty", "div", "mod", "eq", "ne", "lt", "gt", "le", "ge");

	private final String text;
	private int at;
	/** The span of each parenthesised node, parentheses included, for its parent's span. */
	private final Map<Node, int[]> outer = new IdentityHashMap<>();

	private TreeParser(@Nonnull String text) {
		this.text = text;
	}

	/**
	 * Parses an expression.
	 *
	 * @param text the expression without its prefix or braces
	 * @return the tree
	 */
	public static @Nonnull Node parse(@Nonnull String text) {
		TreeParser parser = new TreeParser(text);
		Node result = parser.conditional();
		parser.skip();
		if (parser.at != text.length()) {
			throw new IllegalArgumentException("Text after the expression at " + parser.at + " in " + text);
		}
		return result;
	}

	private Node conditional() {
		Node condition = binary(0);
		skip();
		if (peek("?")) {
			int question = at;
			at++;
			Node whenTrue = conditional();
			skip();
			expect(":");
			Node whenFalse = conditional();
			return new Node.Conditional(start(condition), end(whenFalse), question, condition, whenTrue, whenFalse);
		}
		return condition;
	}

	/** The binary operators by precedence level, lowest first. */
	private static final List<List<String>> LEVELS = List.of(List.of("||", "or"),
																List.of("&&", "and"),
																List.of("==", "!=", "eq", "ne"),
																List.of("<=", ">=", "<", ">", "le", "ge", "lt", "gt"),
																List.of("+="),
																List.of("+", "-"),
																List.of("*", "/", "%", "div", "mod"));

	private Node binary(int level) {
		if (level == LEVELS.size()) {
			return unary();
		}
		Node left = binary(level + 1);
		while (true) {
			skip();
			String operator = operator(LEVELS.get(level));
			if (operator == null) {
				return left;
			}
			int offset = at;
			at += operator.length();
			Node right = binary(level + 1);
			left = new Node.Binary(start(left), end(right), offset, operator, left, right);
		}
	}

	private String operator(List<String> operators) {
		for (String operator : operators) {
			if (text.startsWith(operator, at)) {
				boolean word = Character.isLetter(operator.charAt(0));
				int after = at + operator.length();
				if (word && (after < text.length()) && Character.isJavaIdentifierPart(text.charAt(after))) {
					continue;
				}
				// "+" must not take "+=", "<" must not take "<="
				if ("+".equals(operator) && text.startsWith("+=", at)) {
					continue;
				}
				return operator;
			}
		}
		return null;
	}

	private Node unary() {
		skip();
		for (String operator : List.of("-", "!", "not", "empty")) {
			if (text.startsWith(operator, at)) {
				int after = at + operator.length();
				if (Character.isLetter(operator.charAt(0)) && (after < text.length()) && Character.isJavaIdentifierPart(text.charAt(after))) {
					continue;
				}
				int offset = at;
				at = after;
				Node operand = unary();
				return new Node.Unary(offset, end(operand), offset, operator, operand);
			}
		}
		return postfix();
	}

	private Node postfix() {
		Node node = primary();
		while (true) {
			skip();
			if (peek(".")) {
				at++;
				skip();
				int nameStart = at;
				String name = identifier();
				skip();
				if (peek("(")) {
					List<Node> arguments = arguments();
					node = new Node.MethodCall(start(node), at, nameStart, node, name, arguments);
				}
				else {
					node = new Node.Property(start(node), nameStart + name.length(), nameStart, node, name, false);
				}
			}
			else if (peek("[")) {
				int bracket = at;
				at++;
				skip();
				Node index = conditional();
				skip();
				expect("]");
				if (index instanceof Node.StringLiteral literal) {
					node = new Node.Property(start(node), at, bracket, node, literal.value(), true);
				}
				else {
					node = new Node.Index(start(node), at, bracket, node, index);
				}
			}
			else {
				return node;
			}
		}
	}

	private Node primary() {
		skip();
		if (at >= text.length()) {
			throw new IllegalArgumentException("Unexpected end of " + text);
		}
		char c = text.charAt(at);
		int begin = at;
		if (c == '(') {
			at++;
			Node inner = conditional();
			skip();
			expect(")");
			outer.put(inner, new int[] {begin, at});
			return inner;
		}
		if ((c == '\'') || (c == '"')) {
			return string(c);
		}
		if (Character.isDigit(c)) {
			while ((at < text.length()) && Character.isDigit(text.charAt(at))) {
				at++;
			}
			boolean decimal = false;
			if ((at + 1 < text.length()) && (text.charAt(at) == '.') && Character.isDigit(text.charAt(at + 1))) {
				decimal = true;
				at++;
				while ((at < text.length()) && Character.isDigit(text.charAt(at))) {
					at++;
				}
			}
			if ((at < text.length()) && ((text.charAt(at) == 'e') || (text.charAt(at) == 'E'))) {
				decimal = true;
				at++;
				if ((text.charAt(at) == '-') || (text.charAt(at) == '+')) {
					at++;
				}
				while ((at < text.length()) && Character.isDigit(text.charAt(at))) {
					at++;
				}
			}
			String literal = text.substring(begin, at);
			return decimal ? new Node.DecimalLiteral(begin, at, begin, literal) : new Node.WholeLiteral(begin, at, begin, literal);
		}
		String name = identifier();
		if (WORD_OPERATORS.contains(name)) {
			throw new IllegalArgumentException("Operator " + name + " where a value is expected in " + text);
		}
		switch (name) {
			case "true":
				return new Node.BooleanLiteral(begin, at, begin, true);
			case "false":
				return new Node.BooleanLiteral(begin, at, begin, false);
			case "null":
				return new Node.NullLiteral(begin, at, begin);
			default:
				break;
		}
		skip();
		if (peek("(")) {
			List<Node> arguments = arguments();
			return new Node.FunctionCall(begin, at, begin, name, arguments);
		}
		return new Node.Identifier(begin, begin + name.length(), begin, name);
	}

	private Node string(char quote) {
		int begin = at;
		at++;
		StringBuilder value = new StringBuilder();
		while (text.charAt(at) != quote) {
			char c = text.charAt(at);
			if (c == '\\') {
				at++;
				c = text.charAt(at);
			}
			value.append(c);
			at++;
		}
		at++;
		return new Node.StringLiteral(begin, at, begin, value.toString());
	}

	private List<Node> arguments() {
		expect("(");
		List<Node> result = new ArrayList<>();
		skip();
		if (peek(")")) {
			at++;
			return result;
		}
		while (true) {
			result.add(conditional());
			skip();
			if (peek(",")) {
				at++;
			}
			else {
				expect(")");
				return result;
			}
		}
	}

	private String identifier() {
		int begin = at;
		if ((at >= text.length()) || (! Character.isJavaIdentifierStart(text.charAt(at)))) {
			throw new IllegalArgumentException("A name expected at " + at + " in " + text);
		}
		while ((at < text.length()) && Character.isJavaIdentifierPart(text.charAt(at))) {
			at++;
		}
		return text.substring(begin, at);
	}

	private int start(Node node) {
		int[] span = outer.get(node);
		return (span == null) ? node.start() : span[0];
	}

	private int end(Node node) {
		int[] span = outer.get(node);
		return (span == null) ? node.end() : span[1];
	}

	private boolean peek(String token) {
		return text.startsWith(token, at);
	}

	private void expect(String token) {
		if (! peek(token)) {
			throw new IllegalArgumentException("Expected " + token + " at " + at + " in " + text);
		}
		at += token.length();
	}

	private void skip() {
		while ((at < text.length()) && Character.isWhitespace(text.charAt(at))) {
			at++;
		}
	}
}
