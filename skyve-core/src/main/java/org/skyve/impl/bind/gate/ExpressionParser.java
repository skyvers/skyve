package org.skyve.impl.bind.gate;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.List;

import org.skyve.impl.bind.gate.ExpressionTokenizer.Kind;
import org.skyve.impl.bind.gate.ExpressionTokenizer.Token;

import jakarta.annotation.Nonnull;

/**
 * Parses an expression into a {@link Node} tree, accepting only the syntax of the gate's subset of EL. Every form in
 * the subset parses to the same tree shape as in Expressly; every other form is refused.
 *
 * <p>The parser is a recursive descent over Expressly 6's grammar, with its precedence and associativity, loosest
 * first: {@code ?:} (right associative, its middle a whole conditional); {@code ||} {@code or}; {@code &&} {@code and};
 * {@code ==} {@code eq} {@code !=} {@code ne}; {@code <} {@code lt} {@code >} {@code gt} {@code <=} {@code le}
 * {@code >=} {@code ge}; {@code +=}; {@code +} {@code -}; {@code *} {@code /} {@code div} {@code %} {@code mod}; the
 * prefix operators {@code -} {@code !} {@code not} {@code empty}, which bind tighter than every binary operator and
 * chain; and the suffixes <code>.name</code>, <code>.name(...)</code> and <code>[...]</code>. Binary operators are left
 * associative. There is no unary {@code +}.
 *
 * <p>Besides what {@link ExpressionTokenizer} refuses, it refuses: a list literal; a function from a namespace
 * (<code>ns:f(x)</code>), including the one EL reads in <code>a ? b : c(1)</code>; a second argument list
 * (<code>f(1)(2)</code>, <code>a.b(1)(2)</code>); a call on a bracketed name (<code>a['b'](c)</code>); a reserved word
 * after a dot (<code>bean.empty</code>); {@code instanceof}; a whole literal above {@link Long#MAX_VALUE}, which EL
 * parses and fails on only when it runs; text after the expression; more than {@link ExpressionTokenizer#MAX_LENGTH}
 * characters; more than {@link #MAX_DEPTH} levels of nesting; and a tree more than {@link #MAX_HEIGHT} nodes high.
 * Class names, statics and methods parse to ordinary nodes: the typer decides which it allows.
 *
 * <p>Between brackets any expression of the subset parses: a string literal gives a {@link Node.Property}, anything
 * else a {@link Node.Index}, whose type the typer checks.
 *
 * <p>Thread safety: {@link #parse(String)} is thread safe; each call parses with its own instance.
 *
 * <p>Complexity: O(n) time and space in the length of the text; recursion is no deeper than {@link #MAX_DEPTH}
 * levels. A replacement in a message costs one more parse of the corrected text.
 */
public final class ExpressionParser {
	/**
	 * The most levels of nesting an expression may have. Every construct that recurses counts one level: brackets,
	 * parentheses, a call's arguments, each prefix operator of a chain, and the middle and last part of a
	 * {@code ?:}. Expressly parses by recursion too and overflows its stack at a few hundred bracket levels, so the
	 * limit keeps both parsers far from it.
	 */
	static final int MAX_DEPTH = 64;

	/**
	 * The most nodes a path from the tree's root to a leaf may hold. The parser builds chains of binary operators,
	 * <code>.name</code>, <code>.name(...)</code> and <code>[...]</code> by iteration, so {@link #MAX_DEPTH} does not
	 * bound them, but each link is one more level of the tree, which the typer walks by recursion. Every node counts, so a
	 * chain adds to the height of the nesting around it. The records' {@code toString}, {@code equals} and
	 * {@code hashCode} use the same stack at any height ({@link NodeMethods}); the limit keeps recursion over the tree
	 * far from the end of a 512 KB stack, even interpreted, where each level can cost about 2 KB. A real expression is
	 * under 20 nodes high.
	 */
	static final int MAX_HEIGHT = 128;

	/** The digits of {@link Long#MAX_VALUE}. */
	private static final String LONG_MAX_DIGITS = String.valueOf(Long.MAX_VALUE);

	/** The start of what a limit's refusal expected, such as <code>at most 64 levels of nesting</code>. */
	private static final String AT_MOST = "at most ";

	/** The text. */
	private final String text;

	/** The tokens, ending with {@link Kind#END} or {@link Kind#ERROR}. */
	private final List<Token> tokens;

	/** The index of the current token. */
	private int position;

	/**
	 * {@code true} while parsing a corrected text to check a replacement, when no replacement is offered, so that the
	 * check cannot recurse.
	 */
	private final boolean checking;

	/** The levels of nesting open. */
	private int depth;

	/**
	 * {@code true} while parsing the middle of a {@code ?:} outside any bracket, where EL reads <code>b : c(</code> as
	 * a function from a namespace.
	 */
	private boolean inChoiceMiddle;

	/**
	 * Creates a parser.
	 *
	 * @param text the expression text
	 * @param checking {@code true} to parse a corrected text, offering no replacement
	 */
	private ExpressionParser(@Nonnull String text, boolean checking) {
		this.text = text;
		this.checking = checking;
		tokens = ExpressionTokenizer.tokenize(text);
	}

	/**
	 * Parses an expression.
	 *
	 * @param text the expression without its prefix or braces, as EL would get it between <code>${</code> and
	 * 			<code>}</code>
	 * @return the tree
	 * @throws GateSyntaxException when the text uses a form outside the subset, or does not parse; it carries the
	 * 			first problem found
	 */
	public static @Nonnull Node parse(@Nonnull String text) {
		int length = text.length();
		if (length > ExpressionTokenizer.MAX_LENGTH) {
			throw new GateSyntaxException(GateSyntaxException.problem(text,
																		0,
																		length,
																		GateRules.TOO_LONG,
																		length + " characters",
																		AT_MOST + ExpressionTokenizer.MAX_LENGTH + " characters",
																		"the expression has " + length + " characters, and at most " +
																			ExpressionTokenizer.MAX_LENGTH + " are allowed."));
		}
		return new ExpressionParser(text, false).expression();
	}

	/**
	 * Tests whether the gate accepts a corrected text, without offering replacements while it parses.
	 *
	 * @param text the corrected text
	 * @return {@code true} when it parses
	 */
	private static boolean accepts(@Nonnull String text) {
		if (text.length() > ExpressionTokenizer.MAX_LENGTH) {
			return false;
		}
		try {
			new ExpressionParser(text, true).expression();
			return true;
		}
		catch (@SuppressWarnings("unused") GateSyntaxException e) {
			return false;
		}
	}

	/**
	 * Parses the whole text as one expression, and checks the tree's height.
	 *
	 * @return the tree
	 */
	private @Nonnull Node expression() {
		Node result = choice();
		Token token = current();
		if (token.kind() != Kind.END) {
			throw unexpected(token, GateRules.TRAILING_TEXT, "an operator or the end of the expression");
		}
		checkHeight(result);
		return result;
	}

	/**
	 * Refuses a tree more than {@link #MAX_HEIGHT} nodes high, at the first node, in the order the parser builds them,
	 * that is higher. It walks the tree with a stack of its own, so a tree of any height is checked without recursion.
	 *
	 * @param root the tree
	 */
	private void checkHeight(@Nonnull Node root) {
		Deque<Frame> stack = new ArrayDeque<>();
		stack.push(new Frame(root));
		while (! stack.isEmpty()) {
			Frame frame = stack.peek();
			List<Node> children = frame.children;
			if (frame.next < children.size()) {
				stack.push(new Frame(children.get(frame.next)));
				frame.next++;
			}
			else {
				stack.pop();
				int height = frame.height + 1;
				if (height > MAX_HEIGHT) {
					throw tooHigh(frame.node);
				}
				Frame parent = stack.peek();
				if ((parent != null) && (parent.height < height)) {
					parent.height = height;
				}
			}
		}
	}

	/**
	 * Makes the refusal of a tree more than {@link #MAX_HEIGHT} nodes high.
	 *
	 * @param node the first node built that is higher
	 * @return the exception
	 */
	private @Nonnull GateSyntaxException tooHigh(@Nonnull Node node) {
		Token token = tokenAt(node.offset());
		int start = token.start();
		String found = text(token);
		return new GateSyntaxException(GateSyntaxException.problem(text,
																	start,
																	token.end() - start,
																	GateRules.TOO_DEEP,
																	found,
																	AT_MOST + MAX_HEIGHT + " levels",
																	"the expression is more than " + MAX_HEIGHT + " levels deep at `" +
																		GateSyntaxException.shown(found) + "`: each operator, `.name`, " +
																		"call, `[...]`, prefix operator and `?:` adds a level to what it " +
																		"applies to."));
	}

	/**
	 * Returns the token that starts at an offset.
	 *
	 * @param offset the offset of a node's token
	 * @return the token
	 */
	private @Nonnull Token tokenAt(int offset) {
		int low = 0;
		int high = tokens.size() - 1;
		while (low < high) {
			int middle = (low + high) >>> 1;
			if (tokens.get(middle).start() < offset) {
				low = middle + 1;
			}
			else {
				high = middle;
			}
		}
		return tokens.get(low);
	}

	/**
	 * Parses <code>or [? choice : choice]</code>.
	 *
	 * @return the node
	 */
	private @Nonnull Node choice() {
		int start = current().start();
		Node condition = or();
		Token question = current();
		if (question.kind() != Kind.QUESTION) {
			return condition;
		}
		position++;
		enter(question);
		boolean outerMiddle = inChoiceMiddle;
		inChoiceMiddle = true;
		Node whenTrue = choice();
		inChoiceMiddle = outerMiddle;
		expect(Kind.COLON, "`:` and the value when the condition is false");
		Node whenFalse = choice();
		depth--;
		return new Node.Conditional(start, previousEnd(), question.start(), condition, whenTrue, whenFalse);
	}

	/**
	 * Parses {@code ||} and {@code or}.
	 *
	 * @return the node
	 */
	private @Nonnull Node or() {
		int start = current().start();
		Node result = and();
		Token operator = current();
		while (operator.kind() == Kind.OR) {
			position++;
			result = binary(start, operator, result, and());
			operator = current();
		}
		return result;
	}

	/**
	 * Parses {@code &&} and {@code and}.
	 *
	 * @return the node
	 */
	private @Nonnull Node and() {
		int start = current().start();
		Node result = equality();
		Token operator = current();
		while (operator.kind() == Kind.AND) {
			position++;
			result = binary(start, operator, result, equality());
			operator = current();
		}
		return result;
	}

	/**
	 * Parses {@code ==}, {@code eq}, {@code !=} and {@code ne}.
	 *
	 * @return the node
	 */
	private @Nonnull Node equality() {
		int start = current().start();
		Node result = compare();
		Token operator = current();
		Kind kind = operator.kind();
		while ((kind == Kind.EQ) || (kind == Kind.NE)) {
			position++;
			result = binary(start, operator, result, compare());
			operator = current();
			kind = operator.kind();
		}
		return result;
	}

	/**
	 * Parses {@code <}, {@code lt}, {@code >}, {@code gt}, {@code <=}, {@code le}, {@code >=} and {@code ge}.
	 *
	 * @return the node
	 */
	private @Nonnull Node compare() {
		int start = current().start();
		Node result = concatenation();
		Token operator = current();
		Kind kind = operator.kind();
		while ((kind == Kind.LT) || (kind == Kind.GT) || (kind == Kind.LE) || (kind == Kind.GE)) {
			position++;
			result = binary(start, operator, result, concatenation());
			operator = current();
			kind = operator.kind();
		}
		return result;
	}

	/**
	 * Parses {@code +=}, which has its own level between the comparisons and {@code +}.
	 *
	 * @return the node
	 */
	private @Nonnull Node concatenation() {
		int start = current().start();
		Node result = math();
		Token operator = current();
		while (operator.kind() == Kind.CONCAT) {
			position++;
			result = binary(start, operator, result, math());
			operator = current();
		}
		return result;
	}

	/**
	 * Parses binary {@code +} and {@code -}.
	 *
	 * @return the node
	 */
	private @Nonnull Node math() {
		int start = current().start();
		Node result = multiplication();
		Token operator = current();
		Kind kind = operator.kind();
		while ((kind == Kind.PLUS) || (kind == Kind.MINUS)) {
			position++;
			result = binary(start, operator, result, multiplication());
			operator = current();
			kind = operator.kind();
		}
		return result;
	}

	/**
	 * Parses {@code *}, {@code /}, {@code div}, {@code %} and {@code mod}.
	 *
	 * @return the node
	 */
	private @Nonnull Node multiplication() {
		int start = current().start();
		Node result = unary();
		Token operator = current();
		Kind kind = operator.kind();
		while ((kind == Kind.MULT) || (kind == Kind.DIV) || (kind == Kind.MOD)) {
			position++;
			result = binary(start, operator, result, unary());
			operator = current();
			kind = operator.kind();
		}
		return result;
	}

	/**
	 * Makes a binary node.
	 *
	 * @param start the offset of the left operand's first token
	 * @param operator the operator
	 * @param left the left operand
	 * @param right the right operand, just parsed
	 * @return the node
	 */
	private @Nonnull Node binary(int start, @Nonnull Token operator, @Nonnull Node left, @Nonnull Node right) {
		return new Node.Binary(start, previousEnd(), operator.start(), text(operator), left, right);
	}

	/**
	 * Parses the prefix operators {@code -}, {@code !}, {@code not} and {@code empty}, which chain.
	 *
	 * @return the node
	 */
	private @Nonnull Node unary() {
		Token operator = current();
		Kind kind = operator.kind();
		if ((kind != Kind.MINUS) && (kind != Kind.NOT) && (kind != Kind.EMPTY)) {
			return value();
		}
		position++;
		enter(operator);
		Node operand = unary();
		depth--;
		int start = operator.start();
		return new Node.Unary(start, previousEnd(), start, text(operator), operand);
	}

	/**
	 * Parses a value and its suffixes: <code>.name</code>, <code>.name(arguments)</code> and <code>[expression]</code>.
	 *
	 * @return the node
	 */
	private @Nonnull Node value() {
		int start = current().start();
		Node result = prefix();
		Token token = current();
		Kind kind = token.kind();
		while ((kind == Kind.DOT) || (kind == Kind.LBRACK)) {
			position++;
			result = (kind == Kind.DOT) ? dot(start, token, result) : bracket(start, token, result);
			token = current();
			kind = token.kind();
		}
		return result;
	}

	/**
	 * Parses what follows a dot: a property's name, or a method's name and arguments. A reserved word there is
	 * refused, with the bracket form that reads the property when the gate accepts the text with it.
	 *
	 * @param start the offset of the value's first token
	 * @param dot the dot
	 * @param target what the dot follows
	 * @return the node
	 */
	private @Nonnull Node dot(int start, @Nonnull Token dot, @Nonnull Node target) {
		Token name = current();
		Kind kind = name.kind();
		int nameStart = name.start();
		int nameEnd = name.end();
		if (kind != Kind.IDENTIFIER) {
			if ((kind != Kind.END) && (kind != Kind.ERROR) && ExpressionTokenizer.isLetter(text.charAt(nameStart))) {
				throw reservedWord(dot, name);
			}
			throw unexpected(name, GateRules.SYNTAX, "a property or method name after `.`");
		}
		position++;
		String spelling = text(name);
		if (current().kind() != Kind.LPAREN) {
			return new Node.Property(start, nameEnd, nameStart, target, spelling, false);
		}
		List<Node> arguments = arguments();
		Node result = new Node.MethodCall(start, previousEnd(), nameStart, target, spelling, arguments);
		refuseSecondArguments(GateRules.REPEATED_CALL, "the result of `" + spelling + "(...)` cannot be called again.");
		return result;
	}

	/**
	 * Makes the refusal of a reserved word after a dot. Before an argument list it names a method no expression can
	 * call; otherwise brackets read the property, which is the replacement when the gate accepts the text with it.
	 *
	 * @param dot the dot
	 * @param name the reserved word
	 * @return the exception
	 */
	private @Nonnull GateSyntaxException reservedWord(@Nonnull Token dot, @Nonnull Token name) {
		int dotStart = dot.start();
		int length = name.end() - dotStart;
		String word = text(name);
		if (token(position + 1).kind() == Kind.LPAREN) {
			return new GateSyntaxException(GateSyntaxException.problem(text,
																		dotStart,
																		length,
																		GateRules.RESERVED_WORD,
																		word,
																		"a method name that is not a reserved word",
																		'`' + word + "` is a reserved word in EL, so it cannot follow a dot, and " +
																			"no expression can call a method with that name."));
		}
		GateProblem problem = GateSyntaxException.problem(text,
															dotStart,
															length,
															GateRules.RESERVED_WORD,
															word,
															"a property or method name",
															'`' + word + "` is a reserved word in EL, so it cannot follow a dot; " +
																"brackets read the property.");
		return new GateSyntaxException(withReplacement(problem, "['" + word + "']"));
	}

	/**
	 * Gives a problem a replacement for its span when the gate accepts the text with it, and the problem was not
	 * found while checking another replacement.
	 *
	 * @param problem the problem, with no replacement
	 * @param replacement the text that would replace the problem's span
	 * @return the problem with the replacement, or the problem as it was
	 */
	private @Nonnull GateProblem withReplacement(@Nonnull GateProblem problem, @Nonnull String replacement) {
		if (checking) {
			return problem;
		}
		int offset = problem.offset();
		String corrected = text.substring(0, offset) + replacement + text.substring(offset + problem.length());
		return accepts(corrected) ? GateSyntaxException.replace(problem, replacement, corrected) : problem;
	}

	/**
	 * Parses what follows an opening bracket: an expression and the closing bracket.
	 *
	 * @param start the offset of the value's first token
	 * @param bracket the opening bracket
	 * @param target what the bracket follows
	 * @return a {@link Node.Property} for a string literal, otherwise a {@link Node.Index}
	 */
	private @Nonnull Node bracket(int start, @Nonnull Token bracket, @Nonnull Node target) {
		enter(bracket);
		boolean outerMiddle = inChoiceMiddle;
		inChoiceMiddle = false;
		Node index = choice();
		inChoiceMiddle = outerMiddle;
		expect(Kind.RBRACK, "`]`");
		depth--;
		int offset = bracket.start();
		Node result = (index instanceof Node.StringLiteral name) ?
						new Node.Property(start, previousEnd(), offset, target, name.value(), true) :
						new Node.Index(start, previousEnd(), offset, target, index);
		refuseSecondArguments(GateRules.BRACKET_CALL,
								"EL would call the method the brackets name, which is not allowed. Call a method with `.name(...)`.");
		return result;
	}

	/**
	 * Refuses an argument list straight after a call or a bracket, which EL reads as a call.
	 *
	 * @param rule the rule's code
	 * @param reason why, as a sentence
	 */
	private void refuseSecondArguments(@Nonnull String rule, @Nonnull String reason) {
		Token token = current();
		if (token.kind() == Kind.LPAREN) {
			throw new GateSyntaxException(GateSyntaxException.problem(text,
																		token.start(),
																		1,
																		rule,
																		"(",
																		"an operator or the end of the expression",
																		reason));
		}
	}

	/**
	 * Parses a literal, a name, a function call, or an expression in parentheses.
	 *
	 * @return the node
	 */
	private @Nonnull Node prefix() {
		Token token = current();
		int start = token.start();
		int end = token.end();
		switch (token.kind()) {
			case STRING:
				position++;
				return new Node.StringLiteral(start, end, start, string(token));
			case WHOLE:
				position++;
				return wholeLiteral(token);
			case DECIMAL:
				position++;
				return new Node.DecimalLiteral(start, end, start, text(token));
			case TRUE:
				position++;
				return new Node.BooleanLiteral(start, end, start, true);
			case FALSE:
				position++;
				return new Node.BooleanLiteral(start, end, start, false);
			case NULL:
				position++;
				return new Node.NullLiteral(start, end, start);
			case LPAREN:
				return parenthesised(token);
			case IDENTIFIER:
				return name(token);
			case LBRACK:
				throw new GateSyntaxException(GateSyntaxException.problem(text,
																			start,
																			1,
																			GateRules.COLLECTION_LITERAL,
																			"[",
																			"a value",
																			"`[` starts a list literal here, which is not allowed."));
			default:
				throw unexpected(token, GateRules.SYNTAX, "a value");
		}
	}

	/**
	 * Parses a whole literal, refusing one above {@link Long#MAX_VALUE}, which EL parses and fails on only when it
	 * runs.
	 *
	 * @param token the literal
	 * @return the node
	 */
	private @Nonnull Node wholeLiteral(@Nonnull Token token) {
		int start = token.start();
		String literal = text(token);
		int length = literal.length();
		int first = 0; // the first significant digit
		while ((first < length - 1) && (literal.charAt(first) == '0')) {
			first++;
		}
		int digits = length - first;
		if ((digits > LONG_MAX_DIGITS.length()) ||
				((digits == LONG_MAX_DIGITS.length()) && (literal.substring(first).compareTo(LONG_MAX_DIGITS) > 0))) {
			throw new GateSyntaxException(GateSyntaxException.problem(text,
																		start,
																		length,
																		GateRules.WHOLE_LITERAL_RANGE,
																		literal,
																		"a whole number up to " + Long.MAX_VALUE,
																		"the whole number is larger than " + Long.MAX_VALUE +
																			", the largest EL can hold."));
		}
		return new Node.WholeLiteral(start, token.end(), start, literal);
	}

	/**
	 * Parses an expression in parentheses, which leaves no node.
	 *
	 * @param parenthesis the opening parenthesis
	 * @return the node of the expression inside
	 */
	private @Nonnull Node parenthesised(@Nonnull Token parenthesis) {
		position++;
		enter(parenthesis);
		boolean outerMiddle = inChoiceMiddle;
		inChoiceMiddle = false;
		Node result = choice();
		inChoiceMiddle = outerMiddle;
		expect(Kind.RPAREN, "`)`");
		depth--;
		return result;
	}

	/**
	 * Parses a name, or a function call when an argument list follows it. As in EL, a name followed by
	 * <code>: name (</code> is a function from a namespace, which is refused.
	 *
	 * @param name the name
	 * @return the node
	 */
	private @Nonnull Node name(@Nonnull Token name) {
		int start = name.start();
		String spelling = text(name);
		Token next = token(position + 1);
		Kind kind = next.kind();
		if (kind == Kind.LPAREN) {
			position++;
			List<Node> arguments = arguments();
			Node result = new Node.FunctionCall(start, previousEnd(), start, spelling, arguments);
			refuseSecondArguments(GateRules.REPEATED_CALL, "the result of `" + spelling + "(...)` cannot be called again.");
			return result;
		}
		if (kind == Kind.COLON) {
			Token function = token(position + 2);
			if ((function.kind() == Kind.IDENTIFIER) && (token(position + 3).kind() == Kind.LPAREN)) {
				throw namespaced(name, function);
			}
		}
		position++;
		return new Node.Identifier(start, name.end(), start, spelling);
	}

	/**
	 * Makes the refusal of a function from a namespace, <code>ns:f(</code>. In the middle of a {@code ?:}, EL reads
	 * <code>a ? b : c(1)</code> this way too, so the message there says to put the middle in parentheses, and gives that
	 * as the replacement when the gate accepts the text with it.
	 *
	 * @param prefix the namespace
	 * @param function the function's name
	 * @return the exception
	 */
	private @Nonnull GateSyntaxException namespaced(@Nonnull Token prefix, @Nonnull Token function) {
		int start = prefix.start();
		String found = text.substring(start, function.end());
		String shown = GateSyntaxException.shown(found);
		String namespace = text(prefix);
		if (inChoiceMiddle) {
			GateProblem problem = GateSyntaxException.problem(text,
																start,
																namespace.length(),
																GateRules.NAMESPACED_FUNCTION,
																found,
																"`:` and the value when the condition is false",
																"EL reads `" + shown + "(` as the function `" + GateSyntaxException.shown(text(function)) +
																	"` of the namespace `" + GateSyntaxException.shown(namespace) +
																	"`, not as the end of the middle of `?:`. Put the middle in parentheses.");
			return new GateSyntaxException(withReplacement(problem, '(' + namespace + ')'));
		}
		return new GateSyntaxException(GateSyntaxException.problem(text,
																	start,
																	found.length(),
																	GateRules.NAMESPACED_FUNCTION,
																	found,
																	"a function without a namespace",
																	'`' + shown + "(` calls a function from a namespace, which is not allowed. " +
																		"Only functions without a prefix may be called."));
	}

	/**
	 * Parses an argument list: <code>( [expression {, expression}] )</code>.
	 *
	 * @return the arguments
	 */
	private @Nonnull List<Node> arguments() {
		Token parenthesis = current();
		position++;
		enter(parenthesis);
		boolean outerMiddle = inChoiceMiddle;
		inChoiceMiddle = false;
		List<Node> result = new ArrayList<>(4);
		Token token = current();
		if (token.kind() != Kind.RPAREN) {
			result.add(choice());
			token = current();
			while (token.kind() == Kind.COMMA) {
				position++;
				result.add(choice());
				token = current();
			}
		}
		inChoiceMiddle = outerMiddle;
		expect(Kind.RPAREN, result.isEmpty() ? "an argument or `)`" : "`,` or `)`");
		depth--;
		return result;
	}

	/**
	 * Opens a level of nesting, refusing one more than {@link #MAX_DEPTH}.
	 *
	 * @param token the token that opens it
	 */
	private void enter(@Nonnull Token token) {
		depth++;
		if (depth > MAX_DEPTH) {
			String found = text(token);
			throw new GateSyntaxException(GateSyntaxException.problem(text,
																		token.start(),
																		found.length(),
																		GateRules.TOO_DEEP,
																		found,
																		AT_MOST + MAX_DEPTH + " levels of nesting",
																		"the expression nests more than " + MAX_DEPTH +
																			" levels deep here (brackets, parentheses, calls, prefix operators and " +
																			"`?:` each count one level)."));
		}
	}

	/**
	 * Consumes the current token, which must be of a kind.
	 *
	 * @param kind the kind
	 * @param expected what was expected, for the message
	 */
	private void expect(@Nonnull Kind kind, @Nonnull String expected) {
		Token token = current();
		if (token.kind() != kind) {
			throw unexpected(token, GateRules.SYNTAX, expected);
		}
		position++;
	}

	/**
	 * Makes the refusal of a token where something else was expected. A token refused wherever it stands, such as
	 * {@code ->} or {@code ;}, is reported in its place even when it comes later in the text, so that
	 * <code>(a, b) -> a</code> is refused as a lambda expression rather than for its comma.
	 *
	 * @param token the token
	 * @param rule the rule's code
	 * @param expected what was expected
	 * @return the exception
	 */
	private @Nonnull GateSyntaxException unexpected(@Nonnull Token token, @Nonnull String rule, @Nonnull String expected) {
		GateProblem problem = tokens.get(tokens.size() - 1).problem();
		if (problem != null) {
			return new GateSyntaxException(problem);
		}
		Kind kind = token.kind();
		int start = token.start();
		if (kind == Kind.END) {
			return new GateSyntaxException(GateSyntaxException.problem(text,
																		start,
																		0,
																		rule,
																		GateSyntaxException.END,
																		expected,
																		"the expression ends where " + expected + " was expected."));
		}
		String found = text(token);
		if (kind == Kind.INSTANCEOF) {
			return new GateSyntaxException(GateSyntaxException.problem(text,
																		start,
																		found.length(),
																		GateRules.INSTANCEOF,
																		found,
																		expected,
																		"`instanceof` is reserved in EL and cannot be used."));
		}
		return new GateSyntaxException(GateSyntaxException.problem(text,
																	start,
																	found.length(),
																	rule,
																	found,
																	expected,
																	"found `" + GateSyntaxException.shown(found) + "` where " + expected +
																		" was expected."));
	}

	/**
	 * Returns the current token.
	 *
	 * @return the token
	 */
	private @Nonnull Token current() {
		return tokens.get(position);
	}

	/**
	 * Returns a token, or the last one (the end, or the refusal) for an index past it.
	 *
	 * @param index the token's index
	 * @return the token
	 */
	private @Nonnull Token token(int index) {
		return tokens.get(Math.min(index, tokens.size() - 1));
	}

	/**
	 * Returns the offset just after the last token consumed.
	 *
	 * @return the offset
	 */
	private int previousEnd() {
		return tokens.get(position - 1).end();
	}

	/**
	 * Returns a token's text.
	 *
	 * @param token the token
	 * @return the text
	 */
	private @Nonnull String text(@Nonnull Token token) {
		return text.substring(token.start(), token.end());
	}

	/**
	 * Returns a string literal's value, with its escapes resolved as EL resolves them: a backslash before a backslash
	 * or the string's quote stands for that character.
	 *
	 * @param token the literal
	 * @return the value
	 */
	private @Nonnull String string(@Nonnull Token token) {
		int start = token.start();
		int end = token.end() - 1;
		StringBuilder result = new StringBuilder(end - start);
		int i = start + 1;
		while (i < end) {
			char c = text.charAt(i);
			if (c == '\\') {
				c = text.charAt(i + 1);
				i += 2;
			}
			else {
				i++;
			}
			result.append(c);
		}
		return result.toString();
	}

	/**
	 * A node on the stack of {@link #checkHeight(Node)}.
	 */
	private static final class Frame {
		/** The node. */
		private final Node node;

		/** Its children, in the order of the text. */
		private final List<Node> children;

		/** The index of the next child to visit. */
		private int next;

		/** The height of its highest child visited so far, 0 before any. */
		private int height;

		/**
		 * Makes the frame of a node.
		 *
		 * @param node the node
		 */
		private Frame(@Nonnull Node node) {
			this.node = node;
			children = children(node);
		}

		/**
		 * Returns a node's children, in the order of the text.
		 *
		 * @param node the node
		 * @return the children, none for a literal or a name
		 */
		private static @Nonnull List<Node> children(@Nonnull Node node) {
			List<Node> result = new ArrayList<>(3);
			if (node instanceof Node.Binary binary) {
				result.add(binary.left());
				result.add(binary.right());
			}
			else if (node instanceof Node.Unary unary) {
				result.add(unary.operand());
			}
			else if (node instanceof Node.Property property) {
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
			else if (node instanceof Node.Conditional conditional) {
				result.add(conditional.condition());
				result.add(conditional.whenTrue());
				result.add(conditional.whenFalse());
			}
			return result;
		}
	}
}
