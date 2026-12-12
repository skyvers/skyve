package org.skyve.impl.bind.gate;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Splits the text of an expression, as EL gets it between <code>${</code> and <code>}</code>, into tokens by
 * Expressly 6's token rules, so that {@link ExpressionParser} reads every text as EL reads it.
 *
 * <p>The rules are Expressly's, as the EL gate's step 0 found them by running its parser:
 * <ul>
 * <li>Only space, tab, {@code \n} and {@code \r} are whitespace.</li>
 * <li>The longest match wins, and a keyword wins a tie with a name: {@code eq} is the operator, {@code eqx} a name.</li>
 * <li>A string literal is quoted with {@code '} or {@code "}; in it a backslash escapes only a backslash or the
 * 		string's own quote, and a raw new line is allowed.</li>
 * <li>A whole literal is ASCII digits, with no sign, underscore, base or suffix; a decimal literal has a {@code .}, an
 * 		exponent or both ({@code 1.}, {@code .5}, {@code 1e3}).</li>
 * <li>A name starts with a letter of Expressly's own table or {@code #}, and goes on with letters and ASCII digits
 * 		(not Java's identifier rules).</li>
 * </ul>
 *
 * <p>The tokens the gate refuses wherever they stand are refused here, so that they are refused inside call arguments
 * and brackets too: {@code ;}, {@code =}, {@code ->}, <code>{</code> (a set or map literal), <code>}</code> (which would
 * end the expression early), a nested <code>${</code> or <code>#{</code>, and any character Expressly does not accept.
 *
 * <p>Complexity: O(n) time and space in the length of the text.
 */
final class ExpressionTokenizer {
	/** The most characters an expression may have. */
	static final int MAX_LENGTH = 4096;

	/** The keywords, which can never be names, by their spelling. */
	private static final Map<String, Kind> KEYWORDS = Map.ofEntries(Map.entry("true", Kind.TRUE),
																		Map.entry("false", Kind.FALSE),
																		Map.entry("null", Kind.NULL),
																		Map.entry("and", Kind.AND),
																		Map.entry("or", Kind.OR),
																		Map.entry("not", Kind.NOT),
																		Map.entry("eq", Kind.EQ),
																		Map.entry("ne", Kind.NE),
																		Map.entry("lt", Kind.LT),
																		Map.entry("gt", Kind.GT),
																		Map.entry("le", Kind.LE),
																		Map.entry("ge", Kind.GE),
																		Map.entry("div", Kind.DIV),
																		Map.entry("mod", Kind.MOD),
																		Map.entry("empty", Kind.EMPTY),
																		Map.entry("instanceof", Kind.INSTANCEOF));

	/**
	 * The ranges of Expressly's name letters from U+00C0 up, as pairs of first and last character. Below U+00C0 they are
	 * {@code $}, {@code _} and the ASCII letters.
	 */
	private static final char[] LETTER_RANGES = {'\u00c0', '\u00d6', '\u00d8', '\u00f6', '\u00f8', '\u1fff', '\u3040', '\u318f',
													'\u3300', '\u337f', '\u3400', '\u3d2d', '\u4e00', '\u9fff', '\uf900', '\ufaff'};

	/**
	 * The kinds of token.
	 */
	enum Kind {
		/** A string literal. */
		STRING,
		/** A whole-number literal. */
		WHOLE,
		/** A decimal or exponent literal. */
		DECIMAL,
		/** {@code true}. */
		TRUE,
		/** {@code false}. */
		FALSE,
		/** {@code null}. */
		NULL,
		/** A name. */
		IDENTIFIER,
		/** {@code .} */
		DOT,
		/** {@code (} */
		LPAREN,
		/** {@code )} */
		RPAREN,
		/** {@code [} */
		LBRACK,
		/** {@code ]} */
		RBRACK,
		/** {@code :} */
		COLON,
		/** {@code ,} */
		COMMA,
		/** {@code ?} */
		QUESTION,
		/** {@code +} */
		PLUS,
		/** {@code -} */
		MINUS,
		/** {@code *} */
		MULT,
		/** {@code /} or {@code div}. */
		DIV,
		/** {@code %} or {@code mod}. */
		MOD,
		/** {@code +=} */
		CONCAT,
		/** {@code ==} or {@code eq}. */
		EQ,
		/** {@code !=} or {@code ne}. */
		NE,
		/** {@code <} or {@code lt}. */
		LT,
		/** {@code >} or {@code gt}. */
		GT,
		/** {@code <=} or {@code le}. */
		LE,
		/** {@code >=} or {@code ge}. */
		GE,
		/** {@code &&} or {@code and}. */
		AND,
		/** {@code ||} or {@code or}. */
		OR,
		/** {@code !} or {@code not}. */
		NOT,
		/** {@code empty}. */
		EMPTY,
		/** {@code instanceof}, reserved by EL with no meaning. */
		INSTANCEOF,
		/** The end of the text. */
		END,
		/** Text the gate refuses; the token carries the problem, and nothing follows it. */
		ERROR
	}

	/**
	 * A token.
	 *
	 * @param kind the kind
	 * @param start the offset of its first character
	 * @param end the offset just after its last character
	 * @param problem why the text is refused, for {@link Kind#ERROR} only; otherwise {@code null}
	 */
	record Token(@Nonnull Kind kind, int start, int end, @Nullable GateProblem problem) {
		// a record
	}

	/** The text. */
	private final String text;

	/** The tokens so far. */
	private final List<Token> tokens;

	/**
	 * Creates a tokenizer.
	 *
	 * @param text the expression text
	 */
	private ExpressionTokenizer(@Nonnull String text) {
		this.text = text;
		tokens = new ArrayList<>(text.length() / 2 + 2);
	}

	/**
	 * Splits an expression into tokens. The last token is {@link Kind#END}, or {@link Kind#ERROR} at the first text
	 * the gate refuses wherever it stands; the parser reports that in place of a syntax error before it.
	 *
	 * @param text the expression text, at most {@link #MAX_LENGTH} characters (the parser checks the length first)
	 * @return the tokens, in order
	 */
	static @Nonnull List<Token> tokenize(@Nonnull String text) {
		ExpressionTokenizer tokenizer = new ExpressionTokenizer(text);
		tokenizer.run();
		return tokenizer.tokens;
	}

	/**
	 * Adds the tokens of the text, ending with {@link Kind#END} or {@link Kind#ERROR}.
	 */
	private void run() {
		int length = text.length();
		int i = 0;
		while (i < length) {
			char c = text.charAt(i);
			if (isWhitespace(c)) {
				i++;
			}
			else {
				i = token(i, c);
				if (i < 0) {
					return; // refused
				}
			}
		}
		tokens.add(new Token(Kind.END, length, length, null));
	}

	/**
	 * Adds the token that starts at an offset.
	 *
	 * @param start the offset
	 * @param c the character there
	 * @return the offset just after the token, or -1 when the text there is refused
	 */
	private int token(int start, char c) {
		if ((c == '\'') || (c == '"')) {
			return string(start, c);
		}
		if (isAsciiDigit(c) || ((c == '.') && isAsciiDigit(charAt(start + 1)))) {
			return number(start);
		}
		if ((c == '#') || isLetter(c)) {
			return name(start);
		}
		return operator(start, c);
	}

	/**
	 * Adds a string literal.
	 *
	 * @param start the offset of the opening quote
	 * @param quote the quote
	 * @return the offset just after the closing quote, or -1 when the literal is refused
	 */
	private int string(int start, char quote) {
		int length = text.length();
		int i = start + 1;
		while (i < length) {
			char c = text.charAt(i);
			if (c == quote) {
				return add(Kind.STRING, start, i + 1);
			}
			if (c == '\\') {
				char next = charAt(i + 1);
				if ((next != '\\') && (next != quote)) {
					if (i + 1 >= length) {
						break; // unterminated
					}
					String escape = text.substring(i, i + 2);
					return refuse(i,
									escape.length(),
									GateRules.STRING_ESCAPE,
									escape,
									"\\\\ or \\" + quote,
									'`' + GateSyntaxException.shown(escape) + "` is not an escape EL accepts: in a string quoted with " + quote +
										", a backslash may only escape a backslash (`\\\\`) or " + quote + " (`\\" + quote +
										"`). Write the character itself.");
				}
				i += 2;
			}
			else {
				i++;
			}
		}
		return refuse(start,
						length - start,
						GateRules.UNTERMINATED_STRING,
						String.valueOf(quote),
						"a closing " + quote,
						"the string that starts here has no closing " + quote + '.');
	}

	/**
	 * Adds a whole or decimal literal, by the longest match: digits with a {@code .} or an exponent are a decimal.
	 *
	 * @param start the offset of the first digit, or of a {@code .} before a digit
	 * @return the offset just after the literal
	 */
	private int number(int start) {
		int digitsEnd = digits(start);
		boolean decimal = false;
		int end = digitsEnd;
		if (charAt(end) == '.') {
			end = digits(end + 1);
			decimal = true;
		}
		int exponentEnd = exponent(end);
		if (exponentEnd > end) {
			end = exponentEnd;
			decimal = true;
		}
		return decimal ? add(Kind.DECIMAL, start, end) : add(Kind.WHOLE, start, digitsEnd);
	}

	/**
	 * Skips ASCII digits.
	 *
	 * @param start the offset to start at
	 * @return the offset of the first character that is not one
	 */
	private int digits(int start) {
		int i = start;
		while (isAsciiDigit(charAt(i))) {
			i++;
		}
		return i;
	}

	/**
	 * Matches an exponent, {@code e} or {@code E}, an optional sign and at least one digit.
	 *
	 * @param start the offset of the {@code e}
	 * @return the offset just after the exponent, or {@code start} when there is none
	 */
	private int exponent(int start) {
		char e = charAt(start);
		if ((e != 'e') && (e != 'E')) {
			return start;
		}
		int i = start + 1;
		char sign = charAt(i);
		if ((sign == '+') || (sign == '-')) {
			i++;
		}
		int end = digits(i);
		return (end > i) ? end : start;
	}

	/**
	 * Adds a name or keyword. A name starts with {@code #} or a letter and goes on with letters and ASCII digits.
	 * {@code #} is not a letter, so it can only be a name's first character, and the one name that ends with it is
	 * {@code #} itself. A name ending in {@code $} or {@code #} followed by <code>{</code> is a nested <code>${</code> or
	 * <code>#{</code>.
	 *
	 * @param start the offset of the first character
	 * @return the offset just after the name, or -1 when it is refused
	 */
	private int name(int start) {
		int i = start + 1;
		while (isLetter(charAt(i)) || isAsciiDigit(charAt(i))) {
			i++;
		}
		char last = text.charAt(i - 1);
		if ((charAt(i) == '{') && ((last == '$') || (last == '#'))) {
			String found = last + "{";
			return refuse(i - 1,
							2,
							GateRules.NESTED_EXPRESSION,
							found,
							"an expression without " + found,
							'`' + found + "` starts an expression inside the expression, which is not allowed. Write the inner " +
								"expression itself, without `" + found + "` and `}`.");
		}
		Kind keyword = KEYWORDS.get(text.substring(start, i));
		return add((keyword == null) ? Kind.IDENTIFIER : keyword, start, i);
	}

	/**
	 * Adds an operator or punctuation, or refuses the character.
	 *
	 * @param start the offset
	 * @param c the character there
	 * @return the offset just after the token, or -1 when it is refused
	 */
	private int operator(int start, char c) {
		char next = charAt(start + 1);
		Kind pair = pair(c, next);
		if (pair != null) {
			return add(pair, start, start + 2);
		}
		Kind single = single(c);
		if (single != null) {
			return add(single, start, start + 1);
		}
		switch (c) {
			case '-':
				if (next != '>') {
					return add(Kind.MINUS, start, start + 1);
				}
				return refuse(start, 2, GateRules.LAMBDA, "->", "no lambda expression", "`->` makes a lambda expression, which is not allowed.");
			case '=':
				return assignment(start, next);
			case ';':
				return refuse(start, 1, GateRules.SEMICOLON, ";", "one expression",
								"`;` separates statements in EL, and an expression is one statement.");
			case '{':
				return refuse(start, 1, GateRules.COLLECTION_LITERAL, "{", "a value",
								"`{` starts a set or map literal, which is not allowed.");
			case '}':
				return refuse(start, 1, GateRules.STRAY_BRACE, "}", "a } only inside a string",
								"a `}` outside a string would end the expression early.");
			case '&':
				return illegal(start, "&&");
			case '|':
				return illegal(start, "||");
			default:
				return illegal(start, null);
		}
	}

	/**
	 * Refuses a lone {@code =}. Before {@code >} or {@code <} it is most likely {@code >=} or {@code <=} written the
	 * wrong way round; otherwise {@code ==} is the likely intent. No replacement is given, as neither is sure.
	 *
	 * @param start the offset of the {@code =}
	 * @param next the next character, or {@code 0} at the end
	 * @return -1
	 */
	private int assignment(int start, char next) {
		if ((next == '>') || (next == '<')) {
			return refuse(start, 1, GateRules.ASSIGNMENT, "=", ">= or <= to compare",
							"`=` assigns a value in EL, which is not allowed. To compare, `>=` and `<=` are written with " +
								"the `=` second.");
		}
		return refuse(start, 1, GateRules.ASSIGNMENT, "=", "== to compare",
						"`=` assigns a value in EL, which is not allowed. To compare, use `==`.");
	}

	/**
	 * Returns the two-character operator a character and the next make, if any.
	 *
	 * @param c the character
	 * @param next the next character, or {@code 0} at the end
	 * @return {@code +=}, {@code <=}, {@code >=}, {@code !=}, {@code ==}, {@code &&} or {@code ||}, or {@code null}
	 */
	private static @Nullable Kind pair(char c, char next) {
		if (next == '=') {
			switch (c) {
				case '+':
					return Kind.CONCAT;
				case '<':
					return Kind.LE;
				case '>':
					return Kind.GE;
				case '!':
					return Kind.NE;
				case '=':
					return Kind.EQ;
				default:
					return null;
			}
		}
		if ((next == c) && ((c == '&') || (c == '|'))) {
			return (c == '&') ? Kind.AND : Kind.OR;
		}
		return null;
	}

	/**
	 * Returns the one-character operator or punctuation a character is, if any, other than {@code -}, which may start
	 * {@code ->}.
	 *
	 * @param c the character
	 * @return the kind, or {@code null}
	 */
	private static @Nullable Kind single(char c) {
		switch (c) {
			case '.':
				return Kind.DOT;
			case '(':
				return Kind.LPAREN;
			case ')':
				return Kind.RPAREN;
			case '[':
				return Kind.LBRACK;
			case ']':
				return Kind.RBRACK;
			case ':':
				return Kind.COLON;
			case ',':
				return Kind.COMMA;
			case '?':
				return Kind.QUESTION;
			case '*':
				return Kind.MULT;
			case '/':
				return Kind.DIV;
			case '%':
				return Kind.MOD;
			case '+':
				return Kind.PLUS;
			case '<':
				return Kind.LT;
			case '>':
				return Kind.GT;
			case '!':
				return Kind.NOT;
			default:
				return null;
		}
	}

	/**
	 * Refuses a character Expressly does not accept where it stands.
	 *
	 * @param start the offset of the character
	 * @param operator the operator meant, such as {@code &&} for a lone {@code &}, or {@code null}
	 * @return -1
	 */
	private int illegal(int start, @Nullable String operator) {
		int codePoint = text.codePointAt(start);
		int length = Character.charCount(codePoint);
		String found = text.substring(start, start + length);
		String shown = GateSyntaxException.shown(found);
		Integer code = Integer.valueOf(codePoint);
		String reason = shown.equals(found) ?
							String.format("EL does not accept the character `%s` (U+%04X) here.", found, code) :
							String.format("EL does not accept the character U+%04X here.", code);
		if (operator != null) {
			reason += " The operator is `" + operator + "`.";
		}
		return refuse(start, length, GateRules.ILLEGAL_CHARACTER, found, (operator == null) ? "a character EL accepts" : operator, reason);
	}

	/**
	 * Adds a token.
	 *
	 * @param kind the kind
	 * @param start the offset of its first character
	 * @param end the offset just after its last character
	 * @return {@code end}
	 */
	private int add(@Nonnull Kind kind, int start, int end) {
		tokens.add(new Token(kind, start, end, null));
		return end;
	}

	/**
	 * Adds an {@link Kind#ERROR} token for text the gate refuses.
	 *
	 * @param start the offset of the text
	 * @param length its length
	 * @param rule the rule's code
	 * @param found what was found
	 * @param expected what was expected
	 * @param reason what was found and why it is refused, as a sentence
	 * @return -1
	 */
	private int refuse(int start, int length, @Nonnull String rule, @Nonnull String found, @Nonnull String expected, @Nonnull String reason) {
		GateProblem problem = GateSyntaxException.problem(text, start, length, rule, found, expected, reason);
		tokens.add(new Token(Kind.ERROR, start, start + length, problem));
		return -1;
	}

	/**
	 * Returns the character at an offset, or {@code 0} past the end.
	 *
	 * @param i the offset
	 * @return the character
	 */
	private char charAt(int i) {
		return (i < text.length()) ? text.charAt(i) : 0;
	}

	/**
	 * Tests whether a character is whitespace to EL: space, tab, {@code \n} or {@code \r}, and nothing else.
	 *
	 * @param c the character
	 * @return {@code true} when it is
	 */
	private static boolean isWhitespace(char c) {
		return (c == ' ') || (c == '\t') || (c == '\n') || (c == '\r');
	}

	/**
	 * Tests whether a character is an ASCII digit.
	 *
	 * @param c the character
	 * @return {@code true} for {@code 0} to {@code 9}
	 */
	private static boolean isAsciiDigit(char c) {
		return (c >= '0') && (c <= '9');
	}

	/**
	 * Tests whether a character is a letter of Expressly's name table ({@code LETTER} in its grammar). Its
	 * {@code DIGIT} ranges beyond ASCII all lie in U+0100 to U+1FFF, so a letter or an ASCII digit is a name's part.
	 *
	 * @param c the character
	 * @return {@code true} when it is
	 */
	static boolean isLetter(char c) {
		if (c < '\u00c0') {
			return (c == '$') || (c == '_') || ((c >= 'A') && (c <= 'Z')) || ((c >= 'a') && (c <= 'z'));
		}
		for (int i = 0; i < LETTER_RANGES.length; i += 2) {
			if ((c >= LETTER_RANGES[i]) && (c <= LETTER_RANGES[i + 1])) {
				return true;
			}
		}
		return false;
	}
}
