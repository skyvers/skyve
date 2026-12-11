package org.skyve.impl.bind;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Evaluates and types the expressions of an agent's task in the task mode: skyve-core's restricted data mode with the
 * task rules on top (P5, P23). Neither ever uses the full EL, {@link ExpressionEvaluator#validate} or
 * {@link BindUtil#formatMessage}.
 *
 * <p>An expression is literal text, one <code>{...}</code> part, or both. Literal text alone is itself (a backslash
 * escapes a brace); one part alone is its value; text with parts is a string, each part's value written as display
 * text, and a value is never scanned for expressions, so text an expression produced is never evaluated. A part is:
 * <ul>
 * <li><code>{el:...}</code>: EL in the task mode. Its names are the task's inputs and variables, {@code bean} (the
 * 		current view's visible fields, by binding, a dotted binding read as one) and the fixed Skyve functions but the
 * 		{@code newDecimal} ones. Method calls, class names, static members, constructors (but the {@code Decimal}
 * 		types' constructors and fields), assignment, {@code ;}, lambdas, decimal literals, {@code user} and
 * 		{@code stash} are refused, as are more than {@value TaskExpressionText#MAX_LENGTH} characters, more than
 * 		{@value TaskExpressionText#MAX_DEPTH} levels of nesting, and a binary fraction as a value or a {@code Decimal}
 * 		argument: a {@code Double}, which a division of whole numbers, a remainder of a decimal or arithmetic on text
 * 		gives, or a decimal of more than {@value TaskExpressionText#MAX_SCALE} places, which a double's expansion in
 * 		decimal arithmetic gives (see {@link DataELResolver} and {@link TaskExpressionText}). A decimal is a
 * 		{@link BigDecimal}, so that EL keeps its scale; dividing one rounds half up to the scale of the dividend
 * 		({@code 22.00 / 7} is {@code 3.14}). Whole numbers are {@code long}s, whose arithmetic wraps past
 * 		{@link Long#MAX_VALUE}. No call is written, but {@code +=} joins values as text through their
 * 		{@code toString()}, so {@code bean += ''} is the visible fields as text.</li>
 * <li><code>{binding}</code> and <code>{bean:binding}</code>: the field the view shows with that binding.</li>
 * <li><code>{USER}</code>, <code>{USERID}</code>, <code>{USERNAME}</code>, <code>{CONTACTID}</code>,
 * 		<code>{DATAGROUPID}</code>, <code>{CUSTOMER}</code>, <code>{DATE}</code>, <code>{TIME}</code>,
 * 		<code>{DATETIME}</code>, <code>{TIMESTAMP}</code>, <code>{i18n:key}</code> and <code>{role:module.role}</code>,
 * 		as everywhere in Skyve, with no format suffix.</li>
 * </ul>
 * Any other prefix ({@code stash}, {@code disp}, {@code desc}, {@code rtel}, {@code user} or an application's) is
 * refused. The names {@code bean}, {@code user} and {@code stash}, and the fixed functions' names, cannot be inputs or
 * variables.
 *
 * <p>Typing evaluates against typed placeholders inside the same task mode: each input and variable is a value of its
 * type, and {@code bean} is the current document, whose attributes (inherited ones too, and implicit ones as text) are
 * typed from metadata, not the generated class, so that a task added with a new document types on its first generate;
 * an association is typed as its bizId, a {@link String}, a collection as a {@link List} of rows, each a {@link Map}.
 * A fixed function or a {@code Decimal} constructor gives a value of its type, and is not run.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
public final class TaskExpressionEvaluator {
	/** The built-in expressions of a task, each with its type. */
	private static final Map<String, Class<?>> BUILT_INS = Map.of(ExpressionEvaluator.USER_EXPRESSION, String.class,
																	ExpressionEvaluator.USERID_EXPRESSION, String.class,
																	ExpressionEvaluator.USERNAME_EXPRESSION, String.class,
																	ExpressionEvaluator.CONTACTID_EXPRESSION, String.class,
																	ExpressionEvaluator.DATAGROUPID_EXPRESSION, String.class,
																	ExpressionEvaluator.CUSTOMER_EXPRESSION, String.class,
																	ExpressionEvaluator.DATE_EXPRESSION, DateOnly.class,
																	ExpressionEvaluator.TIME_EXPRESSION, TimeOnly.class,
																	ExpressionEvaluator.DATETIME_EXPRESSION, DateTime.class,
																	ExpressionEvaluator.TIMESTAMP_EXPRESSION, Timestamp.class);
	/**
	 * The expression context's own names, {@code bean}, {@code user} and {@code stash}, which no input, output or
	 * variable of a task, and no {@code var} of a behaviour {@code forEach}, may have.
	 */
	public static final Set<String> RESERVED_NAMES = Set.of(ELExpressionEvaluator.BEAN_VARIABLE,
															ELExpressionEvaluator.USER_VARIABLE,
															ELExpressionEvaluator.STASH_VARIABLE);
	/** The names of the task mode's fixed functions, such as {@code newDateOnly}, which no input or variable may hide. */
	public static final Set<String> FUNCTION_NAMES = Set.copyOf(ELExpressionEvaluator.fixedFunctionNames());
	/** A binding the view can show: names separated by dots. */
	private static final Pattern BINDING = Pattern.compile("[A-Za-z_$][\\w$]*+(?:\\.[A-Za-z_$][\\w$]*+)*+");
	/** The start of an {@code el} part's text. */
	private static final Pattern EL_START = Pattern.compile("\\s*" + ELExpressionEvaluator.EL_PREFIX + "\\s*:");
	/** The start of the message of an expression's error. */
	private static final String EXPRESSION = "Expression ";

	/**
	 * One part of an expression: literal text, or the text between the braces of a <code>{...}</code> part.
	 *
	 * @param text the literal text, or the text between the braces
	 * @param braced {@code true} for a <code>{...}</code> part
	 */
	private record Part(@Nonnull String text, boolean braced) {}

	/**
	 * Prevents construction: the evaluator is static.
	 */
	private TaskExpressionEvaluator() {
		// static
	}

	/**
	 * Evaluates a task expression at run time.
	 *
	 * @param expression the expression, such as {@code {el:amount * 2}} or a literal; never {@code null}
	 * @param variables the task's inputs and variables by name, already typed for expressions (a Skyve {@code Decimal}
	 * 			as {@link java.math.BigDecimal}); never {@code null}
	 * @param bean the current view's visible fields as a flat map keyed by binding as the observation lists them
	 * 			({@code "contact.name"}), so that {@code bean.contact.name} and {@code {contact.name}} both read that
	 * 			key; never {@code null}
	 * @return the value, which may be {@code null}; a string when the expression is literal text, or text with parts
	 * @throws RefusedExpressionException if the expression uses a form the task mode refuses
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be evaluated for any other reason,
	 * 			such as a field the view does not show
	 */
	public static @Nullable Object evaluate(@Nonnull String expression,
												@Nonnull Map<String, Object> variables,
												@Nonnull Map<String, Object> bean) {
		try {
			List<Part> parts = parts(expression);
			Map<String, Object> names = new HashMap<>();
			for (Map.Entry<String, Object> variable : variables.entrySet()) {
				names.put(name(variable.getKey()), DataELResolver.bigDecimal(variable.getValue()));
			}
			names.put(ELExpressionEvaluator.BEAN_VARIABLE, bean);
			Part only = (parts.size() == 1) ? parts.get(0) : null;
			if ((only != null) && only.braced()) {
				return evaluatePart(only.text(), names, bean);
			}
			StringBuilder result = new StringBuilder();
			Customer customer = null; // only text with parts needs it
			for (Part part : parts) {
				String text = part.text();
				if (part.braced()) {
					if (customer == null) {
						customer = CORE.getCustomer();
					}
					result.append(BindUtil.toDisplay(customer, evaluatePart(text, names, bean)));
				}
				else {
					result.append(text);
				}
			}
			return result.toString();
		}
		catch (RuntimeException e) {
			throw failure(expression, e);
		}
		catch (@SuppressWarnings("unused") StackOverflowError e) {
			throw tooDeep(expression);
		}
	}

	/**
	 * Types a task expression for validation, against typed placeholders inside the task mode, with {@code bean}
	 * typed from the current document's attributes.
	 *
	 * @param expression the expression; never {@code null}
	 * @param variables the types of the task's inputs and variables by name; one named like {@link #RESERVED_NAMES}
	 * 			or {@link #FUNCTION_NAMES}, which the validator reports at its declaration, is left out, so that it hides
	 * 			nothing; never {@code null}
	 * @param customer the customer whose metadata types {@code bean}; never {@code null}
	 * @param document the current document, whose attributes type {@code bean}, or {@code null} when no record is open
	 * @return the expression's type: {@link String} for literal text or text with parts, {@link BigDecimal} for a
	 * 			decimal, {@link String} for an association (its bizId) or an enumeration (its code), {@link List} for a
	 * 			collection, {@link Object} for {@code null}; never {@code null}
	 * @throws RefusedExpressionException if the expression uses a form the task mode refuses
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be typed for any other reason, such as a
	 * 			name that is not an attribute of the document
	 */
	public static @Nonnull Class<?> typeOf(@Nonnull String expression,
											@Nonnull Map<String, Class<?>> variables,
											@Nonnull Customer customer,
											@Nullable Document document) {
		try {
			List<Part> parts = parts(expression);
			Map<String, Object> names = new HashMap<>();
			for (Map.Entry<String, Class<?>> variable : variables.entrySet()) {
				String name = variable.getKey();
				// the validator reports an input or variable named so once, at its declaration; it hides nothing here
				if ((! RESERVED_NAMES.contains(name)) && (! FUNCTION_NAMES.contains(name))) {
					names.put(name, DataELResolver.placeholder(variable.getValue()));
				}
			}
			if (document != null) {
				names.put(ELExpressionEvaluator.BEAN_VARIABLE, document);
			}
			Class<?> result = String.class;
			for (Part part : parts) {
				if (part.braced()) {
					result = typePart(part.text(), names, customer);
				}
			}
			return ((parts.size() == 1) && parts.get(0).braced()) ? result : String.class;
		}
		catch (RuntimeException e) {
			throw failure(expression, e);
		}
		catch (@SuppressWarnings("unused") StackOverflowError e) {
			throw tooDeep(expression);
		}
	}

	/**
	 * Evaluates one <code>{...}</code> part at run time.
	 *
	 * @param text the text between the braces
	 * @param names {@code bean} and the inputs and variables
	 * @param bean the current view's visible fields by binding
	 * @return the value
	 */
	private static @Nullable Object evaluatePart(@Nonnull String text, @Nonnull Map<String, Object> names, @Nonnull Map<String, Object> bean) {
		String content = text.trim();
		int colonIndex = content.indexOf(':');
		if (colonIndex < 0) {
			return BUILT_INS.containsKey(content) ?
						ExpressionEvaluator.evaluate('{' + content + '}') :
						field(bean, binding(content));
		}
		String prefix = content.substring(0, colonIndex).trim();
		String body = content.substring(colonIndex + 1).trim();
		return switch (prefix) {
			case ELExpressionEvaluator.EL_PREFIX -> ELExpressionEvaluator.evaluateTask(body, names);
			case BindingExpressionEvaluator.PREFIX -> field(bean, binding(body));
			case I18NExpressionEvaluator.PREFIX -> {
				checkKey(body);
				yield ExpressionEvaluator.evaluate('{' + prefix + ':' + body + '}');
			}
			case RoleExpressionEvaluator.PREFIX -> {
				checkRole(body);
				yield ExpressionEvaluator.evaluate('{' + prefix + ':' + body + '}');
			}
			default -> throw RefusedExpressionException.inTask(content, "the prefix " + prefix);
		};
	}

	/**
	 * Types one <code>{...}</code> part.
	 *
	 * @param text the text between the braces
	 * @param names {@code bean}, the current document, and the inputs and variables as typed placeholders
	 * @param customer the customer whose metadata types {@code bean}
	 * @return the part's type
	 */
	private static @Nonnull Class<?> typePart(@Nonnull String text, @Nonnull Map<String, Object> names, @Nonnull Customer customer) {
		String content = text.trim();
		int colonIndex = content.indexOf(':');
		if (colonIndex < 0) {
			Class<?> result = BUILT_INS.get(content);
			return (result == null) ? typeOfBinding(binding(content), names, customer) : result;
		}
		String prefix = content.substring(0, colonIndex).trim();
		String body = content.substring(colonIndex + 1).trim();
		return switch (prefix) {
			case ELExpressionEvaluator.EL_PREFIX -> type(ELExpressionEvaluator.validateTask(body, names, customer), names);
			case BindingExpressionEvaluator.PREFIX -> typeOfBinding(binding(body), names, customer);
			case I18NExpressionEvaluator.PREFIX -> {
				checkKey(body);
				yield String.class;
			}
			case RoleExpressionEvaluator.PREFIX -> {
				checkRole(body);
				yield Boolean.class;
			}
			default -> throw RefusedExpressionException.inTask(content, "the prefix " + prefix);
		};
	}

	/**
	 * Types a binding the view shows, as {@code bean} reads it.
	 *
	 * @param binding the binding
	 * @param names {@code bean}, the current document, and the inputs and variables as typed placeholders
	 * @param customer the customer whose metadata types {@code bean}
	 * @return the binding's type
	 */
	private static @Nonnull Class<?> typeOfBinding(@Nonnull String binding, @Nonnull Map<String, Object> names, @Nonnull Customer customer) {
		return type(ELExpressionEvaluator.validateTask(ELExpressionEvaluator.BEAN_VARIABLE + '.' + binding, names, customer), names);
	}

	/**
	 * Returns the type a validation placeholder stands for.
	 *
	 * @param placeholder what an expression evaluated to against typed placeholders
	 * @param names the names it was evaluated with, whose {@code bean} is the current document
	 * @return {@link Map} for {@code bean} itself and for a row of a collection, {@link String} for another document (an
	 * 			association, read as its bizId), {@link List} for a list (a collection), the class itself for a class,
	 * 			{@link Object} for
	 * 			{@code null}, and otherwise the placeholder's class
	 */
	private static @Nonnull Class<?> type(@Nullable Object placeholder, @Nonnull Map<String, Object> names) {
		if (placeholder == null) {
			return Object.class;
		}
		if (placeholder == names.get(ELExpressionEvaluator.BEAN_VARIABLE)) {
			return Map.class;
		}
		if (placeholder instanceof Document) {
			return String.class;
		}
		if (placeholder instanceof DataELResolver.TaskRow) {
			return Map.class;
		}
		if (placeholder instanceof List<?>) {
			return List.class;
		}
		return (placeholder instanceof Class<?> type) ? type : placeholder.getClass();
	}

	/**
	 * Checks the name of an input or variable at run time.
	 *
	 * @param name the name
	 * @return the name
	 * @throws DomainException if the name is one of {@link #RESERVED_NAMES} or {@link #FUNCTION_NAMES}, which it would
	 * 			hide
	 */
	private static @Nonnull String name(@Nonnull String name) {
		if (RESERVED_NAMES.contains(name) || FUNCTION_NAMES.contains(name)) {
			throw new DomainException("The name " + name + " is reserved, so no input or variable of a task can have it", false);
		}
		return name;
	}

	/**
	 * Returns the refusal of an expression whose evaluation overflowed the stack, which the lexical limits make rare
	 * ({@code - - - ... 1}, say) but which must not leave the evaluator as an {@link Error}.
	 *
	 * @param expression the expression
	 * @return the refusal
	 */
	private static @Nonnull RefusedExpressionException tooDeep(@Nonnull String expression) {
		return RefusedExpressionException.inTask(expression, "more nesting than the stack can evaluate");
	}

	/**
	 * Reads a field the view shows.
	 *
	 * @param bean the current view's visible fields by binding
	 * @param binding the binding
	 * @return the value, a Skyve decimal as a {@link BigDecimal}
	 * @throws DomainException if the view does not show the binding
	 */
	private static @Nullable Object field(@Nonnull Map<String, Object> bean, @Nonnull String binding) {
		if (! bean.containsKey(binding)) {
			throw new DomainException(EXPRESSION + '{' + binding + "} reads " + binding + ", which the view does not show", false);
		}
		return DataELResolver.bigDecimal(bean.get(binding));
	}

	/**
	 * Checks a binding's text.
	 *
	 * @param binding the text
	 * @return the binding
	 * @throws DomainException if the text is not names separated by dots
	 */
	private static @Nonnull String binding(@Nonnull String binding) {
		if (! BINDING.matcher(binding).matches()) {
			throw new DomainException(EXPRESSION + '{' + binding + "} is not a binding, a built-in expression or a prefixed expression", false);
		}
		return binding;
	}

	/**
	 * Checks an i18n key.
	 *
	 * @param key the key
	 * @throws DomainException if the key is empty or has a format suffix, which a task does not have
	 */
	private static void checkKey(@Nonnull String key) {
		if (key.isEmpty() || (key.indexOf('|') >= 0)) {
			throw new DomainException(EXPRESSION + "{i18n:" + key + "} needs a key, with no format suffix", false);
		}
	}

	/**
	 * Checks a role's name.
	 *
	 * @param role the role, as {@code module.role}
	 * @throws DomainException if the role is not {@code module.role}, or has a format suffix
	 */
	private static void checkRole(@Nonnull String role) {
		int dotIndex = role.indexOf('.');
		if ((dotIndex <= 0) || (dotIndex == role.length() - 1) || (role.indexOf('|') >= 0)) {
			throw new DomainException(EXPRESSION + "{role:" + role + "} needs a role as <module>.<role>, with no format suffix", false);
		}
	}

	/**
	 * Splits an expression into its literal text and its <code>{...}</code> parts. A backslash before a brace makes it
	 * literal; a <code>}</code> outside a part is literal. An {@code el} part ends at the <code>}</code> that closes it
	 * outside its string literals, so that it can hold braces in a string or a map; any other part ends at its first
	 * <code>}</code> and holds no <code>{</code>.
	 *
	 * @param expression the expression
	 * @return the parts, in order; none for an empty expression
	 * @throws DomainException if a part is not closed, or holds a <code>{</code> when it is not an {@code el} part
	 */
	private static @Nonnull List<Part> parts(@Nonnull String expression) {
		List<Part> result = new ArrayList<>();
		StringBuilder literal = new StringBuilder();
		int length = expression.length();
		int i = 0;
		while (i < length) {
			char c = expression.charAt(i);
			char next = (i + 1 < length) ? expression.charAt(i + 1) : '\0';
			if ((c == '\\') && ((next == '{') || (next == '}'))) {
				literal.append(next);
				i += 2;
			}
			else if (c == '{') {
				if (! literal.isEmpty()) {
					result.add(new Part(literal.toString(), false));
					literal.setLength(0);
				}
				int end = closingBrace(expression, i);
				result.add(new Part(expression.substring(i + 1, end), true));
				i = end + 1;
			}
			else {
				literal.append(c);
				i++;
			}
		}
		if (! literal.isEmpty()) {
			result.add(new Part(literal.toString(), false));
		}
		return result;
	}

	/**
	 * Finds the <code>}</code> that closes a part.
	 *
	 * @param expression the expression
	 * @param open the index of the part's <code>{</code>
	 * @return the index of its <code>}</code>
	 * @throws DomainException if there is none, or a part other than an {@code el} part holds a <code>{</code>
	 */
	private static int closingBrace(@Nonnull String expression, int open) {
		if (EL_START.matcher(expression).region(open + 1, expression.length()).lookingAt()) {
			return elClosingBrace(expression, open);
		}
		int result = expression.indexOf('}', open + 1);
		int brace = expression.indexOf('{', open + 1);
		if ((brace >= 0) && ((result < 0) || (brace < result))) {
			throw new DomainException(EXPRESSION + expression + " has a { inside a part that is not an el expression", false);
		}
		if (result < 0) {
			throw unclosed(expression);
		}
		return result;
	}

	/**
	 * Finds the <code>}</code> that closes an {@code el} part: the first one outside string literals that closes no
	 * <code>{</code> of the expression itself.
	 *
	 * @param expression the expression
	 * @param open the index of the part's <code>{</code>
	 * @return the index of its <code>}</code>
	 * @throws DomainException if there is none
	 */
	private static int elClosingBrace(@Nonnull String expression, int open) {
		int length = expression.length();
		int depth = 0;
		int i = open + 1;
		while (i < length) {
			char c = expression.charAt(i);
			if ((c == '\'') || (c == '"')) {
				i = ELExpressionEvaluator.endOfStringLiteral(expression, i);
			}
			else {
				if (c == '{') {
					depth++;
				}
				else if (c == '}') {
					if (depth == 0) {
						return i;
					}
					depth--;
				}
				i++;
			}
		}
		throw unclosed(expression);
	}

	/**
	 * Returns the exception for a part that no <code>}</code> closes.
	 *
	 * @param expression the expression
	 * @return the exception
	 */
	private static @Nonnull DomainException unclosed(@Nonnull String expression) {
		return new DomainException(EXPRESSION + expression + " has a { that no } closes", false);
	}

	/**
	 * Returns the exception for an expression that failed: the exception itself if it is a {@link DomainException}
	 * (a refusal among them, which EL passes on from the resolver unwrapped), and otherwise a {@link DomainException}
	 * naming the expression and the cause.
	 *
	 * @param expression the expression
	 * @param e what it threw
	 * @return the exception to throw
	 */
	private static @Nonnull DomainException failure(@Nonnull String expression, @Nonnull RuntimeException e) {
		if (e instanceof DomainException domain) {
			return domain;
		}
		return new DomainException(EXPRESSION + expression + " cannot be evaluated: " + e.getMessage(), e, false);
	}
}
