package org.skyve.impl.bind;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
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
	/** The Skyve attribute types of the Java types a task's value has, which the gate types as that attribute type. */
	private static final Map<Class<?>, AttributeType> ATTRIBUTE_TYPES = Map.of(Decimal2.class, AttributeType.decimal2,
																				Decimal5.class, AttributeType.decimal5,
																				Decimal10.class, AttributeType.decimal10,
																				DateOnly.class, AttributeType.date,
																				TimeOnly.class, AttributeType.time,
																				DateTime.class, AttributeType.dateTime,
																				Timestamp.class, AttributeType.timestamp);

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
	 * Evaluates a task expression at run time. Each {@code el} part is checked by the EL gate first, with the inputs,
	 * variables and {@code bean} typed by their values ({@link #valueType(Object)}), then evaluated in the task mode.
	 *
	 * @param expression the expression, such as {@code {el:amount.multiply(2)}} or a literal; never {@code null}
	 * @param variables the task's inputs and variables by name, as their declared types give them (a decimal as a
	 * 			{@code Decimal2}, {@code Decimal5} or {@code Decimal10}); never {@code null}
	 * @param bean the current view's visible fields as a flat map keyed by binding as the observation lists them
	 * 			({@code "contact.name"}), so that {@code bean.contact.name} and {@code {contact.name}} both read that
	 * 			key; never {@code null}
	 * @return the value, which may be {@code null}; a string when the expression is literal text, or text with parts
	 * @throws RefusedExpressionException if the gate refuses an {@code el} part, or it uses a form the task mode refuses
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be evaluated for any other reason,
	 * 			such as a field the view does not show
	 */
	public static @Nullable Object evaluate(@Nonnull String expression,
												@Nonnull Map<String, Object> variables,
												@Nonnull Map<String, Object> bean) {
		return evaluate(ELExpressionEvaluator.GATE, expression, variables, bean);
	}

	/**
	 * Evaluates a task expression at run time through a gate (see {@link #evaluate(String, Map, Map)}).
	 *
	 * @param gate the gate to check each {@code el} part with first
	 * @param expression the expression; never {@code null}
	 * @param variables the task's inputs and variables by name; never {@code null}
	 * @param bean the current view's visible fields by binding; never {@code null}
	 * @return the value, which may be {@code null}
	 */
	static @Nullable Object evaluate(@Nonnull ExpressionGate gate,
										@Nonnull String expression,
										@Nonnull Map<String, Object> variables,
										@Nonnull Map<String, Object> bean) {
		try {
			List<Part> parts = parts(expression);
			Map<String, Object> names = new HashMap<>();
			Map<String, GateType> types = new LinkedHashMap<>();
			for (Map.Entry<String, Object> variable : variables.entrySet()) {
				String name = name(variable.getKey());
				Object value = variable.getValue();
				names.put(name, value);
				types.put(name, valueType(value));
			}
			names.put(ELExpressionEvaluator.BEAN_VARIABLE, bean);
			types.put(ELExpressionEvaluator.BEAN_VARIABLE, valueType(bean));
			Evaluation evaluation = null; // only parts need it
			StringBuilder result = new StringBuilder();
			for (Part part : parts) {
				String text = part.text();
				if (part.braced()) {
					if (evaluation == null) {
						Customer customer = userCustomer();
						evaluation = new Evaluation(gate, GateContext.task(customer, types, null), customer, names, bean);
					}
					if (parts.size() == 1) {
						return evaluatePart(text, evaluation);
					}
					result.append(BindUtil.toDisplay(evaluation.customer(), evaluatePart(text, evaluation)));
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
	 * Returns the customer of the user a task runs as, against whose metadata the gate types its expressions.
	 *
	 * @return	the customer; never {@code null}
	 * @throws IllegalStateException	when there is no user: a task always runs as one
	 */
	private static @Nonnull Customer userCustomer() {
		User user = AbstractPersistence.get().getUser();
		@SuppressWarnings({"null", "java:S2583"}) // a persistence has no user until one is set, whatever getUser() declares
		boolean noUser = (user == null);
		if (noUser) {
			throw new IllegalStateException("a task expression is typed against its user's customer, and there is no user");
		}
		return user.getCustomer();
	}

	/**
	 * What the parts of one expression are evaluated with at run time.
	 *
	 * @param gate the gate each {@code el} part is checked with
	 * @param context the gate's context: the task mode, the customer, and the names typed by their values
	 * @param customer the current user's customer
	 * @param names {@code bean} and the inputs and variables, as values
	 * @param bean the current view's visible fields by binding
	 */
	private record Evaluation(@Nonnull ExpressionGate gate,
								@Nonnull GateContext context,
								@Nonnull Customer customer,
								@Nonnull Map<String, Object> names,
								@Nonnull Map<String, Object> bean) {
		// a record
	}

	/**
	 * Types a task expression for validation: each {@code el} part is checked by the EL gate with the inputs and
	 * variables typed by their declarations and {@code bean} as the current document's fields, then typed against typed
	 * placeholders inside the task mode, with {@code bean} typed from the current document's attributes.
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
	 * @throws RefusedExpressionException if the gate refuses an {@code el} part, or it uses a form the task mode refuses
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be typed for any other reason, such as a
	 * 			name that is not an attribute of the document
	 */
	public static @Nonnull Class<?> typeOf(@Nonnull String expression,
											@Nonnull Map<String, Class<?>> variables,
											@Nonnull Customer customer,
											@Nullable Document document) {
		return typeOf(ELExpressionEvaluator.GATE, expression, variables, customer, document);
	}

	/**
	 * Types a task expression for validation through a gate (see {@link #typeOf(String, Map, Customer, Document)}).
	 *
	 * @param gate the gate to check each {@code el} part with first
	 * @param expression the expression; never {@code null}
	 * @param variables the types of the task's inputs and variables by name; never {@code null}
	 * @param customer the customer whose metadata types {@code bean}; never {@code null}
	 * @param document the current document, or {@code null} when no record is open
	 * @return the expression's type; never {@code null}
	 */
	static @Nonnull Class<?> typeOf(@Nonnull ExpressionGate gate,
										@Nonnull String expression,
										@Nonnull Map<String, Class<?>> variables,
										@Nonnull Customer customer,
										@Nullable Document document) {
		try {
			List<Part> parts = parts(expression);
			Map<String, Object> names = new HashMap<>();
			Map<String, GateType> types = new LinkedHashMap<>();
			for (Map.Entry<String, Class<?>> variable : variables.entrySet()) {
				String name = variable.getKey();
				// the validator reports an input or variable named so once, at its declaration; it hides nothing here
				if ((! RESERVED_NAMES.contains(name)) && (! FUNCTION_NAMES.contains(name))) {
					Class<?> type = variable.getValue();
					names.put(name, DataELResolver.placeholder(type));
					types.put(name, declaredType(type));
				}
			}
			if (document != null) {
				names.put(ELExpressionEvaluator.BEAN_VARIABLE, document);
				types.put(ELExpressionEvaluator.BEAN_VARIABLE, new GateType.Fields(Map.of(), document, false));
			}
			Typing typing = new Typing(gate, GateContext.task(customer, types, null), customer, names);
			Class<?> result = String.class;
			for (Part part : parts) {
				if (part.braced()) {
					result = typePart(part.text(), typing);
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
	 * What the parts of one expression are typed with.
	 *
	 * @param gate the gate each {@code el} part and binding is checked with
	 * @param context the gate's context: the task mode, the customer, and the names typed by their declarations
	 * @param customer the customer whose metadata types {@code bean}
	 * @param names {@code bean}, the current document, and the inputs and variables as typed placeholders
	 */
	private record Typing(@Nonnull ExpressionGate gate,
							@Nonnull GateContext context,
							@Nonnull Customer customer,
							@Nonnull Map<String, Object> names) {
		// a record
	}

	/**
	 * Returns the type the gate gives a value of a declared type of a task's input, output or variable, as the task
	 * validator types them: a Skyve decimal or temporal type as its attribute type, a geometry as {@code geometry}, and
	 * {@link Object} (not known) as {@link GateType#UNKNOWN}; any other class as {@link GateType#of(Class)}, so that a
	 * {@link String} is {@link GateType#STRING} and a {@link Boolean} {@link GateType#BOOLEAN}.
	 *
	 * @param type the declared type; never {@code null}
	 * @return the gate's type; never {@code null}
	 */
	static @Nonnull GateType declaredType(@Nonnull Class<?> type) {
		AttributeType attributeType = Geometry.class.isAssignableFrom(type) ? AttributeType.geometry : ATTRIBUTE_TYPES.get(type);
		if (attributeType != null) {
			return new GateType.Value(attributeType, null);
		}
		return Object.class.equals(type) ? GateType.UNKNOWN : GateType.of(type);
	}

	/**
	 * Returns the type the gate gives a value of a task at run time: {@code null} is {@link GateType#UNKNOWN}, which the
	 * gate refuses nothing about; a map, such as the view's fields or a grid's row, is {@link GateType.Fields} of its
	 * keys' values; a list of maps, such as a grid's rows, is {@link GateType.Fields} of every row's keys, many; an
	 * empty list, or one of other values, is {@link GateType#UNKNOWN}; anything else is typed by its class
	 * ({@link #declaredType(Class)}). A field typed {@link GateType#UNKNOWN} in one row takes its type from a later row.
	 * The view decodes each value by its widget's attribute type, so a value has its field's type: only a field with no
	 * value, or a grid with no rows, is not typed, and the expression was typed against the document's attributes when
	 * the task was validated.
	 *
	 * @param value the value, or {@code null}
	 * @return the gate's type; never {@code null}
	 */
	static @Nonnull GateType valueType(@Nullable Object value) {
		if (value == null) {
			return GateType.UNKNOWN;
		}
		if (value instanceof Map<?, ?> fields) {
			Map<String, GateType> result = new LinkedHashMap<>();
			addFieldTypes(fields, result);
			return new GateType.Fields(result, null, false);
		}
		if (value instanceof List<?> rows) {
			Map<String, GateType> result = new LinkedHashMap<>();
			for (Object row : rows) {
				if (! (row instanceof Map<?, ?> fields)) {
					return GateType.UNKNOWN;
				}
				addFieldTypes(fields, result);
			}
			return result.isEmpty() ? GateType.UNKNOWN : new GateType.Fields(result, null, true);
		}
		return declaredType(value.getClass());
	}

	/**
	 * Adds the types of a map's values by key, keeping a type already added unless it is {@link GateType#UNKNOWN}.
	 *
	 * @param fields the map
	 * @param types the types by key, to add to
	 */
	private static void addFieldTypes(@Nonnull Map<?, ?> fields, @Nonnull Map<String, GateType> types) {
		for (Map.Entry<?, ?> field : fields.entrySet()) {
			String key = String.valueOf(field.getKey());
			GateType known = types.get(key);
			if ((known == null) || (known == GateType.UNKNOWN)) {
				types.put(key, valueType(field.getValue()));
			}
		}
	}

	/**
	 * Evaluates one <code>{...}</code> part at run time.
	 *
	 * @param text the text between the braces
	 * @param evaluation the gate, its context, the names and {@code bean}
	 * @return the value
	 */
	private static @Nullable Object evaluatePart(@Nonnull String text, @Nonnull Evaluation evaluation) {
		Map<String, Object> bean = evaluation.bean();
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
			case ELExpressionEvaluator.EL_PREFIX -> {
				ELExpressionEvaluator.check(evaluation.gate(), body, evaluation.context(), true);
				yield ELExpressionEvaluator.evaluateTask(body, evaluation.names());
			}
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
	 * @param typing the gate, its context, the customer and the names
	 * @return the part's type
	 */
	private static @Nonnull Class<?> typePart(@Nonnull String text, @Nonnull Typing typing) {
		String content = text.trim();
		int colonIndex = content.indexOf(':');
		if (colonIndex < 0) {
			Class<?> result = BUILT_INS.get(content);
			return (result == null) ? typeOfBinding(binding(content), typing) : result;
		}
		String prefix = content.substring(0, colonIndex).trim();
		String body = content.substring(colonIndex + 1).trim();
		return switch (prefix) {
			case ELExpressionEvaluator.EL_PREFIX -> typeOfEL(body, typing);
			case BindingExpressionEvaluator.PREFIX -> typeOfBinding(binding(body), typing);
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
	 * @param typing the gate, its context, the customer and the names
	 * @return the binding's type
	 */
	private static @Nonnull Class<?> typeOfBinding(@Nonnull String binding, @Nonnull Typing typing) {
		return typeOfEL(ELExpressionEvaluator.BEAN_VARIABLE + '.' + binding, typing);
	}

	/**
	 * Types an EL expression: the gate checks it, then it is typed against the placeholders in the task mode.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param typing the gate, its context, the customer and the names
	 * @return the expression's type
	 */
	private static @Nonnull Class<?> typeOfEL(@Nonnull String expression, @Nonnull Typing typing) {
		ELExpressionEvaluator.check(typing.gate(), expression, typing.context(), true);
		Map<String, Object> names = typing.names();
		return type(ELExpressionEvaluator.validateTask(expression, names, typing.customer()), names);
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
	 * @return the value
	 * @throws DomainException if the view does not show the binding
	 */
	private static @Nullable Object field(@Nonnull Map<String, Object> bean, @Nonnull String binding) {
		if (! bean.containsKey(binding)) {
			throw new DomainException(EXPRESSION + '{' + binding + "} reads " + binding + ", which the view does not show", false);
		}
		return bean.get(binding);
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
