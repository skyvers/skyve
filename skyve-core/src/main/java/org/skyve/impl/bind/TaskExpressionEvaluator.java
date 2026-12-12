package org.skyve.impl.bind;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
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
import org.skyve.impl.bind.gate.ExpressionParser;
import org.skyve.impl.bind.gate.ExpressionTyper;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateFunctions;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Evaluates and types the expressions of an agent's task in the task mode: skyve-core's restricted data mode with the
 * task rules on top. Neither ever uses the full EL, {@link ExpressionEvaluator#validate} or
 * {@link BindUtil#formatMessage}.
 *
 * <p>An expression is literal text, one <code>{...}</code> part, or both. Literal text alone is itself (a backslash
 * escapes a brace); one part alone is its value; text with parts is a string, each part's value written as display
 * text, and a value is never scanned for expressions, so text an expression produced is never evaluated. A part is:
 * <ul>
 * <li><code>{el:...}</code>: EL in the task mode. The EL gate checks it first, in its task mode, with the inputs and
 * 		variables typed by their declarations when the task is validated and by their values when it runs, and
 * 		{@code bean} (the current view's visible fields, by binding, a dotted binding read as one) typed by the
 * 		document's attributes and by the view's values: it refuses what it does not accept with each problem's
 * 		position and a fix (decimal operators among them, whose fix is a method such as {@code amount.multiply(2)}).
 * 		Then {@link DataELResolver}'s task rules evaluate it, as a second layer. A decimal is a Skyve
 * 		{@code Decimal2}, {@code Decimal5} or {@code Decimal10}; whole numbers are {@code long}s, whose arithmetic
 * 		wraps past {@link Long#MAX_VALUE}.</li>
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
 * <p>Typing is the gate's: an {@code el} part's type is the type the gate gives it ({@link #classOf(GateType)}), with
 * {@code bean} typed from the current document's attributes (inherited ones too, and implicit ones as text), from
 * metadata, not the generated class, so that a task added with a new document types on its first generate; nothing is
 * evaluated.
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
	/**
	 * The functions an input or variable of a task coexists with, as EL resolves a call and a name apart: the gate's
	 * functions ({@link GateFunctions#names()}) but its conversions, whose names start with {@code new}.
	 */
	private static final Set<String> UNRESERVED_FUNCTIONS = unreservedFunctionNames();
	/**
	 * The names of the task mode's fixed functions that no input or variable may have, such as {@code newDateOnly}:
	 * the conversions, whose names tasks have always reserved, kept so that no task changes meaning; the gate's other
	 * functions ({@code count}, {@code today} and the rest) are not reserved.
	 */
	private static final Set<String> FUNCTION_NAMES = reservedFunctionNames();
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
	 * A run's gate types of its list and map values, by identity, so that a list variable is typed once when it is
	 * first evaluated against, not again on each evaluation (a {@code forEach} over its rows would otherwise type every
	 * row on every iteration). A value is typed as it is when first seen: a run assigns a new value rather than change
	 * one it holds. At most {@value #MAX_ENTRIES} values are kept; beyond that the types start again.
	 *
	 * <p>Threading: not thread-safe; one per run, on the run's thread.
	 */
	public static final class ValueTypes {
		/** The most values whose types are kept. */
		static final int MAX_ENTRIES = 64;

		/** The types of list and map values, by identity. */
		private final Map<Object, GateType> types = new IdentityHashMap<>();

		/**
		 * Returns a value's gate type: a list's or a map's as typed when first seen, anything else's as it is now.
		 *
		 * @param value the value, or {@code null}
		 * @return the type; never {@code null}
		 */
		@Nonnull GateType typeOf(@Nullable Object value) {
			if (! ((value instanceof List<?>) || (value instanceof Map<?, ?>))) {
				return valueType(value);
			}
			GateType result = types.get(value);
			if (result == null) {
				if (types.size() >= MAX_ENTRIES) {
					types.clear();
				}
				result = valueType(value);
				types.put(value, result);
			}
			return result;
		}

		/**
		 * Returns how many values' types are kept.
		 *
		 * @return the count
		 */
		int size() {
			return types.size();
		}
	}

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
		return evaluate(ELExpressionEvaluator.GATE, expression, variables, bean, new ValueTypes());
	}

	/**
	 * Evaluates a task expression at run time (see {@link #evaluate(String, Map, Map)}), typing each list or map
	 * variable once for a run: a value the run's types have typed before is not typed again.
	 *
	 * @param expression the expression; never {@code null}
	 * @param variables the task's inputs and variables by name; never {@code null}
	 * @param bean the current view's visible fields by binding; never {@code null}
	 * @param types the run's types of its values, kept between its evaluations; never {@code null}
	 * @return the value, which may be {@code null}
	 */
	public static @Nullable Object evaluate(@Nonnull String expression,
												@Nonnull Map<String, Object> variables,
												@Nonnull Map<String, Object> bean,
												@Nonnull ValueTypes types) {
		return evaluate(ELExpressionEvaluator.GATE, expression, variables, bean, types);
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
		return evaluate(gate, expression, variables, bean, new ValueTypes());
	}

	/**
	 * Evaluates a task expression at run time through a gate, typing each list or map variable once for a run (see
	 * {@link #evaluate(String, Map, Map, ValueTypes)}).
	 *
	 * @param gate the gate to check each {@code el} part with first
	 * @param expression the expression; never {@code null}
	 * @param variables the task's inputs and variables by name; never {@code null}
	 * @param bean the current view's visible fields by binding; never {@code null}
	 * @param valueTypes the run's types of its values; never {@code null}
	 * @return the value, which may be {@code null}
	 */
	static @Nullable Object evaluate(@Nonnull ExpressionGate gate,
										@Nonnull String expression,
										@Nonnull Map<String, Object> variables,
										@Nonnull Map<String, Object> bean,
										@Nonnull ValueTypes valueTypes) {
		try {
			List<Part> parts = parts(expression);
			Map<String, Object> names = new HashMap<>();
			Map<String, GateType> types = new LinkedHashMap<>();
			for (Map.Entry<String, Object> variable : variables.entrySet()) {
				String name = name(variable.getKey());
				Object value = variable.getValue();
				names.put(name, value);
				types.put(name, valueTypes.typeOf(value));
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
			throw failure(expression, e, false);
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
		// a persistence has no user until one is set, whatever getUser() declares
		return Optional.ofNullable(AbstractPersistence.get().getUser())
						.orElseThrow(() -> new IllegalStateException("a task expression is typed against its user's customer, and there is no user"))
						.getCustomer();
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
		// the components are all one expression's evaluation needs; it has no behaviour of its own
	}

	/**
	 * Types a task expression for validation: each {@code el} part is checked by the EL gate with the inputs and
	 * variables typed by their declarations and {@code bean} as the current document's fields, and its type is the
	 * gate's ({@link #classOf(GateType)}); nothing is evaluated.
	 *
	 * @param expression the expression; never {@code null}
	 * @param variables the types of the task's inputs and variables by name; one named like {@link #RESERVED_NAMES}
	 * 			or a fixed function ({@link #isFunctionName(String)}), which the validator reports at its declaration, is
	 * 			left out, so that it hides nothing; never {@code null}
	 * @param customer the customer whose metadata types {@code bean}; never {@code null}
	 * @param document the current document, whose attributes type {@code bean}, or {@code null} when no record is open
	 * @return the expression's type: {@link String} for literal text or text with parts, and for an {@code el} part the
	 * 			class of the gate's type ({@link #classOf(GateType)}); never {@code null}
	 * @throws RefusedExpressionException if the gate refuses an {@code el} part, such as one that names what the
	 * 			document does not have
	 * @throws org.skyve.domain.messages.DomainException if the expression cannot be typed for any other reason, such as a
	 * 			part that is not closed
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
			Map<String, GateType> types = new LinkedHashMap<>();
			for (Map.Entry<String, Class<?>> variable : variables.entrySet()) {
				String name = variable.getKey();
				// the validator reports an input or variable named so once, at its declaration; it hides nothing here
				if ((! RESERVED_NAMES.contains(name)) && (! FUNCTION_NAMES.contains(name))) {
					types.put(name, declaredType(variable.getValue()));
				}
			}
			if (document != null) {
				types.put(ELExpressionEvaluator.BEAN_VARIABLE, new GateType.Fields(Map.of(), document, false));
			}
			Typing typing = new Typing(gate, GateContext.task(customer, types, null));
			Class<?> result = String.class;
			for (Part part : parts) {
				if (part.braced()) {
					result = typePart(part.text(), typing);
				}
			}
			return ((parts.size() == 1) && parts.get(0).braced()) ? result : String.class;
		}
		catch (RuntimeException e) {
			throw failure(expression, e, true);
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
	 */
	private record Typing(@Nonnull ExpressionGate gate, @Nonnull GateContext context) {
		// the components are all one expression's typing needs; it has no behaviour of its own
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
				GateContext context = evaluation.context();
				ELExpressionEvaluator.check(evaluation.gate(), body, context, true);
				yield ELExpressionEvaluator.evaluateTask(bracketBeanBindings(body, context), body, evaluation.names());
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
	 * Types an EL expression: the gate's type of it.
	 *
	 * @param expression the EL expression without prefix or suffix
	 * @param typing the gate and its context
	 * @return the expression's type
	 * @throws RefusedExpressionException if the gate refuses the expression
	 */
	private static @Nonnull Class<?> typeOfEL(@Nonnull String expression, @Nonnull Typing typing) {
		return classOf(ELExpressionEvaluator.check(typing.gate(), expression, typing.context(), true).type());
	}

	/**
	 * Returns the class of the values of a gate type in a task, which the task validator checks a target against
	 * ({@code TaskTypes.compatible}): a Skyve decimal, temporal or geometry attribute as its Java type, a whole number as
	 * {@link Integer} or {@link Long}, a boolean as {@link Boolean}, text, an enumeration (its code) and an association
	 * (its bizId) as {@link String}, the view's fields or a row as {@link Map}, many fields, rows or beans as
	 * {@link List}, a Java type as itself, and a type that is not known, untyped, {@code null} or a class name as
	 * {@link Object}.
	 *
	 * @param type the gate's type; never {@code null}
	 * @return the class; never {@code null}
	 */
	static @Nonnull Class<?> classOf(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			return switch (value.type()) {
				case decimal2 -> Decimal2.class;
				case decimal5 -> Decimal5.class;
				case decimal10 -> Decimal10.class;
				case integer -> Integer.class;
				case longInteger -> Long.class;
				case bool -> Boolean.class;
				case date -> DateOnly.class;
				case dateTime -> DateTime.class;
				case time -> TimeOnly.class;
				case timestamp -> Timestamp.class;
				case geometry -> Geometry.class;
				case collection, inverseMany -> List.class;
				case inverseOne -> Map.class;
				default -> String.class; // text, an enumeration's code, an association's bizId, content's id
			};
		}
		if (type instanceof GateType.Java java) {
			return java.type();
		}
		if (type instanceof GateType.Fields fields) {
			return fields.many() ? List.class : Map.class;
		}
		if (type instanceof GateType.Beans beans) {
			return beans.many() ? List.class : Map.class;
		}
		return Object.class; // Statics, Untyped, Unknown and Null
	}

	/**
	 * Writes each chain of names after {@code bean} (or a row) that reads one binding of the view's fields as one key,
	 * <code>bean['contact.name']</code>, so that EL reads the binding as the map's key: the chains are
	 * the gate's ({@link ExpressionTyper#beanBindings}), and a binding's {@code '} and {@code \} are escaped. A chain
	 * through parentheses keeps them closed before the key, so that <code>(bean.contact).name</code> becomes
	 * <code>(bean)['contact.name']</code>.
	 *
	 * @param text the EL expression, which the gate accepted in the context
	 * @param context the task context it was checked in
	 * @return the text to evaluate; the expression itself when it has no such chain
	 */
	static @Nonnull String bracketBeanBindings(@Nonnull String text, @Nonnull GateContext context) {
		List<ExpressionTyper.BeanBinding> bindings = ExpressionTyper.beanBindings(text, ExpressionParser.parse(text), context);
		if (bindings.isEmpty()) {
			return text;
		}
		StringBuilder result = new StringBuilder(text.length() + (bindings.size() * 4));
		int at = 0;
		for (ExpressionTyper.BeanBinding binding : bindings) {
			int start = binding.start();
			int end = binding.end();
			result.append(text, at, start).append(bracketedChain(text, start, end, binding.binding()));
			at = end;
		}
		return result.append(text, at, text.length()).toString();
	}

	/**
	 * Rewrites the text of a chain that reads one binding: the binding's names and the dots before them are taken out
	 * from the end of the chain, the closing parentheses between them are kept, and the binding is written after them
	 * as one key. Whatever comes before the first name's dot, such as <code>(bean</code>, is kept as it is.
	 *
	 * @param text the EL expression
	 * @param start where the chain's text starts
	 * @param end where it ends, after the binding's last name
	 * @param binding the binding: the names, separated by dots
	 * @return the chain's text with the binding as one key
	 * @throws IllegalStateException if the text does not end with the binding's names, which the gate found there
	 */
	static @Nonnull String bracketedChain(@Nonnull String text, int start, int end, @Nonnull String binding) {
		String[] names = binding.split("\\.");
		StringBuilder closings = new StringBuilder();
		int i = end;
		for (int n = names.length - 1; n >= 0; n--) {
			String name = names[n];
			i -= name.length();
			if ((i < start) || (! text.startsWith(name, i))) {
				throw new IllegalStateException("The chain of " + binding + " in " + text + " does not end with its names");
			}
			i = skipBack(text, start, i, false);
			if ((i == start) || (text.charAt(i - 1) != '.')) {
				throw new IllegalStateException("The chain of " + binding + " in " + text + " has no dot before " + name);
			}
			i--;
			if (n > 0) {
				int dot = i;
				i = skipBack(text, start, i, true);
				for (int c = i; c < dot; c++) {
					if (text.charAt(c) == ')') {
						closings.append(')');
					}
				}
			}
		}
		return text.substring(start, i) + closings + bracketed(binding);
	}

	/**
	 * Moves back from a position over white space, and closing parentheses when asked, but not before a start.
	 *
	 * @param text the text
	 * @param start the furthest back to move
	 * @param from the position to move back from
	 * @param closings {@code true} to move over closing parentheses too
	 * @return the position moved back to
	 */
	private static int skipBack(@Nonnull String text, int start, int from, boolean closings) {
		int result = from;
		while ((result > start) && (Character.isWhitespace(text.charAt(result - 1)) || (closings && (text.charAt(result - 1) == ')')))) {
			result--;
		}
		return result;
	}

	/**
	 * Writes a key as EL's bracket form, <code>['key']</code>, with its {@code '} and {@code \} escaped as EL reads a
	 * string literal; the gate's bindings are names, which have neither, but the rewrite does not rely on it.
	 *
	 * @param key the key
	 * @return the bracket form
	 */
	static @Nonnull String bracketed(@Nonnull String key) {
		StringBuilder result = new StringBuilder(key.length() + 4).append("['");
		for (int i = 0, l = key.length(); i < l; i++) {
			char c = key.charAt(i);
			if ((c == '\'') || (c == '\\')) {
				result.append('\\');
			}
			result.append(c);
		}
		return result.append("']").toString();
	}

	/**
	 * Evaluates an EL expression of a task with its names as values, outside a task expression's parts: a
	 * {@code count} condition over a task's rows, with {@code bean} as the row. The gate checks it with the names typed
	 * by their values against the current user's customer, then it is evaluated in the task mode.
	 *
	 * @param gate the gate
	 * @param expression the EL expression without prefix or suffix
	 * @param names the names' values, {@code bean} among them
	 * @return the value, or {@code null}
	 * @throws RefusedExpressionException if the gate refuses the expression, or the task rules refuse what it does
	 * @throws DomainException if it fails for any other reason
	 */
	static @Nullable Object evaluateEL(@Nonnull ExpressionGate gate, @Nonnull String expression, @Nonnull Map<String, Object> names) {
		Map<String, GateType> types = new LinkedHashMap<>();
		for (Map.Entry<String, Object> name : names.entrySet()) {
			types.put(name.getKey(), valueType(name.getValue()));
		}
		GateContext context = GateContext.task(userCustomer(), types, null);
		ELExpressionEvaluator.check(gate, expression, context, true);
		return ELExpressionEvaluator.evaluateTask(bracketBeanBindings(expression, context), expression, names);
	}

	/**
	 * Lists the gate's functions an input or variable may share a name with: all but the conversions, whose names start
	 * with {@code new}.
	 *
	 * @return the names
	 */
	private static @Nonnull Set<String> unreservedFunctionNames() {
		Set<String> result = new HashSet<>();
		for (String name : GateFunctions.names()) {
			if (! name.startsWith("new")) {
				result.add(name);
			}
		}
		return Set.copyOf(result);
	}

	/**
	 * Lists the fixed functions' names that no input or variable may have: all but {@link #UNRESERVED_FUNCTIONS}.
	 *
	 * @return the names
	 */
	private static @Nonnull Set<String> reservedFunctionNames() {
		Set<String> result = ELExpressionEvaluator.fixedFunctionNames();
		result.removeAll(UNRESERVED_FUNCTIONS);
		return Set.copyOf(result);
	}

	/**
	 * Determines whether a name is a fixed function's that no input or variable may have, such as {@code newDateOnly};
	 * the gate's functions ({@code count}, {@code today} and the rest) are not.
	 *
	 * @param name the name
	 * @return {@code true} when no input or variable may have it
	 */
	public static boolean isFunctionName(@Nonnull String name) {
		return FUNCTION_NAMES.contains(name);
	}

	/**
	 * Checks the name of an input or variable at run time.
	 *
	 * @param name the name
	 * @return the name
	 * @throws DomainException if the name is one of {@link #RESERVED_NAMES} or a fixed function's
	 * 			({@link #isFunctionName(String)}), which it would hide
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
	 * naming the expression, what failed and the cause.
	 *
	 * @param expression the expression
	 * @param e what it threw
	 * @param typing {@code true} when the expression was being typed, {@code false} when it was being evaluated
	 * @return the exception to throw
	 */
	private static @Nonnull DomainException failure(@Nonnull String expression, @Nonnull RuntimeException e, boolean typing) {
		if (e instanceof DomainException domain) {
			return domain;
		}
		return new DomainException(EXPRESSION + expression + (typing ? " cannot be typed: " : " cannot be evaluated: ") + ELExpressionEvaluator.describe(e), e, false);
	}
}
