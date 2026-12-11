package org.skyve.impl.bind;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.Collection;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELClass;
import jakarta.el.ELContext;
import jakarta.el.ELResolver;
import jakarta.el.LambdaExpression;

/**
 * Restricts the resolution of an EL expression whose text comes from data, such as a template stored in a
 * database row, and delegates what it allows to the resolver of the processor it wraps.
 *
 * <p>It refuses, with a {@link RefusedExpressionException} naming the expression and what was refused:
 * <ul>
 * <li>a method called {@code getClass}, {@code getDeclaringClass}, {@code wait}, {@code notify} or
 * 		{@code notifyAll}, or whose name starts with {@code set}, whatever the receiver;</li>
 * <li>any other method call, except on a value ({@code String}, {@code Boolean}, {@code Character}, an
 * 		immutable number ({@code Integer}, {@code Long}, {@code Short}, {@code Byte}, {@code Double},
 * 		{@code Float}, {@code BigInteger}, {@code BigDecimal} or a {@code Decimal}), a {@code java.util.Date}, a
 * 		type in {@code java.time} or its sub-packages, or a JTS {@code Geometry} (but its mutators {@code apply},
 * 		{@code normalize}, {@code geometryChanged} and {@code geometryChangedAction}), and {@code size}, {@code isEmpty},
 * 		{@code contains} and {@code containsKey} on a {@code Collection} or {@code Map}; {@code repeat} on a
 * 		{@code String} and {@code pow} on a number are refused, as they can exhaust memory; a method the application
 * 		allows ({@link AllowedMethods}) is allowed on any receiver, when every public overload of that name and number of
 * 		arguments on the receiver's class is allowed, so that EL calls an allowed one whichever it picks;</li>
 * <li>a constructive spatial operation ({@code buffer}, {@code union}, {@code intersection}, {@code difference},
 * 		{@code symDifference} or {@code convexHull}) whose receiver and arguments have more than
 * 		{@value #MAX_SPATIAL_POINTS} points together, and a {@code buffer} with more than its distance, whose segments
 * 		could make any number of points (E6);</li>
 * <li>a static method, whatever the receiver, and a static field or constructor of a class, except the
 * 		constructors and static fields of the imported {@code Decimal2}, {@code Decimal5} and {@code Decimal10},
 * 		and the constants of an enumeration;</li>
 * <li>reading the property {@code class} or {@code declaringClass} of anything, any property of a
 * 		{@code Class}, a {@code ClassLoader} or a type from {@code java.lang.reflect} or {@code java.lang.invoke},
 * 		and any property of a {@link User} but its identity properties;</li>
 * <li>assignment.</li>
 * </ul>
 * The functions of {@link ELFunctions} are not resolved here and stay allowed.
 *
 * <p>When validating, the processor evaluates the expression against typed placeholders (see
 * {@link ValidationELResolver}): a {@code Class} stands for an instance of that class, a {@link DocumentImpl}
 * for a bean of that document, {@code Bean.class} for a bean of unknown document and {@code Object.class} for a
 * value of unknown type, on which a call is allowed, as it is checked when the expression is evaluated.
 *
 * <p>In the task mode (the task rules of agent phase 3, P5), it resolves the names itself: the task's inputs and
 * variables and {@code bean} (the current view's visible fields, a map by binding at run time, the document when
 * validating). It then refuses also:
 * <ul>
 * <li>every method call and static method, but the constructors of {@code Decimal2}, {@code Decimal5} and
 * 		{@code Decimal10};</li>
 * <li>a class name, but those three, and their static fields only;</li>
 * <li>{@code user} and {@code stash}, which a task does not have, and the {@code newDecimal} functions, whose Skyve
 * 		decimals EL computes with as whole numbers;</li>
 * <li>a property of anything but a map or a list (a value's property is a call of its getter), and a field the view
 * 		does not show (a key {@code bean} does not have; when validating, a name that is not an attribute of the
 * 		document, nor implicit).</li>
 * </ul>
 * A {@code Decimal} that a constructor gives is a Skyve decimal of its type, as every decimal of a task is; a constructor
 * parses its one argument exactly, and refuses a binary fraction and one beyond {@link #MAX_DECIMAL_DIGITS} digits
 * before or after the point. A refusal in the task mode says so
 * ({@link RefusedExpressionException#inTask(String, String)}). When validating, a constructor and a fixed function
 * give a placeholder of their type and are not run, and a row of a collection is a {@link TaskRow}.
 *
 * <p>Threading: not thread-safe; one instance belongs to one evaluation of one expression.
 */
final class DataELResolver extends ELResolver {
	private static final Set<String> REFUSED_METHODS = Set.of("getClass", "getDeclaringClass", "wait", "notify", "notifyAll");
	private static final String SETTER_PREFIX = "set";
	private static final Set<String> REFUSED_PROPERTIES = Set.of("class", "declaringClass");
	private static final Set<String> COLLECTION_METHODS = Set.of("size", "isEmpty", "contains", "containsKey");
	/** The methods of a JTS {@code Geometry} that change it, beyond its setters. */
	private static final Set<String> GEOMETRY_MUTATORS = Set.of("apply", "normalize", "geometryChanged", "geometryChangedAction");
	/** The constructive spatial operations, whose input points are limited (E6). */
	private static final Set<String> CONSTRUCTIVE_OPERATIONS = Set.of("buffer", "union", "intersection", "difference", "symDifference", "convexHull");
	/** The spatial operation whose arguments beyond its distance (its segments) are refused. */
	private static final String BUFFER = "buffer";
	/** The most points the receiver and arguments of a constructive spatial operation may have together (E6). */
	static final int MAX_SPATIAL_POINTS = 10_000;
	private static final Set<Class<?>> DECIMAL_TYPES = Set.of(Decimal2.class, Decimal5.class, Decimal10.class);
	/**
	 * The typing placeholder of each {@code Decimal} type: one at the type's scale, so that EL's arithmetic on the
	 * placeholders gives the scale the values will have at run, which {@link TaskExpressionText#isBinaryFraction(Object)}
	 * checks.
	 */
	private static final Map<Class<?>, BigDecimal> DECIMAL_PLACEHOLDERS = Map.of(Decimal2.class, BigDecimal.ONE.setScale(Decimal2.ZERO.scale()),
																				Decimal5.class, BigDecimal.ONE.setScale(Decimal5.ZERO.scale()),
																				Decimal10.class, BigDecimal.ONE.setScale(Decimal10.ZERO.scale()));
	private static final Set<Class<?>> NUMBER_TYPES = Set.of(Integer.class, Long.class, Short.class, Byte.class,
																Double.class, Float.class, BigInteger.class, BigDecimal.class);
	private static final Set<String> USER_PROPERTIES = Set.of("id", "name", "contactId", "contactName", "customerName",
																"dataGroupId", "homeModuleName", "languageTag", "attributes");
	private static final String CONSTRUCTOR = "<init>";
	/** The start of the refusal of a property, a static method and a method, followed by its name. */
	private static final String THE_PROPERTY = "the property ";
	private static final String THE_STATIC_METHOD = "the static method ";
	private static final String THE_METHOD = "the method ";
	/**
	 * The most digits a {@code Decimal} constructed from data or in the task mode may have before the point, and after
	 * it.
	 */
	static final int MAX_DECIMAL_DIGITS = 64;
	/** The start of the names of the fixed functions that make a Skyve decimal, refused in the task mode. */
	private static final String DECIMAL_FUNCTION_PREFIX = "newDecimal";

	private final ELResolver resolver;
	private final String expression;
	private final boolean validation;
	/** The names of the task mode by name ({@code bean} and the task's inputs and variables), or {@code null} in the data mode. */
	private final @Nullable Map<String, Object> taskNames;
	/**
	 * The customer whose metadata types {@code bean} when validating in the task mode, and whose bean classes a document
	 * placeholder stands for when validating in the data mode; otherwise {@code null}.
	 */
	private final @Nullable Customer customer;

	/**
	 * Creates a resolver that restricts the given one.
	 *
	 * @param resolver	the processor's resolver, which resolves what is allowed
	 * @param expression	the expression being evaluated, for the refusal message
	 * @param validation	{@code true} when the processor evaluates against typed placeholders to validate
	 */
	DataELResolver(@Nonnull ELResolver resolver, @Nonnull String expression, boolean validation) {
		this(resolver, expression, validation, null);
	}

	/**
	 * Creates a resolver that restricts the given one, validating against the documents of a customer.
	 *
	 * @param resolver	the processor's resolver, which resolves what is allowed
	 * @param expression	the expression being evaluated, for the refusal message
	 * @param validation	{@code true} when the processor evaluates against typed placeholders to validate
	 * @param customer	the customer whose bean class a document placeholder stands for, or {@code null}
	 */
	DataELResolver(@Nonnull ELResolver resolver, @Nonnull String expression, boolean validation, @Nullable Customer customer) {
		this.resolver = resolver;
		this.expression = expression;
		this.validation = validation;
		taskNames = null;
		this.customer = customer;
	}

	/**
	 * Creates a resolver that restricts the given one by the task rules.
	 *
	 * @param resolver	the processor's resolver, which resolves what is allowed
	 * @param expression	the expression being evaluated, for the refusal message
	 * @param names	the names an expression can use: {@code bean} and the task's inputs and variables, as values at run
	 * 				time, as typed placeholders when validating
	 * @param customer	the customer whose metadata types {@code bean} when validating, or {@code null} at run time
	 */
	DataELResolver(@Nonnull ELResolver resolver,
					@Nonnull String expression,
					@Nonnull Map<String, Object> names,
					@Nullable Customer customer) {
		this.resolver = resolver;
		this.expression = expression;
		validation = (customer != null);
		taskNames = names;
		this.customer = customer;
	}

	/**
	 * Resolves a property, unless it is {@code class} or {@code declaringClass}, a property of a reflective
	 * type, a property of a user other than its identity ({@code id}, {@code name}, {@code contactId},
	 * {@code contactName}, {@code customerName}, {@code dataGroupId}, {@code homeModuleName}, {@code languageTag} and
	 * {@code attributes}), or a static field other than a {@code Decimal} one or an enumeration constant. When validating, a
	 * property of the {@code Bean} placeholder, a bean of unknown document, is of unknown type ({@code Object.class}).
	 *
	 * @throws RefusedExpressionException	when the property is refused
	 */
	@Override
	public @Nullable Object getValue(@SuppressWarnings("null") @Nonnull ELContext context, @Nullable Object base, @Nullable Object property) {
		if (taskNames != null) {
			return getTaskValue(context, taskNames, base, property);
		}
		if (base != null) {
			String name = String.valueOf(property);
			if (REFUSED_PROPERTIES.contains(name)) {
				throw refused(THE_PROPERTY + name);
			}
			if (base instanceof ELClass elClass) {
				Class<?> type = elClass.getKlass();
				if (! isAllowedStaticField(type, name)) {
					throw refused("the static field " + name + " of " + type.getName());
				}
			}
			else if (validation && Bean.class.equals(base)) {
				// a bean of unknown document: its properties are of unknown type
				context.setPropertyResolved(base, property);
				return Object.class;
			}
			else {
				refuseInstanceProperty(base, name);
			}
		}
		return resolver.getValue(context, base, property);
	}

	/**
	 * Refuses a property of a reflective type, and a property of a user other than its identity.
	 *
	 * @param base	the object whose property is read, or when validating, a typed placeholder
	 * @param name	the property name
	 * @throws RefusedExpressionException	when the property is refused
	 */
	private void refuseInstanceProperty(@Nonnull Object base, @Nonnull String name) {
		Class<?> type = typeOf(base);
		if (isReflective(type)) {
			throw refused(THE_PROPERTY + name + " of " + type.getName());
		}
		if (User.class.isAssignableFrom(type) && (! USER_PROPERTIES.contains(name))) {
			throw refused(THE_PROPERTY + name + " of the user");
		}
	}

	/**
	 * Constructs a Skyve {@code Decimal} type in the task mode, which allows no other call (see {@link #constructDecimal(ELContext, Class, Object[])}).
	 *
	 * @param context	the EL context
	 * @param base	the receiver, or an {@link ELClass} for a static method or constructor
	 * @param name	the method name, {@code <init>} for a constructor
	 * @param params	the arguments, or {@code null}
	 * @return the constructed decimal, or when validating its placeholder
	 * @throws RefusedExpressionException	when the call is anything else
	 */
	private @Nonnull Object invokeTask(@Nonnull ELContext context, @Nullable Object base, @Nonnull String name, @Nullable Object[] params) {
		if (base instanceof ELClass elClass) {
			Class<?> type = elClass.getKlass();
			if (CONSTRUCTOR.equals(name) && DECIMAL_TYPES.contains(type)) {
				return constructDecimal(context, type, params);
			}
			String typeName = type.getName();
			throw refused(CONSTRUCTOR.equals(name) ?
								"a constructor of " + typeName :
								THE_STATIC_METHOD + name + " of " + typeName);
		}
		throw refused(THE_METHOD + name + " on " + receiver(base));
	}

	/**
	 * Constructs a Skyve {@code Decimal} type from one argument, at the type's scale: a whole
	 * number, a {@link BigDecimal}, a Skyve decimal or a numeric string. The argument is parsed exactly, without the
	 * type's own constructors, which cannot choose for a whole number. It is refused when it is a binary fraction
	 * ({@link TaskExpressionText#isBinaryFraction(Object)}), which rounding would hide, and when it is beyond
	 * {@link #MAX_DECIMAL_DIGITS} digits before or after the point, as scaling a value such as {@code '1e9999999'} would
	 * take minutes and much of the heap. When validating, nothing is constructed: the result is a placeholder, after the
	 * same checks on an argument that parses as a number.
	 *
	 * @param context	the EL context
	 * @param type	{@link Decimal2}, {@link Decimal5} or {@link Decimal10}
	 * @param params	the arguments, or {@code null}
	 * @return	the value, or when validating its placeholder
	 * @throws RefusedExpressionException	when the argument is a binary fraction or beyond the bound
	 * @throws DomainException	when there is not one argument, or it is not a number
	 */
	private @Nonnull Object constructDecimal(@Nonnull ELContext context, @Nonnull Class<?> type, @Nullable Object[] params) {
		context.setPropertyResolved(true);
		String typeName = type.getSimpleName();
		if ((params == null) || (params.length != 1)) {
			throw new DomainException("Expression " + expression + " constructs a " + typeName + " from other than one value", false);
		}
		Object argument = params[0];
		if (TaskExpressionText.isBinaryFraction(argument)) {
			throw refused(TaskExpressionText.BINARY_FRACTION);
		}
		BigDecimal value = decimalArgument(argument);
		if ((value != null) && isBeyondDecimalDigits(value)) {
			throw refused(beyondDecimalDigits(type));
		}
		if (validation) {
			return placeholder(type);
		}
		if (value == null) {
			throw new DomainException("Expression " + expression + " constructs a " + typeName + " from " + argument + ", which is not a number", false);
		}
		if (Decimal2.class.equals(type)) {
			return new Decimal2(value);
		}
		if (Decimal5.class.equals(type)) {
			return new Decimal5(value);
		}
		return new Decimal10(value);
	}

	/**
	 * Determines whether a number has more than {@link #MAX_DECIMAL_DIGITS} digits before the point, or after it.
	 *
	 * @param value	the number
	 * @return	{@code true} when it is beyond the bound
	 */
	static boolean isBeyondDecimalDigits(@Nonnull BigDecimal value) {
		int scale = value.scale();
		return (value.precision() - scale > MAX_DECIMAL_DIGITS) || (Math.abs(scale) > MAX_DECIMAL_DIGITS);
	}

	/**
	 * Names a decimal beyond {@link #MAX_DECIMAL_DIGITS}, as a refusal does.
	 *
	 * @param type	the decimal type
	 * @return	what was refused, naming the type and the limit
	 */
	static @Nonnull String beyondDecimalDigits(@Nonnull Class<?> type) {
		return "a " + type.getSimpleName() + " beyond " + MAX_DECIMAL_DIGITS + " digits before or after the point";
	}

	/**
	 * Refuses a {@code Decimal} constructor in the data mode whose argument is a number beyond {@link #MAX_DECIMAL_DIGITS}
	 * digits before or after the point, before the type's constructor scales it.
	 *
	 * @param type	the decimal type
	 * @param params	the arguments, or {@code null}
	 * @throws RefusedExpressionException	when the argument is beyond the bound
	 */
	private void refuseBeyondDecimalDigits(@Nonnull Class<?> type, @Nullable Object[] params) {
		if ((params != null) && (params.length == 1)) {
			BigDecimal value = decimalArgument(params[0]);
			if ((value != null) && isBeyondDecimalDigits(value)) {
				throw refused(beyondDecimalDigits(type));
			}
		}
	}

	/**
	 * Parses the argument of a {@code Decimal} constructor or of a bounded decimal function exactly: a big decimal, a
	 * Skyve decimal, a whole number or numeric text. In the task mode a binary fraction is refused before.
	 *
	 * @param argument	the argument
	 * @return	the number, or {@code null} when it is not one
	 */
	static @Nullable BigDecimal decimalArgument(@Nullable Object argument) {
		try {
			if (argument instanceof BigDecimal decimal) {
				return decimal;
			}
			if (argument instanceof Decimal decimal) {
				return decimal.bigDecimalValue();
			}
			if ((argument instanceof Long) || (argument instanceof Integer) || (argument instanceof Short) || (argument instanceof Byte)) {
				return BigDecimal.valueOf(((Number) argument).longValue());
			}
			if (argument instanceof BigInteger integer) {
				return new BigDecimal(integer);
			}
			return (argument instanceof String text) ? new BigDecimal(text.trim()) : null;
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			return null;
		}
	}

	/**
	 * Returns the placeholder that types a value of a type when validating in the task mode: for a {@code Decimal} type,
	 * a {@link BigDecimal} one at the type's scale ({@code 1.00} for {@link Decimal2}), and for a decimal of no known
	 * scale ({@link BigDecimal} itself), one at scale 0, so that typing never refuses what a run would not; the empty
	 * string for an enumeration (a code); and otherwise {@link ValidationELResolver}'s placeholder.
	 *
	 * @param type	the type
	 * @return	the placeholder
	 */
	static @Nonnull Object placeholder(@Nonnull Class<?> type) {
		BigDecimal decimal = DECIMAL_PLACEHOLDERS.get(type);
		if (decimal != null) {
			return decimal;
		}
		if (Decimal.class.isAssignableFrom(type) || BigDecimal.class.equals(type)) {
			return BigDecimal.ONE;
		}
		return type.isEnum() ? "" : ValidationELResolver.mock(type);
	}

	/**
	 * Invokes a method, if the receiver and the method name are allowed.
	 *
	 * @throws RefusedExpressionException	when the call is refused
	 */
	@Override
	public @Nullable Object invoke(@SuppressWarnings("null") @Nonnull ELContext context,
									@Nullable Object base,
									@Nullable Object method,
									@Nullable Class<?>[] paramTypes,
									@Nullable Object[] params) {
		String name = String.valueOf(method);
		if (taskNames != null) {
			return invokeTask(context, base, name, params);
		}
		if (REFUSED_METHODS.contains(name) || name.startsWith(SETTER_PREFIX)) {
			throw refused(THE_METHOD + name);
		}
		if (base instanceof ELClass elClass) {
			Class<?> type = elClass.getKlass();
			boolean constructor = CONSTRUCTOR.equals(name);
			if (! (constructor && DECIMAL_TYPES.contains(type))) {
				throw new RefusedExpressionException(expression,
														constructor ?
															"a constructor of " + type.getName() :
															THE_STATIC_METHOD + name + " of " + type.getName());
			}
			refuseBeyondDecimalDigits(type, params);
		}
		else if ((base == null) || ((! isAllowedCall(base, name)) && (! isApplicationAllowed(base, name, params)))) {
			throw refused(THE_METHOD + name + " on " + receiver(base));
		}
		else {
			refuseStaticCall(base, name, params);
			refuseLargeSpatialOperation(base, name, params);
		}
		return resolver.invoke(context, base, method, paramTypes, params);
	}

	/**
	 * Determines whether the application allows a call ({@link AllowedMethods}): every public, non-static overload of the
	 * name that takes that many arguments on the receiver's class is allowed, so that the one EL picks is. When
	 * validating, a document placeholder stands for its bean class, and a bean of unknown document for any receiver, on
	 * which a method allowed on any class is allowed, as the call is checked again when the expression is evaluated.
	 *
	 * @param base	the receiver, or when validating, a typed placeholder
	 * @param name	the method name
	 * @param params	the arguments, or {@code null} for none
	 * @return	{@code true} when the application allows the call
	 */
	private boolean isApplicationAllowed(@Nonnull Object base, @Nonnull String name, @Nullable Object[] params) {
		if (! AllowedMethods.allowedMethodNames().contains(name)) {
			return false; // allowed on no class, so no bean class need be loaded
		}
		if (validation && Bean.class.equals(base)) {
			return true;
		}
		Class<?> type;
		if (validation && (base instanceof DocumentImpl document)) {
			try {
				type = document.getBeanClass(customer);
			}
			catch (@SuppressWarnings("unused") ClassNotFoundException e) {
				return false; // no class, no method: refused
			}
		}
		else {
			type = typeOf(base);
		}
		int arguments = (params == null) ? 0 : params.length;
		boolean result = false;
		for (Method method : type.getMethods()) {
			int parameters = method.getParameterCount();
			if (name.equals(method.getName()) &&
					(! Modifier.isStatic(method.getModifiers())) &&
					((parameters == arguments) || (method.isVarArgs() && (arguments >= parameters - 1)))) {
				if (! AllowedMethods.isAllowed(type, method)) {
					return false;
				}
				result = true;
			}
		}
		return result;
	}

	/**
	 * Refuses a constructive spatial operation whose input is beyond the limit (E6): the receiver's and the geometry
	 * arguments' points together more than {@link #MAX_SPATIAL_POINTS}, or a {@code buffer} with more than its distance.
	 * When validating, the receiver is a placeholder, and nothing is refused here.
	 *
	 * @param base	the receiver, or when validating, a typed placeholder
	 * @param name	the method name
	 * @param params	the arguments, or {@code null} for none
	 * @throws RefusedExpressionException	when the operation is beyond the limit
	 */
	private void refuseLargeSpatialOperation(@Nonnull Object base, @Nonnull String name, @Nullable Object[] params) {
		if ((! (base instanceof Geometry geometry)) || (! CONSTRUCTIVE_OPERATIONS.contains(name))) {
			return;
		}
		Object[] arguments = (params == null) ? new Object[0] : params;
		if (BUFFER.equals(name) && (arguments.length > 1)) {
			throw refused("the spatial operation buffer with more than its distance, whose segments are JTS's default");
		}
		int points = geometry.getNumPoints();
		for (Object argument : arguments) {
			if (argument instanceof Geometry other) {
				points += other.getNumPoints();
			}
		}
		if (points > MAX_SPATIAL_POINTS) {
			throw refused("the spatial operation " + name + " on " + points + " points, beyond the limit of " +
								MAX_SPATIAL_POINTS + " input points");
		}
	}

	/**
	 * Refuses a call that could reach a static method of the receiver's type, as a call through an instance does.
	 *
	 * @param base	the receiver, or when validating, a typed placeholder
	 * @param name	the method name
	 * @param params	the arguments, or {@code null} for none
	 * @throws RefusedExpressionException	when the call could reach a static method
	 */
	private void refuseStaticCall(@Nonnull Object base, @Nonnull String name, @Nullable Object[] params) {
		Class<?> type = typeOf(base);
		if (isStaticMethod(type, name, (params == null) ? 0 : params.length)) {
			throw refused(THE_STATIC_METHOD + name + " of " + type.getName());
		}
	}

	/**
	 * Resolves a name or a property in the task mode.
	 *
	 * @param context	the evaluation context
	 * @param names	the names of the task mode
	 * @param base	the object whose property is read, or {@code null} for a name
	 * @param property	the name or property
	 * @return	the value, or when validating, a typed placeholder
	 * @throws RefusedExpressionException	when the name or property is refused
	 * @throws DomainException	when {@code bean} has no such field
	 */
	private @Nullable Object getTaskValue(@Nonnull ELContext context,
											@Nonnull Map<String, Object> names,
											@Nullable Object base,
											@Nullable Object property) {
		String name = String.valueOf(property);
		if (base == null) {
			return getTaskName(context, names, name);
		}
		if (REFUSED_PROPERTIES.contains(name)) {
			throw refused(THE_PROPERTY + name);
		}
		if (base instanceof ELClass elClass) {
			Class<?> type = elClass.getKlass();
			if (! DECIMAL_TYPES.contains(type)) {
				throw refused("the static field " + name + " of " + type.getName());
			}
			Object result = resolver.getValue(context, base, property);
			return validation ? bigDecimal(result) : result;
		}
		if (base instanceof DocumentImpl document) {
			return getField(context, document, name);
		}
		if (base instanceof TaskRow row) {
			return getField(context, row.document(), name);
		}
		if ((base == names.get(ELExpressionEvaluator.BEAN_VARIABLE)) && (! ((Map<?, ?>) base).containsKey(name))) {
			throw new DomainException("Expression " + expression + " reads bean." + name + ", which the view does not show", false);
		}
		if (! ((base instanceof Map<?, ?>) || (base instanceof List<?>) || isUnknown(base))) {
			throw refused(THE_PROPERTY + name + " of " + typeOf(base).getName());
		}
		return resolver.getValue(context, base, property);
	}

	/**
	 * Resolves a name in the task mode: an input or variable, or {@code bean}; when validating, a fixed function, as a
	 * {@link TypedFunction} that gives a placeholder of its type and does not run; a name the task mode does not define
	 * is left to the processor, which resolves a fixed function or one of the {@code Decimal} types, or fails.
	 *
	 * @param context	the evaluation context
	 * @param names	the names of the task mode
	 * @param name	the name
	 * @return	the value, or {@code null} unresolved
	 * @throws RefusedExpressionException	for {@code user}, {@code stash}, a {@code newDecimal} function and a class
	 * 			other than the {@code Decimal} types
	 * @throws DomainException	for {@code bean} when no record is open
	 */
	private @Nullable Object getTaskName(@Nonnull ELContext context, @Nonnull Map<String, Object> names, @Nonnull String name) {
		if (names.containsKey(name)) {
			context.setPropertyResolved(null, name);
			return names.get(name);
		}
		if (name.startsWith(DECIMAL_FUNCTION_PREFIX)) {
			throw refused("the function " + name + ", whose decimal EL computes with as a whole number: " +
								"write Decimal2(...), Decimal5(...) or Decimal10(...) of a number or a string, such as Decimal2('1.5')");
		}
		if (validation) {
			Method function = ELExpressionEvaluator.fixedFunction(name);
			if (function != null) {
				context.setPropertyResolved(null, name);
				return new TypedFunction(function);
			}
		}
		if (ELExpressionEvaluator.BEAN_VARIABLE.equals(name)) {
			throw new DomainException("Expression " + expression + " reads bean, but no record is open", false);
		}
		if (ELExpressionEvaluator.USER_VARIABLE.equals(name) || ELExpressionEvaluator.STASH_VARIABLE.equals(name)) {
			throw refused(name + ", which a task does not have");
		}
		Class<?> type = context.getImportHandler().resolveClass(name);
		if ((type != null) && (! DECIMAL_TYPES.contains(type))) {
			throw refused("the class " + type.getName());
		}
		return resolver.getValue(context, null, name);
	}

	/**
	 * Resolves, when validating in the task mode, a property of a bean of the document as the view would show it: an
	 * attribute (inherited ones too) typed as its value on the wire decodes (a decimal as a {@link BigDecimal}, an
	 * enumeration as its code, a collection as a list of one {@link TaskRow}), or an implicit attribute, which the view
	 * shows as text. A dotted binding
	 * ({@code bean['contact.name']}) is walked through the documents its references name.
	 *
	 * @param context	the evaluation context
	 * @param document	the document
	 * @param binding	the property name, or a dotted binding
	 * @return	a typed placeholder
	 * @throws DomainException	when a document has no such attribute, or a step before the last is not a reference
	 */
	private @Nullable Object getField(@Nonnull ELContext context, @Nonnull DocumentImpl document, @Nonnull String binding) {
		Object result = document;
		for (String name : binding.split("\\.", -1)) {
			if (! (result instanceof DocumentImpl current)) {
				throw new DomainException("Expression " + expression + " reads " + binding + ", whose " + name + " follows no reference", false);
			}
			if (BindUtil.isImplicit(name)) {
				context.setPropertyResolved(current, name);
				result = "";
			}
			else {
				@SuppressWarnings("null") // the task mode validates with a customer
				boolean attribute = (current.getPolymorphicAttribute(customer, name) != null);
				if (! attribute) {
					throw new DomainException("Expression " + expression + " reads " + name + ", which is not an attribute of " +
												current.getOwningModuleName() + '.' + current.getName(), false);
				}
				result = bigDecimal(resolver.getValue(context, current, name));
			}
		}
		if ((result instanceof List<?> list) && (! list.isEmpty()) && (list.get(0) instanceof DocumentImpl element)) {
			return List.of(new TaskRow(element)); // the rows of a data grid, each a map at run
		}
		return (result instanceof Enum<?>) ? "" : result;
	}

	/**
	 * Determines whether the base is a validation placeholder of unknown type, or of a list or map type.
	 *
	 * @param base	the base
	 * @return	{@code true} when validating and the base is {@code Object.class}, or a list or map class
	 */
	private boolean isUnknown(@Nonnull Object base) {
		return validation &&
				(base instanceof Class<?> type) &&
				(Object.class.equals(type) || List.class.isAssignableFrom(type) || Map.class.isAssignableFrom(type));
	}

	/**
	 * Returns a Skyve decimal as a {@link BigDecimal}, so that EL computes with it at its scale.
	 *
	 * @param value	any value
	 * @return	the value, or its {@link BigDecimal} when it is a {@link Decimal}
	 */
	static @Nullable Object bigDecimal(@Nullable Object value) {
		return (value instanceof Decimal decimal) ? decimal.bigDecimalValue() : value;
	}

	/**
	 * The placeholder of a row of a collection when validating in the task mode: at run, a data grid's row is a map of
	 * its columns by binding, so a property of the row is an attribute of the collection's document.
	 *
	 * @param document	the collection's document
	 */
	record TaskRow(@Nonnull DocumentImpl document) {
		// a placeholder
	}

	/**
	 * A fixed function when validating in the task mode: invoked as EL invokes a lambda that a name resolves to, it
	 * gives a placeholder of the function's return type, and never runs the function on placeholders. EL checks the
	 * number of arguments when it parses the call.
	 *
	 * <p>Threading: thread-safe; it is immutable.
	 */
	static final class TypedFunction extends LambdaExpression {
		private final Class<?> type;

		/**
		 * Creates the placeholder.
		 *
		 * @param function	the fixed function
		 */
		TypedFunction(@Nonnull Method function) {
			super(List.of(), null);
			type = function.getReturnType();
		}

		/**
		 * Gives the placeholder of the function's return type.
		 */
		@Override
		public @Nonnull Object invoke(@Nullable ELContext context, @Nullable Object... args) {
			return placeholder(type);
		}

		/**
		 * Gives the placeholder of the function's return type.
		 */
		@Override
		public @Nonnull Object invoke(@Nullable Object... args) {
			return placeholder(type);
		}
	}

	/**
	 * Refuses every assignment.
	 *
	 * @throws RefusedExpressionException	always
	 */
	@Override
	public void setValue(@SuppressWarnings("null") @Nonnull ELContext context,
							@Nullable Object base,
							@Nullable Object property,
							@Nullable Object value) {
		throw refused("an assignment to " + property);
	}

	/**
	 * Refuses, as the evaluation of an expression asks for a property's type only to assign to it.
	 *
	 * @throws RefusedExpressionException	always
	 */
	@Override
	public @Nullable Class<?> getType(@SuppressWarnings("null") @Nonnull ELContext context, @Nullable Object base, @Nullable Object property) {
		throw refused("an assignment to " + property);
	}

	/**
	 * Delegates.
	 */
	@Override
	public boolean isReadOnly(@SuppressWarnings("null") @Nonnull ELContext context, @Nullable Object base, @Nullable Object property) {
		return resolver.isReadOnly(context, base, property);
	}

	/**
	 * Delegates.
	 */
	@Override
	public @Nullable Class<?> getCommonPropertyType(@SuppressWarnings("null") @Nonnull ELContext context, @Nullable Object base) {
		return resolver.getCommonPropertyType(context, base);
	}

	/**
	 * Delegates.
	 */
	@Override
	public @Nullable <T> T convertToType(@SuppressWarnings("null") @Nonnull ELContext context, @Nullable Object obj, @Nullable Class<T> targetType) {
		return resolver.convertToType(context, obj, targetType);
	}

	/**
	 * Returns the type of the value that the base is or stands for.
	 *
	 * @param base	a value, or when validating, a typed placeholder
	 * @return	the class a validation placeholder stands for, otherwise the base's class
	 */
	private @Nonnull Class<?> typeOf(@Nonnull Object base) {
		return (validation && (base instanceof Class<?> type)) ? type : base.getClass();
	}

	/**
	 * Determines whether a method of the given name may be called on the base.
	 *
	 * @param base	the receiver, or when validating, a typed placeholder
	 * @param name	the method name, already checked against the names refused on any receiver
	 * @return	{@code true} for a value type (but {@code repeat} on a {@code String} and {@code pow} on a number), a
	 * 			geometry (but its mutators), a collection's size and membership methods, and when validating, a receiver
	 * 			of unknown type
	 */
	private boolean isAllowedCall(@Nonnull Object base, @Nonnull String name) {
		if (validation) {
			if (base instanceof DocumentImpl) {
				return false;
			}
			if (Object.class.equals(base)) {
				return true;
			}
		}
		Class<?> type = typeOf(base);
		if (Collection.class.isAssignableFrom(type) || Map.class.isAssignableFrom(type)) {
			return COLLECTION_METHODS.contains(name);
		}
		if (String.class.equals(type)) {
			return ! "repeat".equals(name);
		}
		if (NUMBER_TYPES.contains(type) || Decimal.class.isAssignableFrom(type)) {
			return ! "pow".equals(name);
		}
		if (Geometry.class.isAssignableFrom(type)) {
			return ! GEOMETRY_MUTATORS.contains(name);
		}
		String packageName = type.getPackageName();
		return Boolean.class.equals(type) ||
				Character.class.equals(type) ||
				Date.class.isAssignableFrom(type) ||
				"java.time".equals(packageName) ||
				packageName.startsWith("java.time.");
	}

	/**
	 * Determines whether a call of the name and number of arguments could reach a static method of the type,
	 * which a call through an instance dispatches to.
	 *
	 * @param type	the receiver's type
	 * @param name	the method name
	 * @param arguments	the number of arguments
	 * @return	{@code true} when a public static method of the name accepts that many arguments
	 */
	private static boolean isStaticMethod(@Nonnull Class<?> type, @Nonnull String name, int arguments) {
		for (Method method : type.getMethods()) {
			if (Modifier.isStatic(method.getModifiers()) && method.getName().equals(name)) {
				int parameters = method.getParameterCount();
				if ((parameters == arguments) || (method.isVarArgs() && (arguments >= parameters - 1))) {
					return true;
				}
			}
		}
		return false;
	}

	/**
	 * Describes a refused receiver for the refusal message.
	 *
	 * @param base	the receiver
	 * @return	{@code "a bean"} (of the document, when known) for a validation bean placeholder, otherwise the
	 * 			receiver's type name
	 */
	private @Nonnull String receiver(@Nullable Object base) {
		if (base == null) {
			return "nothing";
		}
		if (validation) {
			if (base instanceof DocumentImpl document) {
				return "a bean of " + document.getOwningModuleName() + '.' + document.getName();
			}
			if (Bean.class.equals(base)) {
				return "a bean";
			}
		}
		return typeOf(base).getName();
	}

	/**
	 * Creates the refusal of a form, worded for the task mode or the data mode.
	 *
	 * @param what	what was refused, such as {@code "the method getClass on java.lang.String"}
	 * @return	the exception to throw
	 */
	private @Nonnull RefusedExpressionException refused(@Nonnull String what) {
		return (taskNames == null) ? new RefusedExpressionException(expression, what) : RefusedExpressionException.inTask(expression, what);
	}

	/**
	 * Determines whether reading a property of the type could reach reflection or class loading.
	 *
	 * @param type	the type of the value whose property is read
	 * @return	{@code true} for {@code Class}, a {@code ClassLoader} and the {@code java.lang.reflect} and
	 * 			{@code java.lang.invoke} types
	 */
	private static boolean isReflective(@Nonnull Class<?> type) {
		String packageName = type.getPackageName();
		return Class.class.equals(type) ||
				ClassLoader.class.isAssignableFrom(type) ||
				"java.lang.reflect".equals(packageName) ||
				"java.lang.invoke".equals(packageName);
	}

	/**
	 * Determines whether a static field of the type may be read.
	 *
	 * @param type	the class named in the expression
	 * @param name	the field name
	 * @return	{@code true} for a field of {@code Decimal2}, {@code Decimal5} or {@code Decimal10}
	 * 			(the delegate reads only public static fields), or a constant of an enumeration
	 */
	private static boolean isAllowedStaticField(@Nonnull Class<?> type, @Nonnull String name) {
		if (DECIMAL_TYPES.contains(type)) {
			return true;
		}
		if (type.isEnum()) {
			for (Object constant : type.getEnumConstants()) {
				if (((Enum<?>) constant).name().equals(name)) {
					return true;
				}
			}
		}
		return false;
	}
}
