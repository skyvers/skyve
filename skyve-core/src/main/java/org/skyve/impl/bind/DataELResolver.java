package org.skyve.impl.bind;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.apache.commons.lang3.ClassUtils;
import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELClass;
import jakarta.el.ELContext;
import jakarta.el.ELResolver;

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
 * 		{@code contains} and {@code containsKey} on a {@code Collection} or {@code Map}; on a {@code String},
 * 		{@code repeat}, {@code indent} and {@code formatted} are refused, as a short expression can make them exhaust
 * 		memory, and so are {@code matches}, {@code replaceAll}, {@code replaceFirst} and {@code split}, whose regular
 * 		expressions can take exponential time; {@code pow} on a number is refused, as it can exhaust memory; a
 * 		{@code replace} on text whose result would grow it past {@value #MAX_TEXT_LENGTH} characters is refused, as
 * 		chained calls multiply its length; a method the application
 * 		allows ({@link AllowedMethods}) is allowed on any receiver, when every public overload of that name and number of
 * 		arguments on the receiver's class is allowed, so that EL calls an allowed one whichever it picks;</li>
 * <li>a constructive spatial operation ({@code buffer}, {@code union}, {@code intersection}, {@code difference},
 * 		{@code symDifference} or {@code convexHull}) whose receiver and arguments have more than
 * 		{@value #MAX_SPATIAL_POINTS} points together, and a {@code buffer} with more than its distance, whose segments
 * 		could make any number of points;</li>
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
 * <p>Before any call it refuses an index of a list or array, and a whole-number argument of an {@code int},
 * {@code short}, {@code byte} or {@code char} parameter, whose value is beyond the parameter's range, which EL would
 * otherwise wrap ({@code substring(4294967296 + 2)} would run as {@code substring(2)}).
 *
 * <p>A {@code Decimal} constructor, and the {@code newDecimal} functions from text or a big decimal
 * ({@link DataDecimalFunctions}), refuse a number beyond {@link #MAX_DECIMAL_DIGITS} digits before or after the point.
 *
 * <p>In the task mode, the mode of an agent's task expressions, it resolves the names itself: the task's inputs and
 * variables and {@code bean} (the current view's visible fields, a map by binding). Calls follow the data mode's rules,
 * but for the methods an application allows, which apply to beans and so not in a task. It refuses also:
 * <ul>
 * <li>a class name, but {@code Decimal2}, {@code Decimal5} and {@code Decimal10}, and their static fields and
 * 		constructors only;</li>
 * <li>{@code user} and {@code stash}, which a task does not have;</li>
 * <li>a property of anything but a map or a list (a value's property is a call of its getter), and a field the view
 * 		does not show (a key {@code bean} does not have).</li>
 * </ul>
 * A refusal in the task mode says so ({@link RefusedExpressionException#inTask(String, String)}). The EL gate checks
 * every expression before it gets here; this is the second layer.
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
	/** The spatial operation whose arguments beyond its distance (its segments) are refused. */
	private static final String BUFFER = "buffer";
	/** The constructive spatial operations, whose input points are limited. */
	private static final Set<String> CONSTRUCTIVE_OPERATIONS = Set.of(BUFFER, "union", "intersection", "difference", "symDifference", "convexHull");
	/** The most points the receiver and arguments of a constructive spatial operation may have together. */
	static final int MAX_SPATIAL_POINTS = 10_000;
	/**
	 * The most characters a {@code replace} may grow text to: a million characters (about 2 MB) is far more than any
	 * message, template or condition builds, and small enough that many evaluations at once cannot exhaust the heap;
	 * chained calls multiply a length, so each must stay under it, and a chain of n calls holds at most n times it.
	 */
	static final int MAX_TEXT_LENGTH = 1_000_000;
	/** The methods of a {@code String} refused: those that can grow text without a bound, and the regular expressions. */
	private static final Set<String> REFUSED_TEXT_METHODS = Set.of("repeat", "indent", "formatted", "matches", "replaceAll", "replaceFirst", "split");
	/** The method of a {@code String} whose growth is bounded ({@link #MAX_TEXT_LENGTH}). */
	private static final String REPLACE = "replace";
	private static final Set<Class<?>> DECIMAL_TYPES = Set.of(Decimal2.class, Decimal5.class, Decimal10.class);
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
	/**
	 * The parameter types that take a whole number without narrowing it to another: a {@code long}, a {@code double}, their
	 * boxes, and {@code Number}, {@code Object}, {@code BigInteger} and {@code BigDecimal}.
	 */
	private static final Set<Class<?>> WIDE_PARAMETERS = Set.of(long.class, Long.class, double.class, Double.class, Number.class,
																Object.class, BigInteger.class, BigDecimal.class);
	/** The range of each primitive whole-number parameter type that EL would narrow a whole number to. */
	private static final Map<Class<?>, long[]> NARROW_RANGES = Map.of(int.class, new long[] {Integer.MIN_VALUE, Integer.MAX_VALUE},
																	Integer.class, new long[] {Integer.MIN_VALUE, Integer.MAX_VALUE},
																	short.class, new long[] {Short.MIN_VALUE, Short.MAX_VALUE},
																	Short.class, new long[] {Short.MIN_VALUE, Short.MAX_VALUE},
																	byte.class, new long[] {Byte.MIN_VALUE, Byte.MAX_VALUE},
																	Byte.class, new long[] {Byte.MIN_VALUE, Byte.MAX_VALUE},
																	char.class, new long[] {Character.MIN_VALUE, Character.MAX_VALUE},
																	Character.class, new long[] {Character.MIN_VALUE, Character.MAX_VALUE});

	private final ELResolver resolver;
	private final String expression;
	private final boolean validation;
	/** The names of the task mode by name ({@code bean} and the task's inputs and variables), or {@code null} in the data mode. */
	private final @Nullable Map<String, Object> taskNames;
	/** The customer whose bean classes a document placeholder stands for when validating; otherwise {@code null}. */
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
	 * @param names	the names an expression can use: {@code bean} and the task's inputs and variables, as values
	 */
	DataELResolver(@Nonnull ELResolver resolver, @Nonnull String expression, @Nonnull Map<String, Object> names) {
		this.resolver = resolver;
		this.expression = expression;
		validation = false;
		taskNames = names;
		customer = null;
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
		refuseIndexBeyondRange(base, property);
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
	 * Refuses a {@code Decimal} constructor whose argument is a number beyond {@link #MAX_DECIMAL_DIGITS}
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
	 * Skyve decimal, a whole number or numeric text.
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
		if (REFUSED_METHODS.contains(name) || name.startsWith(SETTER_PREFIX)) {
			throw refused(THE_METHOD + name);
		}
		if (base instanceof ELClass elClass) {
			Class<?> type = elClass.getKlass();
			boolean constructor = CONSTRUCTOR.equals(name);
			if (! (constructor && DECIMAL_TYPES.contains(type))) {
				String typeName = type.getName();
				throw refused(constructor ? "a constructor of " + typeName : THE_STATIC_METHOD + name + " of " + typeName);
			}
			refuseBeyondDecimalDigits(type, params);
		}
		else if ((base == null) || ((! isAllowedCall(base, name)) && (! isApplicationAllowed(base, name, params)))) {
			throw refused(THE_METHOD + name + " on " + receiver(base));
		}
		else {
			refuseStaticCall(base, name, params);
			refuseLargeSpatialOperation(base, name, params);
			refuseArgumentBeyondRange(base, name, params);
			refuseLongReplace(base, name, params);
		}
		return resolver.invoke(context, base, method, paramTypes, params);
	}

	/**
	 * Refuses a {@code replace} on text whose result would be longer than {@link #MAX_TEXT_LENGTH} characters and longer
	 * than the text, before it runs: the result's length is the text's, plus each occurrence of the target (each of the
	 * text's length plus one places for an empty target) times the difference in length between the replacement and the
	 * target. A replace that does not grow text, however long, runs.
	 *
	 * @param base	the receiver
	 * @param name	the method name
	 * @param params	the arguments, or {@code null} for none
	 * @throws RefusedExpressionException	when the result would be too long
	 */
	private void refuseLongReplace(@Nonnull Object base, @Nonnull String name, @Nullable Object[] params) {
		if ((! (base instanceof String text)) || (! REPLACE.equals(name)) || (params == null) || (params.length != 2)) {
			return;
		}
		String target = asText(params[0]);
		String replacement = asText(params[1]);
		long length = text.length();
		long growth = (long) replacement.length() - target.length();
		if (growth <= 0) {
			return;
		}
		long result = length + (occurrences(text, target) * growth);
		if (result > MAX_TEXT_LENGTH) {
			throw refused("the method replace on text of " + length + " characters, which would make text of " + result +
								" characters, more than " + MAX_TEXT_LENGTH);
		}
	}

	/**
	 * Returns an argument as the text EL gives a text parameter: empty text for {@code null}, and a value's text.
	 *
	 * @param argument	the argument
	 * @return	the text; never {@code null}
	 */
	private static @Nonnull String asText(@Nullable Object argument) {
		return (argument == null) ? "" : argument.toString();
	}

	/**
	 * Counts the occurrences {@code String.replace} replaces: those of the target that do not overlap, from the start;
	 * for an empty target, each place between characters and at both ends.
	 *
	 * @param text	the text
	 * @param target	the target
	 * @return	the count
	 */
	private static long occurrences(@Nonnull String text, @Nonnull String target) {
		int step = target.length();
		if (step == 0) {
			return text.length() + 1L;
		}
		long result = 0;
		int from = text.indexOf(target);
		while (from >= 0) {
			result++;
			from = text.indexOf(target, from + step);
		}
		return result;
	}

	/**
	 * Determines whether the application allows a call ({@link AllowedMethods}), but in the task mode, which has no beans:
	 * every public, non-static overload of the name that takes that many arguments on the receiver's class is allowed,
	 * so that the one EL picks is. When
	 * validating, a document placeholder stands for its bean class, and a bean of unknown document for any receiver, on
	 * which a method allowed on any class is allowed, as the call is checked again when the expression is evaluated.
	 *
	 * @param base	the receiver, or when validating, a typed placeholder
	 * @param name	the method name
	 * @param params	the arguments, or {@code null} for none
	 * @return	{@code true} when the application allows the call
	 */
	private boolean isApplicationAllowed(@Nonnull Object base, @Nonnull String name, @Nullable Object[] params) {
		if ((taskNames != null) || (! AllowedMethods.allowedMethodNames().contains(name))) {
			return false; // a task has no beans; or allowed on no class, so no bean class need be loaded
		}
		if (validation && Bean.class.equals(base)) {
			return true;
		}
		Class<?> type = receiverClass(base);
		int arguments = (params == null) ? 0 : params.length;
		boolean result = false;
		for (Method method : type.getMethods()) {
			if (isCandidate(method, name, arguments)) {
				if (! AllowedMethods.isAllowed(type, method)) {
					return false;
				}
				result = true;
			}
		}
		return result;
	}

	/**
	 * Returns the class whose methods a call on a receiver may resolve to: when validating, a document placeholder's
	 * bean class; otherwise the receiver's type.
	 *
	 * @param base	the receiver, or when validating, a typed placeholder
	 * @return	the class; never {@code null}
	 * @throws MetaDataException	when the document's bean class cannot be loaded, which is bad metadata
	 */
	private @Nonnull Class<?> receiverClass(@Nonnull Object base) {
		if (validation && (base instanceof DocumentImpl document)) {
			try {
				return document.getBeanClass(customer);
			}
			catch (ClassNotFoundException e) {
				throw new MetaDataException("The bean class of document " + document.getOwningModuleName() + '.' + document.getName() +
												" cannot be loaded, so the methods an expression calls on it cannot be checked", e);
			}
		}
		return typeOf(base);
	}

	/**
	 * Determines whether EL could call a method for a call of a name with a number of arguments: a public, non-static
	 * method of the name taking that many arguments, or a variable number from one fewer.
	 *
	 * @param method	the method
	 * @param name	the name called
	 * @param arguments	the number of arguments
	 * @return	{@code true} when EL could pick it
	 */
	private static boolean isCandidate(@Nonnull Method method, @Nonnull String name, int arguments) {
		int parameters = method.getParameterCount();
		return name.equals(method.getName()) &&
				(! Modifier.isStatic(method.getModifiers())) &&
				((parameters == arguments) || (method.isVarArgs() && (arguments >= parameters - 1)));
	}

	/**
	 * Refuses a constructive spatial operation whose input is beyond the limit: the receiver's and the geometry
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
	 * @return	the value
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
			return resolver.getValue(context, base, property);
		}
		if ((base == names.get(ELExpressionEvaluator.BEAN_VARIABLE)) && (! ((Map<?, ?>) base).containsKey(name))) {
			throw new DomainException("Expression " + expression + " reads bean." + name + ", which the view does not show", false);
		}
		if (! ((base instanceof Map<?, ?>) || (base instanceof List<?>))) {
			throw refused(THE_PROPERTY + name + " of " + typeOf(base).getName());
		}
		return resolver.getValue(context, base, property);
	}

	/**
	 * Resolves a name in the task mode: an input or variable, or {@code bean}; a name the task mode does not define is
	 * left to the processor, which resolves a fixed function or one of the {@code Decimal} types, or fails.
	 *
	 * @param context	the evaluation context
	 * @param names	the names of the task mode
	 * @param name	the name
	 * @return	the value, or {@code null} unresolved
	 * @throws RefusedExpressionException	for {@code user}, {@code stash} and a class other than the {@code Decimal} types
	 * @throws DomainException	for {@code bean} when no record is open
	 */
	private @Nullable Object getTaskName(@Nonnull ELContext context, @Nonnull Map<String, Object> names, @Nonnull String name) {
		if (names.containsKey(name)) {
			context.setPropertyResolved(null, name);
			return names.get(name);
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
	 * Refuses an index of a list or array that is not a whole number, or is beyond the range of an {@code int}, which
	 * EL would otherwise narrow to another index.
	 *
	 * @param base	the list or array, or anything else, which is left alone
	 * @param property	the index
	 * @throws RefusedExpressionException	when the index is a number beyond the range or not whole
	 */
	private void refuseIndexBeyondRange(@Nullable Object base, @Nullable Object property) {
		if (((base instanceof List<?>) || ((base != null) && base.getClass().isArray())) &&
				isBeyond(property, Integer.MIN_VALUE, Integer.MAX_VALUE)) {
			throw refused("the index " + property + (isWhole(property) ?
														", beyond the range of a whole number EL can index with" :
														", which is not a whole number"));
		}
	}

	/**
	 * Refuses an argument that EL would narrow to another value: one beyond the range of an {@code int}, {@code short},
	 * {@code byte} or {@code char} parameter (or its box, or the component of such a variable arity parameter), or not a
	 * whole number, in its place. EL picks among the methods of the name that take that many arguments in tiers: those
	 * every argument matches exactly, then those every argument is assignable to, then those it can coerce every
	 * argument to, then those of variable arity. A method that narrows a number takes it by coercion, so EL never prefers
	 * it to a fixed arity method that every argument is assignable to. The argument is therefore let through only when
	 * such a method exists and takes it, at each narrowing place, by a parameter that does not narrow a whole number
	 * ({@link #WIDE_PARAMETERS}): EL calls that one, or another of its tier, or fails as ambiguous. Whatever the
	 * overloads, anything else is refused, so the guard can refuse a call EL would make safely, but never lets a
	 * narrowing through.
	 *
	 * @param base	the receiver
	 * @param name	the method name
	 * @param params	the arguments, or {@code null} for none
	 * @throws RefusedExpressionException	when an argument is a number beyond such a parameter's range or not whole, and
	 * 			no method of the name and number of arguments takes it widely
	 */
	private void refuseArgumentBeyondRange(@Nonnull Object base, @Nonnull String name, @Nullable Object[] params) {
		if ((params == null) || (params.length == 0)) {
			return;
		}
		List<Method> candidates = new ArrayList<>();
		for (Method candidate : typeOf(base).getMethods()) {
			if (name.equals(candidate.getName()) && takesArguments(candidate, params.length)) {
				candidates.add(candidate);
			}
		}
		boolean[] narrowed = new boolean[params.length];
		String refusal = null;
		for (Method candidate : candidates) {
			String narrowing = narrowing(candidate, params, narrowed);
			if (refusal == null) {
				refusal = narrowing;
			}
		}
		if (refusal == null) {
			return;
		}
		for (Method candidate : candidates) {
			if (takesWidely(candidate, params, narrowed)) {
				return;
			}
		}
		throw refused(refusal);
	}

	/**
	 * Marks each argument a method would narrow: one beyond the range of its {@code int}, {@code short}, {@code byte}
	 * or {@code char} parameter (or its box, or such a variable arity component), or not a whole number.
	 *
	 * @param method	the method, of the name and number of arguments
	 * @param arguments	the arguments
	 * @param narrowed	whether each argument, by index, is at a narrowing place, to mark
	 * @return	what the first argument the method narrows is, for a refusal, or {@code null} when it narrows none
	 */
	private static @Nullable String narrowing(@Nonnull Method method, @Nonnull Object[] arguments, @Nonnull boolean[] narrowed) {
		String result = null;
		for (int i = 0; i < arguments.length; i++) {
			Class<?> parameter = parameterAt(method, i);
			long[] range = NARROW_RANGES.get(parameter);
			Object argument = arguments[i];
			if ((range != null) && isBeyond(argument, range[0], range[1])) {
				narrowed[i] = true;
				if (result == null) {
					result = "the argument " + argument + " of " + method.getName() + (isWhole(argument) ?
																							", beyond the range of its " + parameter.getSimpleName() + " parameter" :
																							", which is not a whole number");
				}
			}
		}
		return result;
	}

	/**
	 * Determines whether a method takes a number of arguments: as many as its parameters, or for a variable arity
	 * method, at least one fewer.
	 *
	 * @param method	the method
	 * @param arguments	the number of arguments
	 * @return	{@code true} if it does
	 */
	private static boolean takesArguments(@Nonnull Method method, int arguments) {
		int parameters = method.getParameterCount();
		return (parameters == arguments) || (method.isVarArgs() && (arguments >= parameters - 1));
	}

	/**
	 * Returns the type of the parameter that takes an argument: the parameter in its place, or for an argument at or
	 * beyond a variable arity method's last parameter, that parameter's component type.
	 *
	 * @param method	the method
	 * @param index	the argument's index
	 * @return	the type; never {@code null}
	 */
	private static @Nonnull Class<?> parameterAt(@Nonnull Method method, int index) {
		Class<?>[] parameters = method.getParameterTypes();
		int last = parameters.length - 1;
		if (method.isVarArgs() && (index >= last)) {
			return parameters[last].getComponentType();
		}
		return parameters[index];
	}

	/**
	 * Determines whether EL would rather call a method than any that narrows a number, and the method takes each
	 * narrowed number whole: it is of fixed arity, every argument is assignable to its parameter (a {@code null} to any,
	 * a primitive parameter as its box), and its parameter at each narrowing place does not narrow a whole number
	 * ({@link #WIDE_PARAMETERS}).
	 *
	 * @param method	the method, of the name and number of arguments
	 * @param arguments	the arguments
	 * @param places	whether each argument, by index, is at a narrowing place
	 * @return	{@code true} if it does
	 */
	private static boolean takesWidely(@Nonnull Method method, @Nonnull Object[] arguments, @Nonnull boolean[] places) {
		if (method.isVarArgs()) {
			return false;
		}
		Class<?>[] parameters = method.getParameterTypes();
		for (int i = 0; i < arguments.length; i++) {
			Class<?> parameter = parameters[i];
			Object argument = arguments[i];
			if ((argument != null) && (! ClassUtils.primitiveToWrapper(parameter).isAssignableFrom(argument.getClass()))) {
				return false;
			}
			if (places[i] && (! WIDE_PARAMETERS.contains(parameter))) {
				return false;
			}
		}
		return true;
	}

	/**
	 * Determines whether a value is a whole number, or not a number at all.
	 *
	 * @param value	the value
	 * @return	{@code false} for a number with a fraction, NaN or an infinity; {@code true} for anything else
	 */
	private static boolean isWhole(@Nullable Object value) {
		if ((value instanceof Double) || (value instanceof Float)) {
			double number = ((Number) value).doubleValue();
			return Double.isFinite(number) && (number == Math.rint(number));
		}
		BigDecimal number = null;
		if (value instanceof Decimal decimal) {
			number = decimal.bigDecimalValue();
		}
		else if (value instanceof BigDecimal decimal) {
			number = decimal;
		}
		return (number == null) || (number.stripTrailingZeros().scale() <= 0);
	}

	/**
	 * Determines whether a value is a number beyond a range of whole numbers, or one that is not whole.
	 *
	 * @param value	the value
	 * @param min	the least whole number in the range
	 * @param max	the greatest
	 * @return	{@code true} for a number outside the range or not whole; {@code false} for anything else
	 */
	private static boolean isBeyond(@Nullable Object value, long min, long max) {
		if ((value instanceof Long) || (value instanceof Integer) || (value instanceof Short) || (value instanceof Byte)) {
			long whole = ((Number) value).longValue();
			return (whole < min) || (whole > max);
		}
		if ((value instanceof BigInteger) || (value instanceof BigDecimal) || (value instanceof Decimal)) {
			BigDecimal number;
			if (value instanceof BigInteger integer) {
				number = new BigDecimal(integer);
			}
			else if (value instanceof Decimal decimal) {
				number = decimal.bigDecimalValue();
			}
			else {
				number = (BigDecimal) value;
			}
			return (number.compareTo(BigDecimal.valueOf(min)) < 0) ||
					(number.compareTo(BigDecimal.valueOf(max)) > 0) ||
					(number.stripTrailingZeros().scale() > 0);
		}
		if ((value instanceof Double) || (value instanceof Float)) {
			double number = ((Number) value).doubleValue();
			return Double.isNaN(number) || (number < min) || (number > max) || (number != Math.rint(number));
		}
		return false;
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
			return ! REFUSED_TEXT_METHODS.contains(name);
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
