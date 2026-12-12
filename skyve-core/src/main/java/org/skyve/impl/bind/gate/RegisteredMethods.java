package org.skyve.impl.bind.gate;

import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.lang.reflect.ParameterizedType;
import java.lang.reflect.Type;
import java.lang.reflect.WildcardType;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.gate.ExpressionTyper.Typed;
import org.skyve.impl.bind.gate.GateTypes.Kind;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Types the calls of methods an application registered with {@link AllowedMethods}, on a bean (through
 * its document's domain class, extension included) or a Java value, in the data and metadata modes. The overload is
 * the one EL would call, by the number and the types of the arguments: one whose every argument is of its parameter's
 * class, else one whose every argument EL converts without loss, the most specific of them; the call is refused when
 * none fits or when the gate cannot tell which EL would call. The result is typed from the method's generic return
 * type: a domain bean as its document, a collection of them as a list of its document, and any other class by
 * {@link GateTypes#of(Class)}, so that a Skyve decimal result meets the decimal rules.
 *
 * <p>Threading: not thread-safe; one instance belongs to one typer.
 */
final class RegisteredMethods {
	private static final String TAKES = "` takes ";

	/** An argument EL cannot pass to the parameter, or converts with loss. */
	private static final int NONE = 0;
	/** An argument EL converts to the parameter's class without loss. */
	private static final int CONVERTED = 1;
	/** An argument of the parameter's class. */
	private static final int EXACT = 2;

	/** The number classes EL converts a number to. */
	private static final Set<Class<?>> EL_NUMBERS = Set.of(Byte.class, Short.class, Integer.class, Long.class, Float.class,
															Double.class, BigInteger.class, BigDecimal.class);
	/** The whole-number classes, which EL converts to any of its number classes without loss (but for overflow). */
	private static final Set<Class<?>> WHOLE_NUMBERS = Set.of(Byte.class, Short.class, Integer.class, Long.class, BigInteger.class);

	private final ExpressionTyper typer;
	private final @Nullable Customer customer;

	/**
	 * Creates the registered methods of a typer.
	 *
	 * @param typer the typer
	 */
	RegisteredMethods(@Nonnull ExpressionTyper typer) {
		this.typer = typer;
		customer = typer.context().customer();
	}

	/**
	 * Returns the class whose registered methods a receiver has: a bean's domain class, or a Java value's class.
	 *
	 * @param receiver the receiver's type
	 * @param customer the customer, or {@code null}
	 * @return the class, or {@code null} for a receiver that has no registered methods
	 */
	static @Nullable Class<?> receiverClass(@Nonnull GateType receiver, @Nullable Customer customer) {
		if ((receiver instanceof GateType.Beans beans) && (! beans.many())) {
			return beanClass(beans.document(), customer);
		}
		return (receiver instanceof GateType.Java java) ? java.type() : null;
	}

	/**
	 * Lists the public methods of a name that {@link AllowedMethods} allows on a class, one per parameter list: of an
	 * interface's methods inherited from two interfaces with the same parameters, the one with the more specific return
	 * type, which is what the call gives.
	 *
	 * <p>Complexity: O(m &times; k) in the class's public methods and those of the name. The caller checks first that
	 * the name is registered at all.
	 *
	 * @param receiverClass the receiver's class
	 * @param name the method's name
	 * @return the methods, empty when none is allowed
	 */
	static @Nonnull List<Method> allowed(@Nonnull Class<?> receiverClass, @Nonnull String name) {
		List<Method> result = new ArrayList<>();
		for (Method method : receiverClass.getMethods()) {
			if ((! method.isBridge()) && name.equals(method.getName()) && AllowedMethods.isAllowed(receiverClass, method)) {
				add(result, method);
			}
		}
		return result;
	}

	/**
	 * Lists the methods {@link AllowedMethods} allows on a class, for completion. The caller checks first that some
	 * name is registered.
	 *
	 * @param receiverClass the receiver's class
	 * @return {@code name(} for a method that takes arguments and {@code name()} for one that takes none, sorted
	 */
	static @Nonnull Set<String> members(@Nonnull Class<?> receiverClass) {
		Set<String> result = new TreeSet<>();
		for (Method method : receiverClass.getMethods()) {
			String name = method.getName();
			if ((! method.isBridge()) && AllowedMethods.isNameAllowed(name) && AllowedMethods.isAllowed(receiverClass, method)) {
				result.add((method.getParameterCount() == 0) ? name + "()" : name + '(');
			}
		}
		return result;
	}

	/**
	 * Types a call of a registered method.
	 *
	 * @param call the call
	 * @param target the receiver
	 * @param typed the arguments
	 * @param methods the allowed methods of the call's name on the receiver's class, at least one
	 * @return the type
	 */
	@Nonnull Typed call(@Nonnull Node.MethodCall call, @Nonnull Typed target, @Nonnull List<Typed> typed, @Nonnull List<Method> methods) {
		String name = call.name();
		Node targetNode = call.target();
		List<Node> arguments = call.arguments();
		int arity = arguments.size();
		List<Method> sameArity = sameArity(methods, arity);
		boolean one = (sameArity.size() == 1);
		int offset = call.offset();
		List<Typed> checked = new ArrayList<>(typed);
		if (one) {
			meetLiterals(sameArity.get(0), arguments, checked);
		}
		String spliced = splice(call, targetNode, target, arguments, checked);
		String described = GateTypes.describe(target.type());
		if (sameArity.isEmpty()) {
			return typer.refuse(call, offset, GateRules.ARGUMENT_TYPE, arity + " arguments", arities(methods) + " arguments",
								"`" + name + "` on " + described + " takes " + arities(methods) + " arguments, not " + arity +
									" (a method that takes a variable number of arguments is refused)",
								null, false, GateType.UNKNOWN, GateType.UNKNOWN, spliced);
		}
		List<Method> pool = pool(sameArity, arguments, checked);
		Method chosen = mostSpecific(pool);
		if (chosen != null) {
			return new Typed(result(chosen), spliced, false);
		}
		boolean none = pool.isEmpty();
		if (none && one) {
			return arguments(call, target, sameArity.get(0), checked);
		}
		String what = none ?
						"no overload of `" + name + "` on " + described + " takes " + describe(checked) :
						"EL could call more than one overload of `" + name + "` with " + describe(checked) +
							": convert the arguments so that one overload fits them exactly";
		return typer.refuse(call, offset, GateRules.ARGUMENT_TYPE, describe(checked), "the arguments of one overload of " + name,
							what, null, false, GateType.UNKNOWN, GateType.UNKNOWN, spliced);
	}

	/**
	 * Lists the overloads of an arity, leaving out those that take a variable number of arguments.
	 *
	 * @param methods the overloads
	 * @param arity the arity
	 * @return those of the arity
	 */
	private static @Nonnull List<Method> sameArity(@Nonnull List<Method> methods, int arity) {
		List<Method> result = new ArrayList<>();
		for (Method method : methods) {
			if ((! method.isVarArgs()) && (method.getParameterCount() == arity)) {
				result.add(method);
			}
		}
		return result;
	}

	/**
	 * Makes each decimal literal argument meet the scale of its decimal parameter.
	 *
	 * @param method the one overload of the call's arity
	 * @param arguments the arguments
	 * @param checked their types, each literal's replaced with its met type
	 */
	private void meetLiterals(@Nonnull Method method, @Nonnull List<Node> arguments, @Nonnull List<Typed> checked) {
		Class<?>[] parameters = method.getParameterTypes();
		for (int i = 0; i < parameters.length; i++) {
			int scale = GateTypes.decimalScale(parameters[i]);
			if ((scale > 0) && (arguments.get(i) instanceof Node.DecimalLiteral literal)) {
				checked.set(i, typer.meet(literal, scale));
			}
		}
	}

	/**
	 * Lists the overloads EL would choose among, as Expressly does: those the arguments fit exactly, or when there are
	 * none, those they fit with conversion.
	 *
	 * @param sameArity the overloads of the call's arity
	 * @param arguments the arguments
	 * @param checked their types
	 * @return the overloads
	 */
	private @Nonnull List<Method> pool(@Nonnull List<Method> sameArity, @Nonnull List<Node> arguments, @Nonnull List<Typed> checked) {
		List<Method> fitting = new ArrayList<>();
		List<Method> exact = new ArrayList<>();
		for (Method method : sameArity) {
			int fit = fit(method, arguments, checked);
			if (fit >= CONVERTED) {
				fitting.add(method);
			}
			if (fit == EXACT) {
				exact.add(method);
			}
		}
		return exact.isEmpty() ? fitting : exact;
	}

	/**
	 * Refuses the arguments of the one overload of a call's arity that do not fit it, each with a conversion where
	 * there is one.
	 *
	 * @param call the call
	 * @param target the receiver
	 * @param method the overload
	 * @param typed the arguments
	 * @return the method's result type when every refused argument has a fix, otherwise the unknown type
	 */
	private @Nonnull Typed arguments(@Nonnull Node.MethodCall call, @Nonnull Typed target, @Nonnull Method method, @Nonnull List<Typed> typed) {
		List<Node> arguments = call.arguments();
		Class<?>[] parameters = method.getParameterTypes();
		List<Typed> fixed = new ArrayList<>(typed);
		boolean allFixed = true;
		for (int i = 0; i < parameters.length; i++) {
			Node node = arguments.get(i);
			Typed argument = typed.get(i);
			if (fit(parameters[i], node, argument) == NONE) {
				Typed refused = refuseArgument(call, node, argument, parameters[i]);
				allFixed = allFixed && (refused.fix() != null);
				fixed.set(i, refused);
			}
		}
		String spliced = splice(call, call.target(), target, arguments, fixed);
		GateType type = (allFixed && (typer.mode() != GateContext.Mode.METADATA)) ? result(method) : GateType.UNKNOWN;
		return new Typed(type, spliced, false);
	}

	/**
	 * Refuses an argument that does not fit its parameter.
	 *
	 * @param call the call
	 * @param node the argument
	 * @param typed its type
	 * @param parameter the parameter's class
	 * @return the argument's type, with its fix
	 */
	private @Nonnull Typed refuseArgument(@Nonnull Node.MethodCall call, @Nonnull Node node, @Nonnull Typed typed, @Nonnull Class<?> parameter) {
		GateType type = typed.type();
		Kind kind = GateTypes.kind(type);
		String name = call.name();
		int scale = GateTypes.decimalScale(parameter);
		String expected = describe(parameter);
		String found = GateTypes.describe(type);
		String rule = GateRules.ARGUMENT_TYPE;
		String what = "`" + name + TAKES + expected + ", not " + found;
		if (kind == Kind.NULL) {
			what = "`" + name + TAKES + expected + ", which EL would pass as zero or false for a null value";
		}
		else if ((kind == Kind.UNTYPED) || (scale > 0)) {
			return refuseForDecimal(node, typed, name, scale, expected);
		}
		else if ((kind == Kind.DECIMAL) && EL_NUMBERS.contains(wrap(parameter))) {
			rule = GateRules.LOSSY_ARGUMENT;
			what += ": EL would convert the decimal through a binary double or by dropping its places";
		}
		else if ((kind == Kind.WHOLE) && WHOLE_NUMBERS.contains(wrap(parameter))) {
			String narrow = parameter.isPrimitive() ? parameter.getName() : parameter.getSimpleName();
			rule = GateRules.LOSSY_ARGUMENT;
			what = "`" + name + TAKES + (("aeiouAEIOU".indexOf(narrow.charAt(0)) >= 0) ? "an " : "a ") + narrow +
					", and EL wraps a literal beyond its range silently:" + ExpressionTyper.INT_VALUES;
		}
		return typer.refuse(node, node.offset(), rule, found, expected, what, null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
	}

	/**
	 * Refuses an untyped argument, or one that does not fit a Skyve decimal parameter, with the parameter's decimal
	 * made from it where there is one.
	 *
	 * @param node the argument
	 * @param typed its type
	 * @param name the method's name
	 * @param scale the parameter's scale, or 0 when it is no Skyve decimal
	 * @param expected the parameter, described
	 * @return the argument's type, with its fix
	 */
	private @Nonnull Typed refuseForDecimal(@Nonnull Node node, @Nonnull Typed typed, @Nonnull String name, int scale, @Nonnull String expected) {
		GateType type = typed.type();
		Kind kind = GateTypes.kind(type);
		String text = typer.text(node, typed);
		String found = GateTypes.describe(type);
		String rule = GateRules.ARGUMENT_TYPE;
		String what = "`" + name + TAKES + expected + ", not " + found;
		String fix;
		if (kind == Kind.UNTYPED) {
			rule = GateRules.UNTYPED_VALUE;
			fix = (scale > 0) ? ExpressionTyper.toDecimal(scale, kind, text) : null;
			what = typer.untyped(node, fix);
		}
		else {
			fix = (kind == Kind.UNKNOWN) ? null : ExpressionTyper.toDecimal(scale, kind, text);
			if ((kind == Kind.DECIMAL) && (GateTypes.decimalScale(type) > scale)) {
				rule = GateRules.NARROWING_SCALE;
				what = "`" + name + TAKES + expected + ": narrow the " + found + " explicitly";
			}
		}
		GateType fixedType = (fix == null) ? GateType.UNKNOWN : ExpressionTyper.decimalType(scale);
		return typer.refuse(node, node.offset(), rule, found, expected, what, fix, false, fixedType, GateType.UNKNOWN, null);
	}

	/**
	 * Tells how well a call's arguments fit an overload.
	 *
	 * @param method the overload
	 * @param arguments the arguments
	 * @param typed their types
	 * @return the worst fit of an argument: {@link #NONE}, {@link #CONVERTED} or {@link #EXACT}
	 */
	private int fit(@Nonnull Method method, @Nonnull List<Node> arguments, @Nonnull List<Typed> typed) {
		Class<?>[] parameters = method.getParameterTypes();
		int result = EXACT;
		for (int i = 0; i < parameters.length; i++) {
			result = Math.min(result, fit(parameters[i], arguments.get(i), typed.get(i)));
		}
		return result;
	}

	/**
	 * Tells how well an argument fits a parameter, as EL would pass it.
	 *
	 * @param parameter the parameter's class
	 * @param node the argument
	 * @param typed its type
	 * @return {@link #NONE}, {@link #CONVERTED} or {@link #EXACT}
	 */
	private int fit(@Nonnull Class<?> parameter, @Nonnull Node node, @Nonnull Typed typed) {
		GateType type = typed.type();
		Kind kind = GateTypes.kind(type);
		if (kind == Kind.UNKNOWN) {
			return CONVERTED;
		}
		if (kind == Kind.NULL) {
			return parameter.isPrimitive() ? NONE : EXACT;
		}
		Class<?> boxed = wrap(parameter);
		Class<?> argument = argumentClass(type);
		if (boxed.isAssignableFrom(argument) || (Enum.class.equals(argument) && boxed.isEnum())) {
			return EXACT;
		}
		if ((kind == Kind.WHOLE) && WHOLE_NUMBERS.contains(boxed) && (! GateTypes.wholeFits(boxed, node))) {
			// a literal EL would wrap
			return NONE;
		}
		return converted(boxed, argument, kind, node);
	}

	/**
	 * Tells whether EL converts an argument that is not of a parameter's class to it: a whole number, boolean,
	 * enumeration or untyped value to text, a whole number to a number, a binary fraction to another, and a string
	 * literal naming a constant to an enumeration.
	 *
	 * @param boxed the parameter's class, a primitive boxed
	 * @param argument the argument's class
	 * @param kind the argument's kind
	 * @param node the argument
	 * @return {@link #NONE} or {@link #CONVERTED}
	 */
	private static int converted(@Nonnull Class<?> boxed, @Nonnull Class<?> argument, @Nonnull Kind kind, @Nonnull Node node) {
		if (String.class.equals(boxed)) {
			return ((kind == Kind.WHOLE) || (kind == Kind.BOOL) || (kind == Kind.ENUM) || (kind == Kind.UNTYPED)) ? CONVERTED : NONE;
		}
		if (EL_NUMBERS.contains(boxed)) {
			boolean binary = Double.class.equals(argument) || Float.class.equals(argument);
			return (WHOLE_NUMBERS.contains(argument) || (binary && (Double.class.equals(boxed) || Float.class.equals(boxed)))) ? CONVERTED : NONE;
		}
		return (boxed.isEnum() && (node instanceof Node.StringLiteral literal) && names(boxed, literal.value())) ? CONVERTED : NONE;
	}

	/**
	 * Tells whether a string names a constant of an enumeration, as EL coerces it.
	 *
	 * @param enumeration the enumeration's class
	 * @param value the string
	 * @return {@code true} when a constant has the name
	 */
	private static boolean names(@Nonnull Class<?> enumeration, @Nonnull String value) {
		for (Object constant : enumeration.getEnumConstants()) {
			if (((Enum<?>) constant).name().equals(value)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns the overload whose every parameter's class is assignable to the corresponding parameter's class of each
	 * other overload.
	 *
	 * @param pool the overloads that fit
	 * @return the most specific, or {@code null} when there is none or more than one
	 */
	private static @Nullable Method mostSpecific(@Nonnull List<Method> pool) {
		Method result = null;
		for (Method method : pool) {
			boolean specific = true;
			for (Method other : pool) {
				if ((other != method) && (! moreSpecific(method, other))) {
					specific = false;
				}
			}
			if (specific) {
				if (result != null) {
					return null;
				}
				result = method;
			}
		}
		return result;
	}

	/**
	 * Tells whether each parameter of one overload is assignable to the corresponding parameter of another.
	 *
	 * @param method the overload
	 * @param other the other overload, of the same arity
	 * @return {@code true} when it is at least as specific
	 */
	private static boolean moreSpecific(@Nonnull Method method, @Nonnull Method other) {
		Class<?>[] parameters = method.getParameterTypes();
		Class<?>[] others = other.getParameterTypes();
		for (int i = 0; i < parameters.length; i++) {
			if (! wrap(others[i]).isAssignableFrom(wrap(parameters[i]))) {
				return false;
			}
		}
		return true;
	}

	/**
	 * Types a registered method's result from its generic return type.
	 *
	 * @param method the method
	 * @return a domain bean as its document, a collection of domain beans as a list of their document, otherwise
	 * 			{@link GateTypes#of(Class)}
	 */
	private @Nonnull GateType result(@Nonnull Method method) {
		Class<?> returned = method.getReturnType();
		if (void.class.equals(returned)) {
			return GateType.NULL;
		}
		Document document = document(returned);
		if (document != null) {
			return new GateType.Beans(document, false);
		}
		if (Collection.class.isAssignableFrom(returned) && (method.getGenericReturnType() instanceof ParameterizedType generic)) {
			Type[] elements = generic.getActualTypeArguments();
			Type element = (elements.length == 1) ? elements[0] : null;
			if (element instanceof WildcardType wildcard) {
				Type[] bounds = wildcard.getUpperBounds();
				element = (bounds.length == 1) ? bounds[0] : null;
			}
			Document elementDocument = (element instanceof Class<?> type) ? document(type) : null;
			if (elementDocument != null) {
				return new GateType.Beans(elementDocument, true);
			}
		}
		return GateTypes.of(returned);
	}

	/**
	 * Returns the document of a domain bean class, from its {@code MODULE_NAME} and {@code DOCUMENT_NAME} constants.
	 *
	 * @param type the class
	 * @return the document, or {@code null} for a class that is no domain bean
	 */
	private @Nullable Document document(@Nonnull Class<?> type) {
		Customer c = customer;
		if ((c == null) || (! Bean.class.isAssignableFrom(type))) {
			return null;
		}
		Object module = constant(type, "MODULE_NAME");
		Object document = constant(type, "DOCUMENT_NAME");
		if ((module instanceof String moduleName) && (document instanceof String documentName)) {
			return c.getModule(moduleName).getDocument(c, documentName);
		}
		return null;
	}

	/**
	 * Reads a public static constant of a class.
	 *
	 * @param type the class
	 * @param name the constant's name
	 * @return its value, or {@code null} when the class has no such public static field
	 */
	private static @Nullable Object constant(@Nonnull Class<?> type, @Nonnull String name) {
		try {
			Field field = type.getField(name);
			return Modifier.isStatic(field.getModifiers()) ? field.get(null) : null;
		}
		catch (@SuppressWarnings("unused") NoSuchFieldException | IllegalAccessException e) {
			return null;
		}
	}

	/**
	 * Returns a document's domain class for a customer, extension included.
	 *
	 * @param document the document
	 * @param customer the customer, or {@code null}
	 * @return the class, or {@code null} without a customer or for a document that is not a {@link DocumentImpl}
	 * @throws MetaDataException when the document's domain class cannot be loaded, as its metadata names a class
	 * 			that is not there
	 */
	private static @Nullable Class<?> beanClass(@Nonnull Document document, @Nullable Customer customer) {
		if ((customer == null) || (! (document instanceof DocumentImpl impl))) {
			return null;
		}
		try {
			return impl.getBeanClass(customer);
		}
		catch (ClassNotFoundException e) {
			throw new MetaDataException("The domain class of document " + impl.getOwningModuleName() + '.' + impl.getName() +
											" cannot be loaded for customer " + customer.getName(), e);
		}
	}

	/**
	 * Returns the Java class of an argument's type, as EL would see it.
	 *
	 * @param type the type, never unknown or null (the caller has fitted those)
	 * @return the class
	 */
	private @Nonnull Class<?> argumentClass(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			return switch (value.type()) {
				case date -> DateOnly.class;
				case time -> TimeOnly.class;
				case dateTime -> DateTime.class;
				case timestamp -> Timestamp.class;
				case integer -> Integer.class;
				case longInteger -> Long.class;
				case decimal2 -> Decimal2.class;
				case decimal5 -> Decimal5.class;
				case decimal10 -> Decimal10.class;
				case bool -> Boolean.class;
				case enumeration -> Enum.class;
				case geometry -> Geometry.class;
				// text of every kind; a relation is typed as beans, never as a value
				default -> String.class;
			};
		}
		if (type instanceof GateType.Java java) {
			return java.type();
		}
		if (type instanceof GateType.Beans beans) {
			if (beans.many()) {
				return List.class;
			}
			Class<?> bean = beanClass(beans.document(), customer);
			return (bean == null) ? Bean.class : bean;
		}
		if (type instanceof GateType.Fields fields) {
			return fields.many() ? List.class : Map.class;
		}
		// an untyped value: whatever EL finds, so an Object
		return Object.class;
	}

	/**
	 * Describes a parameter's class.
	 *
	 * @param parameter the class
	 * @return such as {@code a decimal2} or {@code a whole number}
	 */
	private static @Nonnull String describe(@Nonnull Class<?> parameter) {
		Class<?> boxed = wrap(parameter);
		if (Decimal.class.equals(boxed)) {
			return "a decimal";
		}
		return GateTypes.describe(GateTypes.of(boxed));
	}

	/**
	 * Describes the arguments' types.
	 *
	 * @param typed the arguments
	 * @return such as {@code (text, a whole number)}
	 */
	private static @Nonnull String describe(@Nonnull List<Typed> typed) {
		StringBuilder result = new StringBuilder("(");
		for (int i = 0; i < typed.size(); i++) {
			if (i > 0) {
				result.append(", ");
			}
			result.append(GateTypes.describe(typed.get(i).type()));
		}
		return result.append(')').toString();
	}

	/**
	 * Describes the numbers of arguments the overloads of a method take.
	 *
	 * @param methods the overloads
	 * @return such as {@code 1 or 2}
	 */
	private static @Nonnull String arities(@Nonnull List<Method> methods) {
		Set<Integer> counts = new TreeSet<>();
		for (Method method : methods) {
			if (! method.isVarArgs()) {
				counts.add(Integer.valueOf(method.getParameterCount()));
			}
		}
		if (counts.isEmpty()) {
			return "a variable number of";
		}
		StringBuilder result = new StringBuilder();
		for (Integer count : counts) {
			if (! result.isEmpty()) {
				result.append(" or ");
			}
			result.append(count);
		}
		return result.toString();
	}

	/**
	 * Returns a call's text with its receiver's and arguments' fixes.
	 *
	 * @param call the call
	 * @param targetNode the receiver
	 * @param target its type
	 * @param arguments the arguments
	 * @param typed their types
	 * @return the text, or {@code null} when nothing has a fix
	 */
	private @Nullable String splice(@Nonnull Node call,
										@Nonnull Node targetNode,
										@Nonnull Typed target,
										@Nonnull List<Node> arguments,
										@Nonnull List<Typed> typed) {
		int count = arguments.size();
		Object[] pairs = new Object[2 + (2 * count)];
		pairs[0] = targetNode;
		pairs[1] = target;
		for (int i = 0; i < count; i++) {
			pairs[2 + (2 * i)] = arguments.get(i);
			pairs[3 + (2 * i)] = typed.get(i);
		}
		return typer.splice(call, pairs);
	}

	/**
	 * Adds a method to a list, unless the list has one of the same parameter types; then the one with the more
	 * specific return type is kept.
	 *
	 * @param methods the list
	 * @param method the method
	 */
	private static void add(@Nonnull List<Method> methods, @Nonnull Method method) {
		Class<?>[] parameters = method.getParameterTypes();
		for (int i = 0, l = methods.size(); i < l; i++) {
			Method other = methods.get(i);
			if (Arrays.equals(parameters, other.getParameterTypes())) {
				if (other.getReturnType().isAssignableFrom(method.getReturnType())) {
					methods.set(i, method);
				}
				return;
			}
		}
		methods.add(method);
	}

	/**
	 * Returns the wrapper of a primitive class.
	 *
	 * @param type the class
	 * @return the wrapper, or the class when it is no primitive
	 */
	private static @Nonnull Class<?> wrap(@Nonnull Class<?> type) {
		return MethodType.methodType(type).wrap().returnType();
	}
}
