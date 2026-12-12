package org.skyve.metadata.controller;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.Arrays;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;

import jakarta.annotation.Nonnull;

/**
 * Lists the methods, beyond bean property getters, that text written by users or agents may call: FreeMarker report
 * templates stored as data in <code>admin.ReportTemplate</code> rows, and EL expressions checked by Skyve's expression
 * gate (<code>{el:...}</code> in data, and agent task inputs).
 *
 * <p>Such text may read the properties of Skyve beans, and call nothing else, unless the application allows a method
 * here. A developer allows a method in code, from {@link Customisations#registerAllowedMethods()}, which Skyve calls
 * at startup:
 * <pre>
 * &#64;Override
 * public void registerAllowedMethods() {
 *     AllowedMethods.allow(CustomerAgreementExtension.class, "timesheetLineInRange");
 * }
 * </pre>
 * Allow only methods that read: such text can call an allowed method with any arguments it can make. Nothing stored
 * adds to this list. Report templates and expressions supplied by the project, in files, metadata or code, are not
 * restricted and need nothing here.
 *
 * <p>Threading: every method is thread safe.
 */
public final class AllowedMethods {
	/**
	 * A method that text written by users or agents may call.
	 *
	 * @param declaringClass	The class or interface that declares the method.
	 * @param methodName	The method's name; every public overload of that name on the class is allowed.
	 */
	private record Allowed(@Nonnull Class<?> declaringClass, @Nonnull String methodName) {
		// nothing more
	}

	private static final Set<Allowed> ALLOWED = ConcurrentHashMap.newKeySet();
	private static final AtomicInteger VERSION = new AtomicInteger();

	/**
	 * Disallows instantiation.
	 */
	private AllowedMethods() {
		// nothing to see here
	}

	/**
	 * Allows stored report templates and gated EL expressions to call a method, on the class that declares it and on
	 * every subclass or implementation of that class (so on persistence proxies too).
	 *
	 * <p>Allow only methods that read: such text can call an allowed method with any arguments it can make.
	 *
	 * <p>Side effects: adds to a list held for the life of the JVM, and changes {@link #version()}; stored report
	 * templates see it from the next template that is looked up.
	 *
	 * @param declaringClass	The class or interface that declares the method.
	 * @param methodName	The method's name; every public, non-static overload of that name on the class is allowed.
	 * @throws IllegalArgumentException	When the class has no public, non-static method of that name.
	 */
	public static void allow(@Nonnull Class<?> declaringClass, @Nonnull String methodName) {
		boolean declared = Arrays.stream(declaringClass.getMethods())
									.anyMatch(m -> methodName.equals(m.getName()) && (! Modifier.isStatic(m.getModifiers())));
		if (! declared) {
			throw new IllegalArgumentException(declaringClass.getName() + " has no public, non-static method " + methodName +
												" to allow");
		}
		if (ALLOWED.add(new Allowed(declaringClass, methodName))) {
			VERSION.incrementAndGet();
		}
	}

	/**
	 * Determines whether stored report templates and gated EL expressions may call a method on an object of a class.
	 *
	 * <p>Complexity: O(n) in the number of allowed methods, with one reflective lookup on each entry whose name
	 * matches; callers check once per method invocation.
	 *
	 * @param receiverClass	The class of the object the method is called on.
	 * @param method	The public method, as that class exposes it.
	 * @return	{@code true} when an allowed class is the receiver's class or one of its supertypes, and declares a
	 * 			public method of the same name and parameter types; static methods are never allowed.
	 */
	public static boolean isAllowed(@Nonnull Class<?> receiverClass, @Nonnull Method method) {
		if (Modifier.isStatic(method.getModifiers())) {
			return false;
		}
		String name = method.getName();
		Class<?>[] parameterTypes = method.getParameterTypes();
		for (Allowed allowed : ALLOWED) {
			Class<?> declaringClass = allowed.declaringClass();
			if (name.equals(allowed.methodName()) && declaringClass.isAssignableFrom(receiverClass) && declares(declaringClass, name, parameterTypes)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns the names of the allowed methods, whatever class declares them.
	 *
	 * @return	A sorted copy.
	 */
	public static @Nonnull Set<String> allowedMethodNames() {
		Set<String> result = new TreeSet<>();
		for (Allowed allowed : ALLOWED) {
			result.add(allowed.methodName());
		}
		return result;
	}

	/**
	 * Determines whether a method of a name is allowed on any class, without copying the names.
	 *
	 * <p>Complexity: O(n) in the number of allowed methods.
	 *
	 * @param methodName	The method's name.
	 * @return	{@code true} when some class has an allowed method of that name.
	 */
	public static boolean isNameAllowed(@Nonnull String methodName) {
		for (Allowed allowed : ALLOWED) {
			if (allowed.methodName().equals(methodName)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Determines whether any method is allowed.
	 *
	 * @return	{@code true} when the application has allowed at least one method.
	 */
	public static boolean hasAny() {
		return ! ALLOWED.isEmpty();
	}

	/**
	 * Returns a number that changes whenever a method is allowed, so that a cache of what a class exposes can tell
	 * that it is out of date.
	 *
	 * @return	The number of methods allowed so far.
	 */
	public static int version() {
		return VERSION.get();
	}

	/**
	 * Determines whether a class has a public method of a name and parameter types.
	 */
	private static boolean declares(@Nonnull Class<?> type, @Nonnull String name, @Nonnull Class<?>[] parameterTypes) {
		try {
			type.getMethod(name, parameterTypes);
			return true;
		}
		catch (@SuppressWarnings("unused") NoSuchMethodException e) {
			return false;
		}
	}
}
