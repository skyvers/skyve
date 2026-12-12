package org.skyve.impl.report.freemarker;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;

import org.apache.commons.beanutils.DynaBean;
import org.skyve.domain.Bean;
import org.skyve.metadata.controller.AllowedMethods;

import freemarker.ext.beans.ClassMemberAccessPolicy;
import freemarker.ext.beans.MemberAccessPolicy;
import jakarta.annotation.Nonnull;

/**
 * The FreeMarker member access policy of the templates stored as data in <code>admin.ReportTemplate</code> rows, which
 * application users edit. It is a whitelist:
 * <ul>
 * <li>the property getters (<code>getX()</code>, <code>isX()</code>) of Skyve beans, which give every bean property;</li>
 * <li><code>get(String)</code> of a <code>DynaBean</code>, which gives the columns of SQL and class datasets (a key
 * holding <code>.</code>, <code>[</code> or <code>(</code> is refused by {@link StoredTemplateObjectWrapper});</li>
 * <li>the methods an application allows with {@link AllowedMethods#allow(Class, String)};</li>
 * <li><code>toString()</code>, so that a value prints as before.</li>
 * </ul>
 * Every other method, every constructor and every field is refused, <code>getClass()</code> included. Text, numbers
 * (Skyve decimals included), dates and times, booleans, lists and maps need no member: FreeMarker wraps them as its own
 * values, and reads them with built-ins.
 *
 * <p>FreeMarker asks the policy once per class and caches the answer, so a method allowed later is seen only once the
 * wrapper's class introspection cache is cleared (see {@link FreemarkerReportUtil}).
 */
final class StoredTemplateMemberAccessPolicy implements MemberAccessPolicy {
	/**
	 * Returns the policy for the members of one class.
	 *
	 * @param contextClass	The class FreeMarker introspects, that is the class of a wrapped object.
	 * @return	The class's policy.
	 */
	@Override
	public @Nonnull ClassMemberAccessPolicy forClass(@SuppressWarnings("null") @Nonnull Class<?> contextClass) {
		boolean bean = Bean.class.isAssignableFrom(contextClass);
		boolean dynaBean = DynaBean.class.isAssignableFrom(contextClass);
		return new ClassMemberAccessPolicy() {
			/**
			 * Allows a property getter of a bean, the generic get of a dyna bean, and a method the application allows.
			 */
			@Override
			public boolean isMethodExposed(@SuppressWarnings("null") @Nonnull Method method) {
				return (bean && isGetter(method)) ||
						(dynaBean && isGenericGet(method)) ||
						AllowedMethods.isAllowed(contextClass, method);
			}

			/**
			 * Refuses every constructor.
			 */
			@Override
			public boolean isConstructorExposed(@SuppressWarnings("null") @Nonnull Constructor<?> constructor) {
				return false;
			}

			/**
			 * Refuses every field.
			 */
			@Override
			public boolean isFieldExposed(@SuppressWarnings("null") @Nonnull Field field) {
				return false;
			}
		};
	}

	/**
	 * Exposes <code>toString()</code> on every object, so that enums and other values print as before.
	 *
	 * @return	{@code true}.
	 */
	@Override
	public boolean isToStringAlwaysExposed() {
		return true;
	}

	/**
	 * Determines whether a method is a property getter: public, not static, not declared by <code>Object</code>
	 * (so not <code>getClass()</code>), with no parameters, named <code>getX</code> with a result or <code>isX</code>
	 * with a boolean result.
	 */
	private static boolean isGetter(@Nonnull Method method) {
		if (Modifier.isStatic(method.getModifiers()) || (method.getParameterCount() != 0) || (method.getDeclaringClass() == Object.class)) {
			return false;
		}
		String name = method.getName();
		Class<?> type = method.getReturnType();
		if (name.startsWith("get")) {
			return (name.length() > 3) && (type != void.class);
		}
		return name.startsWith("is") && (name.length() > 2) && ((type == boolean.class) || (type == Boolean.class));
	}

	/**
	 * Determines whether a method is the generic <code>get(String)</code> through which FreeMarker reads a dyna bean's
	 * properties.
	 */
	private static boolean isGenericGet(@Nonnull Method method) {
		Class<?>[] parameterTypes = method.getParameterTypes();
		return "get".equals(method.getName()) &&
				(! Modifier.isStatic(method.getModifiers())) &&
				(parameterTypes.length == 1) &&
				(parameterTypes[0] == String.class);
	}
}
