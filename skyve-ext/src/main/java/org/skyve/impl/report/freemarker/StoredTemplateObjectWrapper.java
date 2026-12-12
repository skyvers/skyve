package org.skyve.impl.report.freemarker;

import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;

import org.apache.commons.beanutils.DynaBean;

import freemarker.template.DefaultObjectWrapper;
import freemarker.template.TemplateModel;
import freemarker.template.TemplateModelException;
import freemarker.template.Version;
import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The FreeMarker object wrapper of the templates stored as data in <code>admin.ReportTemplate</code> rows. It wraps as
 * {@link DefaultObjectWrapper} does, with {@link StoredTemplateMemberAccessPolicy}, except that a dyna bean (a dataset
 * row or a {@link org.skyve.domain.DynamicBean}) refuses a key holding <code>.</code>, <code>[</code> or
 * <code>(</code>, read with brackets or passed to <code>get</code>: its <code>get(String)</code> would follow such a key
 * as a binding, through getters the policy refuses (<code>row['text.bytes']</code> and
 * <code>row.get('text.bytes')</code> would read <code>String.getBytes()</code>). A key of one name,
 * <code>row.text</code>, <code>row['text']</code> or <code>row.get('text')</code>, is not affected.
 *
 * <p>Threading: thread safe once write protected, as {@link DefaultObjectWrapper} is.
 */
final class StoredTemplateObjectWrapper extends DefaultObjectWrapper {
	/**
	 * Creates the wrapper. Its class introspection cache is its own, so it can be cleared.
	 *
	 * @param incompatibleImprovements	The FreeMarker version whose behaviour to follow.
	 */
	StoredTemplateObjectWrapper(@Nonnull Version incompatibleImprovements) {
		super(incompatibleImprovements);
	}

	/**
	 * Calls a method, refusing a dyna bean's <code>get</code> with a compound key, whether the template reads
	 * <code>row['a.b']</code> or calls <code>row.get('a.b')</code>: FreeMarker calls every method, the generic get
	 * included, through here.
	 *
	 * @param object	The object to call the method on.
	 * @param method	The method, which the member access policy exposes.
	 * @param args	The arguments, or null when there are none.
	 * @return	The wrapped result.
	 * @throws InvocationTargetException	When the method throws.
	 * @throws IllegalAccessException	When the method cannot be called.
	 * @throws TemplateModelException	When the key is compound, or the result cannot be wrapped.
	 */
	@Override
	protected TemplateModel invokeMethod(@Nullable Object object, Method method, @Nullable Object[] args)
	throws InvocationTargetException, IllegalAccessException, TemplateModelException {
		if ((object instanceof DynaBean) && "get".equals(method.getName()) && (args != null) && (args.length > 0) &&
				(args[0] instanceof String key) && isCompoundKey(key)) {
			throw new TemplateModelException("A report template stored in admin.ReportTemplate may not read the key \"" + key +
												"\" of a row: a key holding '.', '[' or '(' is refused. Read one property at a time, as in row.a.b");
		}
		return super.invokeMethod(object, method, args);
	}

	/**
	 * Determines whether a key would be followed as a binding rather than read as one name.
	 *
	 * @param key	The key.
	 * @return	{@code true} when it holds <code>.</code>, <code>[</code> or <code>(</code>.
	 */
	static boolean isCompoundKey(@Nonnull String key) {
		return (key.indexOf('.') >= 0) || (key.indexOf('[') >= 0) || (key.indexOf('(') >= 0);
	}
}
