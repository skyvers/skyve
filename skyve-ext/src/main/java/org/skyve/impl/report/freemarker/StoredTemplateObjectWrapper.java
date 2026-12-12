package org.skyve.impl.report.freemarker;

import java.lang.reflect.InvocationTargetException;
import java.util.Map;

import org.apache.commons.beanutils.DynaBean;

import freemarker.ext.beans.BeansWrapper;
import freemarker.ext.beans.GenericObjectModel;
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
 * <code>(</code>: its generic <code>get(String)</code> would follow such a key as a binding, through getters the policy
 * refuses (<code>row['text.bytes']</code> would read <code>String.getBytes()</code>). A key read one name at a time,
 * <code>row.text</code> or <code>row['text']</code>, is not affected.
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
	 * Wraps a dyna bean in a model that refuses compound keys, and anything else as {@link DefaultObjectWrapper} does.
	 *
	 * @param obj	An object that is not text, a number, a date, a boolean, a collection, a map or an iterator.
	 * @return	Its model.
	 * @throws TemplateModelException	When it cannot be wrapped.
	 */
	@Override
	protected TemplateModel handleUnknownType(@Nullable Object obj) throws TemplateModelException {
		if (obj instanceof DynaBean) {
			return new DynaBeanModel(obj, this);
		}
		return super.handleUnknownType(obj);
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

	/**
	 * The model of a dyna bean, which refuses a compound key before its generic get follows it.
	 */
	static final class DynaBeanModel extends GenericObjectModel {
		/**
		 * Creates the model.
		 *
		 * @param object	The dyna bean.
		 * @param wrapper	The stored template wrapper.
		 */
		DynaBeanModel(@Nonnull Object object, @Nonnull BeansWrapper wrapper) {
			super(object, wrapper);
		}

		/**
		 * Refuses a compound key, and otherwise reads it with the dyna bean's generic get.
		 *
		 * @param classInfo	FreeMarker's introspection of the class.
		 * @param clazz	The class.
		 * @param key	The key.
		 * @return	The value, or FreeMarker's unknown marker when the class has no generic get.
		 * @throws TemplateModelException	When the key is compound.
		 */
		@Override
		protected TemplateModel invokeGenericGet(Map classInfo, Class<?> clazz, String key)
		throws IllegalAccessException, InvocationTargetException, TemplateModelException {
			if (isCompoundKey(key)) {
				throw new TemplateModelException("A report template stored in admin.ReportTemplate may not read the key \"" + key +
													"\" of a row: a key holding '.', '[' or '(' is refused. Read one property at a time, as in row.a.b");
			}
			return super.invokeGenericGet(classInfo, clazz, key);
		}
	}
}
