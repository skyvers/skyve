package org.skyve.impl.bind;

import java.beans.PropertyDescriptor;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.apache.commons.beanutils.PropertyUtils;
import org.locationtech.jts.geom.Geometry;
import org.locationtech.jts.geom.GeometryFactory;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.InverseMany;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Enumeration.EnumeratedValue;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELContext;
import jakarta.el.ELResolver;
import jakarta.el.MethodNotFoundException;
import jakarta.el.PropertyNotFoundException;

/**
 * Used to Resolve to classes/Documents/singletonList(Document) when walking an EL AST.
 * This class provides extra type safety across Collections/InverseManys when evaluating/traversing 
 * Skyve domain objects.
 * If ELExpressionEvaluator.validate() is called with Object.class, no type safety is checked.
 * If ELExpressionEvaluator.validate() is called with a Skyve Document or other classes, static type checking is done.
 * NB Static type checking may come undone where expressions assume polymorphic instances exist.
 * @author mike
 */
class ValidationELResolver extends ELResolver {
	private static final Class<?> UNMODIFIABLE_LIST_CLASS = Collections.unmodifiableList(new ArrayList<>()).getClass();
	private static final Class<?> UNMODIFIABLE_MAP_CLASS = Collections.unmodifiableMap(new HashMap<>()).getClass();
	
	private static final String CANNOT_GET_BEAN_CLASS_FOR_DOCUMENT = "Cannot get bean class for document ";
	private static final String METHOD_PREFIX = "Method ";
	private static final String ON_INFIX = " on ";
	private static final String DOES_NOT_EXIST = " does not exist";
	
	private Customer customer;
	
	private static final Map<Class<?>, Object> TERMINATING_MOCKS = new HashMap<>();
	static {
		TERMINATING_MOCKS.put(Boolean.TYPE, Boolean.TRUE);
		TERMINATING_MOCKS.put(Boolean.class, Boolean.TRUE);
		TERMINATING_MOCKS.put(Byte.TYPE, Byte.valueOf((byte) 1));
		TERMINATING_MOCKS.put(Byte.class, Byte.valueOf((byte) 1));
		TERMINATING_MOCKS.put(Short.TYPE, Short.valueOf((short) 1));
		TERMINATING_MOCKS.put(Short.class, Short.valueOf((short) 1));
		TERMINATING_MOCKS.put(Character.TYPE, Character.valueOf('\0'));
		TERMINATING_MOCKS.put(Character.class, Character.valueOf('\0'));
		TERMINATING_MOCKS.put(Integer.TYPE, Integer.valueOf(1));
		TERMINATING_MOCKS.put(Integer.class, Integer.valueOf(1));
		TERMINATING_MOCKS.put(Long.TYPE,  Long.valueOf(1L));
		TERMINATING_MOCKS.put(Long.class,  Long.valueOf(1L));
		TERMINATING_MOCKS.put(Float.TYPE, Float.valueOf(1.0F));
		TERMINATING_MOCKS.put(Float.class, Float.valueOf(1.0F));
		TERMINATING_MOCKS.put(Double.TYPE, Double.valueOf(1.0F));
		TERMINATING_MOCKS.put(Double.class, Double.valueOf(1.0F));

		TERMINATING_MOCKS.put(BigInteger.class, BigInteger.valueOf(1L));
		TERMINATING_MOCKS.put(BigDecimal.class, BigDecimal.valueOf(1.0));
		TERMINATING_MOCKS.put(Decimal2.class, new Decimal2(1.0));
		TERMINATING_MOCKS.put(Decimal5.class, new Decimal5(1.0));
		TERMINATING_MOCKS.put(Decimal10.class, new Decimal10(1.0));
		
		TERMINATING_MOCKS.put(String.class, "");
	}
	
	ValidationELResolver(@Nullable Customer customer) {
		this.customer = customer;
	}
	
	@Override
	public @Nullable Class<?> getType(@SuppressWarnings("null") @Nonnull ELContext context,
										@Nullable Object base,
										@SuppressWarnings("null") @Nonnull Object property) {
		Class<?> type = getType(base, property);
		if (type != null) {
			context.setPropertyResolved(true);
		}
		return type;
	}

	@Override
	public @Nullable Object getValue(@SuppressWarnings("null") @Nonnull ELContext context,
									@Nullable Object base,
									@SuppressWarnings("null") @Nonnull Object property) {
		Object value = getClassOrDocument(base, property);
		if (value != null) {
			context.setPropertyResolved(base, property);
		}
		return value;
	}
	
	@Override
	public void setValue(@SuppressWarnings("null") @Nonnull ELContext context,
						@Nullable Object base,
						@SuppressWarnings("null") @Nonnull Object property,
						@Nullable Object val) {
		Class<?> type = getType(base, property);
		if (type != null) {
			if (val == null) {
				if (type.isPrimitive()) {
					throw new PropertyNotFoundException("Cannot set a value of null on primitive type " + type + " for property " + property + " on object " + base);
				}
				context.setPropertyResolved(base, property);
			}
			else {
				if (Object.class.equals(type)) { // we are not in type-safe mode
					context.setPropertyResolved(base, property);
				}
				else if (type.isAssignableFrom(val.getClass())) {
					context.setPropertyResolved(base, property);
				}
				else {
					throw new PropertyNotFoundException("Property " + property + " cannot be set to value " + val);
				}
			}
		}
	}

	/**
	 * This method returns 
	 * <ul>
	 * 	<li>an enum code if given enumeration metadata and a declared value name.</li>
	 * 	<li>a document if given a document as a base and the property is an association or inverseOne.</li>
	 * 	<li>a singleton list of document if given a document as a base and the property is a collection or inverseMany.</li>
	 * 	<li>Object.class if base is Object.class (in non type-safe mode)</li>
	 * 	<li>The array component type if base is an array (property is checked for integer)</li>
	 * 	<li>Object.class if base is a List (property is check for integer)</li>
	 * 	<li>Object.class if base is a Map</li>
	 * 	<li>Otherwise the Bean Introspector's idea on what the property type is</li>
	 * </ul>
	 * @param base
	 * @param property
	 * @return an enum code, document, list, or class
	 */
	@SuppressWarnings({"java:S6541", "java:S3776"}) // Not a brain method
	private @Nullable Object getClassOrDocument(@Nullable Object base, @Nonnull Object property) {
		Object object = base;
		final String propertyName = property.toString();
		if (object instanceof Enumeration enumeration) {
			for (EnumeratedValue value : enumeration.getValues()) {
				if (value.toJavaIdentifier().equals(propertyName)) {
					return value.getCode();
				}
			}
			throw new PropertyNotFoundException("Enumeration value " + propertyName + " does not exist on " + enumeration.toJavaIdentifier());
		}

		// Possible Collection or InverseMany
		// If so, return the single element in the list which is the related document
		if (object instanceof List<?> list) {
			if (list.size() == 1) {
				Object e = list.get(0);
				if (e instanceof DocumentImpl) {
					checkInteger(property);
					return e;
				}
			}
		}
		else if (object instanceof DocumentImpl document) {
			Document currentDocument = document;
			while (currentDocument != null) {
				// Conditions are boolean type
				if (currentDocument.getCondition(propertyName) != null) {
					return Boolean.TRUE;
				}

				Attribute attribute = currentDocument.getAttribute(propertyName);
				if (attribute != null) {
					if (attribute instanceof Relation relation) {
						String relationDocumentName = relation.getDocumentName();
						Module module = customer.getModule(currentDocument.getOwningModuleName());
						DocumentImpl relationDocument = (DocumentImpl) module.getDocument(customer, relationDocumentName);
						// Collection and InverseMany are a singleton List<Document>
						if ((attribute instanceof Collection) || (attribute instanceof InverseMany)) {
							return Collections.singletonList(relationDocument);
						}
						// Associations and InverseOne return the related Document
						return relationDocument;
					}
					// Generated enum classes may not exist yet during domain generation.
					if (attribute instanceof Enumeration) {
						try {
							return mock(attribute.getImplementingType());
						}
						catch (MetaDataException e) {
							if (! Enumeration.isEnumClassLoadingFailure(e)) {
								throw e;
							}
							return mock(String.class);
						}
					}
					return mock(attribute.getImplementingType());
				}
				
				// Get super-document if applicable
				Extends currentExtends = currentDocument.getExtends();
				if (currentExtends == null) {
					currentDocument = null;
				}
				else {
					Module module = customer.getModule(currentDocument.getOwningModuleName());
					currentDocument = module.getDocument(customer, currentExtends.getDocumentName());
				}
			}			

			// If we are here, then the property name is not a condition or attribute.
			// Set the object to the domain class and try below.
			try {
				object = document.getBeanClass(customer);
			}
			catch (ClassNotFoundException e) {
				throw new IllegalStateException(CANNOT_GET_BEAN_CLASS_FOR_DOCUMENT + document.getOwningModuleName() + "." + document.getName(), e);
			}
		}
		
		if (object instanceof Class<?> type) {
			if (Object.class.equals(type)) { // we are not in type-safe mode
				return Object.class;
			}
			else if (type.isArray()) {
				checkInteger(property);
				return mock(type.getComponentType());
			}
			else if (List.class.isAssignableFrom(type)) {
				checkInteger(property);
				return Object.class;
			}
			else if (Map.class.isAssignableFrom(type)) {
				return Object.class;
			}
			else { // try a bean property
				for (PropertyDescriptor descriptor : PropertyUtils.getPropertyDescriptors(type)) {
					if (descriptor.getName().equals(propertyName)) {
						return mock(descriptor.getPropertyType());
					}
				}
				throw new PropertyNotFoundException("Property " + propertyName + ON_INFIX + type + DOES_NOT_EXIST);
			}
		}
		
		return null; // we don't handle it
	}

	private @Nullable Class<?> getType(@Nullable Object base, @Nonnull Object property) {
		Class<?> result = null;
		
		Object value = getClassOrDocument(base, property);
		if (value instanceof Class<?> type) {
			result = type;
		}
		else if (value instanceof Enum<?> constant) {
			result = constant.getDeclaringClass();
		}
		else if (value instanceof List<?>) {
			result = List.class;
		}
		else if (value instanceof DocumentImpl document) {
			try {
				result = document.getBeanClass(customer);
			}
			catch (ClassNotFoundException e) {
				throw new IllegalStateException(CANNOT_GET_BEAN_CLASS_FOR_DOCUMENT + document.getOwningModuleName() + "." + document.getName(), e);
			}
		}
		
		return result;
	}
	
	@Override
	@SuppressWarnings("java:S3776") // Cognitive Complexity not too high
	public @Nullable Object invoke(@SuppressWarnings("null") @Nonnull ELContext context,
									@Nullable Object base,
									@SuppressWarnings("null") @Nonnull Object method,
									@Nullable Class<?>[] paramTypes,
									@Nullable Object[] params) {
		Class<?> type = null;
		if (Object.class.equals(base)) { // we are not in type-safe mode
			context.setPropertyResolved(base, method);
			return Object.class;
		}
		else if (base instanceof List<?>) {
			type = List.class;
		}
		else if (base instanceof DocumentImpl document) {
			try {
				type = document.getBeanClass(customer);
			}
			catch (ClassNotFoundException e) {
				throw new MethodNotFoundException(METHOD_PREFIX + method + ON_INFIX + base + " cannot be invoked", e);
			}
		}
		else if (base instanceof Class<?> clazz) {
			type = clazz;
		}
		else {
			return null; // we don't handle this
		}
		
		try {
			if (paramTypes != null) {
				Method m = type.getMethod((String) method, paramTypes);
				if (Modifier.isPublic(m.getModifiers())) {
					context.setPropertyResolved(base, method);
					return mock(m.getReturnType());
	            }
				throw new MethodNotFoundException(METHOD_PREFIX + method + ON_INFIX + base + " is not public");
			}
			
			int paramCount = (params == null) ? 0 : params.length;
			for (Method m : type.getMethods()) {
				if (m.getName().equals(method) && 
						(m.isVarArgs() || (m.getParameterTypes().length == paramCount))) {
					context.setPropertyResolved(base, method);
					return mock(m.getReturnType());
				}
			}
			throw new MethodNotFoundException(METHOD_PREFIX + method + ON_INFIX + base + DOES_NOT_EXIST);
		}
		catch (NoSuchMethodException e) {
			throw new MethodNotFoundException(METHOD_PREFIX + method + ON_INFIX + base + DOES_NOT_EXIST, e);
		}
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public boolean isReadOnly(@SuppressWarnings("null") @Nonnull ELContext context,
								@Nullable Object base,
								@SuppressWarnings("null") @Nonnull Object property) {
		if (Object.class.equals(base)) { // we are not in type-safe mode
			context.setPropertyResolved(true);
			return false;
		}
		else if (base instanceof List<?>) {
			checkInteger(property);
			context.setPropertyResolved(true);
			return UNMODIFIABLE_LIST_CLASS.equals(base.getClass());
		}
		
		Object object = base;
		String propertyName = (String) property;
		if (object instanceof DocumentImpl document) {
			Document currentDocument = document;
			while (currentDocument != null) {
				// Conditions are read-only
				if (currentDocument.getCondition(propertyName) != null) {
					context.setPropertyResolved(true);
					return true;
				}

				Attribute attribute = currentDocument.getAttribute(propertyName);
				if (attribute != null) {
					// Attributes are writable except Collection and InverseMany are read-only
					context.setPropertyResolved(true);
					return (attribute instanceof Collection) || (attribute instanceof InverseMany);
				}
				
				// Get super-document if applicable
				Extends currentExtends = currentDocument.getExtends();
				if (currentExtends == null) {
					currentDocument = null;
				}
				else {
					Module module = customer.getModule(currentDocument.getOwningModuleName());
					currentDocument = module.getDocument(customer, currentExtends.getDocumentName());
				}
			}			

			// If we are here, then the property name is not a condition or attribute.
			// Set the object to the domain class and try below.
			try {
				object = document.getBeanClass(customer);
			}
			catch (ClassNotFoundException e) {
				throw new IllegalStateException(CANNOT_GET_BEAN_CLASS_FOR_DOCUMENT + document.getOwningModuleName() + "." + document.getName(), e);
			}
		}
		
		if (object instanceof Class<?> type) {
			context.setPropertyResolved(true);
			if (type.isArray()) {
				checkInteger(property);
				return false;
			}
			else if (List.class.isAssignableFrom(type)) {
				checkInteger(property);
				return UNMODIFIABLE_LIST_CLASS.equals(type);
			}
			else if (Map.class.isAssignableFrom(type)) {
				return UNMODIFIABLE_MAP_CLASS.equals(type);
			}
			else { // try a bean property
				for (PropertyDescriptor descriptor : PropertyUtils.getPropertyDescriptors(type)) {
					if (descriptor.getName().equals(propertyName)) {
						return (descriptor.getWriteMethod() == null);
					}
				}
				throw new PropertyNotFoundException("Bean property " + propertyName + " not found in " + type);
			}
		}

		return false;
	}

	@Override
	public @Nullable Class<?> getCommonPropertyType(@SuppressWarnings("null") @Nonnull ELContext context, @Nullable Object base) {
		if (base instanceof DocumentImpl) {
			return Object.class;
		}
		else if (base instanceof List<?>) {
			return Integer.class;
		}
		else if (base instanceof Class<?> type) {
			if (type.isArray()) {
				return Integer.class;
			}
			else if (List.class.isAssignableFrom(type)) {
				return Integer.class;
			}
			return Object.class;
		}

		return null;
	}

	/**
	 * Returns the placeholder that stands for a value of a type while an expression is validated: a new value for a
	 * date, time or geometry type, the first constant of an enum, a fixed value of a primitive, number or string type,
	 * and otherwise the type itself.
	 *
	 * @param type	the type
	 * @return	the placeholder
	 */
	static @Nonnull Object mock(@Nonnull Class<?> type) {
		// Validation expressions can invoke methods on these values, so never share mutable mocks.
		if (Date.class.equals(type)) {
			return new Date();
		}
		if (DateOnly.class.equals(type)) {
			return new DateOnly();
		}
		if (TimeOnly.class.equals(type)) {
			return new TimeOnly();
		}
		if (DateTime.class.equals(type)) {
			return new DateTime();
		}
		if (Timestamp.class.equals(type)) {
			return new Timestamp();
		}
		if (Geometry.class.equals(type)) {
			return new GeometryFactory().createPoint();
		}
		// Enum constants are immutable singletons; EL cannot coerce a Class to an enum in comparisons.
		if (type.isEnum()) {
			Object[] constants = type.getEnumConstants();
			return (constants.length > 0) ? constants[0] : type;
		}
		Object mock = TERMINATING_MOCKS.get(type);
		return (mock == null) ? type : mock;
	}

	@SuppressWarnings("java:S2201") // we are using this to validate input
	private static void checkInteger(@Nonnull Object p) {
		if (! (p instanceof Number)) {
			if (p instanceof String string) {
				Integer.parseInt(string); // throws NumberFormatException
			}
			else if (! (p instanceof Character)) {
				throw new PropertyNotFoundException(p + " is not coercible to an integer");
			}
		}
	}
}
