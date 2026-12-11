package org.skyve.impl.web.service.agent;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import jakarta.annotation.Nonnull;

/**
 * The JSON Schema builders the agent tools' schemas ({@link AgentTools}) and a task's contract ({@link AttributeSchemas})
 * share: the keywords and types, and objects, arrays, strings, enumerations, booleans and integers, each a new mutable
 * map in a readable order.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
final class JsonSchemas {
	/** The keyword that names a value's types. */
	static final String TYPE = "type";
	/** The keyword that says what a value means. */
	static final String DESCRIPTION = "description";
	/** The keyword of an object's properties. */
	static final String PROPERTIES = "properties";
	/** The keyword of the properties an object must have. */
	static final String REQUIRED = "required";
	/** The keyword of an array's items. */
	static final String ITEMS = "items";
	/** The keyword that bounds an array's length. */
	static final String MAX_ITEMS = "maxItems";
	/** The keyword that bounds a string's length from below. */
	static final String MIN_LENGTH = "minLength";
	/** The keyword that bounds a string's length from above. */
	static final String MAX_LENGTH = "maxLength";
	/** The keyword of a number's least value. */
	static final String MINIMUM = "minimum";
	/** The keyword of a number's greatest value. */
	static final String MAXIMUM = "maximum";
	/** The type {@value}. */
	static final String TYPE_OBJECT = "object";
	/** The type {@value}. */
	static final String TYPE_ARRAY = "array";
	/** The type {@value}. */
	static final String TYPE_STRING = "string";
	/** The type {@value}. */
	static final String TYPE_NUMBER = "number";
	/** The type {@value}. */
	static final String TYPE_INTEGER = "integer";
	/** The type {@value}. */
	static final String TYPE_BOOLEAN = "boolean";
	/** The type {@value}. */
	static final String TYPE_NULL = "null";

	/**
	 * Prevents construction: the class is static.
	 */
	private JsonSchemas() {
		// static
	}

	/**
	 * Returns the schema of an object with only the given properties.
	 *
	 * @param properties the properties' schemas by name, in order; never {@code null}
	 * @param required the properties that must be present; never {@code null}
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> object(@Nonnull Map<String, Object> properties, @Nonnull List<String> required) {
		Map<String, Object> result = map(TYPE, TYPE_OBJECT, PROPERTIES, properties);
		if (! required.isEmpty()) {
			result.put(REQUIRED, List.copyOf(required));
		}
		result.put("additionalProperties", Boolean.FALSE);
		return result;
	}

	/**
	 * Returns the schema of an object with only the given properties.
	 *
	 * @param properties the properties' schemas by name, in order; never {@code null}
	 * @param required the properties that must be present; never {@code null}
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> object(@Nonnull Map<String, Object> properties, @Nonnull String... required) {
		return object(properties, List.of(required));
	}

	/**
	 * Returns the schema of an array.
	 *
	 * @param items the schema of each item; never {@code null}
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> array(@Nonnull Map<String, Object> items) {
		return map(TYPE, TYPE_ARRAY, ITEMS, items);
	}

	/**
	 * Returns the schema of a string.
	 *
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> string() {
		return map(TYPE, TYPE_STRING);
	}

	/**
	 * Returns the schema of a string that holds what a description says.
	 *
	 * @param description what the string holds; never {@code null}
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> string(@Nonnull String description) {
		return map(TYPE, TYPE_STRING, DESCRIPTION, description);
	}

	/**
	 * Returns the schema of a string that is one of some values.
	 *
	 * @param values the values; never {@code null}
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> enumeration(@Nonnull List<String> values) {
		return map(TYPE, TYPE_STRING, "enum", values);
	}

	/**
	 * Returns the schema of a boolean.
	 *
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> bool() {
		return map(TYPE, TYPE_BOOLEAN);
	}

	/**
	 * Returns the schema of an integer.
	 *
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> integer() {
		return map(TYPE, TYPE_INTEGER);
	}

	/**
	 * Returns the schema of an integer in a range.
	 *
	 * @param min the least value allowed
	 * @param max the greatest value allowed
	 * @return a new schema; never {@code null}
	 */
	static @Nonnull Map<String, Object> integer(int min, int max) {
		return map(TYPE, TYPE_INTEGER, MINIMUM, Integer.valueOf(min), MAXIMUM, Integer.valueOf(max));
	}

	/**
	 * Returns a map of keys and values in the order given, so that a schema is written in a readable order.
	 *
	 * @param keysAndValues the keys (strings) each followed by its value; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	static @Nonnull Map<String, Object> map(@Nonnull Object... keysAndValues) {
		Map<String, Object> result = new LinkedHashMap<>(keysAndValues.length);
		for (int i = 0; i < keysAndValues.length; i += 2) {
			result.put((String) keysAndValues[i], keysAndValues[i + 1]);
		}
		return result;
	}
}
