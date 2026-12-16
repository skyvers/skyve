package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * A structural check of the JSON Schema (2020-12) subset that the agent service's tools are described in, and of
 * answers against it: {@code type} (object, array, string, integer, number, boolean or null, or a list of them for a
 * value of any of those types), {@code properties},
 * {@code required}, {@code additionalProperties}, {@code items}, {@code enum}, {@code minimum}, {@code maximum},
 * {@code minLength}, {@code maxLength}, {@code minItems}, {@code maxItems}, {@code title} and {@code description}
 * (text), {@code default} (a value the schema allows), and the extension {@code x-skyve}: an object of an input's Skyve
 * shape, whose members are checked ({@link #X_SKYVE_MEMBERS}). An empty schema allows anything. Any other keyword fails
 * the check, so that a schema cannot use more than this checks.
 */
public final class AgentSchemas {
	/** The keywords a tool's schema may use. */
	private static final Set<String> KEYWORDS = Set.of("type", "properties", "required", "additionalProperties", "items",
														"enum", "minimum", "maximum", "minLength", "maxLength",
														"minItems", "maxItems", "title", "description", "default",
														"x-skyve");
	/** The members an {@code x-skyve} object may have, each text but {@code values}, a list of codes and descriptions. */
	static final Set<String> X_SKYVE_MEMBERS = Set.of("type", "domain", "values", "document", "displayBinding", "group", "attribute");
	/** The types a tool's schema may name. */
	private static final Set<String> TYPES = Set.of("object", "array", "string", "integer", "number", "boolean", "null");

	private AgentSchemas() {
	}

	/**
	 * Asserts that a schema is well formed: only the keywords above, each with a value of the right kind, every
	 * property a schema, and every required property one of the properties.
	 */
	static void assertWellFormed(Map<?, ?> schema, String path) {
		for (Object keyword : schema.keySet()) {
			assertTrue(KEYWORDS.contains(keyword), path + ": unknown keyword " + keyword);
		}
		List<String> types = types(schema, path);
		for (String type : types) {
			assertTrue(TYPES.contains(type), path + ": unknown type " + type);
		}
		Object properties = schema.get("properties");
		if (properties != null) {
			// an object, or a nullable object as a surfaced task's output may be
			assertTrue(List.of("object").equals(types) || List.of("object", "null").equals(types), path + ": properties of a non-object " + types);
			Map<?, ?> declared = assertInstanceOf(Map.class, properties, path);
			for (Map.Entry<?, ?> property : declared.entrySet()) {
				String name = assertInstanceOf(String.class, property.getKey(), path);
				assertWellFormed(assertInstanceOf(Map.class, property.getValue(), path + '.' + name + " is not a schema"), path + '.' + name);
			}
		}
		Object required = schema.get("required");
		if (required != null) {
			Map<?, ?> declared = assertInstanceOf(Map.class, properties, path + ": required with no properties");
			List<?> names = assertInstanceOf(List.class, required, path);
			for (Object name : names) {
				assertTrue(declared.containsKey(name), path + ": required " + name + " is not a property");
			}
		}
		Object additional = schema.get("additionalProperties");
		if (additional != null) {
			assertInstanceOf(Boolean.class, additional, path);
		}
		Object items = schema.get("items");
		if (items != null) {
			assertTrue(types.contains("array"), path + ": items of a non-array");
			assertWellFormed(assertInstanceOf(Map.class, items, path + "[] is not a schema"), path + "[]");
		}
		Object values = schema.get("enum");
		if (values != null) {
			assertFalse(assertInstanceOf(List.class, values, path).isEmpty(), path + ": an empty enum");
		}
		for (String text : List.of("title", "description")) {
			Object value = schema.get(text);
			if (value != null) {
				assertInstanceOf(String.class, value, path + '.' + text);
			}
		}
		Object skyve = schema.get("x-skyve");
		if (skyve != null) {
			assertSkyve(assertInstanceOf(Map.class, skyve, path + ".x-skyve"), path + ".x-skyve");
		}
		if (schema.containsKey("default")) {
			Map<Object, Object> withoutDefault = new LinkedHashMap<>(schema);
			withoutDefault.remove("default");
			assertValid(schema.get("default"), withoutDefault, path + ".default");
		}
		for (String bound : List.of("minimum", "maximum", "minLength", "maxLength", "minItems", "maxItems")) {
			Object value = schema.get(bound);
			if (value != null) {
				assertInstanceOf(Integer.class, value, path + '.' + bound);
			}
		}
	}

	/**
	 * Asserts that an {@code x-skyve} object has only its members: {@code type} (an attribute type), and the text
	 * members, and {@code values}, a list of objects of a {@code code} and a {@code description}.
	 */
	private static void assertSkyve(Map<?, ?> skyve, String path) {
		assertInstanceOf(String.class, skyve.get("type"), path + ".type");
		for (Map.Entry<?, ?> member : skyve.entrySet()) {
			Object name = member.getKey();
			assertTrue(X_SKYVE_MEMBERS.contains(name), path + ": unknown member " + name);
			Object value = member.getValue();
			if ("values".equals(name)) {
				for (Object item : assertInstanceOf(List.class, value, path + ".values")) {
					Map<?, ?> entry = assertInstanceOf(Map.class, item, path + ".values[]");
					assertEquals(Set.of("code", "description"), entry.keySet(), path + ".values[]");
					assertInstanceOf(String.class, entry.get("code"), path + ".values[].code");
				}
			}
			else {
				assertInstanceOf(String.class, value, path + '.' + name);
			}
		}
	}

	/**
	 * Asserts that a value, as a tool answers it in Java (maps, lists, strings, numbers, booleans and {@code null}),
	 * matches a schema.
	 */
	public static void assertValid(Object value, Map<?, ?> schema, String path) {
		List<String> types = types(schema, path);
		if (types.isEmpty()) {
			return;
		}
		String type = (types.size() == 1) ? types.get(0) : typeOf(value, types, path);
		switch (type) {
			case "object" -> assertValidObject(assertInstanceOf(Map.class, value, path), schema, path);
			case "array" -> {
				List<?> list = assertInstanceOf(List.class, value, path);
				Object minItems = schema.get("minItems");
				if (minItems != null) {
					assertTrue(list.size() >= ((Integer) minItems).intValue(), path + ": too few items");
				}
				Object maxItems = schema.get("maxItems");
				if (maxItems != null) {
					assertTrue(list.size() <= ((Integer) maxItems).intValue(), path + ": too many items");
				}
				Map<?, ?> items = (Map<?, ?>) schema.get("items");
				for (int i = 0; i < list.size(); i++) {
					assertValid(list.get(i), items, path + '[' + i + ']');
				}
			}
			case "string" -> {
				String string = assertInstanceOf(String.class, value, path);
				Object values = schema.get("enum");
				if (values != null) {
					assertTrue(((List<?>) values).contains(string), path + ": " + string + " is not one of " + values);
				}
			}
			case "integer" -> assertTrue((value instanceof Integer) || (value instanceof Long), path + ": not an integer: " + value);
			case "number" -> assertInstanceOf(Number.class, value, path);
			case "boolean" -> assertInstanceOf(Boolean.class, value, path);
			case "null" -> assertNull(value, path);
			default -> fail(path + ": unknown type " + type);
		}
	}

	/**
	 * Returns the types a schema names: none, one, or a list of them.
	 */
	private static List<String> types(Map<?, ?> schema, String path) {
		Object type = schema.get("type");
		if (type == null) {
			return List.of();
		}
		if (type instanceof String one) {
			return List.of(one);
		}
		List<?> list = assertInstanceOf(List.class, type, path + ".type");
		assertFalse(list.isEmpty(), path + ": an empty list of types");
		List<String> result = new ArrayList<>(list.size());
		for (Object item : list) {
			result.add(assertInstanceOf(String.class, item, path + ".type"));
		}
		return result;
	}

	/**
	 * Returns which of a union's types a value has, failing if it has none of them.
	 */
	private static String typeOf(Object value, List<String> types, String path) {
		String result;
		if (value == null) {
			result = "null";
		}
		else if (value instanceof Map) {
			result = "object";
		}
		else if (value instanceof List) {
			result = "array";
		}
		else if (value instanceof String) {
			result = "string";
		}
		else if (value instanceof Boolean) {
			result = "boolean";
		}
		else if (((value instanceof Integer) || (value instanceof Long)) && types.contains("integer")) {
			result = "integer";
		}
		else if (value instanceof Number) {
			result = "number";
		}
		else {
			result = value.getClass().getName();
		}
		assertTrue(types.contains(result), path + ": a " + result + " is none of " + types);
		return result;
	}

	/**
	 * Asserts that an object has its required properties, no others if none are allowed, and each property matches
	 * its schema.
	 */
	private static void assertValidObject(Map<?, ?> object, Map<?, ?> schema, String path) {
		Map<?, ?> properties = (Map<?, ?>) schema.get("properties");
		Object required = schema.get("required");
		if (required != null) {
			for (Object name : (List<?>) required) {
				assertTrue(object.containsKey(name), path + ": no " + name);
			}
		}
		for (Map.Entry<?, ?> property : object.entrySet()) {
			Object name = property.getKey();
			Object propertySchema = (properties == null) ? null : properties.get(name);
			if (propertySchema == null) {
				assertNotEquals(Boolean.FALSE, schema.get("additionalProperties"), path + ": no property " + name + " in the schema");
			}
			else {
				assertValid(property.getValue(), (Map<?, ?>) propertySchema, path + '.' + name);
			}
		}
	}
}
