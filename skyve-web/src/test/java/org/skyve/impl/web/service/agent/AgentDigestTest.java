package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;

import java.math.BigDecimal;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

/**
 * The digest that binds a person's confirmation to the call it was asked for: the same for the same names and values
 * in any order of names, and for numbers equal in value; different for another value, another order of a list's items,
 * or a string that only looks like another value.
 */
class AgentDigestTest {
	/** The call whose digest the others are compared with. */
	private final Map<String, Object> call = new LinkedHashMap<>();

	/**
	 * Names in another order, nested maps included, and numbers equal in value give the same digest; another value, a
	 * list's items in another order, and a string in place of a number or a boolean give another.
	 */
	@Test
	void theDigestIgnoresTheOrderOfNamesAndTheScaleOfNumbersOnly() {
		call.put("c", "conversation");
		call.put("values", List.of(Map.of("binding", "amount", "value", Integer.valueOf(1)), Map.of("binding", "flag", "value", Boolean.TRUE)));
		call.put("limit", Integer.valueOf(10));
		call.put("filter", null);

		Map<String, Object> reordered = new LinkedHashMap<>();
		reordered.put("filter", null);
		reordered.put("limit", new BigDecimal("10.00"));
		Map<String, Object> amount = new LinkedHashMap<>();
		amount.put("value", Double.valueOf(1.0));
		amount.put("binding", "amount");
		reordered.put("values", List.of(amount, Map.of("value", Boolean.TRUE, "binding", "flag")));
		reordered.put("c", "conversation");

		Map<String, Object> otherValue = new LinkedHashMap<>(call);
		otherValue.put("limit", Integer.valueOf(11));
		Map<String, Object> otherOrder = new LinkedHashMap<>(call);
		otherOrder.put("values", List.of(Map.of("binding", "flag", "value", Boolean.TRUE), Map.of("binding", "amount", "value", Integer.valueOf(1))));
		Map<String, Object> stringNumber = new LinkedHashMap<>(call);
		stringNumber.put("limit", "10");
		Map<String, Object> stringBoolean = new LinkedHashMap<>(call);
		stringBoolean.put("values", Arrays.asList("true"));
		Map<String, Object> realBoolean = new LinkedHashMap<>(call);
		realBoolean.put("values", Arrays.asList(Boolean.TRUE));

		String digest = DefaultAgentService.digest(call);
		assertAll(() -> assertEquals(digest, DefaultAgentService.digest(reordered)),
					() -> assertNotEquals(digest, DefaultAgentService.digest(otherValue)),
					() -> assertNotEquals(digest, DefaultAgentService.digest(otherOrder)),
					() -> assertNotEquals(digest, DefaultAgentService.digest(stringNumber)),
					() -> assertNotEquals(DefaultAgentService.digest(realBoolean), DefaultAgentService.digest(stringBoolean)),
					() -> assertEquals(44, digest.length(), "SHA-256 in Base64"));
	}
}
