package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentSchemas;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;

import modules.kitchensink.domain.ConditionsFixture;
import util.AbstractH2TestTruncate;

/**
 * Drives the kitchen sink's conditions fixture through the real {@link McpServlet}: a handler's client-only event
 * action shows in the observation's {@code clientOverrides}, a membership is observed with its {@code members} and
 * set with them, and the view's display widgets are listed, each result valid against the output schema that
 * {@code tools/list} gave.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpClientOnlyH2Test extends AbstractH2TestTruncate {
	private static final String DEV = "kitchensink.dev";
	private static final String TARGET = ConditionsFixture.eventTargetPropertyName;
	private static final String MEMBERSHIP = ConditionsFixture.listMembership1PropertyName;

	private User superUser;
	private boolean addedAgentRole;
	private String serverUrl;
	private boolean accessControl;
	private McpClient client;
	/** Each tool's output schema, as the write token's {@code tools/list} answered it. */
	private Map<String, Map<String, Object>> outputSchemas;

	/**
	 * Lets the customer's users use agents, switches access control off (no menu item reaches the fixture), and makes
	 * a client with a {@code write} token of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void writeToken() throws Exception {
		superUser = CORE.getPersistence().getUser();
		addedAgentRole = ((CustomerImpl) superUser.getCustomer()).getAgentRoles().add(AGENT_USER);
		serverUrl = UtilImpl.SERVER_URL;
		UtilImpl.SERVER_URL = McpClient.SERVER_URL;
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		client = new McpClient(superUser).token(issue(user("conditionsAgent", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE));
		outputSchemas = new LinkedHashMap<>();
		for (Map<String, Object> tool : list(result(client.post(client.modern("tools/list", Map.of()))), "tools")) {
			@SuppressWarnings("unchecked")
			Map<String, Object> schema = (Map<String, Object>) tool.get("outputSchema");
			outputSchemas.put((String) tool.get("name"), schema);
		}
	}

	/**
	 * Restores the customer's agent roles, the server's URL, access control and the test's user.
	 */
	@AfterEach
	void restore() {
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			((CustomerImpl) superUser.getCustomer()).getAgentRoles().remove(AGENT_USER);
		}
		UtilImpl.SERVER_URL = serverUrl;
		UtilImpl.ACCESS_CONTROL = accessControl;
	}

	/**
	 * Number's change handler sets Event Target's disabled state from a condition that reads Text as at the last
	 * answer (empty, so enabled): the observation lists it in {@code clientOverrides}, which a rerender (Show set)
	 * forgets. List Membership 1 is observed with its (no) members and its candidates as options, and an empty
	 * {@code members} sets it; the view's blurbs and labels are in {@code display}.
	 */
	@Test
	void theClientOnlyStateMembersAndDisplayAreAnsweredInTheSchema() throws Exception {
		Map<String, Object> opened = ok("open", Map.of("module", "kitchensink", "document", ConditionsFixture.DOCUMENT_NAME));
		Map<String, Object> numbered = ok("set", args(c(opened), "binding", ConditionsFixture.numberPropertyName, "value", Long.valueOf(3)));
		Map<String, Object> rerendered = ok("set", args(c(numbered), "binding", ConditionsFixture.showPropertyName, "value", Boolean.TRUE));
		Map<String, Object> membership = field(opened, MEMBERSHIP);
		Map<String, Object> emptied = ok("set", args(c(rerendered), "binding", MEMBERSHIP, "members", List.of()));
		List<Map<String, Object>> display = list(opened, "display");

		assertAll(() -> assertNull(opened.get("clientOverrides"), "nothing changed on the view yet"),
					() -> assertEquals(List.of(Map.of("binding", TARGET, "disabled", Boolean.FALSE)), numbered.get("clientOverrides")),
					() -> assertNull(rerendered.get("clientOverrides"), "the rerender's answer forgets it"),
					() -> assertEquals(List.of(), membership.get("members")),
					() -> assertTrue(membership.containsKey("options"), membership.toString()),
					() -> assertFalse(membership.containsKey("value"), membership.toString()),
					() -> assertEquals(List.of(), field(emptied, MEMBERSHIP).get("members")),
					() -> assertFalse(display.isEmpty(), opened.toString()),
					() -> assertTrue(display.stream().allMatch(entry -> entry.get("kind") instanceof String && entry.get("text") instanceof String),
										display.toString()));
	}

	/**
	 * Calls a tool, asserts its result is not an error, checks its structured content against the tool's output schema
	 * and that its text block holds the same JSON, and returns the structured content.
	 */
	@SuppressWarnings("unchecked")
	private Map<String, Object> ok(String tool, Map<String, Object> arguments) throws Exception {
		Map<String, Object> result = result(client.post(client.call(tool, arguments)));
		assertEquals(Boolean.FALSE, result.get("isError"), result.toString());
		Map<String, Object> structured = (Map<String, Object>) Objects.requireNonNull(result.get("structuredContent"), result.toString());
		AgentSchemas.assertValid(structured, Objects.requireNonNull(outputSchemas.get(tool), tool), tool);
		List<Map<String, Object>> content = list(result, "content");
		assertEquals(1, content.size(), result.toString());
		assertEquals(structured, JSON.unmarshall((String) content.get(0).get("text"), Map.class), "the text block");
		return structured;
	}

	/**
	 * Builds a tool's arguments: the conversation, then name and value pairs.
	 */
	private static Map<String, Object> args(String c, Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("c", c);
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}

	/**
	 * Returns an observation's conversation.
	 */
	private static String c(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get("c"), observation.toString());
	}

	/**
	 * Returns the observed field with a binding; it must be shown.
	 */
	private static Map<String, Object> field(Map<String, Object> observation, String binding) {
		for (Map<String, Object> field : list(observation, "fields")) {
			if (binding.equals(field.get("binding"))) {
				return field;
			}
		}
		throw new AssertionError(binding + " is not in " + observation);
	}
}
