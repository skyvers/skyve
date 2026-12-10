package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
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

import modules.kitchensink.domain.ActionsFixture;
import util.AbstractH2TestTruncate;

/**
 * Drives the kitchen sink's actions fixture through the real {@link McpServlet}: an action the view shows but disables
 * is answered in the observation with {@code disabled: true}, valid against the output schema that {@code tools/list}
 * gave, and running it is a tool result marked as an error with the code {@code disabled}; an action the view hides is
 * not listed.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpDisabledActionsH2Test extends AbstractH2TestTruncate {
	private static final String DEV = "kitchensink.dev";
	private static final String RUN_FROM_TOOLBAR = "RunFromToolbar";
	private static final String ACTIONS = "actions";
	private static final String NAME = "name";
	private static final String DISABLED = "disabled";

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
		client = new McpClient(superUser).token(issue(user("actionsAgent", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE));
		outputSchemas = new LinkedHashMap<>();
		for (Map<String, Object> tool : list(result(client.post(client.modern("tools/list", Map.of()))), "tools")) {
			@SuppressWarnings("unchecked")
			Map<String, Object> schema = (Map<String, Object>) tool.get("outputSchema");
			outputSchemas.put((String) tool.get(NAME), schema);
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
	 * Disable Toolbar Action lists Run From Toolbar with {@code disabled: true} (and no key while it is enabled); the
	 * call is refused {@code disabled} and nothing ran (Outcome stays empty); Run Without Trigger, hidden, is never
	 * listed.
	 */
	@Test
	void aDisabledActionIsAnsweredDisabledAndRefused() throws Exception {
		Map<String, Object> opened = ok("open", Map.of("module", "kitchensink", "document", ActionsFixture.DOCUMENT_NAME));
		Map<String, Object> disabled = ok("set", args(c(opened), "binding", ActionsFixture.disableToolbarActionPropertyName, "value", Boolean.TRUE));
		Map<String, Object> refused = result(client.post(client.call("action", args(c(disabled), NAME, RUN_FROM_TOOLBAR))));
		Map<String, Object> after = ok("observe", args(c(disabled)));

		@SuppressWarnings("unchecked")
		Map<String, Object> error = (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall((String) list(refused, "content").get(0).get("text"), Map.class)).get("error");
		assertAll(() -> assertFalse(action(opened, RUN_FROM_TOOLBAR).containsKey(DISABLED), opened.toString()),
					() -> assertEquals(Boolean.TRUE, action(disabled, RUN_FROM_TOOLBAR).get(DISABLED)),
					() -> assertEquals(Boolean.TRUE, refused.get("isError")),
					() -> assertEquals(DISABLED, error.get("code")),
					() -> assertNull(field(after, ActionsFixture.outcomePropertyName).get("value"), "nothing ran"),
					() -> assertFalse(names(opened).contains("RunWithoutTrigger"), opened.toString()),
					() -> assertFalse(names(disabled).contains("RunWithoutTrigger"), disabled.toString()));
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
	 * Returns the names of the actions an observation lists.
	 */
	private static List<String> names(Map<String, Object> observation) {
		return list(observation, ACTIONS).stream().map(entry -> (String) entry.get(NAME)).toList();
	}

	/**
	 * Returns the action an observation lists by name; it must be listed.
	 */
	private static Map<String, Object> action(Map<String, Object> observation, String name) {
		for (Map<String, Object> entry : list(observation, ACTIONS)) {
			if (name.equals(entry.get(NAME))) {
				return entry;
			}
		}
		throw new AssertionError(name + " is not in " + observation);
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
