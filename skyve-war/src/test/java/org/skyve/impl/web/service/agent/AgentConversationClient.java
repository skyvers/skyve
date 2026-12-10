package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.domain.Bean;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import modules.admin.User.UserExtension;

/**
 * Drives conversations through {@link EXT#getAgentService()} as an agent would over MCP: as the principal that
 * {@link org.skyve.agent.AgentService#authenticate(String)} makes from a {@code write} token issued to a committed user,
 * calling the conversation tools with their arguments and reading the answers. Every result is checked against its
 * tool's output schema, as an MCP client may.
 *
 * <p>The conversation tools run on the conversation's own persistence, so what a test saved for them to read must be
 * committed first; the thread's persistence is given back to the test's user after each call.
 */
final class AgentConversationClient {
	/** The kitchen sink module, which holds most fixtures the tests drive. */
	static final String KITCHEN_SINK = "kitchensink";
	/** The role a customer lists in its agent roles for its users to use agents. */
	static final String AGENT_USER = "admin.AgentUser";
	/** The key of an observation's fields. */
	static final String FIELDS = "fields";
	/** The key of an observation's actions. */
	static final String ACTIONS = "actions";

	/** The test's own user, whom the thread's persistence is given back after each call. */
	private final User testUser;
	/** The agent the calls are made as. */
	private AgentPrincipal principal;

	/**
	 * Creates a client for an agent of a committed user who may use agents: issues the user a {@code write} token and
	 * authenticates it, as an MCP request does.
	 *
	 * @param testUser the test's own user, given the thread's persistence after each call
	 * @param agentUser the committed user who issues the token
	 */
	AgentConversationClient(User testUser, UserExtension agentUser) {
		this.testUser = testUser;
		principal = authenticate(testUser, AgentFixtures.issue(agentUser, AgentTokens.WRITE_SCOPE));
	}

	/**
	 * Authenticates a token, as an MCP request does, and gives the thread's persistence back to the test's user, in a
	 * new transaction as authenticating ends the request's.
	 *
	 * @param testUser the test's own user
	 * @param token the token
	 * @return the principal; never {@code null}
	 */
	static AgentPrincipal authenticate(User testUser, String token) {
		try {
			return Objects.requireNonNull(EXT.getAgentService().authenticate(token), "the token is good");
		}
		finally {
			AbstractPersistence p = AbstractPersistence.get();
			p.setUser(testUser);
			p.begin();
		}
	}

	/**
	 * Adds {@value #AGENT_USER} to the customer's agent roles, so that its users may use agents.
	 *
	 * @param customer the customer
	 * @return whether it was added, so that the caller removes it again
	 */
	static boolean allowAgents(Customer customer) {
		return ((CustomerImpl) customer).getAgentRoles().add(AGENT_USER);
	}

	/**
	 * Removes {@value #AGENT_USER} from the customer's agent roles, if {@link #allowAgents} added it.
	 *
	 * @param customer the customer
	 * @param added what {@link #allowAgents} answered
	 */
	static void disallowAgents(Customer customer, boolean added) {
		if (added) {
			((CustomerImpl) customer).getAgentRoles().remove(AGENT_USER);
		}
	}

	/** Returns the agent the calls are made as. */
	AgentPrincipal principal() {
		return principal;
	}

	/**
	 * Makes the calls as another agent from now on.
	 *
	 * @param agent the agent
	 */
	void actAs(AgentPrincipal agent) {
		principal = agent;
	}

	/**
	 * Makes the calls as the same agent (the same key) for another user, as when the user's permissions changed after
	 * the conversation was opened.
	 *
	 * @param user the user
	 */
	void actAs(User user) {
		principal = new AgentPrincipal(user, principal.key(), principal.actedBy(), Set.of(AgentScope.read, AgentScope.write));
	}

	/** Opens a new kitchen sink document and returns its conversation. */
	String conversation(String documentName) {
		return c(ok(call(AgentToolNames.OPEN, open(documentName))));
	}

	/** Builds the arguments of an open of a new kitchen sink document. */
	static Map<String, Object> open(String documentName) {
		return open(KITCHEN_SINK, documentName, null);
	}

	/** Builds the arguments of an open. */
	static Map<String, Object> open(String moduleName, String documentName, String bizId) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		result.put(AgentToolNames.DOCUMENT_KEY, documentName);
		if (bizId != null) {
			result.put(Bean.DOCUMENT_ID, bizId);
		}
		return result;
	}

	/** Builds the arguments of a call on a conversation, with name and value pairs. */
	static Map<String, Object> args(String c, Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.CONVERSATION_KEY, c);
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}

	/** Opens a document. */
	AgentAnswer open(Map<String, Object> arguments) {
		return call(AgentToolNames.OPEN, arguments);
	}

	/** Observes a conversation. */
	AgentAnswer observe(String c) {
		return call(AgentToolNames.OBSERVE, args(c));
	}

	/** Sets a binding. */
	AgentAnswer set(String c, String binding, Object value) {
		return call(AgentToolNames.SET, args(c, AgentToolNames.BINDING_KEY, binding, AgentToolNames.VALUE_KEY, value));
	}

	/** Reads a binding. */
	AgentAnswer get(String c, String binding) {
		return call(AgentToolNames.GET, args(c, AgentToolNames.BINDING_KEY, binding));
	}

	/** Runs an action, unconfirmed. */
	AgentAnswer action(String c, String name) {
		return call(AgentToolNames.ACTION, args(c, AgentToolNames.NAME_KEY, name));
	}

	/** Attaches a file to a binding. */
	AgentAnswer attach(String c, String binding, String fileName, String contentType, byte[] bytes) {
		return call(AgentToolNames.ATTACH, args(c, AgentToolNames.BINDING_KEY, binding, AgentContent.FILE_NAME_KEY, fileName,
												AgentContent.CONTENT_TYPE_KEY, contentType,
												AgentToolNames.BASE64_KEY, Base64.getEncoder().encodeToString(bytes)));
	}

	/** Downloads a binding's file. */
	AgentAnswer download(String c, String binding) {
		return call(AgentToolNames.DOWNLOAD, args(c, AgentToolNames.BINDING_KEY, binding));
	}

	/** Sets a binding, which must succeed, and returns the conversation. */
	String setOk(String c, String binding, Object value) {
		return c(ok(set(c, binding, value)));
	}

	/**
	 * Calls a tool as the agent, with the agent's user as the thread's persistence user, and gives the thread's
	 * persistence back to the test's user.
	 */
	AgentAnswer call(String tool, Map<String, Object> arguments) {
		try {
			return AgentFixtures.call(principal, tool, arguments);
		}
		finally {
			AbstractPersistence.get().setUser(testUser);
		}
	}

	/**
	 * Confirms a held delete as the agent, as the transport does once the person said yes.
	 */
	AgentAnswer confirm(String id, Map<String, Object> arguments) {
		return confirm(id, AgentToolNames.DELETE, arguments);
	}

	/**
	 * Confirms a held call as the agent, as the transport does once the person said yes.
	 */
	AgentAnswer confirm(String id, String tool, Map<String, Object> arguments) {
		AbstractPersistence p = AbstractPersistence.get();
		p.setUser(principal.user());
		try {
			return EXT.getAgentService().confirm(principal, id, tool, arguments);
		}
		finally {
			p.setUser(testUser);
			// the delete rolled back the thread's transaction, where the transport's request would then end
			p.begin();
		}
	}

	/**
	 * Answers a conversation's pending question as the agent, through the {@value AgentToolNames#ANSWER} tool.
	 */
	AgentAnswer answer(String c, String id, String code) {
		return call(AgentToolNames.ANSWER, args(c, AgentToolNames.ID_KEY, id, AgentToolNames.CODE_KEY, code));
	}

	/**
	 * Answers the question a call asked as the person, as the transport does when it retries the call with the
	 * person's choice ({@code null} for a decline).
	 */
	AgentAnswer personAnswers(String id, String code, String tool, Map<String, Object> arguments) {
		AbstractPersistence p = AbstractPersistence.get();
		p.setUser(principal.user());
		try {
			return EXT.getAgentService().answer(principal, id, code, tool, arguments);
		}
		finally {
			p.setUser(testUser);
			// the call rolled back the thread's transaction, where the transport's request would then end
			p.begin();
		}
	}

	/**
	 * Asserts an answer is a result, checks it against its tool's output schema, and returns it. The tool is told by
	 * the result's keys: a download's (checked without its bytes, which the transport moves into a content block), a
	 * delete's, a cancel's, an ok's, a find's, a get's, else an observation.
	 */
	static Map<String, Object> ok(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		String tool;
		if (result.containsKey(AgentContent.DATA_KEY)) {
			Map<String, Object> structured = new LinkedHashMap<>(result);
			structured.remove(AgentContent.DATA_KEY);
			AgentSchemas.assertValid(structured, Objects.requireNonNull(AgentTools.tool(AgentToolNames.DOWNLOAD)).outputSchema(), AgentToolNames.DOWNLOAD);
			return result;
		}
		if (result.containsKey(AgentToolNames.DELETED_KEY)) {
			tool = AgentToolNames.DELETE;
		}
		else if (result.containsKey(AgentToolNames.CANCELLED_KEY)) {
			tool = AgentToolNames.CANCEL;
		}
		else if (result.containsKey(AgentToolNames.SAVED_KEY)) {
			tool = AgentToolNames.OK;
		}
		else if (result.containsKey(AgentToolNames.ROWS_KEY)) {
			tool = AgentToolNames.FIND;
		}
		else if (result.containsKey(AgentToolNames.VALUE_KEY)) {
			tool = AgentToolNames.GET;
		}
		else {
			tool = AgentToolNames.OBSERVE;
		}
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(tool), tool).outputSchema(), tool);
		return result;
	}

	/**
	 * Asserts an answer is a refusal with a code, and returns its detail, or an empty map if it has none.
	 */
	static Map<String, Object> assertRefused(AgentAnswer answer, String code) {
		String actual = answer.code();
		String message = answer.message();
		assertEquals(code, actual, () -> actual + ": " + message + ' ' + answer.result());
		assertNotNull(message, code);
		Map<String, Object> detail = answer.detail();
		return (detail == null) ? Map.of() : detail;
	}

	/** Returns an observation's conversation. */
	static String c(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get(AgentToolNames.CONVERSATION_KEY), observation.toString());
	}

	/** Returns the key that starts a conversation. */
	static String key(String c) {
		return c.substring(0, AgentConversations.KEY_LENGTH);
	}

	/** Returns an observation's bizId. */
	static String bizId(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get(Bean.DOCUMENT_ID), observation.toString());
	}

	/** Returns the observed field with a binding, or null if the observation does not show it. */
	@SuppressWarnings("unchecked")
	static Map<String, Object> field(Map<String, Object> observation, String binding) {
		for (Object field : (List<Object>) observation.get(FIELDS)) {
			Map<String, Object> map = (Map<String, Object>) field;
			if (binding.equals(map.get(AgentToolNames.BINDING_KEY))) {
				return map;
			}
		}
		return null;
	}

	/** Returns an observed field's value; the field must be shown. */
	static Object value(Map<String, Object> observation, String binding) {
		Map<String, Object> field = field(observation, binding);
		assertNotNull(field, binding + " in " + observation);
		return field.get(AgentToolNames.VALUE_KEY);
	}

	/** Returns the names of the actions an observation offers. */
	static List<String> actions(Map<String, Object> observation) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> action : AgentFixtures.list(observation, ACTIONS)) {
			result.add((String) action.get(AgentToolNames.NAME_KEY));
		}
		return result;
	}

	/** Returns the action an observation offers with a name, or null if it does not offer it. */
	static Map<String, Object> action(Map<String, Object> observation, String name) {
		for (Map<String, Object> action : AgentFixtures.list(observation, ACTIONS)) {
			if (name.equals(action.get(AgentToolNames.NAME_KEY))) {
				return action;
			}
		}
		return null;
	}
}
