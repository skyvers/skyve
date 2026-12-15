package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentSchemas;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.JSON;

import modules.admin.User.UserExtension;
import modules.kitchensink.domain.DialogsFixture;
import util.AbstractH2TestTruncate;
import util.TestDialogs;

/**
 * Drives the kitchen sink's dialogs fixture's server-side questions through the real {@link McpServlet}, with the
 * request-based dialogs a server runs: a client that declares form elicitation has each question asked of the person
 * as a form of the buttons that go on, and the person's choice runs the call again with the outcome the browser gives;
 * a decline, a cancel or an acceptance with no choice runs nothing and is refused {@value McpServlet#HUMAN_DECLINED};
 * and a client that cannot ask the person is refused {@code questionPending} with the question, which the agent answers
 * through the {@code answer} tool.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpQuestionH2Test extends AbstractH2TestTruncate {
	private static final String KITCHEN_SINK = "kitchensink";
	private static final String DEV = "kitchensink.dev";
	private static final String ACTION = "action";
	private static final String ANSWER = "answer";
	private static final String OUTCOME = DialogsFixture.outcomePropertyName;
	private static final String INPUT_REQUIRED = "input_required";
	private static final String REQUEST_STATE = "requestState";
	private static final String PENDING_QUESTION = "pendingQuestion";
	private static final Map<String, Object> FORM_ELICITATION = Map.of("elicitation", Map.of("form", Map.of()));

	private User superUser;
	private boolean addedAgentRole;
	private String serverUrl;
	private boolean accessControl;
	private UserExtension agentUser;
	private McpClient client;
	/** Each tool's output schema, as the write token's {@code tools/list} answered it. */
	private Map<String, Map<String, Object>> outputSchemas;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixture's view, asks questions with the request-based dialogs, and makes a client with a
	 * {@code write} token of a user with the kitchen sink's role, which declares form elicitation.
	 */
	@BeforeEach
	void writeToken() throws Exception {
		superUser = CORE.getPersistence().getUser();
		addedAgentRole = ((CustomerImpl) superUser.getCustomer()).getAgentRoles().add(AGENT_USER);
		serverUrl = UtilImpl.SERVER_URL;
		UtilImpl.SERVER_URL = McpClient.SERVER_URL;
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		DialogsStaticSingleton.setDefault();
		agentUser = user("questionAgent", AGENT_USER, DEV);
		client = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		outputSchemas = new LinkedHashMap<>();
		for (Map<String, Object> tool : list(result(client.post(client.modern("tools/list", Map.of()))), "tools")) {
			@SuppressWarnings("unchecked")
			Map<String, Object> schema = (Map<String, Object>) tool.get("outputSchema");
			outputSchemas.put((String) tool.get("name"), schema);
		}
	}

	/**
	 * Restores the tests' dialogs, the customer's agent roles, the server's URL, access control and the test's user.
	 */
	@AfterEach
	void restore() {
		DialogsStaticSingleton.set(new TestDialogs());
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			((CustomerImpl) superUser.getCustomer()).getAgentRoles().remove(AGENT_USER);
		}
		UtilImpl.SERVER_URL = serverUrl;
		UtilImpl.ACCESS_CONTROL = accessControl;
	}

	/**
	 * Ask Once is asked of the person as a form: the question as its message, one string field titled with the
	 * record whose choices are the buttons that go on, and the question as the state; the person's OK runs the action.
	 */
	@Test
	void askOnceIsAskedOfThePersonAsAForm() throws Exception {
		String conversation = opened();
		Map<String, Object> arguments = args(conversation, "name", "AskOnce");
		Map<String, Object> asked = result(client.post(client.call(ACTION, arguments)));
		Map<String, Object> answered = structured(ACTION, result(client.post(client.retry(ACTION, arguments, asked.get(REQUEST_STATE), choose("OK")))));

		Map<?, ?> inputRequests = (Map<?, ?>) asked.get("inputRequests");
		Map<?, ?> request = (Map<?, ?>) inputRequests.get(ANSWER);
		Map<?, ?> params = (Map<?, ?>) request.get("params");
		assertAll(() -> assertEquals(INPUT_REQUIRED, asked.get("resultType")),
					() -> assertEquals(List.of(ANSWER), new ArrayList<>(inputRequests.keySet())),
					() -> assertEquals("elicitation/create", request.get("method")),
					() -> assertEquals("form", params.get("mode")),
					() -> assertEquals("Ask once: Carry on with Ask once?", params.get("message")),
					() -> assertEquals(Map.of("type", "object",
												"properties", Map.of(ANSWER, Map.of("type", "string", "title", "Dialogs Fixture: Dialogs Fixture",
																			"oneOf", List.of(Map.of("const", "OK", "title", "OK")))),
												"required", List.of(ANSWER)),
										params.get("requestedSchema")),
					() -> assertTrue((asked.get(REQUEST_STATE) instanceof String text) && (! text.isBlank()), "a requestState"),
					() -> assertFalse(asked.containsKey("isError"), "not a tool result"),
					() -> assertEquals("Ask once answered OK", value(answered, OUTCOME)));
	}

	/**
	 * Ask Twice asks the person twice, each a form of its own with a state of its own, retried with the call the agent
	 * made; Yes or No offers both; a set's rerender and a save's preSave ask too.
	 */
	@Test
	void eachQuestionIsAnsweredByThePerson() throws Exception {
		String conversation = opened();
		Map<String, Object> twice = args(conversation, "name", "AskTwice", "confirmed", Boolean.TRUE);
		Map<String, Object> first = result(client.post(client.call(ACTION, twice)));
		Map<String, Object> second = result(client.post(client.retry(ACTION, twice, first.get(REQUEST_STATE), choose("NO"))));
		Map<String, Object> askedTwice = structured(ACTION, result(client.post(client.retry(ACTION, twice, second.get(REQUEST_STATE), choose("OK")))));

		Map<String, Object> yesNo = args(c(askedTwice), "name", "AskYesNo");
		Map<String, Object> yesNoAsked = result(client.post(client.call(ACTION, yesNo)));
		Map<String, Object> answeredNo = structured(ACTION, result(client.post(client.retry(ACTION, yesNo, yesNoAsked.get(REQUEST_STATE), choose("NO")))));

		Map<String, Object> text = args(c(answeredNo), "binding", DialogsFixture.textPropertyName, "value", "Hi");
		Object textState = result(client.post(client.call("set", text))).get(REQUEST_STATE);
		Map<String, Object> rerendered = structured("set", result(client.post(client.retry("set", text, textState, choose("OK")))));

		Map<String, Object> askOnSave = structured("set", result(client.post(client.call("set", args(c(rerendered), "binding", DialogsFixture.askOnSavePropertyName, "value", Boolean.TRUE)))));
		Map<String, Object> save = args(c(askOnSave));
		Object saveState = result(client.post(client.call("save", save))).get(REQUEST_STATE);
		Map<String, Object> saved = structured("save", result(client.post(client.retry("save", save, saveState, choose("OK")))));

		assertAll(() -> assertEquals(List.of("YES", "NO"), choices(first)),
					() -> assertEquals(List.of("OK"), choices(second)),
					() -> assertNotEquals(first.get(REQUEST_STATE), second.get(REQUEST_STATE)),
					() -> assertEquals("Ask twice answered NO then OK", value(askedTwice, OUTCOME)),
					() -> assertEquals(List.of("YES", "NO"), choices(yesNoAsked)),
					() -> assertEquals("Yes or No answered No", value(answeredNo, OUTCOME)),
					() -> assertEquals("Text change to Hi answered OK", value(rerendered, OUTCOME)),
					() -> assertEquals(Boolean.TRUE, saved.get("persisted")),
					() -> assertEquals("preSave answered OK", stored((String) saved.get("bizId")).getOutcome()));
	}

	/**
	 * A delete is confirmed by the person first, then its preDelete asks the person, and the person's OK deletes the
	 * record without the delete being confirmed again.
	 */
	@Test
	void aDeleteIsConfirmedThenItsQuestionIsAnswered() throws Exception {
		DialogsFixture fixture = DialogsFixture.newInstance();
		fixture.setAskOnDelete(Boolean.TRUE);
		String bizId = McpClient.commit(fixture).getBizId();
		Map<String, Object> delete = args(c(structured("open", result(client.post(client.call("open", open(bizId)))))), "confirmed", Boolean.TRUE);
		Map<String, Object> confirm = result(client.post(client.call("delete", delete)));
		Map<String, Object> asked = result(client.post(client.retry("delete", delete, confirm.get(REQUEST_STATE), Map.of("confirm", Map.of("action", "accept", "content", Map.of("confirm", Boolean.TRUE))))));
		Map<String, Object> deleted = structured("delete", result(client.post(client.retry("delete", delete, asked.get(REQUEST_STATE), choose("OK")))));

		assertAll(() -> assertEquals(List.of("confirm"), new ArrayList<>(((Map<?, ?>) confirm.get("inputRequests")).keySet())),
					() -> assertEquals(List.of(ANSWER), new ArrayList<>(((Map<?, ?>) asked.get("inputRequests")).keySet())),
					() -> assertEquals(Boolean.TRUE, deleted.get("deleted")),
					() -> assertNull(stored(bizId), "deleted"));
	}

	/**
	 * A person who declines or cancels the form, or accepts it without a choice, is refused
	 * {@value McpServlet#HUMAN_DECLINED}, naming the tool: nothing ran, the conversation carries on as it was, and the
	 * question is used up. A choice that ends the call, which the form does not offer, is refused, and the question
	 * still waits.
	 */
	@Test
	void aPersonWhoDoesNotChooseRunsNothing() throws Exception {
		String conversation = opened();
		Map<String, Object> arguments = args(conversation, "name", "AskOnce");
		Object declinedState = result(client.post(client.call(ACTION, arguments))).get(REQUEST_STATE);
		Map<String, Object> declined = refusal(result(client.post(client.retry(ACTION, arguments, declinedState, respond("decline", null)))));
		Map<String, Object> usedUp = refusal(result(client.post(client.retry(ACTION, arguments, declinedState, choose("OK")))));
		Object cancelledState = result(client.post(client.call(ACTION, arguments))).get(REQUEST_STATE);
		Map<String, Object> cancelled = refusal(result(client.post(client.retry(ACTION, arguments, cancelledState, respond("cancel", null)))));
		Object emptyState = result(client.post(client.call(ACTION, arguments))).get(REQUEST_STATE);
		Map<String, Object> empty = refusal(result(client.post(client.retry(ACTION, arguments, emptyState, respond("accept", Map.of())))));
		Object abortingState = result(client.post(client.call(ACTION, arguments))).get(REQUEST_STATE);
		Map<String, Object> aborting = refusal(result(client.post(client.retry(ACTION, arguments, abortingState, choose("CANCEL")))));
		Map<String, Object> waiting = structured("observe", result(client.post(client.call("observe", args(conversation)))));

		assertAll(() -> assertEquals(McpServlet.HUMAN_DECLINED, declined.get("code")),
					() -> assertTrue(((String) declined.get("message")).contains(ACTION), (String) declined.get("message")),
					() -> assertEquals("confirmationExpired", usedUp.get("code"), "a declined question is used up"),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, cancelled.get("code")),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, empty.get("code")),
					() -> assertEquals("badRequest", aborting.get("code")),
					() -> assertNull(value(waiting, OUTCOME), "nothing ran"),
					() -> assertEquals(abortingState, ((Map<?, ?>) waiting.get(PENDING_QUESTION)).get("id"), "the question still waits"));
	}

	/**
	 * A client that cannot ask the person is refused {@code questionPending}, with the question in the tool error; the
	 * agent answers it through the {@code answer} tool, whose result matches its output schema.
	 */
	@Test
	void aClientWithoutElicitationAnswersThroughTheAnswerTool() throws Exception {
		McpClient plain = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE));
		Map<String, Object> opened = structured("open", result(plain.post(plain.call("open", open(null)))));
		Map<String, Object> refused = refusal(result(plain.post(plain.call(ACTION, args(c(opened), "name", "AskOnce")))));
		Map<?, ?> question = (Map<?, ?>) refused.get(PENDING_QUESTION);
		Map<String, Object> answered = structured(ANSWER, result(plain.post(plain.call(ANSWER, args(c(opened), "id", question.get("id"), "code", "OK")))));

		assertAll(() -> assertEquals("questionPending", refused.get("code")),
					() -> assertEquals(Boolean.TRUE, refused.get("asked")),
					() -> assertEquals(List.of("OK", "CANCEL"), question.get("buttons")),
					() -> assertEquals(List.of("CANCEL"), question.get("aborts")),
					() -> assertEquals("Ask once answered OK", value(answered, OUTCOME)));
	}

	/**
	 * Opens a new dialogs fixture, and returns its conversation.
	 */
	private String opened() throws Exception {
		return c(structured("open", result(client.post(client.call("open", open(null))))));
	}

	/**
	 * Asserts a tool result is not an error, checks its structured content against the tool's output schema and that
	 * its text block holds the same JSON, and returns the structured content.
	 */
	@SuppressWarnings("unchecked")
	private Map<String, Object> structured(String tool, Map<String, Object> result) throws Exception {
		assertEquals(Boolean.FALSE, result.get("isError"), result.toString());
		Map<String, Object> structured = (Map<String, Object>) Objects.requireNonNull(result.get("structuredContent"), result.toString());
		AgentSchemas.assertValid(structured, Objects.requireNonNull(outputSchemas.get(tool), tool), tool);
		assertEquals(structured, JSON.unmarshall(text(result), Map.class), "the text block");
		return structured;
	}

	/**
	 * Asserts a tool result is a tool error, and returns its {@code error} object.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> refusal(Map<String, Object> result) throws Exception {
		assertEquals(Boolean.TRUE, result.get("isError"), result.toString());
		Map<String, Object> body = Objects.requireNonNull(JSON.unmarshall(text(result), Map.class));
		return (Map<String, Object>) Objects.requireNonNull(body.get("error"), body.toString());
	}

	/**
	 * Returns the text of a tool result's one content block.
	 */
	private static String text(Map<String, Object> result) {
		List<Map<String, Object>> content = list(result, "content");
		assertEquals(1, content.size(), result.toString());
		return (String) content.get(0).get("text");
	}

	/**
	 * Returns the codes of the choices an {@code input_required} question's form offers, each {@code oneOf}'s
	 * {@code const}, checking that a bizlet's question titles each with its own code.
	 */
	private static List<?> choices(Map<String, Object> asked) {
		Map<?, ?> request = (Map<?, ?>) ((Map<?, ?>) asked.get("inputRequests")).get(ANSWER);
		Map<?, ?> schema = (Map<?, ?>) ((Map<?, ?>) request.get("params")).get("requestedSchema");
		List<?> oneOf = (List<?>) ((Map<?, ?>) ((Map<?, ?>) schema.get("properties")).get(ANSWER)).get("oneOf");
		List<Object> result = new ArrayList<>(oneOf.size());
		for (Object choice : oneOf) {
			Map<?, ?> titled = (Map<?, ?>) choice;
			Object code = titled.get("const");
			assertEquals(code, titled.get("title"), "a bizlet's button is titled with its code");
			result.add(code);
		}
		return result;
	}

	/**
	 * Builds the arguments of an open of a dialogs fixture, new or by bizId.
	 */
	private static Map<String, Object> open(String bizId) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("module", KITCHEN_SINK);
		result.put("document", DialogsFixture.DOCUMENT_NAME);
		if (bizId != null) {
			result.put("bizId", bizId);
		}
		return result;
	}

	/**
	 * Builds the arguments of a call on a conversation, with name and value pairs.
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
	 * Builds the inputResponses of a person who chose a button in a question's form.
	 */
	private static Map<String, Object> choose(String code) {
		return respond("accept", Map.of(ANSWER, code));
	}

	/**
	 * Builds the inputResponses of a person's answer to a question's form, with its content if there is any.
	 */
	private static Map<String, Object> respond(String action, Map<String, Object> content) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("action", action);
		if (content != null) {
			result.put("content", content);
		}
		return Map.of(ANSWER, result);
	}

	/**
	 * Returns an observation's conversation.
	 */
	private static String c(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get("c"), observation.toString());
	}

	/**
	 * Returns an observed field's value; the field must be shown.
	 */
	private static Object value(Map<String, Object> observation, String binding) {
		for (Map<String, Object> field : list(observation, "fields")) {
			if (binding.equals(field.get("binding"))) {
				return field.get("value");
			}
		}
		throw new AssertionError(binding + " is not in " + observation);
	}

	/**
	 * Reads a fixture as stored, or {@code null} if it is not.
	 */
	private static DialogsFixture stored(String bizId) {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		return p.retrieve(KITCHEN_SINK, DialogsFixture.DOCUMENT_NAME, bizId);
	}
}
