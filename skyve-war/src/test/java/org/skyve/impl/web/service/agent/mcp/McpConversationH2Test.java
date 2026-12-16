package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doCallRealMethod;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.commit;
import static org.skyve.impl.web.service.agent.mcp.McpClient.error;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentSchemas;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.util.Util;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.servlet.http.HttpServletResponse;
import modules.admin.DataMaintenance.actions.Restore;
import modules.admin.User.UserExtension;
import modules.admin.domain.DataMaintenance;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import util.AbstractH2TestTruncate;

/**
 * Drives the conversation tools through the real {@link McpServlet}, as an MCP client would: the tools a {@code read}
 * and a {@code write} token list; an expense claim made, approved and saved on the kitchen sink's agent fixture with
 * every result checked against the output schema that {@code tools/list} gave; a refusal's detail in the tool error;
 * and a delete, which the person must confirm: refused, without its confirmation's id, to a client that cannot ask
 * the person, and asked through form elicitation of one that can, then accepted, declined, replayed, or retried with
 * another token's or a stale state.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpConversationH2Test extends AbstractH2TestTruncate {
	private static final String KITCHEN_SINK = "kitchensink";
	private static final String DEV = "kitchensink.dev";
	private static final String AGENT_FIXTURE = AgentFixture.DOCUMENT_NAME;
	private static final String TRAVEL = "Travel";
	private static final String DELETE = "delete";
	private static final String DELETE_TEXT = "Do you want to delete this Agent Fixture?";
	private static final String EXPIRED = "confirmationExpired";
	private static final Map<String, Object> FORM_ELICITATION = Map.of("elicitation", Map.of("form", Map.of()));
	private static final List<String> READ_TOOLS = List.of("describeSystem", "describeDocument", "searchMetadata", "query", "searchTasks", "describeTask");
	private static final List<String> CONVERSATION_TOOLS = List.of("open", "observe", "set", "get", "action", "find", "save", "cancel", DELETE,
																	"zoomIn", "zoomOut", "add", "remove", "select", "rows", "ok", "answer", "attach", "download");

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
	 * reaches the fixture's view, and makes a client with a {@code write} token of a user with the kitchen sink's role,
	 * which declares form elicitation.
	 */
	@BeforeEach
	void writeToken() throws Exception {
		superUser = CORE.getPersistence().getUser();
		addedAgentRole = ((CustomerImpl) superUser.getCustomer()).getAgentRoles().add(AGENT_USER);
		serverUrl = UtilImpl.SERVER_URL;
		UtilImpl.SERVER_URL = McpClient.SERVER_URL;
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		agentUser = user("claimAgent", AGENT_USER, DEV);
		client = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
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
	 * A read token lists the six read tools, and a conversation tool is unknown to it, as any tool it cannot call.
	 */
	@Test
	void aReadTokenListsTheReadToolsAndCannotConverse() throws Exception {
		McpClient reader = new McpClient(superUser).token(issue(user("readAgent", AGENT_USER, DEV)));

		List<String> names = names(result(reader.post(reader.modern("tools/list", Map.of()))));
		MockHttpServletResponse open = reader.post(reader.call("open", open(null)));

		Map<String, Object> refused = error(open, HttpServletResponse.SC_OK, McpError.INVALID_PARAMS);
		assertAll(() -> assertEquals(READ_TOOLS, names),
					() -> assertEquals("Unknown tool", refused.get("message")));
	}

	/**
	 * A write token lists the read tools, the nineteen conversation tools, {@code runTask}, {@code endTask},
	 * {@code draftTask} and the kitchen sink's surfaced task, and can still call a read tool.
	 */
	@Test
	void aWriteTokenListsEveryTool() throws Exception {
		List<String> expected = new ArrayList<>(READ_TOOLS);
		expected.addAll(CONVERSATION_TOOLS);
		expected.add("runTask");
		expected.add("endTask");
		expected.add("draftTask");
		expected.add("kitchensink_SurfacedClaim");

		Map<String, Object> system = result(client.post(client.call("describeSystem", Map.of())));

		assertAll(() -> assertEquals(expected, new ArrayList<>(outputSchemas.keySet())),
					() -> assertEquals(Boolean.FALSE, system.get("isError")));
	}

	/**
	 * An expense claim is made as an agent would make it: open a new claim, choose its kind, find the category, set the
	 * category and the amount in one call and see the tax worked out, have Approve refused until it is confirmed (with
	 * its text in the tool error), approve, save, and reopen it by its bizId with what was saved.
	 */
	@Test
	@SuppressWarnings("java:S5961") // one claim's whole life, each step checked
	void anExpenseClaimIsMadeApprovedAndSaved() throws Exception {
		String fares = category("Fares", AgentFixtureCategory.Kind.travel).getBizId();
		category("Pens", AgentFixtureCategory.Kind.office);

		Map<String, Object> opened = ok("open", open(null));
		Map<String, Object> kind = ok("set", args(c(opened), "binding", "kind", "value", TRAVEL));
		Map<String, Object> found = ok("find", args(c(kind), "binding", "category", "text", "Far"));
		List<Map<String, Object>> rows = list(found, "rows");
		Map<String, Object> taxed = ok("set", args(c(kind), "values", List.of(Map.of("binding", "category", "value", fares),
																					Map.of("binding", "amount", "value", new BigDecimal("22.00")))));
		Map<String, Object> amount = ok("get", args(c(taxed), "binding", "amount"));
		Map<String, Object> unconfirmed = refusal(client.post(client.call("action", args(c(taxed), "name", "Approve"))));
		Map<String, Object> approved = ok("action", args(c(taxed), "name", "Approve", "confirmed", Boolean.TRUE));
		Map<String, Object> saved = ok("save", args(c(approved)));
		String bizId = (String) saved.get("bizId");
		Map<String, Object> reopened = ok("open", open(bizId));
		Map<String, Object> cancelled = ok("cancel", args(c(reopened)));
		Map<String, Object> observed = ok("observe", args(c(saved)));

		Map<String, Object> row = rows.get(0);
		assertAll(() -> assertEquals(1, rows.size(), "only the travel category that matches"),
					() -> assertEquals(fares, row.get("bizId")),
					() -> assertEquals("Fares", row.get("description")),
					() -> assertDecimal("20.00", value(taxed, AgentFixture.amountExTaxPropertyName)),
					() -> assertDecimal("2.00", value(taxed, AgentFixture.amountTaxPropertyName)),
					() -> assertEquals("Fares", field(taxed, AgentFixture.categoryPropertyName).get("description")),
					() -> assertDecimal("22.00", amount.get("value")),
					() -> assertEquals("confirmationRequired", unconfirmed.get("code")),
					() -> assertEquals("Approve", unconfirmed.get("action"), "the detail is in the tool error"),
					() -> assertEquals("Approve this claim?", unconfirmed.get("confirm"), "the detail is in the tool error"),
					() -> assertEquals(Boolean.TRUE, value(approved, AgentFixture.approvedPropertyName)),
					() -> assertEquals(Boolean.TRUE, saved.get("persisted")),
					() -> assertEquals(TRAVEL, value(reopened, AgentFixture.kindPropertyName)),
					() -> assertEquals(fares, value(reopened, AgentFixture.categoryPropertyName)),
					() -> assertDecimal("22.00", value(reopened, AgentFixture.amountPropertyName)),
					() -> assertDecimal("20.00", value(reopened, AgentFixture.amountExTaxPropertyName)),
					() -> assertDecimal("2.00", value(reopened, AgentFixture.amountTaxPropertyName)),
					() -> assertEquals(Boolean.TRUE, value(reopened, AgentFixture.approvedPropertyName)),
					() -> assertEquals(Boolean.TRUE, cancelled.get("cancelled")),
					() -> assertEquals(bizId, observed.get("bizId")));
	}

	/**
	 * Skyve's validation messages are in the tool error's detail, as plain text: here the optimistic lock's. A record
	 * changed elsewhere before the agent's delete is refused at that call, before the person is asked; one changed after
	 * the person was asked is refused when they accept, and the state is then used up.
	 */
	@Test
	void anInvalidRefusalHasItsMessagesInTheToolError() throws Exception {
		String bizId = claim().getBizId();
		String early = c(ok("open", open(bizId)));
		changeElsewhere(bizId, "Changed before the delete");
		Map<String, Object> refusedAtOnce = result(client.post(client.call(DELETE, confirmed(early))));
		Map<String, Object> atOnce = refusal(refusedAtOnce);

		String late = c(ok("open", open(bizId)));
		Object state = result(client.post(client.call(DELETE, confirmed(late)))).get("requestState");
		changeElsewhere(bizId, "Changed after the person was asked");
		Map<String, Object> refusal = refusal(result(client.post(client.retry(DELETE, confirmed(late), state, accept(true)))));
		Map<String, Object> replayed = refusal(result(client.post(client.retry(DELETE, confirmed(late), state, accept(true)))));

		assertAll(() -> assertEquals("invalid", atOnce.get("code"), "changed before the delete"),
					() -> assertEquals(atOnce.get("message"), ((List<?>) atOnce.get("messages")).get(0), "the messages, as text"),
					() -> assertFalse(refusedAtOnce.containsKey("requestState"), "the person was not asked"),
					() -> assertNotNull(state, "asked, as the record was as the conversation read it"),
					() -> assertEquals("invalid", refusal.get("code"), "changed after the person was asked"),
					() -> assertEquals(refusal.get("message"), ((List<?>) refusal.get("messages")).get(0), "the messages, as text"),
					() -> assertEquals(EXPIRED, replayed.get("code"), "a state is used once, even by a delete that failed"),
					() -> assertNotNull(retrieve(bizId), "kept"));
	}

	/**
	 * A client that cannot ask the person (one of an earlier revision, or one that declares no form elicitation) has
	 * Delete's text to confirm, then the person's confirmation required, without the confirmation's id; the record is
	 * kept.
	 */
	@Test
	void aDeleteIsRefusedToAClientThatCannotAskThePerson() throws Exception {
		String bizId = claim().getBizId();
		McpClient noElicitation = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE));
		McpClient urlOnly = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE))
												.capabilities(Map.of("elicitation", Map.of("url", Map.of())));
		McpClient legacy = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE));
		McpClient noCapabilities = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE)).capabilities(null);

		Map<String, Object> unconfirmed = refusal(noElicitation.post(noElicitation.call(DELETE, args(opened(noElicitation, bizId)))));
		MockHttpServletResponse none = noElicitation.post(noElicitation.call(DELETE, confirmed(opened(noElicitation, bizId))));
		MockHttpServletResponse url = urlOnly.post(urlOnly.call(DELETE, confirmed(opened(urlOnly, bizId))));
		MockHttpServletResponse undeclared = noCapabilities.post(noCapabilities.call(DELETE, confirmed(opened(noCapabilities, bizId))));
		MockHttpServletResponse old = legacy.post(legacy.legacy("tools/call", Map.of("name", DELETE, "arguments", confirmed(opened(legacy, bizId)))));
		Map<String, Object> legacyMeta = Map.of("io.modelcontextprotocol/clientCapabilities", FORM_ELICITATION);
		MockHttpServletResponse oldWithForm = legacy.post(legacy.legacy("tools/call", Map.of("name", DELETE,
																								"arguments", confirmed(opened(legacy, bizId)),
																								"_meta", legacyMeta)));

		assertAll(() -> assertEquals(Map.of("code", "confirmationRequired", "message", unconfirmed.get("message"),
												"action", "Delete", "confirm", DELETE_TEXT),
										unconfirmed),
					() -> assertHumanConfirmationRequired(none, "no elicitation"),
					() -> assertHumanConfirmationRequired(url, "URL elicitation only"),
					() -> assertHumanConfirmationRequired(undeclared, "no client capabilities in _meta"),
					() -> assertHumanConfirmationRequired(old, "an earlier revision"),
					() -> assertHumanConfirmationRequired(oldWithForm, "an earlier revision, whatever it declares"),
					() -> assertNotNull(retrieve(bizId), "kept"));
	}

	/**
	 * A client that declares form elicitation (as a form, or as an empty object) is asked for the person's
	 * confirmation, with one boolean field; the person's acceptance deletes the record, and the same state a second
	 * time has expired.
	 */
	@Test
	void aPersonAsksThroughAFormAndAcceptsTheDelete() throws Exception {
		AgentFixture claim = claim();
		String bizId = claim.getBizId();
		McpClient emptyElicitation = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE))
														.capabilities(Map.of("elicitation", Map.of()));
		String conversation = opened(client, bizId);
		MockHttpServletRequest ask = client.call(DELETE, confirmed(conversation));
		Map<String, Object> asked = result(client.post(ask));
		Object state = asked.get("requestState");
		Map<String, Object> deleted = result(client.post(client.retry(DELETE, confirmed(conversation), state, accept(true))));
		AgentFixture gone = retrieve(bizId);
		Map<String, Object> replayed = refusal(result(client.post(client.retry(DELETE, confirmed(conversation), state, accept(true)))));
		String other = claim().getBizId();
		Map<String, Object> askedOfEmpty = result(emptyElicitation.post(emptyElicitation.call(DELETE, confirmed(opened(emptyElicitation, other)))));

		Map<?, ?> inputRequests = (Map<?, ?>) asked.get("inputRequests");
		Map<?, ?> request = (Map<?, ?>) inputRequests.get("confirm");
		Map<?, ?> params = (Map<?, ?>) request.get("params");
		assertAll(() -> assertEquals("input_required", asked.get("resultType")),
					() -> assertEquals(List.of("confirm"), new ArrayList<>(inputRequests.keySet())),
					() -> assertEquals("elicitation/create", request.get("method")),
					() -> assertEquals("form", params.get("mode")),
					() -> assertEquals(DELETE_TEXT, params.get("message")),
					() -> assertEquals(Map.of("type", "object",
												"properties", Map.of("confirm", Map.of("type", "boolean", "title", "Agent Fixture: " + claim.getBizKey())),
												"required", List.of("confirm")),
										params.get("requestedSchema")),
					() -> assertTrue((state instanceof String text) && (! text.isBlank()), "a requestState"),
					() -> assertFalse(asked.containsKey("isError"), "not a tool result"),
					() -> assertEquals(Boolean.TRUE, structured(DELETE, deleted).get("deleted")),
					() -> assertEquals("complete", deleted.get("resultType")),
					() -> assertNull(gone, "deleted"),
					() -> assertEquals(EXPIRED, replayed.get("code"), "a state is used once"),
					() -> assertEquals("input_required", askedOfEmpty.get("resultType"), "an empty elicitation object is form"));
	}

	/**
	 * A person who declines or cancels the form, or accepts it without saying yes, keeps the record, and the
	 * conversation carries on; nothing is asked of the service.
	 */
	@Test
	void aPersonWhoDoesNotConfirmKeepsTheRecord() throws Exception {
		String bizId = claim().getBizId();
		String conversation = opened(client, bizId);
		Object state = result(client.post(client.call(DELETE, confirmed(conversation)))).get("requestState");

		Map<String, Object> declined = refusal(result(client.post(client.retry(DELETE, confirmed(conversation), state, answer("decline", null)))));
		Map<String, Object> cancelled = refusal(result(client.post(client.retry(DELETE, confirmed(conversation), state, answer("cancel", null)))));
		Map<String, Object> notTrue = refusal(result(client.post(client.retry(DELETE, confirmed(conversation), state, accept(false)))));
		Map<String, Object> noContent = refusal(result(client.post(client.retry(DELETE, confirmed(conversation), state, answer("accept", null)))));
		Map<String, Object> observed = ok("observe", args(conversation));

		assertAll(() -> assertEquals(McpServlet.HUMAN_DECLINED, declined.get("code")),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, cancelled.get("code")),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, notTrue.get("code")),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, noContent.get("code")),
					() -> assertEquals(bizId, observed.get("bizId"), "the conversation carries on"),
					() -> assertNotNull(retrieve(bizId), "kept"));
	}

	/**
	 * A state is the token's that asked for it: another token of the same user, retrying with it on the conversation,
	 * finds it expired and deletes nothing; so does a state that was never issued, and one of a conversation that has
	 * ended. A retry with no answer to the form, and an answer with no state (which answers nothing asked), are asked
	 * again.
	 */
	@Test
	void anotherTokensOrAStaleStateHasExpired() throws Exception {
		String bizId = claim().getBizId();
		McpClient sameUser = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		String conversation = opened(client, bizId);
		Object state = result(client.post(client.call(DELETE, confirmed(conversation)))).get("requestState");

		Map<String, Object> other = refusal(result(sameUser.post(sameUser.retry(DELETE, confirmed(conversation), state, accept(true)))));
		Map<String, Object> forged = refusal(result(client.post(client.retry(DELETE, confirmed(conversation), "not a state", accept(true)))));
		Map<String, Object> noResponses = result(client.post(client.retry(DELETE, confirmed(conversation), state, null)));
		Map<String, Object> acceptedWithNoState = result(client.post(client.retry(DELETE, confirmed(conversation), null, accept(true))));
		Map<String, Object> declinedWithNoState = result(client.post(client.retry(DELETE, confirmed(conversation), null, answer("decline", null))));
		Map<String, Object> askedAgain = result(client.post(client.retry(DELETE, confirmed(conversation), state, Map.of())));
		Object newState = askedAgain.get("requestState");
		ok("cancel", args(conversation));
		Map<String, Object> ended = refusal(result(client.post(client.retry(DELETE, confirmed(conversation), newState, accept(true)))));

		assertAll(() -> assertEquals(EXPIRED, other.get("code"), "another token's"),
					() -> assertEquals(EXPIRED, forged.get("code"), "never issued"),
					() -> assertEquals("input_required", noResponses.get("resultType"), "no responses: asked again"),
					() -> assertEquals("input_required", acceptedWithNoState.get("resultType"), "an acceptance of nothing asked: asked again"),
					() -> assertEquals("input_required", declinedWithNoState.get("resultType"), "a decline of nothing asked: asked again"),
					() -> assertEquals("input_required", askedAgain.get("resultType"), "no answer: asked again"),
					() -> assertEquals(EXPIRED, ended.get("code"), "an ended conversation's"),
					() -> assertNotNull(retrieve(bizId), "kept"));
	}

	/**
	 * A retry whose requestState is not a string, or whose inputResponses are not an answer to the form (with a state
	 * or without one), is refused as invalid params, and deletes nothing.
	 */
	@Test
	void aMalformedRetryIsInvalidParams() throws Exception {
		String bizId = claim().getBizId();
		String conversation = opened(client, bizId);
		Object state = result(client.post(client.call(DELETE, confirmed(conversation)))).get("requestState");
		Map<String, Object> noAction = Map.of("confirm", Map.of("content", Map.of("confirm", Boolean.TRUE)));
		Map<String, Object> unknownAction = Map.of("confirm", Map.of("action", "approve", "content", Map.of("confirm", Boolean.TRUE)));
		Map<String, Object> contentNotAnObject = Map.of("confirm", Map.of("action", "accept", "content", Boolean.TRUE));

		String notAString = "The requestState must be a string";
		String notAnAnswer = "The inputResponses are not an answer to the confirmation's form";

		assertAll(() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), Long.valueOf(7), accept(true)), notAString, "a number as the state"),
					() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), state, List.of(accept(true))), notAnAnswer, "responses that are not an object"),
					() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), state, "accept"), notAnAnswer, "responses that are a string"),
					() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), null, "accept"), notAnAnswer, "malformed responses with no state"),
					() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), state, Map.of("confirm", "accept")), notAnAnswer, "an answer that is not an object"),
					() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), state, noAction), notAnAnswer, "no action"),
					() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), state, unknownAction), notAnAnswer, "an action MCP does not define"),
					() -> assertInvalidParams(client.retry(DELETE, confirmed(conversation), state, contentNotAnObject), notAnAnswer, "content that is not an object"),
					() -> assertNotNull(retrieve(bizId), "kept"));
		Map<String, Object> deleted = result(client.post(client.retry(DELETE, confirmed(conversation), state, accept(true))));
		assertEquals(Boolean.TRUE, structured(DELETE, deleted).get("deleted"), "the state was not used by the malformed retries");
	}

	/**
	 * Human Action, reached through Run Human's server change handler, is asked of the person through a form whose
	 * message names the action and whose field is titled with the record; the person's acceptance runs the held set
	 * once. A person who declines the button's Human Action is told nothing changed, naming the tool, and a client that
	 * cannot ask the person is refused {@code humanConfirmationRequired}.
	 */
	@Test
	void aHumanActionIsAskedOfThePersonThroughAForm() throws Exception {
		String conversation = gridFixture(client, "Mcp");
		Map<String, Object> setArgs = args(conversation, "binding", "runHuman", "value", Boolean.TRUE);
		Map<String, Object> asked = result(client.post(client.call("set", setArgs)));
		Object state = asked.get("requestState");
		Map<String, Object> accepted = structured("set", result(client.post(client.retry("set", setArgs, state, accept(true)))));
		Map<String, Object> actionArgs = args(c(accepted), "name", "HumanAction");
		Object actionState = result(client.post(client.call("action", actionArgs))).get("requestState");
		Map<String, Object> declined = refusal(result(client.post(client.retry("action", actionArgs, actionState, answer("decline", null)))));
		Map<String, Object> observed = ok("observe", args(c(accepted)));
		McpClient noElicitation = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE));
		String plain = gridFixture(noElicitation, "Plain");
		MockHttpServletResponse refused = noElicitation.post(noElicitation.call("set", args(plain, "binding", "runHuman", "value", Boolean.TRUE)));

		Map<?, ?> request = (Map<?, ?>) ((Map<?, ?>) asked.get("inputRequests")).get("confirm");
		Map<?, ?> params = (Map<?, ?>) request.get("params");
		Map<?, ?> schema = (Map<?, ?>) params.get("requestedSchema");
		Map<?, ?> field = (Map<?, ?>) ((Map<?, ?>) schema.get("properties")).get("confirm");
		assertAll(() -> assertEquals("input_required", asked.get("resultType")),
					() -> assertEquals("Run Human Action?", params.get("message")),
					() -> assertEquals("Agent Grid Fixture: Mcp", field.get("title")),
					() -> assertEquals("1", String.valueOf(value(accepted, "humanCount"))),
					() -> assertEquals(Boolean.TRUE, value(accepted, "runHuman")),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, declined.get("code")),
					() -> assertEquals("The person did not confirm the action, so nothing was changed", declined.get("message")),
					() -> assertEquals("1", String.valueOf(value(observed, "humanCount")), "the declined action did not run"),
					() -> assertHumanConfirmationRequired(refused, "no elicitation"));
	}

	/**
	 * Human Action, reached through the Lines grid's selected handler, is asked of the person through a form too: their
	 * decline runs nothing, and their acceptance of the select asked again runs the held select once.
	 */
	@Test
	void aGridsSelectedHandlerIsAskedOfThePersonThroughAForm() throws Exception {
		String conversation = gridFixture(client, "Selected");
		Map<String, Object> lined = ok("add", args(conversation, "binding", "lines"));
		Map<String, Object> lines = list(lined, "grids").stream()
											.filter(grid -> "lines".equals(grid.get("name")))
											.findFirst()
											.orElseThrow();
		String line = (String) list(lines, "rows").get(0).get("bizId");
		Map<String, Object> selectArgs = args(c(lined), "binding", "lines", "row", line);
		Map<String, Object> asked = result(client.post(client.call("select", selectArgs)));
		Map<String, Object> declined = refusal(result(client.post(client.retry("select", selectArgs, asked.get("requestState"), answer("decline", null)))));
		Object again = result(client.post(client.call("select", selectArgs))).get("requestState");
		Map<String, Object> accepted = structured("select", result(client.post(client.retry("select", selectArgs, again, accept(true)))));

		Map<?, ?> params = (Map<?, ?>) ((Map<?, ?>) ((Map<?, ?>) asked.get("inputRequests")).get("confirm")).get("params");
		assertAll(() -> assertEquals("input_required", asked.get("resultType")),
					() -> assertEquals("Run Human Action?", params.get("message")),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, declined.get("code")),
					() -> assertEquals("1", String.valueOf(value(accepted, "humanCount"))));
	}

	/**
	 * Restore on admin's Data Maintenance, tagged {@code human} and offered once a backup is selected in the Backups
	 * list grid (whose model has no filter), is asked of the person through a form even though the agent confirmed
	 * the view's own confirmation; the person's decline is answered {@code humanDeclined} and Restore (a Mockito mock
	 * here, with Restore's own policy) does not run; a client that cannot ask the person is refused
	 * {@code humanConfirmationRequired}. No Restore is ever confirmed here.
	 */
	@Test
	void restoreIsAskedOfThePersonAndNotRunWhenDeclined() throws Exception {
		Path directory = Path.of(Util.getBackupDirectory() + "backup_" + superUser.getCustomerName());
		Files.createDirectories(directory);
		Path backup = directory.resolve("mcp" + System.nanoTime() + ".zip");
		Files.write(backup, new byte[0]);
		ProvidedRepository repository = ProvidedRepositoryFactory.get();
		ProvidedRepository spied = spy(repository);
		Restore restore = mock(Restore.class);
		doCallRealMethod().when(restore).getAgentPolicy(); // its policy as Restore declares it
		doReturn(restore).when(spied).getServerSideAction(any(),
															argThat(document -> (document != null) && DataMaintenance.DOCUMENT_NAME.equals(document.getName())),
															eq("Restore"),
															anyBoolean());
		ProvidedRepositoryFactory.set(spied);
		try {
			UserExtension devOps = user("restoreAgent", AGENT_USER, "admin.DevOps");
			McpClient asker = new McpClient(superUser).token(issue(devOps, AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
			Map<String, Object> restoreArgs = args(selectedBackup(asker, backup), "name", "Restore", "confirmed", Boolean.TRUE);
			Map<String, Object> asked = result(asker.post(asker.call("action", restoreArgs)));
			Map<String, Object> declined = refusal(result(asker.post(asker.retry("action", restoreArgs, asked.get("requestState"), answer("decline", null)))));
			Map<String, Object> observed = result(asker.post(asker.call("observe", args((String) restoreArgs.get("c")))));
			McpClient noElicitation = new McpClient(superUser).token(issue(devOps, AgentTokens.WRITE_SCOPE));
			Map<String, Object> plainArgs = args(selectedBackup(noElicitation, backup), "name", "Restore", "confirmed", Boolean.TRUE);
			MockHttpServletResponse refused = noElicitation.post(noElicitation.call("action", plainArgs));

			Map<?, ?> request = (Map<?, ?>) ((Map<?, ?>) asked.get("inputRequests")).get("confirm");
			Map<?, ?> params = (Map<?, ?>) request.get("params");
			@SuppressWarnings("unchecked")
			Map<String, Object> structured = (Map<String, Object>) Objects.requireNonNull(observed.get("structuredContent"), observed.toString());
			assertAll(() -> assertEquals("input_required", asked.get("resultType")),
						() -> assertTrue(String.valueOf(params.get("message")).startsWith("Run Restore?"), String.valueOf(params.get("message"))),
						() -> assertEquals(McpServlet.HUMAN_DECLINED, declined.get("code")),
						() -> assertEquals(List.of(), list(structured, "messages"), "no message of a restore"),
						() -> verify(restore, never()).execute(any(), any()),
						() -> assertHumanConfirmationRequired(refused, "no elicitation"));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
			Files.deleteIfExists(backup);
		}
	}

	/**
	 * Every new tool answers structured content that its output schema, as {@code tools/list} gave it, accepts: rows
	 * are added through a grid and filled, paged with rows, selected, removed, zoomed into and out of, and the record
	 * saved with ok.
	 */
	@Test
	void theGridToolsAnswerWhatTheirSchemasSay() throws Exception {
		String conversation = gridFixture(client, "Schemas");
		String zoomed = c(ok("add", args(conversation, "binding", "rows")));
		zoomed = c(ok("set", args(zoomed, "binding", "name", "value", "A row")));
		Map<String, Object> out = ok("zoomOut", args(zoomed));
		Map<String, Object> paged = ok("rows", args(c(out), "binding", "rows", "limit", Integer.valueOf(10)));
		String row = (String) list(list(paged, "grids").get(0), "rows").get(0).get("bizId");
		Map<String, Object> selected = ok("select", args(c(paged), "binding", "rows", "row", row));
		Map<String, Object> in = ok("zoomIn", args(c(selected), "binding", "rows", "row", row));
		Map<String, Object> removed = ok("remove", args(c(in)));
		Map<String, Object> saved = ok("ok", args(c(removed)));

		assertAll(() -> assertEquals("1", String.valueOf(value(selected, "selectedCount"))),
					() -> assertEquals(row, in.get("bizId")),
					() -> assertEquals(Boolean.TRUE, saved.get("saved")),
					() -> assertNotNull(saved.get("bizId")));
	}

	/**
	 * Select with no row (a deselect) and a query of a menu's list of a list model, through the servlet, answer what
	 * their output schemas say: the deselect runs the grid's selected handler again, and the model's list names its
	 * model and its document.
	 */
	@Test
	void aDeselectAndAListModelsQueryAnswerWhatTheirSchemasSay() throws Exception {
		String conversation = gridFixture(client, "Deselect");
		String zoomed = c(ok("add", args(conversation, "binding", "rows")));
		Map<String, Object> out = ok("zoomOut", args(c(ok("set", args(zoomed, "binding", "name", "value", "A row")))));
		String row = (String) list(list(out, "grids").get(0), "rows").get(0).get("bizId");
		Map<String, Object> selected = ok("select", args(c(out), "binding", "rows", "row", row));
		Map<String, Object> deselected = ok("select", args(c(selected), "binding", "rows"));
		Map<String, Object> listed = ok("query", Map.of("module", KITCHEN_SINK, "document", "ConvertersFixture", "model", "ConvertersNumbersModel"));

		assertAll(() -> assertEquals("2", String.valueOf(value(deselected, "selectedCount"))),
					() -> assertEquals("ConvertersNumbersModel", listed.get("model")),
					() -> assertEquals("ConvertersFixture", listed.get("document")));
	}

	// harness

	/**
	 * Opens a new agent grid fixture with a client, names it, and returns the conversation.
	 */
	private static String gridFixture(McpClient opener, String name) throws Exception {
		Map<String, Object> opened = result(opener.post(opener.call("open", Map.of("module", KITCHEN_SINK, "document", "AgentGridFixture"))));
		@SuppressWarnings("unchecked")
		Map<String, Object> structured = (Map<String, Object>) Objects.requireNonNull(opened.get("structuredContent"), opened.toString());
		Map<String, Object> named = result(opener.post(opener.call("set", args(c(structured), "binding", "name", "value", name))));
		@SuppressWarnings("unchecked")
		Map<String, Object> namedStructured = (Map<String, Object>) Objects.requireNonNull(named.get("structuredContent"), named.toString());
		return c(namedStructured);
	}

	/**
	 * Opens admin's Data Maintenance with a client, selects a backup in its Backups list grid, and returns the
	 * conversation.
	 */
	private static String selectedBackup(McpClient opener, Path backup) throws Exception {
		Map<String, Object> opened = result(opener.post(opener.call("open", Map.of("module", "admin", "document", "DataMaintenance"))));
		@SuppressWarnings("unchecked")
		Map<String, Object> structured = (Map<String, Object>) Objects.requireNonNull(opened.get("structuredContent"), opened.toString());
		Map<String, Object> selected = result(opener.post(opener.call("select", args(c(structured), "binding", "BackupsModel",
																					"row", backup.getFileName().toString()))));
		assertEquals(Boolean.FALSE, selected.get("isError"), selected.toString());
		return c(structured);
	}

	/**
	 * Calls a tool with the write token, asserts it answered a result, checks the result against the tool's output
	 * schema, and returns the structured content.
	 */
	private Map<String, Object> ok(String tool, Map<String, Object> arguments) throws Exception {
		return structured(tool, result(client.post(client.call(tool, arguments))));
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
	 * Asserts an answer is a tool error, and returns its {@code error} object.
	 */
	private static Map<String, Object> refusal(MockHttpServletResponse response) throws Exception {
		return refusal(result(response));
	}

	/**
	 * Asserts a tool result is a tool error with no structured content, and returns its {@code error} object.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> refusal(Map<String, Object> result) throws Exception {
		assertEquals(Boolean.TRUE, result.get("isError"), result.toString());
		assertFalse(result.containsKey("structuredContent"), result.toString());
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
	 * Asserts a delete was refused {@code humanConfirmationRequired} as a tool error that carries only its code and
	 * message: no confirmation id, and no {@code requestState}.
	 */
	private static void assertHumanConfirmationRequired(MockHttpServletResponse response, String what) throws Exception {
		Map<String, Object> result = result(response);
		Map<String, Object> refusal = refusal(result);
		assertAll(() -> assertEquals("humanConfirmationRequired", refusal.get("code"), what),
					() -> assertEquals(List.of("code", "message"), new ArrayList<>(refusal.keySet()), what),
					() -> assertFalse(result.containsKey("requestState"), what),
					() -> assertFalse(McpClient.text(response).contains("requestState"), what));
	}

	/**
	 * Asserts a request is refused as invalid params, with status 200 and the message expected.
	 */
	private void assertInvalidParams(MockHttpServletRequest request, String message, String what) throws Exception {
		Map<String, Object> refused = error(client.post(request), HttpServletResponse.SC_OK, McpError.INVALID_PARAMS);
		assertEquals(message, refused.get("message"), what);
	}

	/**
	 * Opens a claim with a client, and returns its conversation.
	 */
	private static String opened(McpClient opener, String bizId) throws Exception {
		Map<String, Object> result = result(opener.post(opener.call("open", open(bizId))));
		assertEquals(Boolean.FALSE, result.get("isError"), result.toString());
		@SuppressWarnings("unchecked")
		Map<String, Object> structured = (Map<String, Object>) result.get("structuredContent");
		return c(structured);
	}

	/**
	 * Builds the arguments of an open of an agent fixture, new or by bizId.
	 */
	private static Map<String, Object> open(String bizId) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("module", KITCHEN_SINK);
		result.put("document", AGENT_FIXTURE);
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
	 * Builds the arguments of a confirmed delete.
	 */
	private static Map<String, Object> confirmed(String c) {
		return args(c, "confirmed", Boolean.TRUE);
	}

	/**
	 * Builds the inputResponses of a person who accepted the form, saying yes or no.
	 */
	private static Map<String, Object> accept(boolean yes) {
		return answer("accept", Map.of("confirm", Boolean.valueOf(yes)));
	}

	/**
	 * Builds the inputResponses of a person's answer to the form, with its content if there is any.
	 */
	private static Map<String, Object> answer(String action, Map<String, Object> content) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("action", action);
		if (content != null) {
			result.put("content", content);
		}
		return Map.of("confirm", result);
	}

	/**
	 * Returns an observation's conversation.
	 */
	private static String c(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get("c"), observation.toString());
	}

	/**
	 * Returns the names of the tools a {@code tools/list} result lists.
	 */
	private static List<String> names(Map<String, Object> result) {
		List<String> names = new ArrayList<>();
		for (Map<String, Object> tool : list(result, "tools")) {
			names.add((String) tool.get("name"));
		}
		return names;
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

	/**
	 * Returns an observed field's value; the field must be shown.
	 */
	private static Object value(Map<String, Object> observation, String binding) {
		return field(observation, binding).get("value");
	}

	/**
	 * Asserts a JSON number is a decimal of a value, at its scale.
	 */
	private static void assertDecimal(String expected, Object actual) {
		assertEquals(new BigDecimal(expected), new BigDecimal(String.valueOf(actual)), String.valueOf(actual));
	}

	/**
	 * Saves and commits an active, taxable category with a tax rate of 10%, for the conversations' own persistence to
	 * read.
	 */
	private static AgentFixtureCategory category(String name, AgentFixtureCategory.Kind kind) {
		AgentFixtureCategory result = AgentFixtureCategory.newInstance();
		result.setName(name);
		result.setKind(kind);
		result.setTaxRate(new Decimal5("0.10000"));
		result.setTaxable(Boolean.TRUE);
		result.setActive(Boolean.TRUE);
		return commit(result);
	}

	/**
	 * Saves and commits a travel claim of 22.00, for the conversations' own persistence to read.
	 */
	private static AgentFixture claim() {
		AgentFixture result = AgentFixture.newInstance();
		result.setKind(AgentFixture.Kind.travel);
		result.setCategory(category("Fares " + System.nanoTime(), AgentFixtureCategory.Kind.travel));
		result.setAmount(new Decimal2("22.00"));
		return commit(result);
	}

	/**
	 * Changes a claim's reference and commits, as another user's request would. Each change needs a reference of its
	 * own, as setting the one it has changes nothing.
	 */
	private static void changeElsewhere(String bizId, String reference) {
		AgentFixture claim = Objects.requireNonNull(CORE.getPersistence().retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId));
		claim.setReference(reference);
		commit(claim);
	}

	/**
	 * Retrieves a claim as it is committed.
	 *
	 * @return the claim, or {@code null} if it is not in the database
	 */
	private static AgentFixture retrieve(String bizId) {
		commit();
		return CORE.getPersistence().retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId);
	}
}
