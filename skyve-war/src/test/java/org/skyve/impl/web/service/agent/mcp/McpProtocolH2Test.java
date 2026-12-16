package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.BASIC_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.dataCode;
import static org.skyve.impl.web.service.agent.mcp.McpClient.error;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.servlet.http.HttpServletResponse;
import util.AbstractH2TestTruncate;

/**
 * Drives the real {@link McpServlet} through both eras of MCP with a token issued by
 * {@link org.skyve.impl.agent.AgentTokens}: a modern client with no {@code initialize}, a legacy client with one, the
 * request metadata headers (missing, mismatched, base64), versions the server does not speak, unknown methods and
 * tools, a tool's refusal as a tool result, and the rate limit as status 429.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpProtocolH2Test extends AbstractH2TestTruncate {
	private static final String DESCRIBE_SYSTEM = "describeSystem";
	private static final String SEARCH_METADATA = "searchMetadata";
	private static final String TOOLS_LIST = "tools/list";
	/** The agent rate limit's default, {@code agent.requestsPerMinute} when {@code skyve.json} does not set it. */
	private static final int REQUESTS_PER_MINUTE = 120;
	private static final String TTL_MS = "ttlMs";
	private static final String CACHE_SCOPE = "cacheScope";
	private static final String CALL = McpHeaders.TOOLS_CALL;
	private static final String RESULT_TYPE = "resultType";
	private static final String IS_ERROR = "isError";
	private static final String CONTENT = "content";
	private static final String STRUCTURED = "structuredContent";

	private User superUser;
	private Set<String> agentRoles;
	private boolean addedAgentRole;
	private String serverUrl;
	private McpClient client;

	@BeforeEach
	void switchAgentsOn() {
		superUser = CORE.getPersistence().getUser();
		agentRoles = ((CustomerImpl) superUser.getCustomer()).getAgentRoles();
		addedAgentRole = agentRoles.add(AGENT_USER);
		serverUrl = UtilImpl.SERVER_URL;
		UtilImpl.SERVER_URL = McpClient.SERVER_URL;
		client = new McpClient(superUser).token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
	}

	@AfterEach
	void switchAgentsOff() {
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			agentRoles.remove(AGENT_USER);
		}
		UtilImpl.SERVER_URL = serverUrl;
	}

	/**
	 * A 2026-07-28 client needs no {@code initialize}: discover, list and call, each result with its result type, and
	 * discover and list with the caching hints the revision requires (the TypeScript SDK's client refuses a list
	 * without them).
	 */
	@Test
	void aModernClientWorksWithoutInitialize() throws Exception {
		Map<String, Object> discover = result(client.post(client.modern("server/discover", Map.of())));
		Map<String, Object> tools = result(client.post(client.modern(TOOLS_LIST, Map.of())));
		MockHttpServletResponse callResponse = client.post(client.call(DESCRIBE_SYSTEM, Map.of()));
		Map<String, Object> call = result(callResponse);
		Map<String, Object> ping = result(client.post(client.modern("ping", Map.of())));

		Map<String, Object> structured = map(call.get(STRUCTURED));
		List<Map<String, Object>> content = list(call, CONTENT);
		assertAll(() -> assertEquals("complete", discover.get(RESULT_TYPE)),
					() -> assertEquals(McpHeaders.SUPPORTED_VERSIONS, discover.get("supportedVersions")),
					() -> assertEquals(Map.of("tools", Map.of(), "resources", Map.of()), discover.get("capabilities")),
					() -> assertEquals(Map.of("name", McpServlet.SERVER_NAME, "version", UtilImpl.SKYVE_VERSION),
										map(discover.get("_meta")).get("io.modelcontextprotocol/serverInfo")),
					() -> assertEquals(EXT.getAgentService().instructions(), discover.get("instructions")),
					() -> assertEquals(Long.valueOf(McpServlet.CACHE_MILLIS), discover.get(TTL_MS)),
					() -> assertEquals("public", discover.get(CACHE_SCOPE), "nothing in discover depends on the token"),
					() -> assertEquals("complete", tools.get(RESULT_TYPE)),
					() -> assertEquals(Long.valueOf(McpServlet.CACHE_MILLIS), tools.get(TTL_MS)),
					() -> assertEquals("private", tools.get(CACHE_SCOPE), "the tools follow the token"),
					() -> assertEquals(List.of(DESCRIBE_SYSTEM, "describeDocument", SEARCH_METADATA, "query", "searchTasks", "describeTask"), names(tools)),
					() -> assertEquals(Set.of("name", "title", "description", "inputSchema", "outputSchema", "annotations"), list(tools, "tools").get(0).keySet()),
					() -> assertEquals("complete", call.get(RESULT_TYPE)),
					() -> assertEquals(Boolean.FALSE, call.get(IS_ERROR)),
					() -> assertEquals("aliceAgent", map(structured.get("user")).get("name")),
					() -> assertEquals(1, content.size()),
					() -> assertEquals("text", content.get(0).get("type")),
					() -> assertEquals(structured, JSON.unmarshall((String) content.get(0).get("text"), Map.class), "the text mirrors the structured content"),
					() -> assertEquals("application/json", callResponse.getContentType().split(";")[0]),
					() -> assertTrue(String.valueOf(callResponse.getHeader("Cache-control")).contains("no-store")),
					() -> assertEquals(Map.of(RESULT_TYPE, "complete"), ping));
	}

	/**
	 * A 2025-11-25 client starts with {@code initialize}, sends {@code notifications/initialized}, and is served with
	 * no session and no result type.
	 */
	@Test
	void aLegacyClientWorks() throws Exception {
		MockHttpServletRequest initializeRequest = client.request(McpClient.json(legacyMessage(1, "initialize", initializeParams(McpHeaders.LATEST_LEGACY_VERSION))));
		MockHttpServletResponse initializeResponse = client.post(initializeRequest);
		Map<String, Object> initialize = result(initializeResponse);
		MockHttpServletRequest notification = client.request(McpClient.json(notification("notifications/initialized")));
		notification.addHeader(McpHeaders.PROTOCOL_VERSION, McpHeaders.LATEST_LEGACY_VERSION);
		MockHttpServletResponse notified = client.post(notification);
		Map<String, Object> tools = result(client.post(client.legacy(TOOLS_LIST, Map.of())));
		Map<String, Object> params = new LinkedHashMap<>();
		params.put("name", "query");
		params.put("arguments", Map.of("module", "admin", "query", "qEnabledReports"));
		Map<String, Object> call = result(client.post(client.legacy(CALL, params)));

		assertAll(() -> assertEquals(McpHeaders.LATEST_LEGACY_VERSION, initialize.get("protocolVersion")),
					() -> assertEquals(Map.of("tools", Map.of("listChanged", Boolean.FALSE), "resources", Map.of("subscribe", Boolean.FALSE, "listChanged", Boolean.FALSE)),
										initialize.get("capabilities")),
					() -> assertEquals(Map.of("name", McpServlet.SERVER_NAME, "version", UtilImpl.SKYVE_VERSION), initialize.get("serverInfo")),
					() -> assertEquals(EXT.getAgentService().instructions(), initialize.get("instructions")),
					() -> assertNull(initialize.get(RESULT_TYPE)),
					() -> assertNull(initializeResponse.getHeader("Mcp-Session-Id"), "no session is minted"),
					() -> assertNull(initializeRequest.getSession(false)),
					() -> assertEquals(HttpServletResponse.SC_ACCEPTED, notified.getStatus()),
					() -> assertEquals("", notified.getContentAsString()),
					() -> assertEquals(6, list(tools, "tools").size()),
					() -> assertNull(tools.get(RESULT_TYPE)),
					() -> assertEquals(Boolean.FALSE, call.get(IS_ERROR)),
					() -> assertEquals("ReportTemplate", map(call.get(STRUCTURED)).get("document"), "the Reports list (Tags are desktop only)"));
	}

	/**
	 * {@code initialize} answers the legacy version a client asks for, else the latest legacy version.
	 */
	@Test
	void initializeAnswersALegacyVersion() {
		assertAll(() -> assertEquals("2025-03-26", initialize("2025-03-26")),
					() -> assertEquals("2025-06-18", initialize("2025-06-18")),
					() -> assertEquals(McpHeaders.LATEST_LEGACY_VERSION, initialize(McpHeaders.MODERN_VERSION), "the modern version has no initialize"),
					() -> assertEquals(McpHeaders.LATEST_LEGACY_VERSION, initialize("1900-01-01")),
					() -> assertEquals(McpHeaders.LATEST_LEGACY_VERSION, initialize(null)));
	}

	@Test
	void aModernRequestsHeadersMustMatchItsBody() {
		MockHttpServletRequest noVersion = client.call(DESCRIBE_SYSTEM, Map.of());
		noVersion.removeHeader(McpHeaders.PROTOCOL_VERSION);
		MockHttpServletRequest wrongVersion = client.call(DESCRIBE_SYSTEM, Map.of());
		replace(wrongVersion, McpHeaders.PROTOCOL_VERSION, McpHeaders.LATEST_LEGACY_VERSION);
		MockHttpServletRequest noMethod = client.call(DESCRIBE_SYSTEM, Map.of());
		noMethod.removeHeader(McpHeaders.METHOD);
		MockHttpServletRequest wrongMethod = client.call(DESCRIBE_SYSTEM, Map.of());
		replace(wrongMethod, McpHeaders.METHOD, TOOLS_LIST);
		MockHttpServletRequest noName = client.call(DESCRIBE_SYSTEM, Map.of());
		noName.removeHeader(McpHeaders.NAME);
		MockHttpServletRequest wrongName = client.call(DESCRIBE_SYSTEM, Map.of());
		replace(wrongName, McpHeaders.NAME, SEARCH_METADATA);
		MockHttpServletRequest legacyClaimingModern = client.legacy(TOOLS_LIST, Map.of());
		replace(legacyClaimingModern, McpHeaders.PROTOCOL_VERSION, McpHeaders.MODERN_VERSION);

		assertAll(() -> assertMismatch(noVersion, "no MCP-Protocol-Version"),
					() -> assertMismatch(wrongVersion, "another MCP-Protocol-Version"),
					() -> assertMismatch(noMethod, "no Mcp-Method"),
					() -> assertMismatch(wrongMethod, "another Mcp-Method"),
					() -> assertMismatch(noName, "no Mcp-Name"),
					() -> assertMismatch(wrongName, "another Mcp-Name"),
					() -> assertMismatch(legacyClaimingModern, "the modern version header with no _meta version"));
	}

	/**
	 * {@code Mcp-Name} is compared after it is decoded from base64: the encoded name of the tool called is accepted, an
	 * encoded other name is not.
	 */
	@Test
	void aBase64McpNameIsDecoded() throws Exception {
		MockHttpServletRequest encoded = client.call(DESCRIBE_SYSTEM, Map.of());
		replace(encoded, McpHeaders.NAME, base64(DESCRIBE_SYSTEM));
		MockHttpServletRequest encodedOther = client.call(DESCRIBE_SYSTEM, Map.of());
		replace(encodedOther, McpHeaders.NAME, base64(SEARCH_METADATA));

		Map<String, Object> result = result(client.post(encoded));

		assertAll(() -> assertEquals(Boolean.FALSE, result.get(IS_ERROR)),
					() -> assertMismatch(encodedOther, "an encoded other name"));
	}

	@Test
	void aVersionTheServerDoesNotSpeakIsRefused() throws Exception {
		Map<String, Object> params = new LinkedHashMap<>();
		params.put("_meta", Map.of(McpHeaders.PROTOCOL_VERSION_META, "1900-01-01"));
		MockHttpServletRequest request = client.request(McpClient.json(legacyMessage(7, TOOLS_LIST, params)));
		request.addHeader(McpHeaders.PROTOCOL_VERSION, "1900-01-01");
		request.addHeader(McpHeaders.METHOD, TOOLS_LIST);

		MockHttpServletResponse response = client.post(request);

		Map<String, Object> error = error(response, HttpServletResponse.SC_BAD_REQUEST, McpError.UNSUPPORTED_PROTOCOL_VERSION);
		assertAll(() -> assertEquals(McpHeaders.SUPPORTED_VERSIONS, map(error.get("data")).get("supported")),
					() -> assertEquals("1900-01-01", map(error.get("data")).get("requested")),
					() -> assertEquals(Long.valueOf(7), McpClient.body(response).get("id")));
	}

	@Test
	void anUnknownMethodIsNotFound() throws Exception {
		Map<String, Object> error = error(client.post(client.modern("prompts/list", Map.of())), HttpServletResponse.SC_NOT_FOUND, McpError.METHOD_NOT_FOUND);

		assertEquals("Method not found", error.get("message"));
	}

	/**
	 * An unknown tool, a call with no tool, or arguments that are not an object, are protocol errors, answered 200.
	 */
	@Test
	void anUnknownToolOrBadArgumentsAreInvalidParams() {
		Map<String, Object> noName = new LinkedHashMap<>();
		noName.put("arguments", Map.of());
		MockHttpServletRequest noNameRequest = client.modern(CALL, noName);
		Map<String, Object> listArguments = new LinkedHashMap<>();
		listArguments.put("name", DESCRIBE_SYSTEM);
		listArguments.put("arguments", List.of());

		assertAll(() -> error(client.post(client.call("dropTables", Map.of())), HttpServletResponse.SC_OK, McpError.INVALID_PARAMS),
					() -> error(client.post(noNameRequest), HttpServletResponse.SC_BAD_REQUEST, McpError.HEADER_MISMATCH),
					() -> error(client.post(client.legacy(CALL, noName)), HttpServletResponse.SC_OK, McpError.INVALID_PARAMS),
					() -> error(client.post(client.modern(CALL, listArguments)), HttpServletResponse.SC_OK, McpError.INVALID_PARAMS));
	}

	/**
	 * A call with no arguments is a call with none; a tool's refusal is a tool result marked as an error, with the
	 * refusal's code and message as text and no structured content.
	 */
	@Test
	void aToolsRefusalIsAToolResult() throws Exception {
		Map<String, Object> params = new LinkedHashMap<>();
		params.put("name", DESCRIBE_SYSTEM);
		Map<String, Object> noArguments = result(client.post(client.modern(CALL, params)));
		Map<String, Object> refused = result(client.post(client.call("describeDocument", Map.of("module", "nonexistent", "document", "Nothing"))));

		Map<?, ?> text = JSON.unmarshall((String) list(refused, CONTENT).get(0).get("text"), Map.class);
		assertNotNull(text);
		Map<String, Object> error = map(text.get("error"));
		assertAll(() -> assertEquals(Boolean.FALSE, noArguments.get(IS_ERROR)),
					() -> assertEquals(Boolean.TRUE, refused.get(IS_ERROR)),
					() -> assertEquals("complete", refused.get(RESULT_TYPE)),
					() -> assertFalse(refused.containsKey(STRUCTURED)),
					() -> assertEquals(AgentRefusal.NOT_FOUND, error.get("code")),
					() -> assertFalse(String.valueOf(error.get("message")).isEmpty()));
	}

	/**
	 * Every authenticated request counts against the token's limit, whatever its method: the one after the limit
	 * answers 429 with {@code Retry-After} before its method runs; another token is not affected.
	 */
	@Test
	void theRequestOverTheRateLimitIsTooManyRequests() throws Exception {
		McpClient other = new McpClient(superUser).token(issue(user("bobAgent", AGENT_USER, BASIC_USER)));
		// a refusal of the tool counts as much as a result, and reads nothing
		Map<String, Object> tooShort = Map.of("text", "x");
		List<Integer> statuses = new ArrayList<>();
		for (int i = 0; i < REQUESTS_PER_MINUTE; i++) {
			MockHttpServletRequest request = switch (i % 3) {
				case 0 -> client.modern(McpServlet.PING, Map.of());
				case 1 -> client.modern(TOOLS_LIST, Map.of());
				default -> client.call(SEARCH_METADATA, tooShort);
			};
			statuses.add(Integer.valueOf(client.post(request).getStatus()));
		}
		MockHttpServletResponse over = client.post(client.modern(McpServlet.PING, Map.of()));
		MockHttpServletResponse otherResponse = other.post(other.call(SEARCH_METADATA, tooShort));

		Map<String, Object> error = error(over, 429, McpError.SERVER_ERROR);
		String retryAfter = Objects.requireNonNull(over.getHeader("Retry-After"));
		int seconds = Integer.parseInt(retryAfter);
		assertAll(() -> assertEquals(List.of(Integer.valueOf(HttpServletResponse.SC_OK)), statuses.stream().distinct().toList()),
					() -> assertEquals(AgentRefusal.RATE_LIMITED, dataCode(error)),
					() -> assertEquals(Long.valueOf(seconds), map(error.get("data")).get("retryAfterSeconds")),
					() -> assertTrue((seconds >= 1) && (seconds <= 60), retryAfter),
					() -> assertFalse(McpClient.body(over).containsKey("id"), "refused before the body is read"),
					() -> assertEquals(HttpServletResponse.SC_OK, otherResponse.getStatus(), "another token"));
	}

	/**
	 * Under a higher {@code agent.requestsPerMinute} the request after the default's 120 is answered, and the one after
	 * the setting's is refused 429: the limit is the setting's.
	 */
	@Test
	void aHigherSettingLetsMoreRequestsThrough() {
		int originalRequestsPerMinute = UtilImpl.AGENT_REQUESTS_PER_MINUTE;
		UtilImpl.AGENT_REQUESTS_PER_MINUTE = REQUESTS_PER_MINUTE + 1;
		try {
			List<Integer> statuses = new ArrayList<>();
			for (int i = 0; i <= REQUESTS_PER_MINUTE; i++) {
				statuses.add(Integer.valueOf(client.post(client.modern(McpServlet.PING, Map.of())).getStatus()));
			}
			MockHttpServletResponse over = client.post(client.modern(McpServlet.PING, Map.of()));

			assertAll(() -> assertEquals(REQUESTS_PER_MINUTE + 1, statuses.size()),
						() -> assertEquals(List.of(Integer.valueOf(HttpServletResponse.SC_OK)), statuses.stream().distinct().toList(),
											"the 121st request is answered"),
						() -> assertEquals(429, over.getStatus(), "the 122nd is refused"));
		}
		finally {
			UtilImpl.AGENT_REQUESTS_PER_MINUTE = originalRequestsPerMinute;
		}
	}

	/**
	 * A notification needs the token too; once authenticated it is accepted with no body.
	 */
	@Test
	void aNotificationIsAcceptedOnlyWithAToken() {
		MockHttpServletResponse accepted = client.post(client.request(McpClient.json(notification("notifications/cancelled"))));
		McpClient anonymous = new McpClient(superUser);
		MockHttpServletResponse refused = anonymous.post(anonymous.request(McpClient.json(notification("notifications/cancelled"))));

		assertAll(() -> assertEquals(HttpServletResponse.SC_ACCEPTED, accepted.getStatus()),
					() -> assertEquals(HttpServletResponse.SC_UNAUTHORIZED, refused.getStatus()),
					() -> assertFalse(McpClient.body(refused).containsKey("id")));
	}

	/**
	 * A notification is held to the request metadata headers as a request is: a modern one must send matching headers,
	 * and a legacy one's headers must match if it sends them; a refusal carries no id.
	 */
	@Test
	void aNotificationsHeadersAreCheckedBeforeItIsAccepted() {
		Map<String, Object> modern = notification("notifications/cancelled");
		modern.put("params", Map.of("_meta", Map.of(McpHeaders.PROTOCOL_VERSION_META, McpHeaders.MODERN_VERSION)));
		MockHttpServletRequest matching = client.request(McpClient.json(modern));
		matching.addHeader(McpHeaders.PROTOCOL_VERSION, McpHeaders.MODERN_VERSION);
		matching.addHeader(McpHeaders.METHOD, "notifications/cancelled");
		MockHttpServletRequest noHeaders = client.request(McpClient.json(modern));
		MockHttpServletRequest legacyOtherMethod = client.request(McpClient.json(notification("notifications/cancelled")));
		legacyOtherMethod.addHeader(McpHeaders.METHOD, "notifications/initialized");

		MockHttpServletResponse accepted = client.post(matching);
		MockHttpServletResponse refused = client.post(noHeaders);
		MockHttpServletResponse legacyRefused = client.post(legacyOtherMethod);

		assertAll(() -> assertEquals(HttpServletResponse.SC_ACCEPTED, accepted.getStatus(), "matching headers"),
					() -> assertEquals(Long.valueOf(McpError.HEADER_MISMATCH), map(McpClient.body(refused).get("error")).get("code"), "a modern one with none"),
					() -> assertFalse(McpClient.body(refused).containsKey("id")),
					() -> assertEquals(HttpServletResponse.SC_BAD_REQUEST, legacyRefused.getStatus(), "a legacy one with another method"));
	}

	/**
	 * Initializes with a requested protocol version and returns the one answered.
	 */
	private Object initialize(String requested) throws Exception {
		return result(client.post(client.request(McpClient.json(legacyMessage(1, "initialize", initializeParams(requested)))))).get("protocolVersion");
	}

	/**
	 * Builds the params of {@code initialize}.
	 */
	private static Map<String, Object> initializeParams(String version) {
		Map<String, Object> result = new LinkedHashMap<>();
		if (version != null) {
			result.put("protocolVersion", version);
		}
		result.put("capabilities", Map.of());
		result.put("clientInfo", Map.of("name", "McpProtocolH2Test", "version", "1.0.0"));
		return result;
	}

	/**
	 * Builds a request with an id and params, as written.
	 */
	private static Map<String, Object> legacyMessage(long id, String method, Map<String, Object> params) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("jsonrpc", "2.0");
		result.put("id", Long.valueOf(id));
		result.put("method", method);
		result.put("params", params);
		return result;
	}

	/**
	 * Builds a notification.
	 */
	private static Map<String, Object> notification(String method) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("jsonrpc", "2.0");
		result.put("method", method);
		return result;
	}

	/**
	 * Asserts a request is refused as a header mismatch.
	 */
	private void assertMismatch(MockHttpServletRequest request, String what) throws Exception {
		MockHttpServletResponse response = client.post(request);
		assertEquals(HttpServletResponse.SC_BAD_REQUEST, response.getStatus(), what);
		assertEquals(Long.valueOf(McpError.HEADER_MISMATCH), map(McpClient.body(response).get("error")).get("code"), what);
	}

	/**
	 * Replaces a header's value.
	 */
	private static void replace(MockHttpServletRequest request, String name, String value) {
		request.removeHeader(name);
		request.addHeader(name, value);
	}

	/**
	 * Encodes a header value in MCP's base64 form.
	 */
	private static String base64(String value) {
		return "=?base64?" + Base64.getEncoder().encodeToString(value.getBytes(StandardCharsets.UTF_8)) + "?=";
	}

	/**
	 * Returns the tools' names, in order.
	 */
	private static List<String> names(Map<String, Object> tools) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> tool : list(tools, "tools")) {
			result.add((String) tool.get("name"));
		}
		return result;
	}

	/**
	 * Returns a JSON object.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Object value) {
		return (Map<String, Object>) Objects.requireNonNull(value);
	}
}
