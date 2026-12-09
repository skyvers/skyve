package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

import java.io.UnsupportedEncodingException;
import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.servlet.http.HttpServletResponse;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.UserRole;

/**
 * Talks to a real {@link McpServlet} as an MCP client would, with Spring's mock requests: builds JSON-RPC requests of
 * either era with their request metadata headers and a bearer token, posts them, and reads the answers. Also makes the
 * users and tokens the tests need, committed to H2 so that the service's own connections see them.
 *
 * <p>Each request rolls back and closes the thread's persistence, so the client gives the thread a persistence for the
 * test's user again, begun, after each one.
 *
 * <p>Each client's requests come from a remote address of its own, so that the failed authentications one test counts
 * never throttle another's. A modern request declares the client capabilities set with {@link #capabilities(Map)}.
 */
final class McpClient {
	/** The URL the tests give the server, whose origin a request may send. */
	static final String SERVER_URL = "http://localhost:8080/skyve";
	/** The H2 tests' customer. */
	static final String CUSTOMER = "bizhub";
	/** The role that lets a user use agents, once the customer lists it in its agent roles. */
	static final String AGENT_USER = "admin.AgentUser";
	/** A role with lists to read. */
	static final String BASIC_USER = "admin.BasicUser";
	/** What the tests call their token. */
	static final String TOKEN_NAME = "Claude Code";

	/** The last remote address given to a client; each client's requests come from an address of its own. */
	private static final AtomicInteger LAST_ADDRESS = new AtomicInteger();

	/** The test's own user, whom the thread's persistence is given back after each request. */
	private final User testUser;
	/**
	 * The remote address the requests come from, the client's own, so that the failed authentications one test
	 * counts against its address never throttle another test's requests.
	 */
	private final String remoteAddress;
	/** The client capabilities a modern request declares in its {@code _meta}. */
	private Map<String, Object> capabilities = Map.of();
	/** The bearer token the requests carry, or {@code null} for none. */
	private String token;
	/** The id of the next request. */
	private long nextId = 1;

	/**
	 * Creates a client with no token.
	 *
	 * @param testUser the user to give the thread's persistence after each request
	 */
	McpClient(User testUser) {
		this.testUser = testUser;
		int address = LAST_ADDRESS.incrementAndGet();
		remoteAddress = "10.0." + (address / 250) + '.' + ((address % 250) + 1);
	}

	/**
	 * Returns the remote address the client's requests come from.
	 */
	String remoteAddress() {
		return remoteAddress;
	}

	/**
	 * Sets the client capabilities that modern requests declare from now on, such as form elicitation.
	 *
	 * @param clientCapabilities the capabilities
	 * @return this client
	 */
	McpClient capabilities(Map<String, Object> clientCapabilities) {
		capabilities = clientCapabilities;
		return this;
	}

	/**
	 * Sets the bearer token the requests carry.
	 *
	 * @param bearerToken the token, or {@code null} for none
	 * @return this client
	 */
	McpClient token(String bearerToken) {
		token = bearerToken;
		return this;
	}

	/**
	 * Builds a security user with roles, saves and commits it.
	 */
	static UserExtension user(String userName, String... roleNames) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setUserName(userName);
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		for (String roleName : roleNames) {
			UserRole role = UserRole.newInstance();
			role.setRoleName(roleName);
			result.addRolesElement(role);
		}
		return commit(result);
	}

	/**
	 * Saves and commits a bean, so that the service's own connections see it, and begins again.
	 */
	static <T extends PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		commit();
		return result;
	}

	/**
	 * Commits what was done, and begins again.
	 */
	static void commit() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * Issues a token to a committed user, as the user would, and commits it.
	 */
	static String issue(UserExtension user) {
		return issue(user, AgentTokens.READ_SCOPE);
	}

	/**
	 * Issues a token of a scope ({@link AgentTokens#READ_SCOPE} or {@link AgentTokens#WRITE_SCOPE}) to a committed user,
	 * as the user would, and commits it.
	 */
	static String issue(UserExtension user, String scope) {
		User resolved = ProvidedRepositoryFactory.getNullSafe().retrieveUser(CUSTOMER + '/' + user.getUserName());
		assertNotNull(resolved);
		String result = AgentTokens.issue(resolved, TOKEN_NAME, 30, scope).token();
		commit();
		return result;
	}

	/**
	 * Builds a modern request: its version in {@code _meta}, and the three request metadata headers.
	 */
	MockHttpServletRequest modern(String method, Map<String, Object> params) {
		Map<String, Object> withMeta = new LinkedHashMap<>(params);
		Map<String, Object> meta = new LinkedHashMap<>();
		meta.put(McpHeaders.PROTOCOL_VERSION_META, McpHeaders.MODERN_VERSION);
		meta.put("io.modelcontextprotocol/clientInfo", Map.of("name", "McpClient", "version", "1.0.0"));
		meta.put("io.modelcontextprotocol/clientCapabilities", capabilities);
		withMeta.put("_meta", meta);
		MockHttpServletRequest result = request(json(request(method, withMeta)));
		result.addHeader(McpHeaders.PROTOCOL_VERSION, McpHeaders.MODERN_VERSION);
		result.addHeader(McpHeaders.METHOD, method);
		if (McpHeaders.TOOLS_CALL.equals(method)) {
			result.addHeader(McpHeaders.NAME, String.valueOf(params.get("name")));
		}
		return result;
	}

	/**
	 * Builds a legacy request, as a client after {@code initialize} sends it: the version header and nothing more.
	 */
	MockHttpServletRequest legacy(String method, Map<String, Object> params) {
		MockHttpServletRequest result = request(json(request(method, params)));
		result.addHeader(McpHeaders.PROTOCOL_VERSION, McpHeaders.LATEST_LEGACY_VERSION);
		return result;
	}

	/**
	 * Builds a modern {@code tools/call}.
	 */
	MockHttpServletRequest call(String tool, Map<String, Object> arguments) {
		Map<String, Object> params = new LinkedHashMap<>();
		params.put("name", tool);
		params.put("arguments", arguments);
		return modern(McpHeaders.TOOLS_CALL, params);
	}

	/**
	 * Builds a modern {@code tools/call} that retries a call answered {@code input_required}: the same tool and
	 * arguments, the server's {@code requestState}, and the client's answers to its input requests.
	 */
	MockHttpServletRequest retry(String tool, Map<String, Object> arguments, Object requestState, Object inputResponses) {
		Map<String, Object> params = new LinkedHashMap<>();
		params.put("name", tool);
		params.put("arguments", arguments);
		params.put("requestState", requestState);
		params.put("inputResponses", inputResponses);
		return modern(McpHeaders.TOOLS_CALL, params);
	}

	/**
	 * Builds a JSON-RPC request with the next id.
	 */
	private Map<String, Object> request(String method, Map<String, Object> params) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("jsonrpc", "2.0");
		result.put("id", Long.valueOf(nextId++));
		result.put("method", method);
		result.put("params", params);
		return result;
	}

	/**
	 * Writes a message as JSON.
	 */
	static String json(Map<String, Object> message) {
		return JSON.marshall(message);
	}

	/**
	 * Builds a POST to {@code /mcp} with a body, carrying the token if there is one, and no session.
	 */
	MockHttpServletRequest request(String body) {
		MockHttpServletRequest result = new MockHttpServletRequest("POST", "/mcp");
		result.setRemoteAddr(remoteAddress);
		result.setContentType("application/json");
		result.addHeader("Accept", "application/json, text/event-stream");
		if (token != null) {
			result.addHeader("Authorization", "Bearer " + token);
		}
		result.setContent(body.getBytes(StandardCharsets.UTF_8));
		return result;
	}

	/**
	 * Posts a request to a new servlet, and gives the thread's persistence back to the test.
	 */
	MockHttpServletResponse post(MockHttpServletRequest request) {
		MockHttpServletResponse result = new MockHttpServletResponse();
		try {
			new McpServlet().doPost(request, result);
		}
		finally {
			AbstractPersistence p = AbstractPersistence.get();
			p.setUser(testUser);
			p.begin();
		}
		return result;
	}

	/**
	 * Asserts the answer is 200 with a JSON-RPC result, and returns the result.
	 */
	@SuppressWarnings("unchecked")
	static Map<String, Object> result(MockHttpServletResponse response) throws Exception {
		Map<String, Object> body = body(response);
		assertEquals(HttpServletResponse.SC_OK, response.getStatus(), body.toString());
		assertEquals("2.0", body.get("jsonrpc"));
		assertNull(body.get("error"), body.toString());
		return (Map<String, Object>) Objects.requireNonNull(body.get("result"), body.toString());
	}

	/**
	 * Asserts the answer is a JSON-RPC error with a status and code, and returns the error object.
	 */
	@SuppressWarnings("unchecked")
	static Map<String, Object> error(MockHttpServletResponse response, int status, int code) throws Exception {
		Map<String, Object> body = body(response);
		assertEquals(status, response.getStatus(), body.toString());
		Map<String, Object> error = (Map<String, Object>) body.get("error");
		assertNotNull(error, body.toString());
		assertEquals(Long.valueOf(code), error.get("code"), body.toString());
		return error;
	}

	/**
	 * Returns the {@code data.code} of a JSON-RPC error.
	 */
	@SuppressWarnings("unchecked")
	static Object dataCode(Map<String, Object> error) {
		return ((Map<String, Object>) Objects.requireNonNull(error.get("data"), error.toString())).get("code");
	}

	/**
	 * Reads an answer's JSON object.
	 */
	@SuppressWarnings("unchecked")
	static Map<String, Object> body(MockHttpServletResponse response) throws Exception {
		String text = text(response);
		Map<?, ?> result = Objects.requireNonNull(JSON.unmarshall(text, Map.class), text);
		return (Map<String, Object>) result;
	}

	/**
	 * Returns an answer's body as text.
	 */
	static String text(MockHttpServletResponse response) throws UnsupportedEncodingException {
		return response.getContentAsString();
	}

	/**
	 * Returns a list in a map.
	 */
	@SuppressWarnings("unchecked")
	static List<Map<String, Object>> list(Map<String, Object> map, String key) {
		return (List<Map<String, Object>>) Objects.requireNonNull(map.get(key), key);
	}
	/**
	 * Asserts that a value read from an answer's JSON (maps, lists, strings, {@code Long} and {@code BigDecimal}
	 * numbers, booleans) matches a tool's schema, as a client checks {@code structuredContent} against the tool's
	 * {@code outputSchema}: {@code type}, {@code properties}, {@code required}, {@code additionalProperties},
	 * {@code items}, {@code enum} and {@code maxItems}. A schema with no type allows anything.
	 */
	static void assertValid(Object value, Map<?, ?> schema, String path) {
		Object type = schema.get("type");
		if (type == null) {
			return;
		}
		switch ((String) type) {
			case "object" -> assertValidObject(assertInstanceOf(Map.class, value, path), schema, path);
			case "array" -> {
				List<?> items = assertInstanceOf(List.class, value, path);
				Object maxItems = schema.get("maxItems");
				assertTrue((maxItems == null) || (items.size() <= ((Number) maxItems).intValue()), path + ": too many items");
				for (int i = 0; i < items.size(); i++) {
					assertValid(items.get(i), (Map<?, ?>) schema.get("items"), path + '[' + i + ']');
				}
			}
			case "string" -> {
				String string = assertInstanceOf(String.class, value, path);
				Object values = schema.get("enum");
				assertTrue((values == null) || ((List<?>) values).contains(string), path + ": " + string + " is not one of " + values);
			}
			case "integer" -> assertInstanceOf(Long.class, value, path);
			case "number" -> assertInstanceOf(Number.class, value, path);
			case "boolean" -> assertInstanceOf(Boolean.class, value, path);
			default -> fail(path + ": unknown type " + type);
		}
	}

	/**
	 * Asserts that an object has its schema's required properties, no others if none are allowed, and that each
	 * property matches its schema.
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
