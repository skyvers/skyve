package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.BASIC_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.commit;
import static org.skyve.impl.web.service.agent.mcp.McpClient.dataCode;
import static org.skyve.impl.web.service.agent.mcp.McpClient.error;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;

import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentService;
import org.skyve.agent.AgentTool;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.impl.web.service.agent.DefaultAgentService;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;
import org.springframework.mock.web.DelegatingServletInputStream;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.mock.web.MockHttpSession;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.ServletInputStream;
import jakarta.servlet.http.HttpServletResponse;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.DataGroup;
import util.AbstractH2TestTruncate;

/**
 * Drives the real {@link McpServlet} for what surrounds the protocol: the switch and the token (401 and 403 with
 * their challenges), the {@code Origin}, malformed bodies, {@code GET} and {@code DELETE}, that no HTTP session is
 * created or read, that a tool call is rolled back, that a failure answers a reference and not its message, that a
 * refusal's detail never replaces its code or message, that an address that fails authentication too often is refused
 * before its token is looked up, and that web.xml declares the servlet at {@code /mcp}. Tokens are issued by
 * {@link org.skyve.impl.agent.AgentTokens} to users committed to H2, in a customer that lists {@code admin.AgentUser}
 * in its agent roles.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class McpServletH2Test extends AbstractH2TestTruncate {
	/** Set when {@link Instantiated} is made, which no request may do. */
	static final AtomicBoolean INSTANTIATED = new AtomicBoolean();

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
		client = new McpClient(superUser);
		INSTANTIATED.set(false);
	}

	@AfterEach
	void switchAgentsOff() {
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			agentRoles.remove(AGENT_USER);
		}
		UtilImpl.SERVER_URL = serverUrl;
		// a test may have made a public user, which the truncate removes
		ProvidedRepositoryFactory.getNullSafe().resetPublicUserName(CUSTOMER);
	}

	@Test
	void aGoodTokenListsTheTools() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));

		Map<String, Object> result = result(client.post(client.modern("tools/list", Map.of())));

		List<String> names = new ArrayList<>();
		for (Map<String, Object> tool : list(result, "tools")) {
			names.add((String) tool.get("name"));
		}
		assertEquals(List.of("describeSystem", "describeDocument", "searchMetadata", "query", "searchTasks", "describeTask"), names);
	}

	@Test
	void noBearerTokenIsChallenged() {
		String token = issue(user("aliceAgent", AGENT_USER, BASIC_USER));
		MockHttpServletRequest basic = client.modern("tools/list", Map.of());
		basic.addHeader("Authorization", "Basic " + token);
		MockHttpServletRequest query = client.modern("tools/list", Map.of());
		query.setQueryString("access_token=" + token);
		query.addParameter("access_token", token);
		query.addParameter("token", token);

		assertAll(() -> assertChallenged(client.post(client.modern("tools/list", Map.of())), McpServlet.CHALLENGE),
					() -> assertChallenged(client.post(basic), McpServlet.CHALLENGE),
					() -> assertChallenged(client.post(query), McpServlet.CHALLENGE));
	}

	@Test
	void anUnknownMalformedExpiredOrRevokedTokenIsRefused() {
		UserExtension alice = user("aliceAgent", AGENT_USER, BASIC_USER);
		String token = issue(alice);
		String unknown = token.substring(0, token.length() - 1) + (token.endsWith("A") ? 'B' : 'A');

		MockHttpServletResponse good = client.token(token).post(client.modern("ping", Map.of()));
		MockHttpServletResponse unknownResponse = client.token(unknown).post(client.modern("ping", Map.of()));
		MockHttpServletResponse malformed = client.token("skyve_short").post(client.modern("ping", Map.of()));
		CORE.getPersistence().newSQL("update ADM_AgentToken set expires = :past")
								.putParameter("past", new Timestamp(System.currentTimeMillis() - 1000L))
								.execute();
		commit();
		MockHttpServletResponse expired = client.token(token).post(client.modern("ping", Map.of()));
		String second = issue(alice);
		CORE.getPersistence().newSQL("delete from ADM_AgentToken").execute();
		commit();
		MockHttpServletResponse revoked = client.token(second).post(client.modern("ping", Map.of()));

		assertAll(() -> assertEquals(HttpServletResponse.SC_OK, good.getStatus(), "the token works first"),
					() -> assertChallenged(unknownResponse, McpServlet.INVALID_TOKEN_CHALLENGE),
					() -> assertChallenged(malformed, McpServlet.INVALID_TOKEN_CHALLENGE),
					() -> assertChallenged(expired, McpServlet.INVALID_TOKEN_CHALLENGE),
					() -> assertChallenged(revoked, McpServlet.INVALID_TOKEN_CHALLENGE));
	}

	@Test
	void anInactiveUsersTokenIsRefused() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		CORE.getPersistence().newSQL("update ADM_SecurityUser set inactive = true").execute();
		commit();

		assertChallenged(client.post(client.modern("ping", Map.of())), McpServlet.INVALID_TOKEN_CHALLENGE);
	}

	/**
	 * The token works, then the user loses the agent role: the same token answers 403 on the next request.
	 */
	@Test
	void aUserWhoLosesTheAgentRoleIsForbidden() {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		MockHttpServletResponse before = client.post(client.modern("ping", Map.of()));
		CORE.getPersistence().newSQL("delete from ADM_SecurityUserRole where roleName = :role")
								.putParameter("role", AGENT_USER, false)
								.execute();
		commit();

		MockHttpServletResponse after = client.post(client.modern("ping", Map.of()));

		assertAll(() -> assertEquals(HttpServletResponse.SC_OK, before.getStatus()),
					() -> assertForbidden(after));
	}

	/**
	 * A customer that lists no agent roles refuses every request of its users, even one with a token row.
	 */
	@Test
	void aCustomerWithAgentsSwitchedOffIsForbidden() {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		agentRoles.remove(AGENT_USER);

		assertAll(() -> assertForbidden(client.post(client.modern("tools/list", Map.of()))),
					() -> assertForbidden(client.post(client.call("describeSystem", Map.of()))));
	}

	@Test
	void thePublicUsersTokenIsForbidden() throws Exception {
		UserExtension alice = user("aliceAgent", AGENT_USER, BASIC_USER);
		client.token(issue(alice));
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		commit(configuration);
		CORE.getPersistence().newSQL("update ADM_Configuration set publicUser_id = :id")
								.putParameter("id", alice.getBizId(), false)
								.execute();
		commit();
		ProvidedRepositoryFactory.getNullSafe().resetPublicUserName(CUSTOMER);

		assertForbidden(client.post(client.modern("ping", Map.of())));
	}

	/**
	 * A foreign origin is refused before anything else, with a JSON-RPC error that has no id; no origin, and the
	 * server's own, are let through.
	 */
	@Test
	void aForeignOriginIsForbidden() {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		MockHttpServletRequest foreign = client.modern("ping", Map.of());
		foreign.addHeader("Origin", "https://example.com");
		MockHttpServletRequest own = client.modern("ping", Map.of());
		own.addHeader("Origin", "http://localhost:8080");
		MockHttpServletRequest foreignWithoutToken = new McpClient(superUser).request("not even JSON");
		foreignWithoutToken.addHeader("Origin", "http://evil.localhost:8080");

		MockHttpServletResponse foreignResponse = client.post(foreign);
		MockHttpServletResponse ownResponse = client.post(own);
		MockHttpServletResponse firstResponse = client.post(foreignWithoutToken);

		assertAll(() -> assertEquals(McpServlet.FORBIDDEN_ORIGIN, dataCode(error(foreignResponse, HttpServletResponse.SC_FORBIDDEN, McpError.SERVER_ERROR))),
					() -> assertFalse(McpClient.body(foreignResponse).containsKey("id"), "no id"),
					() -> assertEquals(HttpServletResponse.SC_OK, ownResponse.getStatus()),
					() -> assertEquals(McpServlet.FORBIDDEN_ORIGIN, dataCode(error(firstResponse, HttpServletResponse.SC_FORBIDDEN, McpError.SERVER_ERROR)), "before the body and the token"));
	}

	@Test
	void aBodyThatIsNotOneJsonRpcMessageIsRefused() {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		String ping = McpClient.json(Map.of("jsonrpc", "2.0", "id", Long.valueOf(1), "method", "ping"));
		String large = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"params\":{\"x\":\"" + "x".repeat(McpServlet.MAXIMUM_BODY_BYTES) + "\"}}";

		assertAll(() -> {
						Map<?, ?> refusal = (Map<?, ?>) McpClient.body(client.post(client.request("[" + ping + "]"))).get("error");
						assertEquals(Long.valueOf(McpError.INVALID_REQUEST), refusal.get("code"), "a batch");
						assertTrue(String.valueOf(refusal.get("message")).startsWith("Batches are not supported"), "a batch is named as one");
					},
					() -> assertRefused("not JSON", McpError.PARSE_ERROR, "not JSON"),
					() -> assertRefused(ping + " trailing", McpError.PARSE_ERROR, "text after the message"),
					() -> assertRefused(ping + " " + ping, McpError.PARSE_ERROR, "two messages"),
					() -> assertRefused("{\"jsonrpc\":\"2.0\",\"id\":99999999999999999999,\"method\":\"ping\"}", McpError.INVALID_REQUEST, "an id beyond a long"),
					() -> assertRefused("{\"jsonrpc\":\"2.0\",\"id\":1.5,\"method\":\"ping\"}", McpError.INVALID_REQUEST, "an id with a fraction"),
					() -> assertRefused(large, McpError.INVALID_REQUEST, "over 64 KiB"),
					() -> assertRefused("42", McpError.INVALID_REQUEST, "a number"),
					() -> assertRefused("{\"jsonrpc\":\"1.0\",\"id\":1,\"method\":\"ping\"}", McpError.INVALID_REQUEST, "another JSON-RPC"),
					() -> assertRefused("{\"id\":1,\"method\":\"ping\"}", McpError.INVALID_REQUEST, "no jsonrpc"),
					() -> assertRefused("{\"jsonrpc\":\"2.0\",\"id\":1}", McpError.INVALID_REQUEST, "no method"),
					() -> assertRefused("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":7}", McpError.INVALID_REQUEST, "a method that is not a string"),
					() -> assertRefused("{\"jsonrpc\":\"2.0\",\"id\":null,\"method\":\"ping\"}", McpError.INVALID_REQUEST, "a null id"),
					() -> assertRefused("{\"jsonrpc\":\"2.0\",\"id\":{},\"method\":\"ping\"}", McpError.INVALID_REQUEST, "an object id"),
					() -> assertRefused("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"params\":[]}", McpError.INVALID_REQUEST, "params that are not an object"),
					() -> assertEquals(HttpServletResponse.SC_OK, client.post(client.request(ping + " \n")).getStatus(), "the same ping, alone"),
					() -> assertEquals(HttpServletResponse.SC_OK, client.post(client.request("{\"jsonrpc\":\"2.0\",\"id\":\"a}b\\\"}\",\"method\":\"ping\"}")).getStatus(), "brackets and quotes in a string"));
	}

	/**
	 * A body whose first key is {@code class} is read as plain JSON: the class it names is never made, and the request
	 * is answered as any other.
	 */
	@Test
	void aClassKeyInTheBodyMakesNoObject() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		String body = "{\"class\":\"" + Instantiated.class.getName() + "\",\"jsonrpc\":\"2.0\",\"id\":\"a\",\"method\":\"ping\"," +
						"\"params\":{\"class\":\"" + Instantiated.class.getName() + "\"}}";

		Map<String, Object> result = result(client.post(client.request(body)));

		assertAll(() -> assertEquals(Map.of(), result),
					() -> assertFalse(INSTANTIATED.get(), "the class is not made"));
	}

	@Test
	void getAndDeleteAreNotAllowed() {
		MockHttpServletResponse get = new MockHttpServletResponse();
		new McpServlet().doGet(new MockHttpServletRequest("GET", "/mcp"), get);
		MockHttpServletResponse delete = new MockHttpServletResponse();
		new McpServlet().doDelete(new MockHttpServletRequest("DELETE", "/mcp"), delete);

		assertAll(() -> assertEquals(HttpServletResponse.SC_METHOD_NOT_ALLOWED, get.getStatus()),
					() -> assertEquals("POST", get.getHeader("Allow")),
					() -> assertEquals(HttpServletResponse.SC_METHOD_NOT_ALLOWED, delete.getStatus()),
					() -> assertEquals("POST", delete.getHeader("Allow")));
	}

	/**
	 * No request creates a session, whatever it answers; a session the request carries, with a signed-in user, neither
	 * authenticates it nor is touched.
	 */
	@Test
	void noSessionIsCreatedAndASessionIsIgnored() {
		String token = issue(user("aliceAgent", AGENT_USER, BASIC_USER));
		MockHttpServletRequest call = client.token(token).call("describeSystem", Map.of());
		MockHttpServletRequest refused = new McpClient(superUser).modern("ping", Map.of());
		MockHttpSession session = new MockHttpSession();
		session.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, superUser);
		MockHttpServletRequest withSession = new McpClient(superUser).modern("tools/list", Map.of());
		withSession.setSession(session);

		MockHttpServletResponse callResponse = client.post(call);
		MockHttpServletResponse refusedResponse = client.post(refused);
		MockHttpServletResponse sessionResponse = client.post(withSession);

		assertAll(() -> assertEquals(HttpServletResponse.SC_OK, callResponse.getStatus()),
					() -> assertNull(call.getSession(false), "a tool call"),
					() -> assertChallenged(refusedResponse, McpServlet.CHALLENGE),
					() -> assertNull(refused.getSession(false), "a refusal"),
					() -> assertChallenged(sessionResponse, McpServlet.CHALLENGE),
					() -> assertSame(session, withSession.getSession(false)),
					() -> assertEquals(List.of(WebContext.USER_SESSION_ATTRIBUTE_NAME), attributeNames(session), "the session is untouched"),
					() -> assertFalse(session.isInvalid()));
	}

	/**
	 * A tool call ends in a rollback: what anything it reaches saves is not kept, and the call is answered.
	 */
	@Test
	void aToolCallIsRolledBack() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		AgentServiceStaticSingleton.set(new WritingService(superUser));

		Map<String, Object> result = result(client.post(client.call("describeSystem", Map.of())));
		Number groups = CORE.getPersistence().newSQL("select count(*) from ADM_DataGroup").scalarResult(Number.class);

		assertAll(() -> assertEquals(Boolean.FALSE, result.get("isError")),
					() -> assertEquals(0, (groups == null) ? -1 : groups.intValue(), "nothing the call saved is kept"));
	}

	/**
	 * An unexpected failure answers 500 with a reference, never the failure's message; a failure that Skyve logs as a
	 * user's message, with no reference, answers 500 with neither.
	 */
	@Test
	void aFailureAnswersAReferenceAndNotItsMessage() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		AgentServiceStaticSingleton.set(new FailingService(new IllegalStateException(FailingService.SECRET), false));
		MockHttpServletResponse response = client.post(client.call("describeSystem", Map.of()));
		AgentServiceStaticSingleton.set(new FailingService(new ValidationException(FailingService.SECRET), false));
		MockHttpServletResponse messageResponse = client.post(client.call("describeSystem", Map.of()));

		Map<String, Object> error = error(response, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, McpError.INTERNAL_ERROR);
		String message = (String) error.get("message");
		Map<String, Object> messageError = error(messageResponse, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, McpError.INTERNAL_ERROR);
		assertAll(() -> assertTrue(message.startsWith("The request failed. Reference: "), message),
					() -> assertFalse(McpClient.text(response).contains(FailingService.SECRET), "the failure's message"),
					() -> assertEquals("The request failed", messageError.get("message")),
					() -> assertFalse(McpClient.text(messageResponse).contains(FailingService.SECRET), "the message's text"));
	}

	/**
	 * A refusal's detail is added to the tool error after its code and message, and never replaces either.
	 */
	@Test
	void aRefusalsDetailNeverReplacesItsCodeOrMessage() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		AgentServiceStaticSingleton.set(new RefusingService(new AgentAnswer(null,
																			"refused",
																			"The service's message",
																			Map.of("code", "detail's code", "message", "detail's message", "extra", "kept"),
																			null,
																			null)));

		Map<String, Object> result = result(client.post(client.call("describeSystem", Map.of())));

		Map<String, Object> text = list(result, "content").get(0);
		Map<?, ?> body = Objects.requireNonNull(JSON.unmarshall((String) text.get("text"), Map.class));
		assertAll(() -> assertEquals(Boolean.TRUE, result.get("isError")),
					() -> assertEquals(Map.of("error", Map.of("code", "refused", "message", "The service's message", "extra", "kept")), body));
	}

	/**
	 * A failure while authenticating, such as a database that has gone, answers 500 with a JSON-RPC error and a
	 * reference, never a page or the failure's message; and no id, as the body is read only after the token.
	 */
	@Test
	void aFailureWhileAuthenticatingAnswersAReference() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		AgentServiceStaticSingleton.set(new FailingService(new IllegalStateException(FailingService.SECRET), true));

		MockHttpServletResponse response = client.post(client.modern("tools/list", Map.of()));

		Map<String, Object> error = error(response, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, McpError.INTERNAL_ERROR);
		String message = (String) error.get("message");
		assertAll(() -> assertTrue(message.startsWith("The request failed. Reference: "), message),
					() -> assertFalse(McpClient.body(response).containsKey("id"), "the body is not read before the token"),
					() -> assertFalse(McpClient.text(response).contains(FailingService.SECRET), "the failure's message"));
	}

	/**
	 * A body that cannot be read, as when the client has gone, is logged: nothing is thrown to the container and
	 * nothing is answered. The body is read once the token is good.
	 */
	@Test
	void aBodyThatCannotBeReadIsLoggedAndNotAnswered() {
		String token = issue(user("aliceAgent", AGENT_USER, BASIC_USER));
		MockHttpServletRequest unreadable = new MockHttpServletRequest("POST", "/mcp") {
			@Override
			@SuppressWarnings("resource") // the servlet closes the stream it reads
			public ServletInputStream getInputStream() {
				return new DelegatingServletInputStream(new InputStream() {
					@Override
					public int read() throws IOException {
						throw new IOException("the client has gone");
					}
				});
			}
		};
		unreadable.addHeader("Authorization", "Bearer " + token);

		MockHttpServletResponse response = client.post(unreadable);

		assertAll(() -> assertEquals(HttpServletResponse.SC_OK, response.getStatus(), "no status was set"),
					() -> assertEquals(0, response.getContentLength()),
					() -> assertEquals("", response.getContentAsString()));
	}

	/**
	 * An address that has failed authentication {@value McpServlet#FAILURES_PER_MINUTE} times in a minute is refused
	 * 429 on its next request, even with a good token, before the token is looked up; a missing bearer token, a refused
	 * token and a forbidden user each count. Another address is not affected.
	 */
	@Test
	void anAddressThatFailsTooOftenIsRefusedBeforeItsTokenIsLookedUp() throws Exception {
		String good = issue(user("aliceAgent", AGENT_USER, BASIC_USER));
		String unknown = good.substring(0, good.length() - 1) + (good.endsWith("A") ? 'B' : 'A');
		CountingService counting = new CountingService();
		AgentServiceStaticSingleton.set(counting);
		List<Integer> statuses = new ArrayList<>();
		for (int i = 0; i < 7; i++) {
			statuses.add(Integer.valueOf(client.token(null).post(client.modern("ping", Map.of())).getStatus()));
			statuses.add(Integer.valueOf(client.token(unknown).post(client.modern("ping", Map.of())).getStatus()));
		}
		agentRoles.remove(AGENT_USER);
		for (int i = 0; i < 6; i++) {
			statuses.add(Integer.valueOf(client.token(good).post(client.modern("ping", Map.of())).getStatus()));
		}
		agentRoles.add(AGENT_USER);
		int authenticated = counting.authentications;

		MockHttpServletResponse refused = client.token(good).post(client.modern("ping", Map.of()));
		int afterRefusal = counting.authentications;
		McpClient elsewhere = new McpClient(superUser).token(good);
		MockHttpServletResponse other = elsewhere.post(elsewhere.modern("ping", Map.of()));

		Map<String, Object> error = error(refused, McpServlet.TOO_MANY_REQUESTS, McpError.SERVER_ERROR);
		int retryAfter = Integer.parseInt(String.valueOf(refused.getHeader("Retry-After")));
		List<Integer> expected = new ArrayList<>();
		for (int i = 0; i < 7; i++) {
			expected.add(Integer.valueOf(HttpServletResponse.SC_UNAUTHORIZED));
			expected.add(Integer.valueOf(HttpServletResponse.SC_UNAUTHORIZED));
		}
		for (int i = 0; i < 6; i++) {
			expected.add(Integer.valueOf(HttpServletResponse.SC_FORBIDDEN));
		}
		assertAll(() -> assertEquals(expected, statuses, "twenty failures are answered as they are"),
					() -> assertEquals(13, authenticated, "the seven without a bearer token never reach the service"),
					() -> assertEquals(authenticated, afterRefusal, "the 21st is refused before the token is looked up"),
					() -> assertEquals(AgentRefusal.RATE_LIMITED, dataCode(error)),
					() -> assertFalse(McpClient.body(refused).containsKey("id"), "refused before the body is read"),
					() -> assertTrue((retryAfter >= 1) && (retryAfter <= 60), "Retry-After " + retryAfter),
					() -> assertEquals(Long.valueOf(retryAfter), ((Map<?, ?>) error.get("data")).get("retryAfterSeconds")),
					() -> assertEquals(HttpServletResponse.SC_OK, other.getStatus(), "another address"));
	}

	@Test
	void webXmlDeclaresTheServletAtMcp() throws Exception {
		DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
		factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
		Document document = factory.newDocumentBuilder().parse(Path.of("src/main/webapp/WEB-INF/web.xml").toFile());

		assertAll(() -> assertEquals(List.of(McpServlet.class.getName()), values(document, "servlet", "servlet-class")),
					() -> assertEquals(List.of("/mcp"), values(document, "servlet-mapping", "url-pattern")));
	}

	/**
	 * Asserts a request was refused 401 with a challenge, and nothing else ran.
	 */
	private static void assertChallenged(MockHttpServletResponse response, String challenge) throws Exception {
		Map<String, Object> error = error(response, HttpServletResponse.SC_UNAUTHORIZED, McpError.SERVER_ERROR);
		assertAll(() -> assertEquals(challenge, response.getHeader("WWW-Authenticate")),
					() -> assertEquals(McpServlet.UNAUTHORIZED, dataCode(error)));
	}

	/**
	 * Asserts a request was refused 403 for its user.
	 */
	private static void assertForbidden(MockHttpServletResponse response) throws Exception {
		Map<String, Object> error = error(response, HttpServletResponse.SC_FORBIDDEN, McpError.SERVER_ERROR);
		assertAll(() -> assertEquals(McpServlet.FORBIDDEN, dataCode(error)),
					() -> assertNull(response.getHeader("WWW-Authenticate")));
	}

	/**
	 * Asserts a body is refused with status 400 and a code.
	 */
	private void assertRefused(String body, int code, String what) throws Exception {
		MockHttpServletResponse response = client.post(client.request(body));
		assertEquals(400, response.getStatus(), what);
		assertEquals(Long.valueOf(code), ((Map<?, ?>) McpClient.body(response).get("error")).get("code"), what);
	}

	/**
	 * Returns a session's attribute names.
	 */
	private static List<String> attributeNames(MockHttpSession session) {
		List<String> result = new ArrayList<>();
		session.getAttributeNames().asIterator().forEachRemaining(result::add);
		return result;
	}

	/**
	 * Returns the text of a child element of every element of a tag for the MCP servlet.
	 */
	private static List<String> values(Document document, String tagName, String childName) {
		List<String> result = new ArrayList<>();
		NodeList elements = document.getElementsByTagName(tagName);
		for (int i = 0, length = elements.getLength(); i < length; i++) {
			Element element = (Element) elements.item(i);
			if ("McpServlet".equals(element.getElementsByTagName("servlet-name").item(0).getTextContent().trim())) {
				result.add(element.getElementsByTagName(childName).item(0).getTextContent().trim());
			}
		}
		return result;
	}

	/**
	 * A class a request may name, which records being made.
	 */
	public static final class Instantiated {
		/**
		 * Records being made.
		 */
		public Instantiated() {
			INSTANTIATED.set(true);
		}
	}

	/**
	 * Skyve's service, whose tool calls save a data group as the super user first, as code a tool reaches might.
	 */
	private static final class WritingService implements AgentService {
		private final AgentService delegate = new DefaultAgentService();
		private final User superUser;

		WritingService(User superUser) {
			this.superUser = superUser;
		}

		@Override
		public AgentPrincipal authenticate(@Nonnull String token) {
			return delegate.authenticate(token);
		}

		@Override
		public @Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal) {
			return delegate.tools(principal);
		}

		@Override
		public @Nonnull String instructions() {
			return delegate.instructions();
		}

		@Override
		@SuppressWarnings("java:S1854") // the saved bean is not read again
		public @Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			AbstractPersistence p = AbstractPersistence.get();
			p.setUser(superUser);
			DataGroup group = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.DATA_GROUP);
			group.setName("written by a read");
			group = p.save(group);
			p.flush();
			p.setUser(principal.user());
			return delegate.call(principal, tool, arguments);
		}

		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			return delegate.confirm(principal, id, tool, arguments);
		}

		@Override
		public @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nullable String code,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			return delegate.answer(principal, id, code, tool, arguments);
		}
	}

	/**
	 * Skyve's service, which counts the tokens it is asked to authenticate.
	 */
	private static final class CountingService implements AgentService {
		private final AgentService delegate = new DefaultAgentService();
		/** The tokens authenticated, good or not. */
		int authentications = 0;

		@Override
		public AgentPrincipal authenticate(@Nonnull String token) {
			authentications++;
			return delegate.authenticate(token);
		}

		@Override
		public @Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal) {
			return delegate.tools(principal);
		}

		@Override
		public @Nonnull String instructions() {
			return delegate.instructions();
		}

		@Override
		public @Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			return delegate.call(principal, tool, arguments);
		}

		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			return delegate.confirm(principal, id, tool, arguments);
		}

		@Override
		public @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nullable String code,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			return delegate.answer(principal, id, code, tool, arguments);
		}
	}

	/**
	 * Skyve's service, whose tool calls all answer one refusal.
	 */
	private static final class RefusingService implements AgentService {
		private final AgentService delegate = new DefaultAgentService();
		private final AgentAnswer refusal;

		/**
		 * Creates a service whose tool calls answer a refusal.
		 *
		 * @param refusal what every tool call answers
		 */
		RefusingService(AgentAnswer refusal) {
			this.refusal = refusal;
		}

		@Override
		public AgentPrincipal authenticate(@Nonnull String token) {
			return delegate.authenticate(token);
		}

		@Override
		public @Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal) {
			return delegate.tools(principal);
		}

		@Override
		public @Nonnull String instructions() {
			return delegate.instructions();
		}

		@Override
		public @Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			return refusal;
		}

		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			return refusal;
		}

		@Override
		public @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nullable String code,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			return refusal;
		}
	}

	/**
	 * Skyve's service, whose tool calls, or authentication, fail with a message no client may see.
	 */
	private static final class FailingService implements AgentService {
		static final String SECRET = "the failure's own message";
		private final AgentService delegate = new DefaultAgentService();
		private final RuntimeException failure;
		private final boolean authenticating;

		/**
		 * Creates a service whose tool calls, or authentication, throw a failure.
		 *
		 * @param failure what is thrown
		 * @param authenticating whether authenticating throws it, rather than every tool call
		 */
		FailingService(RuntimeException failure, boolean authenticating) {
			this.failure = failure;
			this.authenticating = authenticating;
		}

		@Override
		public AgentPrincipal authenticate(@Nonnull String token) {
			if (authenticating) {
				throw failure;
			}
			return delegate.authenticate(token);
		}

		@Override
		public @Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal) {
			return delegate.tools(principal);
		}

		@Override
		public @Nonnull String instructions() {
			return delegate.instructions();
		}

		@Override
		public @Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			throw failure;
		}

		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			throw failure;
		}

		@Override
		public @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
											@Nonnull String id,
											@Nullable String code,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments) {
			throw failure;
		}
	}
}
