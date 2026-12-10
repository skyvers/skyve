package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.URI;
import java.time.Duration;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.WebContainer;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.impl.web.service.agent.mcp.McpServlet;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.sail.engine.McpAgentEndpoint;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;

import jakarta.annotation.Nonnull;
import modules.admin.User.UserExtension;
import util.AbstractEngineSail;
import util.TestDialogs;

/**
 * Drives {@link McpAgentEndpoint} against the real {@link McpServlet} in H2, through a local HTTP server that passes
 * each request to the servlet, as a deployed server's container would: the SAIL engine executor runs a script over MCP
 * with the step results it has in this JVM (a hold confirmed, a question declined at its aborting button and one answered
 * Yes, a save and a confirmed delete), and the endpoint turns each kind of answer back into the service's: a result, a
 * refusal with and without its detail, a hold with its confirmation, an asked question with its buttons and aborts,
 * a waiting question, and a declined one. A sign in selects the user's token, refuses what has none as a wrong password,
 * and refuses with the server's reason a revoked token, never naming the token.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpAgentEndpointH2Test extends AbstractEngineSail {
	/** The role that lets a user use agents, which the tests add to the customer's agent roles. */
	private static final String AGENT_USER = "admin.AgentUser";
	/** The executor's seam script (sail.engine.AgentEndpointH2Test): a hold, a declined and an answered question, a save and a delete. */
	private static final String SCRIPT = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" " +
											"xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Seam\"><method>" +
											"<login user=\"%1$s\" password=\"%1$s\" />" +
											"<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" />" +
											"<action name=\"HumanAction\" />" +
											"<testValue binding=\"humanCount\" value=\"1\" />" +
											"<navigateEdit module=\"kitchensink\" document=\"DialogsFixture\" />" +
											"<action name=\"AskOnce\" confirm=\"false\" />" +
											"<action name=\"AskYesNo\" />" +
											"<navigateEdit module=\"kitchensink\" document=\"AgentFixture\" />" +
											"<dataEnter binding=\"reference\" value=\"R-seam\" />" +
											"<save />" +
											"<delete />" +
											"<testSuccess />" +
											"<logout />" +
											"</method></interaction></automation>";

	/** Passes each request to the servlet. */
	private HttpServer server;
	/** The test's user, put back after each request the servlet answers. */
	private User superUser;
	/** Whether the test added the agent role to the customer's agent roles, to take away after. */
	private boolean addedAgentRole;
	/** The endpoint, with the test user's token registered; closed after each test. */
	@SuppressWarnings("resource") // closed in stop()
	private McpAgentEndpoint endpoint;

	/**
	 * Starts the local server in front of the servlet, lets the customer's users use agents, and makes the endpoint.
	 *
	 * @throws IOException if the server cannot start
	 */
	@BeforeEach
	@SuppressWarnings("resource") // the endpoint is closed in stop()
	void serve() throws IOException {
		superUser = CORE.getPersistence().getUser();
		addedAgentRole = ((CustomerImpl) superUser.getCustomer()).getAgentRoles().add(AGENT_USER);
		server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
		server.createContext("/mcp", McpAgentEndpointH2Test::servlet);
		server.start();
		endpoint = new McpAgentEndpoint(URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/mcp"),
											Objects.requireNonNull(superUser.getCustomerName()),
											Duration.ofSeconds(30));
	}

	/**
	 * Puts the tests' dialogs back, stops the server, forgets the tokens and takes the agent role away again.
	 */
	@AfterEach
	void stop() {
		DialogsStaticSingleton.set(new TestDialogs());
		endpoint.close();
		server.stop(0);
		if (addedAgentRole) {
			((CustomerImpl) superUser.getCustomer()).getAgentRoles().remove(AGENT_USER);
		}
		AbstractPersistence.get().setUser(superUser);
	}

	/**
	 * Answers one request with the servlet, on the server's thread, as a container does.
	 *
	 * @param exchange the request and its response
	 * @throws IOException if the request cannot be read or the response written
	 */
	private static void servlet(@Nonnull HttpExchange exchange) throws IOException {
		MockHttpServletRequest request = new MockHttpServletRequest(exchange.getRequestMethod(), "/mcp");
		request.setRemoteAddr(exchange.getRemoteAddress().getAddress().getHostAddress());
		for (Map.Entry<String, List<String>> header : exchange.getRequestHeaders().entrySet()) {
			for (String value : header.getValue()) {
				request.addHeader(header.getKey(), value);
			}
		}
		try (InputStream in = exchange.getRequestBody()) {
			request.setContent(in.readAllBytes());
		}
		request.setContentType("application/json");
		MockHttpServletResponse response = new MockHttpServletResponse();
		WebContainer.setHttpServletRequestResponse(request, response);
		try {
			new McpServlet().service(request, response);
		}
		catch (jakarta.servlet.ServletException e) {
			throw new IOException(e);
		}
		finally {
			WebContainer.clear();
		}
		for (String name : response.getHeaderNames()) {
			exchange.getResponseHeaders().put(name, response.getHeaders(name));
		}
		byte[] body = response.getContentAsByteArray();
		exchange.sendResponseHeaders(response.getStatus(), (body.length == 0) ? -1 : body.length);
		try (OutputStream out = exchange.getResponseBody()) {
			out.write(body);
		}
	}

	/**
	 * Makes a user with every role, whose password is its name, and issues a {@code write} token for it, committed so
	 * that the servlet's own persistence finds it. The agent tests' helpers that issue a token ({@code McpClient.issue},
	 * {@code AgentFixtures.issue}) are package-private in their own packages, so this test issues its own the same way.
	 *
	 * @param userName the user name; never {@code null}
	 * @return the token; never {@code null}
	 */
	private static @Nonnull String userWithToken(@Nonnull String userName) {
		UserExtension user = user(userName, userName);
		User resolved = Objects.requireNonNull(ProvidedRepositoryFactory.getNullSafe().retrieveUser(user.getBizCustomer() + '/' + userName));
		String result = AgentTokens.issue(resolved, "parity endpoint", 1, AgentTokens.WRITE_SCOPE).token();
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	/**
	 * Returns arguments of a call.
	 *
	 * @param keysAndValues the arguments' names and values, in pairs; never {@code null}
	 * @return the arguments; never {@code null}
	 */
	private static @Nonnull Map<String, Object> args(@Nonnull Object... keysAndValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < keysAndValues.length; i += 2) {
			result.put((String) keysAndValues[i], keysAndValues[i + 1]);
		}
		return result;
	}

	/**
	 * The seam script run over MCP has the step results it has in this JVM: the hold confirmed, the Ask Once question
	 * declined at its aborting Cancel (which the form alone does not name) and Ask Yes or No answered Yes, the save and
	 * the confirmed delete.
	 */
	@Test
	void aScriptOverMcpHasTheStepResultsItHasInProcess() {
		endpoint.register("seam", "seam", userWithToken("seam"));
		String script = String.format(SCRIPT, "seam");
		EngineRun inProcess = engineString("in process", script);
		EngineRun overMcp = engineString("over MCP", script, endpoint);
		assertAll(() -> assertNull(inProcess.failure(), inProcess.table()),
					() -> assertNull(overMcp.failure(), overMcp.table()),
					() -> assertEquals(inProcess.steps(), overMcp.steps(), overMcp.table()));
	}

	/**
	 * Each kind of answer is the service's: a result; a hold with its confirmation, confirmed; a refusal with no detail;
	 * an asked question with its buttons and aborts and the detail the service gives; a waiting question refused with
	 * its detail and no question; a declined question; and a JSON-RPC error throws.
	 */
	@Test
	void eachKindOfAnswerIsTheServices() {
		endpoint.register("kinds", "kinds", userWithToken("kinds"));
		assertNull(endpoint.signIn(null, "kinds", "kinds", null));
		// the server's questions are asked with the request-based dialogs, as a deployed server asks them
		DialogsStaticSingleton.setDefault();

		AgentAnswer notFound = endpoint.call("open", args("module", "admin", "document", "AgentToken"));
		AgentAnswer opened = endpoint.call("open", args("module", "kitchensink", "document", "DialogsFixture"));
		Map<String, Object> result = Objects.requireNonNull(opened.result());
		Object c = result.get("c");
		AgentAnswer asked = endpoint.call("action", args("c", c, "name", "AskOnce"));
		AgentQuestion question = Objects.requireNonNull(asked.question());
		Map<String, Object> askedDetail = Objects.requireNonNull(asked.detail());
		AgentAnswer waiting = endpoint.call("set", args("c", c, "binding", "text", "value", "while asked"));
		Map<String, Object> waitingDetail = Objects.requireNonNull(waiting.detail());
		AgentAnswer declined = endpoint.answer(question.id(), null, "action", args("c", c, "name", "AskOnce"));
		AgentAnswer answered = endpoint.call("action", args("c", c, "name", "AskYesNo"));
		AgentQuestion yesNo = Objects.requireNonNull(answered.question());
		AgentAnswer yes = endpoint.answer(yesNo.id(), "YES", "action", args("c", c, "name", "AskYesNo"));

		AgentAnswer saved = endpoint.call("save", args("c", c));
		Object savedC = Objects.requireNonNull(saved.result()).get("c");
		AgentAnswer held = endpoint.call("delete", args("c", savedC, "confirmed", Boolean.TRUE));
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation());
		AgentAnswer deleted = endpoint.confirm(confirmation.id(), "delete", args("c", savedC, "confirmed", Boolean.TRUE));

		Map<String, Object> noArguments = args();
		IllegalStateException unknownTool = assertThrows(IllegalStateException.class, () -> endpoint.call("noSuchTool", noArguments));
		assertAll(() -> assertEquals(AgentRefusal.NOT_FOUND, notFound.code(), "an agent token is never opened"),
					() -> assertNotNull(c, "the opened record's conversation"),
					() -> assertEquals(AgentAnswer.QUESTION_PENDING, asked.code()),
					() -> assertEquals(List.of("OK", "CANCEL"), question.buttons()),
					() -> assertEquals(List.of("CANCEL"), question.aborts(), "the aborting button the form leaves out"),
					() -> assertEquals("Ask once: Carry on with Ask once?", question.message()),
					() -> assertEquals(Boolean.TRUE, askedDetail.get(AgentRefusal.ASKED_KEY)),
					() -> assertEquals(question.id(), ((Map<?, ?>) askedDetail.get(AgentRefusal.PENDING_QUESTION_KEY)).get("id")),
					() -> assertEquals(AgentAnswer.QUESTION_PENDING, waiting.code(), "a call while the question waits"),
					() -> assertNull(waiting.question(), "a waiting question is the detail's, as the service answers it"),
					() -> assertEquals(Boolean.FALSE, waitingDetail.get(AgentRefusal.ASKED_KEY)),
					() -> assertEquals("humanDeclined", declined.code(), "the form declined"),
					() -> assertNull(declined.detail()),
					() -> assertEquals(List.of("YES", "NO"), yesNo.buttons()),
					() -> assertEquals(List.of(), yesNo.aborts()),
					() -> assertNull(yes.code(), String.valueOf(yes.message())),
					() -> assertNull(saved.code(), String.valueOf(saved.message())),
					() -> assertEquals(AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, held.code()),
					() -> assertEquals("Do you want to delete this Dialogs Fixture?", confirmation.message()),
					() -> assertFalse(confirmation.id().isBlank(), "the confirmation's id, from the form's requestState"),
					() -> assertNull(deleted.code(), String.valueOf(deleted.message())),
					() -> assertTrue(unknownTool.getMessage().contains("JSON-RPC error"), unknownTool.getMessage()));
	}

	/**
	 * A sign in selects the registered user's token: a user with none, another password and another customer are refused
	 * as a wrong password is; roles registered for the view throw; a revoked token is refused with the server's reason,
	 * which never names the token; with no one signed in a call throws; and once closed the endpoint knows no token.
	 */
	@Test
	void aSignInSelectsTheUsersTokenAndRefusesWhatTheServerRefuses() {
		String token = userWithToken("revoked");
		endpoint.register("revoked", "revoked", token);
		String unregistered = endpoint.signIn(null, "nobody", "nobody", null);
		String wrongPassword = endpoint.signIn(null, "revoked", "wrong", null);
		String otherCustomer = endpoint.signIn("other", "revoked", "revoked", null);
		List<String> basicUser = List.of("admin.BasicUser");
		IllegalStateException roles = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "revoked", "revoked", basicUser));
		String good = endpoint.signIn(null, "revoked", "revoked", null);
		endpoint.signOut();
		Map<String, Object> noArguments = args();
		IllegalStateException signedOut = assertThrows(IllegalStateException.class, () -> endpoint.call("describeSystem", noArguments));

		AgentTokens.revokeAll(userBizId("revoked"), "parity endpoint test");
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.begin();
		String revoked = endpoint.signIn(null, "revoked", "revoked", null);
		endpoint.close();
		String closed = endpoint.signIn(null, "revoked", "revoked", null);
		String notCorrect = "The user name or password is not correct";
		assertAll(() -> assertEquals(notCorrect, unregistered),
					() -> assertEquals(notCorrect, wrongPassword),
					() -> assertEquals(notCorrect, otherCustomer),
					() -> assertTrue(roles.getMessage().contains("admin.BasicUser"), roles.getMessage()),
					() -> assertNull(good, "signed in with the registered token"),
					() -> assertEquals("No one is signed in: a <login/> must succeed first", signedOut.getMessage()),
					() -> assertEquals("HTTP 401: The token is not valid: it is unknown, expired or revoked", revoked),
					() -> assertFalse(String.valueOf(revoked).contains(token), "the refusal never names the token"),
					() -> assertEquals(notCorrect, closed, "closing forgets the tokens"));
	}

	/**
	 * Returns the id of a user the test made.
	 *
	 * @param userName the user name; never {@code null}
	 * @return the bizId; never {@code null}
	 */
	private static @Nonnull String userBizId(@Nonnull String userName) {
		return Objects.requireNonNull(ProvidedRepositoryFactory.getNullSafe().retrieveUser(CORE.getUser().getCustomerName() + '/' + userName)).getId();
	}
}
