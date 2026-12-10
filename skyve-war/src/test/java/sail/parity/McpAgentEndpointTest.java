package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Queue;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.sail.engine.McpAgentEndpoint;
import org.skyve.util.JSON;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Tests what {@link McpAgentEndpoint} does with answers that {@code McpServlet} gives rarely or never, from a server that
 * answers each request with the next canned response: a 429 is sent again after its {@code Retry-After}, at most three
 * times, and fails without one; a server without the revision, a body that is not JSON, a refused call, a hold the server
 * did not ask the person about, an input request of an unknown kind, a question that names no conversation or whose
 * conversation waits for another one, and an unreachable server each fail with the reason; an interrupted request or
 * wait fails and keeps the interrupt. {@code McpAgentEndpointH2Test} tests the answers of the real servlet.
 */
class McpAgentEndpointTest {
	/** The token the canned server is sent: made up, never a real one. */
	private static final String TOKEN = "made-up-token-for-the-canned-server";
	/** The arguments of a call in conversation c1. */
	private static final Map<String, Object> IN_C1 = Map.of("c", "c1");
	/** The arguments of a call that names no conversation. */
	private static final Map<String, Object> NO_CONVERSATION = Map.of("a", "Ask");
	/** A discover answer of the revision. */
	private static final String DISCOVERED = "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"supportedVersions\":[\"2026-07-28\"]}}";

	/**
	 * A canned response.
	 *
	 * @param status the status
	 * @param retryAfter the {@code Retry-After} header, or {@code null} for none
	 * @param body the body; never {@code null}
	 */
	private record Canned(int status, @Nullable String retryAfter, @Nonnull String body) {
	}

	/**
	 * A request the server was sent.
	 *
	 * @param authorization its {@code Authorization} header; may be {@code null}
	 * @param method its {@code Mcp-Method} header; may be {@code null}
	 * @param name its {@code Mcp-Name} header; may be {@code null}
	 * @param version its {@code MCP-Protocol-Version} header; may be {@code null}
	 * @param body its body; never {@code null}
	 */
	private record Sent(@Nullable String authorization, @Nullable String method, @Nullable String name, @Nullable String version, @Nonnull String body) {
	}

	/** The responses still to give. */
	private final Queue<Canned> responses = new ConcurrentLinkedQueue<>();
	/** The requests sent. */
	private final List<Sent> sent = new CopyOnWriteArrayList<>();
	/** The canned server. */
	private HttpServer server;
	/** The endpoint, with admin's token registered; closed after each test. */
	@SuppressWarnings("resource") // closed in stop()
	private McpAgentEndpoint endpoint;

	/**
	 * Starts the canned server and an endpoint with admin's made-up token.
	 *
	 * @throws IOException if the server cannot start
	 */
	@BeforeEach
	@SuppressWarnings("resource") // the endpoint is closed in stop()
	void start() throws IOException {
		server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 0);
		server.createContext("/mcp", this::answer);
		server.start();
		endpoint = new McpAgentEndpoint(URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/mcp"), "demo", Duration.ofSeconds(10));
		endpoint.register("admin", "admin", TOKEN);
	}

	/**
	 * Stops the server and forgets the token.
	 */
	@AfterEach
	void stop() {
		endpoint.close();
		server.stop(0);
		// a test that interrupted the thread must not leave it interrupted
		assertFalse(Thread.interrupted(), "the thread is left interrupted");
	}

	/**
	 * Records a request and answers it with the next canned response.
	 *
	 * @param exchange the request; never {@code null}
	 * @throws IOException if it cannot be read or answered
	 */
	private void answer(@Nonnull HttpExchange exchange) throws IOException {
		var headers = exchange.getRequestHeaders();
		sent.add(new Sent(headers.getFirst("Authorization"),
							headers.getFirst("Mcp-Method"),
							headers.getFirst("Mcp-Name"),
							headers.getFirst("MCP-Protocol-Version"),
							body(exchange)));
		Canned canned = responses.poll();
		if (canned == null) {
			canned = new Canned(500, null, "{\"error\":{\"message\":\"no canned response left\"}}");
		}
		String retryAfter = canned.retryAfter();
		if (retryAfter != null) {
			exchange.getResponseHeaders().add("Retry-After", retryAfter);
		}
		byte[] body = canned.body().getBytes(StandardCharsets.UTF_8);
		exchange.sendResponseHeaders(canned.status(), body.length);
		try (OutputStream out = exchange.getResponseBody()) {
			out.write(body);
		}
	}

	/**
	 * Reads a request's body.
	 *
	 * @param exchange the request; never {@code null}
	 * @return the body; never {@code null}
	 * @throws IOException if it cannot be read
	 */
	private static @Nonnull String body(@Nonnull HttpExchange exchange) throws IOException {
		try (InputStream in = exchange.getRequestBody()) {
			return new String(in.readAllBytes(), StandardCharsets.UTF_8);
		}
	}

	/**
	 * Queues responses.
	 *
	 * @param canned the responses, in order; never {@code null}
	 */
	private void respond(@Nonnull Canned... canned) {
		responses.addAll(List.of(canned));
	}

	/**
	 * Queues answers of 200 with JSON-RPC results.
	 *
	 * @param results each result's JSON; never {@code null}
	 */
	private void results(@Nonnull String... results) {
		for (String result : results) {
			responses.add(new Canned(200, null, "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":" + result + '}'));
		}
	}

	/**
	 * Signs admin in against a server that speaks the revision.
	 */
	private void signIn() {
		respond(new Canned(200, null, DISCOVERED));
		assertNull(endpoint.signIn("demo", "admin", "admin", null));
	}

	/**
	 * A 429 is sent again after its {@code Retry-After}, with the same headers: the token, the revision and the method.
	 *
	 * @throws Exception if the request body is not JSON
	 */
	@Test
	void aRateLimitedRequestIsSentAgainAfterItsRetryAfter() throws Exception {
		respond(new Canned(429, "0", "{}"), new Canned(200, null, DISCOVERED));

		String refusal = endpoint.signIn(null, "admin", "admin", null);

		Sent first = sent.get(0);
		Sent second = sent.get(1);
		Map<?, ?> body = JSON.unmarshall(second.body(), Map.class);
		String params = String.valueOf(Objects.requireNonNull(body).get("params"));
		assertAll(() -> assertNull(refusal),
					() -> assertEquals(2, sent.size()),
					() -> assertEquals(first, second),
					() -> assertEquals("Bearer " + TOKEN, second.authorization()),
					() -> assertEquals("server/discover", second.method()),
					() -> assertNull(second.name()),
					() -> assertEquals(McpAgentEndpoint.PROTOCOL_VERSION, second.version()),
					() -> assertTrue(params.contains("io.modelcontextprotocol/protocolVersion=2026-07-28"), params),
					() -> assertTrue(params.contains("elicitation={form={}}"), params));
	}

	/**
	 * A request still over the rate limit after three retries fails, as does a 429 without a {@code Retry-After}.
	 */
	@Test
	void theRateLimitFailsAfterThreeRetriesOrWithoutRetryAfter() {
		respond(new Canned(429, "0", "{}"), new Canned(429, "0", "{}"), new Canned(429, "0", "{}"), new Canned(429, "0", "{}"));
		IllegalStateException exhausted = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));
		int tries = sent.size();
		respond(new Canned(429, null, "{}"));
		IllegalStateException without = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));

		assertAll(() -> assertEquals("The server still refused server/discover as over the rate limit after 3 retries", exhausted.getMessage()),
					() -> assertEquals(4, tries),
					() -> assertEquals("The server refused server/discover as over the rate limit with no Retry-After", without.getMessage()));
	}

	/**
	 * A server that does not speak the revision, and a body that is not JSON, fail the sign in; an unreachable server
	 * fails it too.
	 *
	 * @throws IOException if no free port can be found
	 */
	@Test
	void aServerThatCannotBeSpokenToFailsTheSignIn() throws IOException {
		respond(new Canned(200, null, "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"supportedVersions\":[\"2025-11-25\"]}}"),
				new Canned(200, null, "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}"),
				new Canned(200, null, "<html>a proxy's page</html>"));
		IllegalStateException old = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));
		IllegalStateException none = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));
		IllegalStateException notJson = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));
		int closedPort;
		try (ServerSocket socket = new ServerSocket(0, 1, InetAddress.getLoopbackAddress())) {
			closedPort = socket.getLocalPort();
		}
		IllegalStateException unreachable;
		try (McpAgentEndpoint nowhere = new McpAgentEndpoint(URI.create("http://127.0.0.1:" + closedPort + "/mcp"), "demo", Duration.ofSeconds(10))) {
			nowhere.register("admin", "admin", TOKEN);
			unreachable = assertThrows(IllegalStateException.class, () -> nowhere.signIn(null, "admin", "admin", null));
		}

		String oldMessage = old.getMessage();
		String unreachableMessage = unreachable.getMessage();
		String noneMessage = none.getMessage();
		assertAll(() -> assertTrue(oldMessage.endsWith("does not speak MCP 2026-07-28: [2025-11-25]"), oldMessage),
					() -> assertTrue(noneMessage.endsWith("does not speak MCP 2026-07-28: null"), noneMessage),
					() -> assertEquals("Expected the response to server/discover to be JSON", notJson.getMessage()),
					() -> assertTrue(unreachableMessage.startsWith("Could not send server/discover to http://127.0.0.1:"), unreachableMessage),
					() -> assertFalse(unreachableMessage.contains(TOKEN)));
	}

	/**
	 * A call the server refuses with a status, or answers with something other than a tool result, fails with the
	 * reason; a refusal with no more than its code and message has no detail.
	 */
	@Test
	void aCallThatIsNotAToolResultFails() {
		signIn();
		respond(new Canned(403, null, "{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"code\":-32001,\"message\":\"The user may not use agents\"}}"));
		IllegalStateException refused = assertThrows(IllegalStateException.class, () -> endpoint.call("observe", IN_C1));
		respond(new Canned(502, null, "{\"gateway\":\"down\"}"));
		IllegalStateException proxied = assertThrows(IllegalStateException.class, () -> endpoint.call("observe", IN_C1));
		results("{\"resultType\":\"input_required\",\"requestState\":\"h1\",\"inputRequests\":{\"other\":{}}}",
				"{\"isError\":true,\"content\":[{\"type\":\"text\",\"text\":\"{\\\"error\\\":{\\\"code\\\":\\\"humanConfirmationRequired\\\",\\\"message\\\":\\\"Delete it?\\\"}}\"}]}",
				"{\"isError\":true,\"content\":[{\"type\":\"text\",\"text\":\"{\\\"error\\\":{\\\"code\\\":\\\"notFound\\\",\\\"message\\\":\\\"No such record\\\"}}\"}]}",
				"[]");
		IllegalStateException unknown = assertThrows(IllegalStateException.class, () -> endpoint.call("save", IN_C1));
		IllegalStateException unasked = assertThrows(IllegalStateException.class, () -> endpoint.call("delete", IN_C1));
		AgentAnswer notFound = endpoint.call("edit", Map.of("m", "admin"));
		IllegalStateException notAnObject = assertThrows(IllegalStateException.class, () -> endpoint.call("observe", IN_C1));

		assertAll(() -> assertEquals("The server refused observe: HTTP 403: The user may not use agents", refused.getMessage()),
					() -> assertEquals("The server refused observe: HTTP 502: {gateway=down}", proxied.getMessage()),
					() -> assertEquals("The server asked for input on save that is neither a confirmation nor a question: [other]", unknown.getMessage()),
					() -> assertEquals("The server held delete without asking the person, so the hold has no id to confirm: Delete it?", unasked.getMessage()),
					() -> assertEquals("notFound", notFound.code()),
					() -> assertEquals("No such record", notFound.message()),
					() -> assertNull(notFound.detail()),
					() -> assertEquals("Expected the result of observe to be a JSON object, but it is []", notAnObject.getMessage()));
	}

	/**
	 * A question is read from its conversation; one asked by a call that names no conversation, one whose conversation
	 * the server will not show, one whose conversation waits for another question, and one whose buttons are not a list
	 * fail with the reason.
	 */
	@Test
	void aQuestionThatCannotBeReadFails() {
		signIn();
		String asked = "{\"resultType\":\"input_required\",\"requestState\":\"q1\",\"inputRequests\":{\"answer\":{}}}";
		results(asked);
		IllegalStateException noConversation = assertThrows(IllegalStateException.class, () -> endpoint.call("execute", NO_CONVERSATION));
		results(asked);
		respond(new Canned(404, null, "{\"error\":{\"message\":\"gone\"}}"));
		IllegalStateException unobserved = assertThrows(IllegalStateException.class, () -> endpoint.call("execute", IN_C1));
		results(asked, "{\"structuredContent\":{\"pendingQuestion\":{\"id\":\"q2\",\"title\":\"T\",\"message\":\"M\",\"buttons\":[\"YES\"]}}}");
		IllegalStateException another = assertThrows(IllegalStateException.class, () -> endpoint.call("execute", IN_C1));
		results(asked, "{\"structuredContent\":{\"pendingQuestion\":{\"id\":\"q1\",\"title\":\"T\",\"message\":\"M\",\"buttons\":\"YES\"}}}");
		IllegalStateException buttons = assertThrows(IllegalStateException.class, () -> endpoint.call("execute", IN_C1));
		results(asked, "{\"structuredContent\":{\"pendingQuestion\":{\"id\":\"q1\",\"title\":\"T\",\"message\":\"M\",\"buttons\":[\"YES\",\"NO\"]}}}");
		AgentAnswer question = endpoint.call("execute", IN_C1);
		Map<String, Object> detail = question.detail();
		Object pending = (detail == null) ? null : detail.get("pendingQuestion");

		assertAll(() -> assertEquals("execute asked a question, but names no conversation to read it from", noConversation.getMessage()),
					() -> assertEquals("The server refused to observe the question of execute: HTTP 404: gone", unobserved.getMessage()),
					() -> assertEquals("The conversation of execute waits for another question than the one it asked", another.getMessage()),
					() -> assertEquals("Expected a list of button codes, but it is YES", buttons.getMessage()),
					() -> assertEquals(AgentAnswer.QUESTION_PENDING, question.code()),
					() -> assertEquals(Map.of("id", "q1", "title", "T", "message", "M", "buttons", List.of("YES", "NO")), pending));
	}

	/**
	 * An interrupted request, and an interrupted wait for a rate limit, fail and keep the thread's interrupt.
	 *
	 * @throws InterruptedException if the test is interrupted
	 */
	@Test
	void anInterruptedRequestOrWaitFailsAndKeepsTheInterrupt() throws InterruptedException {
		respond(new Canned(200, null, DISCOVERED));
		Thread.currentThread().interrupt();
		IllegalStateException request = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));
		boolean requestKept = Thread.interrupted();

		responses.clear();
		respond(new Canned(429, "60", "{}"));
		AtomicReference<Throwable> waited = new AtomicReference<>();
		AtomicReference<Boolean> waitKept = new AtomicReference<>();
		Thread waiter = new Thread(() -> {
			try {
				endpoint.signIn(null, "admin", "admin", null);
			}
			catch (Throwable t) {
				waited.set(t);
			}
			waitKept.set(Boolean.valueOf(Thread.currentThread().isInterrupted()));
		});
		waiter.start();
		// a condition wait: the thread sleeps for the 429's Retry-After once the server has answered; 10 s at most
		long deadline = System.nanoTime() + Duration.ofSeconds(10).toNanos();
		while ((waiter.getState() != Thread.State.TIMED_WAITING) && (System.nanoTime() < deadline)) {
			Thread.onSpinWait();
		}
		waiter.interrupt();
		waiter.join(10_000L);

		Throwable wait = waited.get();
		assertAll(() -> assertTrue(request.getMessage().startsWith("Interrupted sending server/discover"), request.getMessage()),
					() -> assertTrue(requestKept),
					() -> assertTrue(wait instanceof IllegalStateException, String.valueOf(wait)),
					() -> assertEquals("Interrupted waiting to send server/discover again", (wait == null) ? null : wait.getMessage()),
					() -> assertEquals(Boolean.TRUE, waitKept.get()));
	}
}
