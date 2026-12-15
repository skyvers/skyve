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
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Queue;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CopyOnWriteArrayList;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.sail.engine.AgentEndpoint;
import org.skyve.sail.engine.McpAgentEndpoint;
import org.skyve.util.JSON;
import org.slf4j.ILoggerFactory;
import org.slf4j.IMarkerFactory;
import org.slf4j.LoggerFactory;
import org.slf4j.Marker;
import org.slf4j.event.Level;
import org.slf4j.helpers.BasicMarkerFactory;
import org.slf4j.helpers.LegacyAbstractLogger;
import org.slf4j.helpers.MessageFormatter;
import org.slf4j.helpers.NOPMDCAdapter;
import org.slf4j.spi.MDCAdapter;
import org.slf4j.spi.SLF4JServiceProvider;

import com.sun.net.httpserver.HttpExchange;
import com.sun.net.httpserver.HttpServer;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Tests what {@link McpAgentEndpoint} does with answers that {@code McpServlet} gives rarely or never, from a server that
 * answers each request with the next canned response: a 429 fails at once with the server's reason and its
 * {@code Retry-After}, never waited out; a server without the revision, a body that is not JSON, a refused call, a hold
 * the server did not ask the person about, an input request of an unknown kind, a question that names no conversation or
 * whose conversation waits for another one, a refusal with no text block, and an unreachable server each fail with the
 * reason; an interrupted request fails and keeps the interrupt; a hold and a question are logged by their tool only, never
 * by the record they name; a URL that would send the token in clear over a network is refused.
 * {@code McpAgentEndpointH2Test} tests the answers of the real servlet.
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
	 * A 429 fails the request at once, sending it once only, with the server's reason and its {@code Retry-After}, or
	 * saying it gave none: the endpoint never waits it out. The request carried the token, the revision and the method.
	 *
	 * @throws Exception if the request body is not JSON
	 */
	@Test
	void aRateLimitedRequestFailsAtOnceWithItsReason() throws Exception {
		String refused = "{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"code\":-32000,\"message\":\"Too many requests\"}}";
		respond(new Canned(429, "42", refused), new Canned(200, null, DISCOVERED));
		IllegalStateException limited = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));
		int tries = sent.size();
		Sent request = sent.get(0);
		Map<?, ?> body = JSON.unmarshall(request.body(), Map.class);
		String params = String.valueOf(Objects.requireNonNull(body).get("params"));
		responses.clear();
		respond(new Canned(429, null, "{}"));
		IllegalStateException without = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));

		assertAll(() -> assertEquals("The server refused server/discover as over the user's rate limit (HTTP 429, Retry-After 42); the endpoint does not wait to send it again: " + refused,
										limited.getMessage()),
					() -> assertEquals(1, tries, "sent once, not again"),
					() -> assertEquals("Bearer " + TOKEN, request.authorization()),
					() -> assertEquals("server/discover", request.method()),
					() -> assertNull(request.name()),
					() -> assertEquals(McpAgentEndpoint.PROTOCOL_VERSION, request.version()),
					() -> assertTrue(params.contains("io.modelcontextprotocol/protocolVersion=2026-07-28"), params),
					() -> assertTrue(params.contains("elicitation={form={}}"), params),
					() -> assertEquals("The server refused server/discover as over the user's rate limit (HTTP 429, Retry-After not given); the endpoint does not wait to send it again: {}",
										without.getMessage()));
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
	 * reason, a refusal with no text block included; a refusal with no more than its code and message has no detail.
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
				"[]",
				"{\"isError\":true,\"content\":[]}");
		IllegalStateException unknown = assertThrows(IllegalStateException.class, () -> endpoint.call("save", IN_C1));
		IllegalStateException unasked = assertThrows(IllegalStateException.class, () -> endpoint.call("delete", IN_C1));
		AgentAnswer notFound = endpoint.call("edit", Map.of("m", "admin"));
		IllegalStateException notAnObject = assertThrows(IllegalStateException.class, () -> endpoint.call("observe", IN_C1));
		IllegalStateException noText = assertThrows(IllegalStateException.class, () -> endpoint.call("save", IN_C1));

		assertAll(() -> assertEquals("The server refused observe: HTTP 403: The user may not use agents", refused.getMessage()),
					() -> assertEquals("The server refused observe: HTTP 502: {gateway=down}", proxied.getMessage()),
					() -> assertEquals("The server asked for input on save that is neither a confirmation nor a question: [other]", unknown.getMessage()),
					() -> assertEquals("The server held delete without asking the person, so the hold has no id to confirm: Delete it?", unasked.getMessage()),
					() -> assertEquals("notFound", notFound.code()),
					() -> assertEquals("No such record", notFound.message()),
					() -> assertNull(notFound.detail()),
					() -> assertEquals("Expected the result of observe to be a JSON object, but it is []", notAnObject.getMessage()),
					() -> assertEquals("Expected the refusal of save to have a text block, but its content is empty", noText.getMessage()));
	}

	/**
	 * A question is read from its conversation, each button labelled as the form's titled choices show it; a task
	 * run's question, asked by a call that names no conversation, is read from its form alone. A question with no form,
	 * one whose form lists no titled choices, one whose conversation the server will not show, one whose conversation
	 * waits for another question, and one whose buttons are not a list fail with the reason.
	 */
	@Test
	void aQuestionThatCannotBeReadFails() {
		signIn();
		String asked = asked("{\"const\":\"YES\",\"title\":\"YES\"},{\"const\":\"NO\",\"title\":\"NO\"}");
		results("{\"resultType\":\"input_required\",\"requestState\":\"q1\",\"inputRequests\":{\"answer\":{}}}");
		IllegalStateException noForm = assertThrows(IllegalStateException.class, () -> endpoint.call("execute", IN_C1));
		results("{\"resultType\":\"input_required\",\"requestState\":\"q1\",\"inputRequests\":{\"answer\":{\"params\":{\"message\":\"M\"," +
					"\"requestedSchema\":{\"properties\":{\"answer\":{\"type\":\"string\",\"title\":\"T\",\"enum\":[\"YES\"]}}}}}}}");
		IllegalStateException noChoices = assertThrows(IllegalStateException.class, () -> endpoint.call("execute", IN_C1));
		results(asked("{\"const\":\"a\",\"title\":\"The first\"},{\"const\":\"b\",\"title\":\"The second\"}"));
		AgentAnswer runQuestion = endpoint.call("runTask", NO_CONVERSATION);
		Map<String, Object> runDetail = runQuestion.detail();
		Object runPending = (runDetail == null) ? null : runDetail.get("pendingQuestion");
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

		assertAll(() -> assertEquals("Expected the question's form to be a JSON object, but it is null", noForm.getMessage()),
					() -> assertTrue(noChoices.getMessage().startsWith("Expected the question's field to list its choices in oneOf"), noChoices.getMessage()),
					() -> assertEquals(Map.of("id", "q1", "title", "T", "message", "M", "buttons", List.of("a", "b"),
												"options", List.of(Map.of("code", "a", "label", "The first"), Map.of("code", "b", "label", "The second"))),
										runPending),
					() -> assertEquals("The server refused to observe the question of execute: HTTP 404: gone", unobserved.getMessage()),
					() -> assertEquals("The conversation of execute waits for another question than the one it asked", another.getMessage()),
					() -> assertEquals("Expected a list of button codes, but it is YES", buttons.getMessage()),
					() -> assertEquals(AgentAnswer.QUESTION_PENDING, question.code()),
					() -> assertEquals(Map.of("id", "q1", "title", "T", "message", "M", "buttons", List.of("YES", "NO")), pending));
	}

	/**
	 * Returns an {@code input_required} for a question {@code q1} titled T with the message M, whose form lists the
	 * titled choices given, as {@code /mcp} writes a question's form ({@code oneOf} of {@code const} and {@code title}).
	 */
	private static String asked(String choices) {
		return "{\"resultType\":\"input_required\",\"requestState\":\"q1\",\"inputRequests\":{\"answer\":{\"params\":{\"message\":\"M\"," +
				"\"requestedSchema\":{\"properties\":{\"answer\":{\"type\":\"string\",\"title\":\"T\",\"oneOf\":[" + choices + "]}}}}}}}";
	}

	/**
	 * An interrupted request fails and keeps the thread's interrupt.
	 */
	@Test
	void anInterruptedRequestFailsAndKeepsTheInterrupt() {
		respond(new Canned(200, null, DISCOVERED));
		Thread.currentThread().interrupt();
		IllegalStateException request = assertThrows(IllegalStateException.class, () -> endpoint.signIn(null, "admin", "admin", null));
		boolean requestKept = Thread.interrupted();

		assertAll(() -> assertTrue(request.getMessage().startsWith("Interrupted sending server/discover"), request.getMessage()),
					() -> assertTrue(requestKept));
	}

	/**
	 * A hold and a question are logged by their tool only: the title of the person's form names the record (its business
	 * key), and never reaches the log. The endpoint runs in a class loader of its own whose SLF4J records, as the test
	 * JVM has no SLF4J provider to read.
	 *
	 * @throws Exception if the endpoint cannot be made in its own class loader
	 */
	@Test
	@SuppressWarnings("unchecked") // the recorded messages are the provider's own list
	void aHoldOrAQuestionIsLoggedByItsToolOnly() throws Exception {
		// the test JVM's own SLF4J is bound before the property names the recording provider
		LoggerFactory.getILoggerFactory();
		String property = LoggerFactory.PROVIDER_PROPERTY_KEY;
		String previous = System.getProperty(property);
		System.setProperty(property, RecordingProvider.class.getName());
		try (Recorded loader = new Recorded()) {
			Class<?> type = loader.loadClass(McpAgentEndpoint.class.getName());
			AgentEndpoint recorded = (AgentEndpoint) type.getConstructor(URI.class, String.class, Duration.class)
															.newInstance(URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/mcp"),
																			"demo",
																			Duration.ofSeconds(10));
			type.getMethod("register", String.class, String.class, String.class).invoke(recorded, "admin", "admin", TOKEN);
			respond(new Canned(200, null, DISCOVERED));
			assertNull(recorded.signIn("demo", "admin", "admin", null));
			results("{\"resultType\":\"input_required\",\"requestState\":\"h1\",\"inputRequests\":{\"confirm\":{\"params\":" +
						"{\"message\":\"Delete it?\",\"requestedSchema\":{\"properties\":{\"confirm\":{\"title\":\"Jane Citizen\"}}}}}}}",
					asked("{\"const\":\"YES\",\"title\":\"Yes\"}"),
					"{\"structuredContent\":{\"pendingQuestion\":{\"id\":\"q1\",\"title\":\"Jane Citizen\",\"message\":\"Go on?\",\"buttons\":[\"YES\"]}}}");
			AgentAnswer held = recorded.call("delete", IN_C1);
			AgentAnswer asked = recorded.call("execute", IN_C1);
			((AutoCloseable) recorded).close();
			List<String> messages = List.copyOf((List<String>) loader.loadClass(RecordingProvider.class.getName()).getField("MESSAGES").get(null));

			assertAll(() -> assertEquals(AgentAnswer.HUMAN_CONFIRMATION_REQUIRED, held.code()),
						() -> assertEquals(AgentAnswer.QUESTION_PENDING, asked.code()),
						() -> assertTrue(messages.contains("MCP delete held for the person"), messages.toString()),
						() -> assertTrue(messages.contains("MCP execute asked a question"), messages.toString()),
						() -> assertTrue(messages.stream().noneMatch(message -> message.contains("Jane Citizen")), messages.toString()));
		}
		finally {
			if (previous == null) {
				System.clearProperty(property);
			}
			else {
				System.setProperty(property, previous);
			}
		}
	}

	/**
	 * A URL that would send the tokens in clear over a network is refused; https, and http to this machine, are taken.
	 */
	@Test
	void aUrlThatSendsTheTokenInClearOverANetworkIsRefused() {
		Duration timeout = Duration.ofSeconds(1);
		int port = server.getAddress().getPort();
		URI overNetwork = URI.create("http://skyve.example/mcp");
		URI named127Url = URI.create("http://127.example.com/mcp");
		URI relativeUrl = URI.create("localhost:8750/skyve/mcp");
		IllegalArgumentException network = assertThrows(IllegalArgumentException.class, () -> new McpAgentEndpoint(overNetwork, "demo", timeout));
		IllegalArgumentException named127 = assertThrows(IllegalArgumentException.class, () -> new McpAgentEndpoint(named127Url, "demo", timeout));
		IllegalArgumentException relative = assertThrows(IllegalArgumentException.class, () -> new McpAgentEndpoint(relativeUrl, "demo", timeout));

		assertAll(() -> assertEquals("The tokens would cross a network in clear to http://skyve.example/mcp: give an https URL, or an http one to localhost, 127.x.x.x or [::1]",
										network.getMessage()),
					() -> assertTrue(named127.getMessage().startsWith("The tokens would cross a network in clear"), named127.getMessage()),
					() -> assertTrue(relative.getMessage().startsWith("The tokens would cross a network in clear"), relative.getMessage()),
					() -> new McpAgentEndpoint(URI.create("http://127.0.0.1:" + port + "/mcp"), "demo", timeout).close(),
					() -> new McpAgentEndpoint(URI.create("https://skyve.example/mcp"), "demo", timeout).close(),
					() -> new McpAgentEndpoint(URI.create("http://localhost:" + port + "/mcp"), "demo", timeout).close(),
					() -> new McpAgentEndpoint(URI.create("http://[::1]:" + port + "/mcp"), "demo", timeout).close());
	}

	/**
	 * Loads the endpoint, SLF4J and the recording provider afresh, and everything else from the test's class loader, so
	 * that the endpoint's logger is bound to the recording provider.
	 */
	private static final class Recorded extends URLClassLoader {
		/**
		 * Loads from where the endpoint, SLF4J and this test are.
		 */
		Recorded() {
			super(new URL[] {location(McpAgentEndpoint.class), location(LoggerFactory.class), location(McpAgentEndpointTest.class)},
					McpAgentEndpointTest.class.getClassLoader());
		}

		/**
		 * Returns where a class was loaded from.
		 *
		 * @param type the class; never {@code null}
		 * @return its jar or folder; never {@code null}
		 */
		private static @Nonnull URL location(@Nonnull Class<?> type) {
			return type.getProtectionDomain().getCodeSource().getLocation();
		}

		/**
		 * Loads the endpoint, SLF4J and the recording provider itself, and delegates everything else.
		 *
		 * @param name the class's name; never {@code null}
		 * @param resolve whether to link the class
		 * @return the class; never {@code null}
		 * @throws ClassNotFoundException if there is no such class
		 */
		@Override
		protected Class<?> loadClass(String name, boolean resolve) throws ClassNotFoundException {
			if (! (name.startsWith("org.slf4j.") ||
					name.startsWith(McpAgentEndpoint.class.getName()) ||
					name.startsWith(McpAgentEndpointTest.class.getName() + "$Recording"))) {
				return super.loadClass(name, resolve);
			}
			synchronized (getClassLoadingLock(name)) {
				Class<?> result = findLoadedClass(name);
				if (result == null) {
					result = findClass(name);
				}
				if (resolve) {
					resolveClass(result);
				}
				return result;
			}
		}
	}

	/**
	 * An SLF4J provider whose loggers record each message, formatted, at every level.
	 */
	public static final class RecordingProvider implements SLF4JServiceProvider {
		/** The messages logged, in order. */
		public static final List<String> MESSAGES = new CopyOnWriteArrayList<>();

		/** Makes the recording loggers. */
		private final ILoggerFactory loggers = RecordingLogger::new;
		/** Makes markers, which the loggers ignore. */
		private final IMarkerFactory markers = new BasicMarkerFactory();
		/** Keeps no diagnostic context. */
		private final MDCAdapter mdc = new NOPMDCAdapter();

		@Override
		public ILoggerFactory getLoggerFactory() {
			return loggers;
		}

		@Override
		public IMarkerFactory getMarkerFactory() {
			return markers;
		}

		@Override
		public MDCAdapter getMDCAdapter() {
			return mdc;
		}

		@Override
		public String getRequestedApiVersion() {
			return "2.0.99";
		}

		@Override
		public void initialize() {
			// nothing to set up
		}
	}

	/**
	 * A logger that records each message, formatted, in {@link RecordingProvider#MESSAGES}.
	 */
	static final class RecordingLogger extends LegacyAbstractLogger {
		private static final long serialVersionUID = 1L;

		/**
		 * Names the logger.
		 *
		 * @param name the logger's name; never {@code null}
		 */
		RecordingLogger(@Nonnull String name) {
			this.name = name;
		}

		@Override
		public boolean isTraceEnabled() {
			return true;
		}

		@Override
		public boolean isDebugEnabled() {
			return true;
		}

		@Override
		public boolean isInfoEnabled() {
			return true;
		}

		@Override
		public boolean isWarnEnabled() {
			return true;
		}

		@Override
		public boolean isErrorEnabled() {
			return true;
		}

		@Override
		protected String getFullyQualifiedCallerName() {
			return null;
		}

		@Override
		protected void handleNormalizedLoggingCall(Level level, Marker marker, String pattern, Object[] arguments, Throwable throwable) {
			RecordingProvider.MESSAGES.add(MessageFormatter.basicArrayFormat(pattern, arguments));
		}
	}
}
