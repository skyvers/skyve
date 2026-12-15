package org.skyve.sail.engine;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Pattern;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.util.JSON;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reaches the agent engine of a deployed server over MCP ({@code /mcp}), so that {@link SailEngineExecutor} runs a
 * script against that server as an agent with a {@code write} token would (parity layer 2, plan_agent_mcp_2.md item 17).
 *
 * <p><b>Tokens.</b> The test that runs the script issues a {@code write} token for each user the script signs in as, and
 * gives it with the user's password to {@link #register}; {@code <login/>} then selects the user's token. The tokens
 * are kept in memory only: no method logs them or puts them in a result, a message or an exception, and
 * {@link #close()} forgets them. A user with no token, or a password other than the one registered, is refused as a
 * sign in with a wrong password is. A sign in with roles registered for the view ({@code roleNames}) throws, as a token's
 * user has its own roles in the server's database and no others.
 *
 * <p><b>The protocol.</b> Revision {@value #PROTOCOL_VERSION}: every request names it in the {@code MCP-Protocol-Version}
 * header and in its {@code _meta}, with the {@code Mcp-Method} and {@code Mcp-Name} headers, and declares form
 * elicitation in its client capabilities, without which a hold comes back with no id to confirm. A sign in asks
 * {@code server/discover} with the token, which checks that the server speaks the revision and that the token is good.
 * A request over the user's rate limit (status 429) fails at once, saying the server's reason and its
 * {@code Retry-After}: the endpoint never waits to send it again, as SAIL has no fixed waits, so a script that goes over
 * the limit must make fewer calls, or the server's limit be raised.
 *
 * <p><b>Answers.</b> A tool's result is its {@code structuredContent}; a refusal ({@code isError}) is its code, message and
 * the rest of its error as the detail; an {@code input_required} for a confirmation is a
 * {@value AgentAnswer#HUMAN_CONFIRMATION_REQUIRED} with the {@link AgentConfirmation} of its {@code requestState}, the
 * form's message and title; an {@code input_required} for a question is a {@value AgentAnswer#QUESTION_PENDING} whose
 * {@link AgentQuestion} is read with {@code observe}, because the form gives only the buttons that go on, and the
 * executor also needs those that abort, each labelled as the form's titled choices ({@code oneOf} of
 * {@code const} and {@code title}) show it; a task run's question, which no conversation holds, is read from its form
 * alone. {@link #confirm} sends the call again with the person's acceptance of the
 * confirmation's form; {@link #answer} with the person's choice in the question's form, or the form declined, as
 * {@code /mcp} answers a client that asks its person. A JSON-RPC error (an unknown tool, malformed parameters) and any
 * status but 200 and 429 is not an answer the engine gave, so it throws.
 *
 * <p>Threading: not thread-safe; one per executor, on the thread that runs the script.
 */
public final class McpAgentEndpoint implements AgentEndpoint, AutoCloseable {
	/** The MCP revision spoken, whose requests carry their version and capabilities in {@code _meta}. */
	public static final String PROTOCOL_VERSION = "2026-07-28";

	/** An IPv4 loopback address as written: 127 and three more numbers, not a name that starts {@code 127.}. */
	private static final Pattern IPV4_LOOPBACK = Pattern.compile("127(\\.\\d{1,3}){3}");
	/** The JSON-RPC method of a tool call. */
	private static final String TOOLS_CALL = "tools/call";
	/** The JSON-RPC method that asks the server's versions and capabilities. */
	private static final String DISCOVER = "server/discover";
	/** The member of a result, and of a retry's parameters, holding the server's state for the retry. */
	private static final String REQUEST_STATE = "requestState";
	/** The member of a retry's parameters holding the answers to the server's input requests. */
	private static final String INPUT_RESPONSES = "inputResponses";
	/** The input request, and its form's field, of a confirmation. */
	private static final String CONFIRM = "confirm";
	/** The input request, and its form's field, of a question. */
	private static final String ANSWER = "answer";
	/** The member naming a request's parameters. */
	private static final String PARAMS = "params";
	/** The member naming a tool, or a form field's title. */
	private static final String NAME = "name";
	/** The member holding a title. */
	private static final String TITLE = "title";
	/** The member holding a message. */
	private static final String MESSAGE = "message";
	/** The member holding a code. */
	private static final String CODE = "code";
	/** The member holding a JSON-RPC error. */
	private static final String ERROR = "error";
	/** The member of an elicitation's answer saying what the person did. */
	private static final String ACTION = "action";
	/** The header carrying the bearer token. */
	private static final String AUTHORIZATION = "Authorization";
	/** The header of a 429 that says how long the server refuses the user's requests. */
	private static final String RETRY_AFTER = "Retry-After";
	/** The status of a request over the rate limit. */
	private static final int TOO_MANY_REQUESTS = 429;
	/** The status of an answer. */
	private static final int OK = 200;

	/** Logs the calls and their outcomes, never a token, a call's arguments, or the record a hold or a question names. */
	private static final Logger LOGGER = LoggerFactory.getLogger(McpAgentEndpoint.class);

	/**
	 * A user's password and token, held in memory only. Not a record, so that its {@code toString} is
	 * {@code Object}'s and never shows the token.
	 */
	private static final class Credential {
		/** The password the script signs in with. */
		private final String password;
		/** The user's {@code write} token. */
		private final String token;

		/**
		 * Holds a password and a token.
		 *
		 * @param password the password the script signs in with; never {@code null}
		 * @param token the user's {@code write} token; never {@code null}
		 */
		Credential(@Nonnull String password, @Nonnull String token) {
			this.password = password;
			this.token = token;
		}
	}

	/**
	 * What the server answered a request.
	 *
	 * @param status the HTTP status
	 * @param body the JSON-RPC response; never {@code null}
	 */
	private record Response(int status, @Nonnull Map<String, Object> body) {}

	/** The server's {@code /mcp} URL. */
	private final URI url;
	/** The customer whose users the tokens are for. */
	private final String customerName;
	/** How long a request may take. */
	private final Duration timeout;
	/** Sends the requests. */
	private final HttpClient client;
	/** Each registered user's password and token, by user name. */
	private final Map<String, Credential> credentials = new HashMap<>();
	/** The signed-in user's credential, or {@code null} when no one is signed in. */
	private @Nullable Credential signedIn;
	/** The next JSON-RPC request's id. */
	private long nextId = 1L;

	/**
	 * Creates an endpoint with no user registered.
	 *
	 * @param url the server's {@code /mcp} URL, such as {@code http://localhost:8750/skyve/mcp}: {@code https}, or
	 * 			{@code http} to this machine only, as the tokens go in every request; never {@code null}
	 * @param customerName the customer whose users the tokens are for, such as {@code demo}; never {@code null}
	 * @param timeout how long a request may take; never {@code null}
	 * @throws IllegalArgumentException if the URL is neither {@code https} nor {@code http} to this machine, so a token
	 * 			would cross a network in clear
	 */
	public McpAgentEndpoint(@Nonnull URI url, @Nonnull String customerName, @Nonnull Duration timeout) {
		String scheme = url.getScheme();
		if ((! "https".equalsIgnoreCase(scheme)) && ((! "http".equalsIgnoreCase(scheme)) || (! isLoopback(url.getHost())))) {
			throw new IllegalArgumentException("The tokens would cross a network in clear to " + url +
												": give an https URL, or an http one to localhost, 127.x.x.x or [::1]");
		}
		this.url = url;
		this.customerName = customerName;
		this.timeout = timeout;
		client = HttpClient.newBuilder().connectTimeout(timeout).build();
	}

	/**
	 * Indicates whether a URL's host is this machine, by its name or address as written (a name is not looked up).
	 *
	 * @param host the host; {@code null} for none
	 * @return {@code true} for {@code localhost}, an IPv4 loopback address and {@code [::1]}
	 */
	private static boolean isLoopback(@Nullable String host) {
		return (host != null) && ("localhost".equalsIgnoreCase(host) || IPV4_LOOPBACK.matcher(host).matches() || "[::1]".equals(host));
	}

	/**
	 * Registers a user the script signs in as: the password it signs in with, and the {@code write} token the test
	 * issued for the user, which the sign in selects.
	 *
	 * @param userName the user name, as the script signs in with it; never {@code null}
	 * @param password the password, as the script signs in with it; never {@code null}
	 * @param token the user's token; never {@code null}
	 */
	public void register(@Nonnull String userName, @Nonnull String password, @Nonnull String token) {
		credentials.put(userName, new Credential(password, token));
	}

	/**
	 * Forgets every token, and signs out.
	 */
	@Override
	public void close() {
		credentials.clear();
		signedIn = null;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Selects the user's registered token and asks {@code server/discover} with it; refuses as a wrong
	 * 			password does a customer other than the endpoint's, a user with no token and a password other than the
	 * 			one registered; refuses with the server's message a token the server refuses.
	 * @throws IllegalStateException if roles are registered for the view, as a token's user has its database roles
	 * 			only, or the server does not speak {@value #PROTOCOL_VERSION}
	 */
	@Override
	public @Nullable String signIn(@Nullable String customer,
									@Nonnull String userName,
									@Nonnull String password,
									@Nullable List<String> roleNames) {
		signedIn = null;
		if (roleNames != null) {
			throw new IllegalStateException("Roles " + roleNames + " are registered for " + userName +
												"'s views, but over MCP a token's user has the roles the server's database gives it, and no others");
		}
		Credential credential = credentials.get(userName);
		if (((customer != null) && (! customer.equals(customerName))) ||
				(credential == null) ||
				(! MessageDigest.isEqual(password.getBytes(StandardCharsets.UTF_8), credential.password.getBytes(StandardCharsets.UTF_8)))) {
			return "The user name or password is not correct";
		}
		Response response = post(credential, DISCOVER, new LinkedHashMap<>(), null);
		int status = response.status();
		Map<String, Object> body = response.body();
		if (status != OK) {
			// the token's user may not use agents, or the token is no longer good: the server says which
			return refusedRequest(status, body);
		}
		Object supported = result(body, DISCOVER).get("supportedVersions");
		if ((! (supported instanceof List<?> versions)) || (! versions.contains(PROTOCOL_VERSION))) {
			throw new IllegalStateException("The server at " + url + " does not speak MCP " + PROTOCOL_VERSION + ": " + supported);
		}
		signedIn = credential;
		return null;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Forgets the selected token; the signed-out agent's conversations are left to expire on the server.
	 */
	@Override
	public void signOut() {
		signedIn = null;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Forgets the selected token: over MCP a sign in changes nothing in this JVM.
	 */
	@Override
	public void endAutomation() {
		signedIn = null;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @throws IllegalStateException if no one is signed in, or the server answers other than with a tool result
	 */
	@Override
	public @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return toolCall(tool, arguments, null, null);
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Sends the call again with the confirmation's id as its {@code requestState} and the person's acceptance
	 * 			of its form.
	 * @throws IllegalStateException if no one is signed in, or the server answers other than with a tool result
	 */
	@Override
	public @Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		Map<String, Object> content = new LinkedHashMap<>();
		content.put(CONFIRM, Boolean.TRUE);
		return toolCall(tool, arguments, id, Map.of(CONFIRM, accepted(content)));
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote Sends the call again with the question's id as its {@code requestState} and the person's choice in its
	 * 			form, or the form declined for no choice, which {@code /mcp} answers {@code humanDeclined}.
	 * @throws IllegalStateException if no one is signed in, or the server answers other than with a tool result
	 */
	@Override
	public @Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		Map<String, Object> response;
		if (code == null) {
			response = new LinkedHashMap<>();
			response.put(ACTION, "decline");
		}
		else {
			Map<String, Object> content = new LinkedHashMap<>();
			content.put(ANSWER, code);
			response = accepted(content);
		}
		return toolCall(tool, arguments, id, Map.of(ANSWER, response));
	}

	/**
	 * Returns an elicitation's answer of a person who accepted its form.
	 *
	 * @param content the form's values; never {@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull Map<String, Object> accepted(@Nonnull Map<String, Object> content) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(ACTION, "accept");
		result.put("content", content);
		return result;
	}

	/**
	 * Calls a tool, or sends a call again with the answers to the server's input requests, and turns the answer into
	 * the service's.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments; never {@code null}
	 * @param requestState the id of the hold or question answered, or {@code null} for a first call
	 * @param inputResponses the answers, or {@code null} for a first call
	 * @return the answer; never {@code null}
	 * @throws IllegalStateException if no one is signed in, or the server answers other than with a tool result
	 */
	private @Nonnull AgentAnswer toolCall(@Nonnull String tool,
											@Nonnull Map<String, Object> arguments,
											@Nullable String requestState,
											@Nullable Map<String, Object> inputResponses) {
		Credential credential = signedIn;
		if (credential == null) {
			throw new IllegalStateException("No one is signed in: a <login/> must succeed first");
		}
		Map<String, Object> params = new LinkedHashMap<>();
		params.put(NAME, tool);
		params.put("arguments", arguments);
		if (requestState != null) {
			params.put(REQUEST_STATE, requestState);
			params.put(INPUT_RESPONSES, inputResponses);
		}
		Response response = post(credential, TOOLS_CALL, params, tool);
		int status = response.status();
		Map<String, Object> body = response.body();
		if (status != OK) {
			throw new IllegalStateException("The server refused " + tool + ": " + refusedRequest(status, body));
		}
		Object error = body.get(ERROR);
		if (error != null) {
			throw new IllegalStateException("The server answered " + tool + " with a JSON-RPC error, not a tool result: " + error);
		}
		Map<String, Object> result = result(body, tool);
		if ("input_required".equals(result.get("resultType"))) {
			return inputRequired(credential, tool, arguments, result);
		}
		if (Boolean.TRUE.equals(result.get("isError"))) {
			return refusal(tool, result);
		}
		return new AgentAnswer(map(result.get("structuredContent"), "the structured content of " + tool), null, null);
	}

	/**
	 * Turns an {@code input_required} into the hold or question the service answered.
	 *
	 * @param credential the signed-in user's credential; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param result the result; never {@code null}
	 * @return the answer; never {@code null}
	 * @throws IllegalStateException if the result is not a confirmation's or a question's form
	 */
	private @Nonnull AgentAnswer inputRequired(@Nonnull Credential credential,
												@Nonnull String tool,
												@Nonnull Map<String, Object> arguments,
												@Nonnull Map<String, Object> result) {
		String id = Objects.requireNonNull((String) result.get(REQUEST_STATE), "the requestState of an input_required");
		Map<String, Object> requests = map(result.get("inputRequests"), "the inputRequests of " + tool);
		Object confirmation = requests.get(CONFIRM);
		if (confirmation != null) {
			Map<String, Object> form = map(map(confirmation, "the confirmation of " + tool).get(PARAMS), "the confirmation's form");
			String message = (String) Objects.requireNonNull(form.get(MESSAGE), "the confirmation's message");
			String title = fieldTitle(form, CONFIRM);
			// never the title, which names the record (its business key)
			LOGGER.info("MCP {} held for the person", tool);
			return new AgentAnswer(null,
									AgentAnswer.HUMAN_CONFIRMATION_REQUIRED,
									message,
									null,
									new AgentConfirmation(id, message, title),
									null);
		}
		if (requests.get(ANSWER) == null) {
			throw new IllegalStateException("The server asked for input on " + tool + " that is neither a confirmation nor a question: " + requests.keySet());
		}
		Map<String, Object> questionForm = map(map(requests.get(ANSWER), "the question of " + tool).get(PARAMS), "the question's form");
		Map<String, String> labels = choices(questionForm);
		AgentQuestion question;
		if (arguments.get(AgentToolNames.CONVERSATION_KEY) == null) {
			// a task run's question, which no conversation holds: its form lists every choice, as a run's own
			// question has none that ends the call
			List<AgentQuestion.Option> options = new ArrayList<>(labels.size());
			labels.forEach((code, label) -> options.add(new AgentQuestion.Option(code, label)));
			question = new AgentQuestion(id,
											fieldTitle(questionForm, ANSWER),
											(String) Objects.requireNonNull(questionForm.get(MESSAGE), "the question's message"),
											options,
											List.of());
		}
		else {
			// the form lists only the buttons that go on: the question itself, aborts and all, is in the conversation
			question = pendingQuestion(credential, tool, arguments, id, labels);
		}
		Map<String, Object> detail = new LinkedHashMap<>();
		Map<String, Object> pending = new LinkedHashMap<>();
		pending.put("id", id);
		String title = question.title();
		String questionMessage = question.message();
		pending.put(TITLE, title);
		pending.put(MESSAGE, questionMessage);
		pending.put("buttons", question.buttons());
		List<AgentQuestion.Option> options = question.options();
		List<Map<String, String>> labelled = new ArrayList<>(options.size());
		boolean relabelled = false;
		for (AgentQuestion.Option option : options) {
			String code = option.code();
			String label = option.label();
			relabelled = relabelled || (! code.equals(label));
			labelled.add(Map.of("code", code, "label", label));
		}
		if (relabelled) {
			pending.put("options", labelled);
		}
		List<String> aborts = question.aborts();
		if (! aborts.isEmpty()) {
			pending.put("aborts", aborts);
		}
		detail.put(AgentRefusal.PENDING_QUESTION_KEY, pending);
		detail.put(AgentRefusal.ASKED_KEY, Boolean.TRUE);
		LOGGER.info("MCP {} asked a question", tool);
		return new AgentAnswer(null, AgentAnswer.QUESTION_PENDING, questionMessage, detail, null, question);
	}

	/**
	 * Reads the question a call asked from its conversation, with {@code observe}.
	 *
	 * @param credential the signed-in user's credential; never {@code null}
	 * @param tool the tool that asked; never {@code null}
	 * @param arguments the call's arguments, which name its conversation; never {@code null}
	 * @param id the question's id, from the form's {@code requestState}; never {@code null}
	 * @param labels each choice's label by its code, as the form shows those that go on; never {@code null}
	 * @return the question, each button labelled as the form shows it, or by its code if the form does not show it;
	 * 			never {@code null}
	 * @throws IllegalStateException if the call names no conversation, or its conversation waits for no question or
	 * 			another one
	 */
	private @Nonnull AgentQuestion pendingQuestion(@Nonnull Credential credential,
													@Nonnull String tool,
													@Nonnull Map<String, Object> arguments,
													@Nonnull String id,
													@Nonnull Map<String, String> labels) {
		Object conversation = arguments.get(AgentToolNames.CONVERSATION_KEY);
		if (conversation == null) {
			throw new IllegalStateException(tool + " asked a question, but names no conversation to read it from");
		}
		Map<String, Object> observeArguments = new LinkedHashMap<>();
		observeArguments.put(AgentToolNames.CONVERSATION_KEY, conversation);
		Map<String, Object> params = new LinkedHashMap<>();
		params.put(NAME, AgentToolNames.OBSERVE);
		params.put("arguments", observeArguments);
		Response response = post(credential, TOOLS_CALL, params, AgentToolNames.OBSERVE);
		int status = response.status();
		Map<String, Object> body = response.body();
		if (status != OK) {
			throw new IllegalStateException("The server refused to observe the question of " + tool + ": " + refusedRequest(status, body));
		}
		Map<String, Object> result = result(body, AgentToolNames.OBSERVE);
		Map<String, Object> observation = map(result.get("structuredContent"), "the observation of the question of " + tool);
		Map<String, Object> pending = map(observation.get(AgentRefusal.PENDING_QUESTION_KEY), "the pending question of " + tool);
		if (! id.equals(pending.get("id"))) {
			throw new IllegalStateException("The conversation of " + tool + " waits for another question than the one it asked");
		}
		List<String> buttons = strings(pending.get("buttons"));
		List<AgentQuestion.Option> options = new ArrayList<>(buttons.size());
		for (String button : buttons) {
			options.add(new AgentQuestion.Option(button, labels.getOrDefault(button, button)));
		}
		return new AgentQuestion(id,
									(String) Objects.requireNonNull(pending.get(TITLE), "the question's title"),
									(String) Objects.requireNonNull(pending.get(MESSAGE), "the question's message"),
									options,
									strings(pending.get("aborts")));
	}

	/**
	 * Reads the choices of a question's form: its field's {@code oneOf}, each a {@code const} (the code to answer
	 * with) titled with its label, as the 2025-11-25 revision's titled single-select enum is written.
	 *
	 * @param form the question's {@code elicitation/create} params; never {@code null}
	 * @return each choice's label by its code, in the form's order; never {@code null}
	 * @throws IllegalStateException if the field has no {@code oneOf}, or a choice is not a titled {@code const}
	 */
	private static @Nonnull Map<String, String> choices(@Nonnull Map<String, Object> form) {
		Map<String, Object> schema = map(form.get("requestedSchema"), "the form's schema");
		Map<String, Object> field = map(map(schema.get("properties"), "the form's fields").get(ANSWER), "the form's " + ANSWER + " field");
		if (! (field.get("oneOf") instanceof List<?> oneOf)) {
			throw new IllegalStateException("Expected the question's field to list its choices in oneOf, but it is " + field);
		}
		Map<String, String> result = new LinkedHashMap<>();
		for (Object choice : oneOf) {
			Map<String, Object> titled = map(choice, "a choice of the question's form");
			result.put((String) Objects.requireNonNull(titled.get("const"), "a choice's const"),
						(String) Objects.requireNonNull(titled.get(TITLE), "a choice's title"));
		}
		return result;
	}

	/**
	 * Turns a tool's refusal ({@code isError}) into the service's: its code and message, and the rest of its error as
	 * the detail, if it has any.
	 *
	 * @param tool the tool; never {@code null}
	 * @param result the result; never {@code null}
	 * @return the answer; never {@code null}
	 * @throws IllegalStateException if the refusal is not the error object {@code /mcp} writes, or is a hold, which the
	 * 			server asks the person instead of refusing when the request declares form elicitation
	 */
	private static @Nonnull AgentAnswer refusal(@Nonnull String tool, @Nonnull Map<String, Object> result) {
		List<?> content = (List<?>) Objects.requireNonNull(result.get("content"), "the content of the refusal of " + tool);
		if (content.isEmpty()) {
			throw new IllegalStateException("Expected the refusal of " + tool + " to have a text block, but its content is empty");
		}
		Map<String, Object> block = map(content.get(0), "the refusal's text block");
		Map<String, Object> text = json((String) Objects.requireNonNull(block.get("text"), "the refusal's text"), "the refusal of " + tool);
		Map<String, Object> error = map(text.get(ERROR), "the refusal's error");
		String code = (String) Objects.requireNonNull(error.get(CODE), "the refusal's code");
		String message = (String) Objects.requireNonNull(error.get(MESSAGE), "the refusal's message");
		if (AgentAnswer.HUMAN_CONFIRMATION_REQUIRED.equals(code)) {
			throw new IllegalStateException("The server held " + tool + " without asking the person, so the hold has no id to confirm: " + message);
		}
		Map<String, Object> detail = new LinkedHashMap<>(error);
		detail.remove(CODE);
		detail.remove(MESSAGE);
		LOGGER.info("MCP {} refused: {}", tool, code);
		return new AgentAnswer(null, code, message, detail.isEmpty() ? null : detail, null, null);
	}

	/**
	 * Returns the title of a form's field.
	 *
	 * @param form the elicitation's parameters; never {@code null}
	 * @param field the field; never {@code null}
	 * @return the title; never {@code null}
	 */
	private static @Nonnull String fieldTitle(@Nonnull Map<String, Object> form, @Nonnull String field) {
		Map<String, Object> schema = map(form.get("requestedSchema"), "the form's schema");
		Map<String, Object> properties = map(schema.get("properties"), "the form's fields");
		return (String) Objects.requireNonNull(map(properties.get(field), "the form's " + field + " field").get(TITLE), "the form field's title");
	}

	/**
	 * Says why the server refused a request: its status and its JSON-RPC error's message (the server never puts the
	 * token in it).
	 *
	 * @param status the HTTP status
	 * @param body the response; never {@code null}
	 * @return the reason; never {@code null}
	 */
	private static @Nonnull String refusedRequest(int status, @Nonnull Map<String, Object> body) {
		Object error = body.get(ERROR);
		Object message = (error instanceof Map<?, ?> map) ? map.get(MESSAGE) : body;
		return "HTTP " + status + ": " + message;
	}

	/**
	 * Posts a JSON-RPC request with the user's token.
	 *
	 * @param credential the user's credential; never {@code null}
	 * @param method the method; never {@code null}
	 * @param params the parameters, to which the request's {@code _meta} is added; never {@code null}
	 * @param tool the tool called, for the {@code Mcp-Name} header, or {@code null} for another method
	 * @return the server's answer; never {@code null}
	 * @throws IllegalStateException if the server cannot be reached, refuses the request as over the user's rate limit
	 * 			(429), or answers something that is not JSON
	 */
	private @Nonnull Response post(@Nonnull Credential credential,
									@Nonnull String method,
									@Nonnull Map<String, Object> params,
									@Nullable String tool) {
		Map<String, Object> meta = new LinkedHashMap<>();
		meta.put("io.modelcontextprotocol/protocolVersion", PROTOCOL_VERSION);
		meta.put("io.modelcontextprotocol/clientInfo", Map.of(NAME, "skyve-sail", "version", "1"));
		meta.put("io.modelcontextprotocol/clientCapabilities", Map.of("elicitation", Map.of("form", Map.of())));
		params.put("_meta", meta);
		Map<String, Object> message = new LinkedHashMap<>();
		message.put("jsonrpc", "2.0");
		message.put("id", Long.valueOf(nextId++));
		message.put("method", method);
		message.put(PARAMS, params);
		HttpRequest.Builder builder = HttpRequest.newBuilder(url)
													.timeout(timeout)
													.header("Content-Type", "application/json")
													.header("Accept", "application/json, text/event-stream")
													.header("MCP-Protocol-Version", PROTOCOL_VERSION)
													.header("Mcp-Method", method)
													.header(AUTHORIZATION, "Bearer " + credential.token)
													.POST(HttpRequest.BodyPublishers.ofString(JSON.marshall(message), StandardCharsets.UTF_8));
		if (tool != null) {
			builder.header("Mcp-Name", tool);
		}
		HttpResponse<String> response = send(builder.build(), method);
		int status = response.statusCode();
		String text = response.body();
		if (status == TOO_MANY_REQUESTS) {
			// never waited out: SAIL has no fixed waits, and the server says why (its JSON-RPC error never holds the token)
			String retryAfter = response.headers().firstValue(RETRY_AFTER).orElse("not given");
			throw new IllegalStateException("The server refused " + method + " as over the user's rate limit (HTTP 429, " + RETRY_AFTER + " " +
												retryAfter + "); the endpoint does not wait to send it again: " + text);
		}
		return new Response(status, json(text, "the response to " + method));
	}

	/**
	 * Sends a request.
	 *
	 * @param request the request; never {@code null}
	 * @param method the request's method, for a failure; never {@code null}
	 * @return the response; never {@code null}
	 * @throws IllegalStateException if the server cannot be reached, or the thread is interrupted
	 */
	private @Nonnull HttpResponse<String> send(@Nonnull HttpRequest request, @Nonnull String method) {
		try {
			return client.send(request, HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
		}
		catch (IOException e) {
			throw new IllegalStateException("Could not send " + method + " to " + url, e);
		}
		catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			throw new IllegalStateException("Interrupted sending " + method + " to " + url, e);
		}
	}

	/**
	 * Returns a JSON-RPC response's result.
	 *
	 * @param body the response; never {@code null}
	 * @param what the method or tool answered, for a failure; never {@code null}
	 * @return the result; never {@code null}
	 * @throws IllegalStateException if the result is not an object
	 */
	private static @Nonnull Map<String, Object> result(@Nonnull Map<String, Object> body, @Nonnull String what) {
		return map(body.get("result"), "the result of " + what);
	}

	/**
	 * Parses a JSON object.
	 *
	 * @param text the JSON; never {@code null}
	 * @param what what it is, for a failure; never {@code null}
	 * @return the object; never {@code null}
	 * @throws IllegalStateException if the text is not a JSON object
	 */
	private static @Nonnull Map<String, Object> json(@Nonnull String text, @Nonnull String what) {
		Object parsed;
		try {
			parsed = JSON.unmarshall(text, Map.class);
		}
		catch (Exception e) {
			throw new IllegalStateException("Expected " + what + " to be JSON", e);
		}
		return map(parsed, what);
	}

	/**
	 * Returns a JSON value as an object.
	 *
	 * @param value the value; may be {@code null}
	 * @param what what it is, for a failure; never {@code null}
	 * @return the object; never {@code null}
	 * @throws IllegalStateException if the value is not an object
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull Map<String, Object> map(@Nullable Object value, @Nonnull String what) {
		if (value instanceof Map<?, ?> result) {
			return (Map<String, Object>) result;
		}
		throw new IllegalStateException("Expected " + what + " to be a JSON object, but it is " + value);
	}

	/**
	 * Returns a JSON value as a list of texts.
	 *
	 * @param value the value; {@code null} for none
	 * @return the texts; never {@code null}
	 * @throws IllegalStateException if the value is not a list of texts
	 */
	private static @Nonnull List<String> strings(@Nullable Object value) {
		if (value == null) {
			return List.of();
		}
		if (value instanceof List<?> list) {
			return list.stream().map(String.class::cast).toList();
		}
		throw new IllegalStateException("Expected a list of button codes, but it is " + value);
	}
}
