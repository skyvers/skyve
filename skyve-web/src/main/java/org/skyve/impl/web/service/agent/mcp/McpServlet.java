package org.skyve.impl.web.service.agent.mcp;

import java.io.IOException;
import java.io.InputStream;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentService;
import org.skyve.agent.AgentTool;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.util.JSON;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

/**
 * The agent service ({@link AgentService}) over MCP: the Streamable HTTP transport at {@code /mcp}, with JSON answers,
 * for agents holding a bearer token that a user issued.
 *
 * <p>Both eras of the protocol are served on the one endpoint (see {@link McpHeaders}): a modern client (revision
 * {@value McpHeaders#MODERN_VERSION}) names its version in every request and may start with {@code server/discover};
 * a legacy client (revisions {@value McpHeaders#LATEST_LEGACY_VERSION} and earlier) starts with {@code initialize},
 * and no session is minted for it. The methods are {@code initialize}, {@code ping}, {@code server/discover},
 * {@code tools/list} and {@code tools/call}; a notification is accepted with status 202 and no body.
 *
 * <p>A {@code POST} is checked in this order, and the first refusal answers: its {@code Origin} (status 403 unless it
 * has none or it is the server's own); its body (status 400 unless it is one JSON-RPC request or notification of at
 * most {@value #MAXIMUM_BODY_BYTES} bytes); its {@code Authorization: Bearer} token (status 401 with
 * {@code WWW-Authenticate} if it has none or the service refuses it, 403 if the token's user may not use agents); its
 * request metadata headers (status 400); then the method (status 404 for one the server does not implement). A tool
 * call over the principal's rate limit answers status 429 with {@code Retry-After}; a tool's refusal is a tool result
 * with {@code isError}; an unexpected failure answers status 500 with a logged reference and never its message.
 *
 * <p>Every request runs on the thread's persistence and ends in a rollback, so a request changes no data even if code
 * it reaches tries to; the service itself records the token's use. No HTTP session is created or read: a session the
 * request carries is ignored, and a token in the query string is never read. {@code GET} and {@code DELETE} answer 405
 * with {@code Allow: POST}.
 *
 * <p>Threading: stateless and thread-safe; each request uses its thread's persistence.
 */
public class McpServlet extends HttpServlet {
	/** The servlet's serial form, which a container may use to serialise it. */
	private static final long serialVersionUID = 2304693563414262718L;

	/** Logs refusals, unreadable requests and failures, never a request's body or token. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(McpServlet.class);

	/** The servlet path the endpoint is mapped to in {@code web.xml}. */
	public static final String PATH = "/mcp";

	/** The most a request's body may hold. */
	static final int MAXIMUM_BODY_BYTES = 64 * 1024;
	/** The realm a refused token is challenged with. */
	static final String CHALLENGE = "Bearer realm=\"Skyve\"";
	/** The challenge for a token that was sent and refused (RFC 6750). */
	static final String INVALID_TOKEN_CHALLENGE = CHALLENGE + ", error=\"invalid_token\"";
	/** The scheme of an {@code Authorization} header's bearer token, with its space. */
	private static final String BEARER = "Bearer ";
	/** The HTTP status of a call over the rate limit. */
	static final int TOO_MANY_REQUESTS = 429;
	/** The name the server gives itself in {@code initialize} and {@code server/discover}. */
	static final String SERVER_NAME = "Skyve";

	/**
	 * How long, in milliseconds, a client may keep a {@code server/discover} or {@code tools/list} result before it
	 * fetches it again (MCP's {@code ttlMs} caching hint): both change only with a new version of the application.
	 */
	static final long CACHE_MILLIS = 5L * 60L * 1000L;

	/** The {@code data.code} of a refused origin. */
	static final String FORBIDDEN_ORIGIN = "forbiddenOrigin";
	/** The {@code data.code} of a missing or refused token. */
	static final String UNAUTHORIZED = "unauthorized";
	/** The {@code data.code} of a token whose user may not use agents. */
	static final String FORBIDDEN = "forbidden";

	/** The member naming the JSON-RPC version. */
	private static final String JSONRPC = "jsonrpc";
	/** The JSON-RPC version, the only one served. */
	private static final String JSONRPC_VERSION = "2.0";
	/** The member holding a request's result. */
	private static final String RESULT = "result";
	/** The member holding a request's error. */
	private static final String ERROR = "error";
	/** The member holding a tool result's content blocks. */
	private static final String CONTENT = "content";
	/** The member saying whether a tool result is a refusal. */
	private static final String IS_ERROR = "isError";
	/** The member naming a tool, or the server in its information. */
	private static final String NAME = "name";
	/** The member holding a request's id. */
	private static final String ID = "id";
	/** The member naming a request's method. */
	private static final String METHOD = "method";
	/** The member holding a request's parameters. */
	private static final String PARAMS = "params";
	/** The member holding MCP metadata, in parameters and results. */
	private static final String META = "_meta";
	/** The member holding an error's code. */
	private static final String CODE = "code";
	/** The member holding an error's message. */
	private static final String MESSAGE = "message";
	/** The member holding the service's instructions for an agent. */
	private static final String INSTRUCTIONS = "instructions";
	/** The member holding the server's capabilities. */
	private static final String CAPABILITIES = "capabilities";
	/** The member, and capability, of the tools. */
	private static final String TOOLS = "tools";
	/** The member saying a modern result is complete. */
	private static final String RESULT_TYPE = "resultType";
	/** The member of MCP's caching hint: how long a result stays fresh. */
	private static final String TTL_MS = "ttlMs";
	/** The member of MCP's caching hint: who may share a cached result. */
	private static final String CACHE_SCOPE = "cacheScope";
	/** The cache scope of a result that is the same for every token. */
	private static final String CACHE_SCOPE_PUBLIC = "public";
	/** The cache scope of a result that depends on the token, which a cache must not share with another. */
	private static final String CACHE_SCOPE_PRIVATE = "private";

	/** A legacy client's first request. */
	static final String INITIALIZE = "initialize";
	/** A liveness check. */
	static final String PING = "ping";
	/** A modern client's request for the server's versions and capabilities. */
	static final String DISCOVER = "server/discover";
	/** The request for the tools the principal may call. */
	static final String TOOLS_LIST = "tools/list";

	/** The request header naming the page that sent a browser's request. */
	private static final String ORIGIN_HEADER = "Origin";
	/** The request header carrying the bearer token. */
	private static final String AUTHORIZATION_HEADER = "Authorization";
	/** The response header challenging a client for a token. */
	private static final String WWW_AUTHENTICATE_HEADER = "WWW-Authenticate";
	/** The response header of a 405, naming the methods the endpoint answers. */
	private static final String ALLOW_HEADER = "Allow";
	/** The methods the endpoint answers. */
	private static final String ALLOWED_METHODS = "POST";
	/** The response header saying how long a client over the rate limit should wait. */
	private static final String RETRY_AFTER_HEADER = "Retry-After";
	/** The response header that keeps an answer out of browser and proxy caches. */
	private static final String CACHE_CONTROL_HEADER = "Cache-Control";
	/** What {@link #CACHE_CONTROL_HEADER} says: never keep an answer. */
	private static final String NEVER_CACHE = "private,no-cache,no-store";
	/** The response header with the date an answer goes stale, for HTTP/1.0 caches. */
	private static final String EXPIRES_HEADER = "Expires";

	/**
	 * Answers one JSON-RPC request or notification (see the class comment). A request that cannot be read, or an
	 * answer that cannot be written, as when the client has gone, is logged without the request's body.
	 */
	@Override
	protected void doPost(HttpServletRequest request, HttpServletResponse response) {
		try {
			post(request, response);
		}
		catch (IOException e) {
			LOGGER.warn("Could not read an MCP request or write its answer", e);
		}
	}

	/**
	 * Refuses a {@code GET}: the endpoint offers no stream to listen on.
	 */
	@Override
	protected void doGet(HttpServletRequest request, HttpServletResponse response) {
		notAllowed(response);
	}

	/**
	 * Refuses a {@code DELETE}: the endpoint keeps no session to end.
	 */
	@Override
	protected void doDelete(HttpServletRequest request, HttpServletResponse response) {
		notAllowed(response);
	}

	/**
	 * Answers 405 with {@code Allow: POST} and no body.
	 *
	 * @param response the response; must not be {@code null}
	 */
	private static void notAllowed(@Nonnull HttpServletResponse response) {
		response.setStatus(HttpServletResponse.SC_METHOD_NOT_ALLOWED);
		response.setHeader(ALLOW_HEADER, ALLOWED_METHODS);
	}

	/**
	 * Checks and answers one {@code POST}, on the thread's persistence, which is always rolled back and closed.
	 *
	 * @param request the request; must not be {@code null}
	 * @param response the response; must not be {@code null}
	 * @throws IOException if the request cannot be read or the answer written
	 */
	private static void post(@Nonnull HttpServletRequest request, @Nonnull HttpServletResponse response) throws IOException {
		noCache(response);
		if (! McpHeaders.originAllowed(request.getHeader(ORIGIN_HEADER), Util.getServerUrl())) {
			LOGGER.warn("MCP request refused: its Origin is not this server's");
			write(response, HttpServletResponse.SC_FORBIDDEN, refused(null, McpError.SERVER_ERROR, "The request's Origin may not use this server", FORBIDDEN_ORIGIN));
			return;
		}
		Map<String, Object> message;
		try {
			message = message(request);
		}
		catch (McpError e) {
			write(response, e.getStatus(), error(null, e));
			return;
		}
		Object id = message.get(ID);
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			AgentPrincipal principal;
			try {
				persistence.begin();
				principal = principal(request, response, id);
			}
			catch (RuntimeException e) {
				// the database, the token's customer or its row failed: answered as any failure, never as a page
				failed(response, id, "MCP authentication failed", e);
				return;
			}
			if (principal != null) {
				answer(request, response, message, principal);
			}
		}
		finally {
			// a read changes nothing: anything the request did is rolled back, and the persistence is always closed
			try {
				persistence.rollback();
			}
			finally {
				persistence.commit(true);
			}
		}
	}

	/**
	 * Authenticates the request's bearer token, or answers its refusal: status 401 with {@code WWW-Authenticate} if
	 * there is no bearer token or the service refuses it, status 403 if the token's user may not use agents.
	 *
	 * @param request the request; must not be {@code null}
	 * @param response the response; must not be {@code null}
	 * @param id the request's id, or {@code null} for a notification
	 * @return the principal, or {@code null} if the refusal has been answered
	 * @throws IOException if a refusal cannot be written
	 */
	private static @Nullable AgentPrincipal principal(@Nonnull HttpServletRequest request,
														@Nonnull HttpServletResponse response,
														@Nullable Object id)
	throws IOException {
		String authorization = request.getHeader(AUTHORIZATION_HEADER);
		if ((authorization == null) || (! authorization.regionMatches(true, 0, BEARER, 0, BEARER.length()))) {
			response.setHeader(WWW_AUTHENTICATE_HEADER, CHALLENGE);
			write(response, HttpServletResponse.SC_UNAUTHORIZED, refused(id, McpError.SERVER_ERROR, "The request needs an Authorization header with a bearer token", UNAUTHORIZED));
			return null;
		}
		AgentPrincipal result;
		try {
			result = EXT.getAgentService().authenticate(authorization.substring(BEARER.length()).strip());
		}
		catch (@SuppressWarnings("unused") SecurityException e) {
			// the service has logged why
			write(response, HttpServletResponse.SC_FORBIDDEN, refused(id, McpError.SERVER_ERROR, "The token's user may not use agents", FORBIDDEN));
			return null;
		}
		if (result == null) {
			response.setHeader(WWW_AUTHENTICATE_HEADER, INVALID_TOKEN_CHALLENGE);
			write(response, HttpServletResponse.SC_UNAUTHORIZED, refused(id, McpError.SERVER_ERROR, "The token is not valid: it is unknown, expired or revoked", UNAUTHORIZED));
		}
		return result;
	}

	/**
	 * Answers an authenticated message: checks its request metadata headers (a notification's too), then accepts a
	 * notification or runs a request's method. A refusal is answered with its status and JSON-RPC error; an unexpected
	 * failure with status 500 and a logged reference.
	 *
	 * @param request the request; must not be {@code null}
	 * @param response the response; must not be {@code null}
	 * @param message the JSON-RPC request or notification; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @throws IOException if the answer cannot be written
	 */
	private static void answer(@Nonnull HttpServletRequest request,
								@Nonnull HttpServletResponse response,
								@Nonnull Map<String, Object> message,
								@Nonnull AgentPrincipal principal)
	throws IOException {
		Object id = message.get(ID);
		String method = (String) message.get(METHOD);
		Map<String, Object> params = params(message);
		String metaVersion = metaVersion(params);
		try {
			McpHeaders.check(request.getHeader(McpHeaders.PROTOCOL_VERSION),
								request.getHeader(McpHeaders.METHOD),
								request.getHeader(McpHeaders.NAME),
								method,
								(params.get(NAME) instanceof String name) ? name : null,
								metaVersion);
			if (id == null) {
				// a notification: there is nothing to answer
				response.setStatus(HttpServletResponse.SC_ACCEPTED);
				return;
			}
			Map<String, Object> result = dispatch(response, method, params, principal);
			if (metaVersion != null) {
				result.put(RESULT_TYPE, "complete");
			}
			Map<String, Object> body = new LinkedHashMap<>();
			body.put(JSONRPC, JSONRPC_VERSION);
			body.put(ID, id);
			body.put(RESULT, result);
			write(response, HttpServletResponse.SC_OK, JSON.marshall(body));
		}
		catch (McpError e) {
			write(response, e.getStatus(), error(id, e));
		}
		catch (Exception e) {
			failed(response, id, "MCP request failed for method " + method, e);
		}
	}

	/**
	 * Answers an unexpected failure: status 500 with {@link McpError#INTERNAL_ERROR} and the reference it is logged
	 * under, never its message. A failure that Skyve logs as a user's message has no reference.
	 *
	 * @param response the response; must not be {@code null}
	 * @param id the request's id, or {@code null} for none
	 * @param context what failed, for the log; must not be {@code null}
	 * @param e the failure; must not be {@code null}
	 * @throws IOException if the answer cannot be written
	 */
	private static void failed(@Nonnull HttpServletResponse response, @Nullable Object id, @Nonnull String context, @Nonnull Exception e)
	throws IOException {
		String reference = WebErrorUtil.logFailureAndGetReference(LOGGER, context, e);
		String text = (reference == null) ? "The request failed" : ("The request failed. Reference: " + reference);
		write(response, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, error(id, McpError.INTERNAL_ERROR, text, null));
	}

	/**
	 * Runs a request's method.
	 *
	 * @param response the response, whose {@code Retry-After} a call over the rate limit sets; must not be
	 * 			{@code null}
	 * @param method the method; must not be {@code null}
	 * @param params the request's params; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 * @throws McpError status 404 with {@link McpError#METHOD_NOT_FOUND} for a method the server does not implement,
	 * 			or a refusal of {@code tools/call}
	 */
	private static @Nonnull Map<String, Object> dispatch(@Nonnull HttpServletResponse response,
															@Nonnull String method,
															@Nonnull Map<String, Object> params,
															@Nonnull AgentPrincipal principal)
	throws McpError {
		AgentService service = EXT.getAgentService();
		return switch (method) {
			case INITIALIZE -> initialize(params, service);
			case PING -> new LinkedHashMap<>();
			case DISCOVER -> discover(service);
			case TOOLS_LIST -> toolsList(service, principal);
			case McpHeaders.TOOLS_CALL -> call(response, params, service, principal);
			default -> throw new McpError(HttpServletResponse.SC_NOT_FOUND, McpError.METHOD_NOT_FOUND, "Method not found", null);
		};
	}

	/**
	 * Answers a legacy client's {@code initialize}: the protocol version it asked for if the server speaks it as a
	 * legacy version, else {@value McpHeaders#LATEST_LEGACY_VERSION}; the tools capability; the server's name and
	 * version; and the service's instructions. No session is minted.
	 *
	 * @param params the request's params; must not be {@code null}
	 * @param service the agent service; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> initialize(@Nonnull Map<String, Object> params, @Nonnull AgentService service) {
		Object requested = params.get("protocolVersion");
		boolean legacy = (requested instanceof String) &&
							(! McpHeaders.MODERN_VERSION.equals(requested)) &&
							McpHeaders.SUPPORTED_VERSIONS.contains(requested);
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("protocolVersion", legacy ? requested : McpHeaders.LATEST_LEGACY_VERSION);
		result.put(CAPABILITIES, Map.of(TOOLS, Map.of("listChanged", Boolean.FALSE)));
		result.put("serverInfo", serverInfo());
		result.put(INSTRUCTIONS, service.instructions());
		return result;
	}

	/**
	 * Answers {@code server/discover}: the protocol versions the server speaks, the tools capability, the server's
	 * name and version, and the service's instructions, with MCP's caching hints. Nothing in it depends on the token,
	 * so its cache scope is public.
	 *
	 * @param service the agent service; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> discover(@Nonnull AgentService service) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("supportedVersions", McpHeaders.SUPPORTED_VERSIONS);
		result.put(CAPABILITIES, Map.of(TOOLS, Map.of()));
		result.put(META, Map.of("io.modelcontextprotocol/serverInfo", serverInfo()));
		result.put(INSTRUCTIONS, service.instructions());
		result.put(TTL_MS, Long.valueOf(CACHE_MILLIS));
		result.put(CACHE_SCOPE, CACHE_SCOPE_PUBLIC);
		return result;
	}

	/**
	 * Returns the server's name and version.
	 *
	 * @return a new map of {@code name} and {@code version}; never {@code null}
	 */
	private static @Nonnull Map<String, Object> serverInfo() {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(NAME, SERVER_NAME);
		result.put("version", UtilImpl.SKYVE_VERSION);
		return result;
	}

	/**
	 * Answers {@code tools/list}: the tools the principal may call, in the service's order, with MCP's caching hints.
	 * The tools follow the token's scopes, so its cache scope is private: a cache must not share it with another token.
	 *
	 * @param service the agent service; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> toolsList(@Nonnull AgentService service, @Nonnull AgentPrincipal principal) {
		List<AgentTool> tools = service.tools(principal);
		List<Map<String, Object>> list = new ArrayList<>(tools.size());
		for (AgentTool tool : tools) {
			Map<String, Object> each = new LinkedHashMap<>();
			each.put(NAME, tool.name());
			each.put("title", tool.title());
			each.put("description", tool.description());
			each.put("inputSchema", tool.inputSchema());
			each.put("outputSchema", tool.outputSchema());
			list.add(each);
		}
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(TOOLS, list);
		result.put(TTL_MS, Long.valueOf(CACHE_MILLIS));
		result.put(CACHE_SCOPE, CACHE_SCOPE_PRIVATE);
		return result;
	}

	/**
	 * Answers {@code tools/call}: runs the tool through the service in a transaction of the principal's user, which the
	 * request always rolls back. A result is answered as {@code structuredContent} with its JSON in a text block too; a
	 * refusal as a text block of {@code {"error":{"code":..., "message":...}}} with {@code isError} (and no
	 * {@code structuredContent}, which would have to match the tool's output schema).
	 *
	 * @param response the response, whose {@code Retry-After} a call over the rate limit sets; must not be
	 * 			{@code null}
	 * @param params the request's params; must not be {@code null}
	 * @param service the agent service; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 * @throws McpError {@link McpError#INVALID_PARAMS} if the request names no tool or one the principal cannot call,
	 * 			or its arguments are not an object; status 429 with {@link McpError#SERVER_ERROR} and {@code data.code}
	 * 			{@value AgentRefusal#RATE_LIMITED} for a call over the principal's rate limit
	 */
	private static @Nonnull Map<String, Object> call(@Nonnull HttpServletResponse response,
														@Nonnull Map<String, Object> params,
														@Nonnull AgentService service,
														@Nonnull AgentPrincipal principal)
	throws McpError {
		String name = (params.get(NAME) instanceof String string) ? string : null;
		if ((name == null) || (! callable(service, principal, name))) {
			throw new McpError(HttpServletResponse.SC_OK, McpError.INVALID_PARAMS, "Unknown tool", null);
		}
		Object arguments = params.get("arguments");
		if ((arguments != null) && (! (arguments instanceof Map<?, ?>))) {
			throw new McpError(HttpServletResponse.SC_OK, McpError.INVALID_PARAMS, "The tool's arguments must be an object", null);
		}
		@SuppressWarnings("unchecked")
		Map<String, Object> argumentMap = (arguments == null) ? new LinkedHashMap<>() : (Map<String, Object>) arguments;

		// authenticate ended its transaction: the tool runs in another, as the principal's user, which the request
		// rolls back (see post)
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		persistence.begin();
		persistence.setUser(principal.user());
		AgentAnswer answer = service.call(principal, name, argumentMap);

		String code = answer.code();
		Map<String, Object> result = new LinkedHashMap<>();
		if (AgentRefusal.RATE_LIMITED.equals(code)) {
			int retryAfterSeconds = answer.retryAfterSeconds();
			response.setHeader(RETRY_AFTER_HEADER, String.valueOf(retryAfterSeconds));
			Map<String, Object> data = new LinkedHashMap<>();
			data.put(CODE, code);
			data.put("retryAfterSeconds", Integer.valueOf(retryAfterSeconds));
			throw new McpError(TOO_MANY_REQUESTS, McpError.SERVER_ERROR, String.valueOf(answer.message()), data);
		}
		if (code != null) {
			Map<String, Object> refusal = new LinkedHashMap<>();
			refusal.put(CODE, code);
			refusal.put(MESSAGE, answer.message());
			result.put(CONTENT, List.of(text(JSON.marshall(Map.of(ERROR, refusal)))));
			result.put(IS_ERROR, Boolean.TRUE);
			return result;
		}
		Map<String, Object> structured = answer.result();
		result.put(CONTENT, List.of(text(JSON.marshall(structured))));
		result.put("structuredContent", structured);
		result.put(IS_ERROR, Boolean.FALSE);
		return result;
	}

	/**
	 * Returns whether a principal may call a tool.
	 *
	 * <p>Complexity: O(t) time, where t is the number of tools.
	 *
	 * @param service the agent service; never {@code null}
	 * @param principal the authenticated agent; never {@code null}
	 * @param name the tool's name; never {@code null}
	 * @return {@code true} if the tool is one of the principal's
	 */
	private static boolean callable(@Nonnull AgentService service, @Nonnull AgentPrincipal principal, @Nonnull String name) {
		for (AgentTool tool : service.tools(principal)) {
			if (tool.name().equals(name)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Makes a text content block.
	 *
	 * @param text the text; never {@code null}
	 * @return a new map of {@code type} and {@code text}; never {@code null}
	 */
	private static @Nonnull Map<String, Object> text(@Nonnull String text) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("type", "text");
		result.put("text", text);
		return result;
	}

	/**
	 * Reads the request's body as one JSON-RPC request or notification, without making Java objects or documents from
	 * it.
	 *
	 * @param request the request; must not be {@code null}
	 * @return the message: an object with {@code jsonrpc} {@code "2.0"}, a string {@code method}, an {@code id} that is
	 * 			a string or an integer (a {@code Long}) or absent, and {@code params} that is an object or absent; never
	 * 			{@code null}
	 * @throws McpError status 400 with {@link McpError#INVALID_REQUEST} for a body over
	 * 			{@value #MAXIMUM_BODY_BYTES} bytes, a batch, a number out of range, an id with a fraction or anything else
	 * 			that is not one such message, or with {@link McpError#PARSE_ERROR} for a body that is not one JSON value
	 * @throws IOException if the body cannot be read
	 */
	private static @Nonnull Map<String, Object> message(@Nonnull HttpServletRequest request) throws McpError, IOException {
		byte[] bytes;
		try (InputStream in = request.getInputStream()) {
			bytes = in.readNBytes(MAXIMUM_BODY_BYTES + 1);
		}
		if (bytes.length > MAXIMUM_BODY_BYTES) {
			throw invalid("The request is larger than " + MAXIMUM_BODY_BYTES + " bytes");
		}
		String text = new String(bytes, StandardCharsets.UTF_8);
		Object json;
		try {
			json = JSON.unmarshall(text, Object.class);
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			// an integer too big for a long, as an id might be: JSON, but not a request the server can answer
			throw invalid("The request has a number that is out of range");
		}
		catch (@SuppressWarnings("unused") Exception e) {
			throw notJson(bytes.length);
		}
		if (! text.substring(endOfValue(text)).isBlank()) {
			// the reader stops at the end of the first value: anything after it is not one message
			throw notJson(bytes.length);
		}
		if (json instanceof List<?>) {
			throw invalid("Batches are not supported: send one request or notification");
		}
		if (! (json instanceof Map<?, ?> map)) {
			throw invalid("The request is not a JSON-RPC request or notification");
		}
		Object id = map.get(ID);
		Object params = map.get(PARAMS);
		if ((! JSONRPC_VERSION.equals(map.get(JSONRPC))) ||
				(! (map.get(METHOD) instanceof String)) ||
				(map.containsKey(ID) && (! (id instanceof String)) && (! (id instanceof Long))) ||
				((params != null) && (! (params instanceof Map<?, ?>)))) {
			throw invalid("The request is not a JSON-RPC request or notification");
		}
		@SuppressWarnings("unchecked")
		Map<String, Object> result = (Map<String, Object>) map;
		return result;
	}

	/**
	 * Returns the index just after the object or array that starts a text the JSON reader has accepted, so that text
	 * after it can be refused: the reader reads the first value and ignores the rest. Strings, in double or single
	 * quotes, are skipped with their escapes.
	 *
	 * <p>Complexity: O(n) time in the text's length.
	 *
	 * @param text the text; must not be {@code null}
	 * @return the index after the first value's closing bracket, or the text's length if it does not start with an
	 * 			object or array
	 */
	static int endOfValue(@Nonnull String text) {
		int depth = 0;
		char quote = 0;
		int i = 0;
		int length = text.length();
		while (i < length) {
			char c = text.charAt(i);
			if (quote != 0) {
				if (c == '\\') {
					i++;
				}
				else if (c == quote) {
					quote = 0;
				}
			}
			else if ((c == '"') || (c == '\'')) {
				quote = c;
			}
			else if ((c == '{') || (c == '[')) {
				depth++;
			}
			else if (((c == '}') || (c == ']')) && (--depth == 0)) {
				return i + 1;
			}
			i++;
		}
		return length;
	}

	/**
	 * Makes the refusal of a body that is not one JSON value, logging only its length (the body is the caller's text).
	 *
	 * @param length the body's length in bytes
	 * @return status 400 with {@link McpError#PARSE_ERROR}; never {@code null}
	 */
	private static @Nonnull McpError notJson(int length) {
		LOGGER.warn("MCP request of {} bytes is not one JSON value", Integer.valueOf(length));
		return new McpError(HttpServletResponse.SC_BAD_REQUEST, McpError.PARSE_ERROR, "Parse error", null);
	}

	/**
	 * Makes the refusal of a body that is not one JSON-RPC request or notification.
	 *
	 * @param message what is wrong; never {@code null}
	 * @return status 400 with {@link McpError#INVALID_REQUEST}; never {@code null}
	 */
	private static @Nonnull McpError invalid(@Nonnull String message) {
		return new McpError(HttpServletResponse.SC_BAD_REQUEST, McpError.INVALID_REQUEST, message, null);
	}

	/**
	 * Returns a message's params.
	 *
	 * @param message the message, whose params are an object or absent; must not be {@code null}
	 * @return the params, or a new empty map if there are none; never {@code null}
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull Map<String, Object> params(@Nonnull Map<String, Object> message) {
		Object params = message.get(PARAMS);
		return (params == null) ? new LinkedHashMap<>() : (Map<String, Object>) params;
	}

	/**
	 * Returns the protocol version a modern request names in its params' {@code _meta}.
	 *
	 * @param params the request's params; must not be {@code null}
	 * @return the version, or {@code null} for a legacy request, which names none
	 */
	private static @Nullable String metaVersion(@Nonnull Map<String, Object> params) {
		return ((params.get(META) instanceof Map<?, ?> meta) && (meta.get(McpHeaders.PROTOCOL_VERSION_META) instanceof String version)) ? version : null;
	}

	/**
	 * Writes a refusal as a JSON-RPC error.
	 *
	 * @param id the request's id, or {@code null} to write none (a message that could not be read, or a notification)
	 * @param e the refusal; must not be {@code null}
	 * @return the JSON text; never {@code null}
	 */
	private static @Nonnull String error(@Nullable Object id, @Nonnull McpError e) {
		return error(id, e.getCode(), String.valueOf(e.getMessage()), e.getData());
	}

	/**
	 * Writes a JSON-RPC error whose data is only a code.
	 *
	 * @param id the request's id, or {@code null} to write none
	 * @param code the JSON-RPC error code
	 * @param message the error's message; never {@code null}
	 * @param dataCode the {@code data.code}; never {@code null}
	 * @return the JSON text; never {@code null}
	 */
	private static @Nonnull String refused(@Nullable Object id, int code, @Nonnull String message, @Nonnull String dataCode) {
		Map<String, Object> data = new LinkedHashMap<>();
		data.put(CODE, dataCode);
		return error(id, code, message, data);
	}

	/**
	 * Writes a JSON-RPC error.
	 *
	 * @param id the request's id, or {@code null} to write none
	 * @param code the JSON-RPC error code
	 * @param message the error's message; never {@code null}
	 * @param data the error's data, or {@code null} for none
	 * @return the JSON text; never {@code null}
	 */
	private static @Nonnull String error(@Nullable Object id, int code, @Nonnull String message, @Nullable Map<String, Object> data) {
		Map<String, Object> error = new LinkedHashMap<>();
		error.put(CODE, Integer.valueOf(code));
		error.put(MESSAGE, message);
		if (data != null) {
			error.put("data", data);
		}
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(JSONRPC, JSONRPC_VERSION);
		if (id != null) {
			result.put(ID, id);
		}
		result.put(ERROR, error);
		return JSON.marshall(result);
	}

	/**
	 * Writes a JSON answer.
	 *
	 * @param response the response; must not be {@code null}
	 * @param status the HTTP status
	 * @param body the JSON text; must not be {@code null}
	 * @throws IOException if the answer cannot be written
	 */
	private static void write(@Nonnull HttpServletResponse response, int status, @Nonnull String body) throws IOException {
		response.setStatus(status);
		response.setContentType(MimeType.json.toString());
		response.setCharacterEncoding(StandardCharsets.UTF_8.name());
		try (PrintWriter pw = response.getWriter()) {
			pw.print(body);
		}
	}

	/**
	 * Stops the answer being cached by a browser or proxy: answers carry the token's user's data. This is HTTP's cache,
	 * which a client's MCP layer does not use: the {@code ttlMs} hint of {@code server/discover} and {@code tools/list}
	 * is how long that layer may keep the result it read.
	 *
	 * @param response the response; must not be {@code null}
	 */
	private static void noCache(@Nonnull HttpServletResponse response) {
		response.addHeader(CACHE_CONTROL_HEADER, NEVER_CACHE);
		response.addDateHeader(EXPIRES_HEADER, 0); // already stale
	}
}
