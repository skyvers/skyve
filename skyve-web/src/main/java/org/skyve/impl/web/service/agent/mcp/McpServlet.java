package org.skyve.impl.web.service.agent.mcp;

import java.io.IOException;
import java.io.InputStream;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.AgentRateLimitException;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentService;
import org.skyve.agent.AgentTool;
import org.skyve.agent.AgentToolAnnotations;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.impl.web.service.agent.AgentContent;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.impl.web.service.agent.DefaultTaskRunner;
import org.skyve.impl.web.service.agent.ExpressionGuide;
import org.skyve.impl.web.service.agent.FixedWindowCounter;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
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
 * {@code tools/list}, {@code tools/call}, {@code resources/list}, {@code resources/templates/list} and
 * {@code resources/read}; a notification is accepted with status 202 and no body. The one resource is the expression
 * guide ({@value ExpressionGuide#URI}), served, as the tools are, only to a request whose token is good.
 *
 * <p>A {@code POST} is checked in this order, and the first refusal answers: its {@code Origin} (status 403 unless it
 * has none or it is the server's own); its remote address (status 429 with {@code Retry-After} once the address
 * has failed authentication {@value #FAILURES_PER_MINUTE} times in a minute, before the database is read); its
 * {@code Authorization: Bearer} token (status 401 with {@code WWW-Authenticate} if it has none or the service refuses
 * it, 403 if the token's user may not use agents, 429 with {@code Retry-After} for any request over the user's rate
 * limit); its body (status 400 unless it is one JSON-RPC request or notification within the token's limit,
 * {@link #bodyLimit(AgentPrincipal)}); its request metadata headers (status 400); then the method (status 404 for one
 * the server does not implement). The body is read only once the token is good, so that a caller without one never
 * makes the server read it, and a body over the limit is refused without being read when its length is declared, and
 * after reading one byte more than the limit when it is not. The refusals before the body is read carry no id. A 401
 * or 403 counts as a failed authentication of the remote address. A tool's refusal is a tool result with
 * {@code isError}; an unexpected failure answers status 500 with a logged reference and never its message.
 *
 * <p>A {@code download}'s file is a content block after the text copy of its structured content: an {@code image}
 * block for a PNG, JPEG, GIF or WebP image, otherwise an embedded {@code resource} with the file's bytes as its
 * {@code blob} and a {@code skyve:content/} URI naming the field and the file, which is not a resource the server
 * lists or serves.
 *
 * <p>A call that the service holds for the person's confirmation (a delete, or a call that reaches an action tagged
 * {@code human}) is asked of the person through form elicitation when the request is of revision
 * {@value McpHeaders#MODERN_VERSION} and its client declares form elicitation: the answer is {@code input_required}
 * with an {@code elicitation/create} form, whose message names the operation and whose field is titled with the
 * record, and the confirmation's id as the {@code requestState}; the client's retry with the person's {@code accept}
 * runs the held call again through {@link AgentService#confirm}. Any other client is refused
 * {@code humanConfirmationRequired}, and never sees the id.
 *
 * <p>Every request runs on the thread's persistence and ends in a rollback, so a read changes no data even if code it
 * reaches tries to; the service itself records the token's use, and a conversation tool commits on its conversation's
 * own persistence. No HTTP session is created or read: a session the request carries is ignored, and a token in the
 * query string is never read. {@code GET} and {@code DELETE} answer 405 with {@code Allow: POST}.
 *
 * <p>Threading: thread-safe; each request uses its thread's persistence, and the failed authentications of each
 * remote address are counted in memory on this node, by a {@link FixedWindowCounter} of at most
 * {@value #MAX_ADDRESSES} addresses, so that addresses made up by the thousand cannot exhaust memory. Behind a proxy,
 * the remote address is the proxy's unless the container is set to trust forwarding headers; nor can a per-address
 * count stop an attacker who has many addresses: the token's randomness does that, and the throttle spares the
 * database.
 */
public class McpServlet extends HttpServlet {
	/** The servlet's serial form, which a container may use to serialise it. */
	private static final long serialVersionUID = 2304693563414262718L;

	/** Logs refusals, unreadable requests and failures, never a request's body or token. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(McpServlet.class);

	/** The servlet path the endpoint is mapped to in {@code web.xml}. */
	public static final String PATH = "/mcp";

	/**
	 * The most a request's body may hold, unless its token has the {@code write} scope
	 * ({@link #bodyLimit(AgentPrincipal)}).
	 */
	static final int MAXIMUM_BODY_BYTES = 64 * 1024;
	/** The URI scheme and path of a downloaded file's embedded resource. */
	static final String CONTENT_URI_PREFIX = "skyve:content/";
	/** The realm a refused token is challenged with. */
	static final String CHALLENGE = "Bearer realm=\"Skyve\"";
	/** The challenge for a token that was sent and refused (RFC 6750). */
	static final String INVALID_TOKEN_CHALLENGE = CHALLENGE + ", error=\"invalid_token\"";
	/** The scheme of an {@code Authorization} header's bearer token, with its space. */
	private static final String BEARER = "Bearer ";
	/** The HTTP status of a request over the rate limit. */
	static final int TOO_MANY_REQUESTS = 429;
	/** The failed authentications a remote address may make in a minute; its next request is refused until the minute ends. */
	static final int FAILURES_PER_MINUTE = 20;
	/** The most remote addresses whose failed authentications are counted at once. */
	private static final int MAX_ADDRESSES = 50_000;
	/** The failed authentications of each remote address, in memory on this node. */
	private static final FixedWindowCounter FAILURES = new FixedWindowCounter("MCP failed authentications", MAX_ADDRESSES);
	/** The name the server gives itself in {@code initialize} and {@code server/discover}. */
	static final String SERVER_NAME = "Skyve";

	/**
	 * How long, in milliseconds, a client may keep a {@code server/discover}, {@code tools/list} or resources result
	 * before it fetches it again (MCP's {@code ttlMs} caching hint): {@code server/discover} and the resources change only
	 * with a new version of the application; {@code tools/list} also with the token's user's roles and the customer's
	 * overrides of a surfaced task, so a client may list a surfaced task's tool for this long after it is gone (its call
	 * is then refused as unknown) or not yet list one that has come.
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
	/** The member, and capability, of the resources. */
	private static final String RESOURCES = "resources";
	/** The member of the resource templates. */
	private static final String RESOURCE_TEMPLATES = "resourceTemplates";
	/** The member of a resource's contents. */
	private static final String CONTENTS = "contents";
	/** The member naming a resource. */
	private static final String URI = "uri";
	/** The member of a resource's media type. */
	private static final String MIME_TYPE = "mimeType";
	/** The member of a resource's text. */
	private static final String TEXT = "text";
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
	/** The member of a result, or a retry's params, holding the server's state for the retry. */
	private static final String REQUEST_STATE = "requestState";
	/** The member of a retry's params holding the client's answers to the server's input requests. */
	private static final String INPUT_RESPONSES = "inputResponses";
	/** The key of the one input request, and of the boolean field of its form: the person's confirmation. */
	private static final String CONFIRM = "confirm";
	/** The key of the one input request, and of the enumerated field of its form: the person's answer to a question. */
	private static final String ANSWER = "answer";
	/** The member of an elicitation's answer saying what the person did. */
	private static final String ACTION = "action";
	/** The elicitation answer of a person who accepted the form. */
	private static final String ACCEPT = "accept";
	/** The elicitation answers the protocol defines. */
	private static final Set<String> ELICITATION_ACTIONS = Set.of(ACCEPT, "decline", "cancel");
	/** The member of the request's {@code _meta} holding the client's capabilities. */
	private static final String CLIENT_CAPABILITIES_META = "io.modelcontextprotocol/clientCapabilities";
	/** The client capability, and the input request method, of elicitation. */
	private static final String ELICITATION = "elicitation";
	/** The mode of elicitation that asks the person to fill in a form. */
	private static final String FORM = "form";
	/** The member of a JSON Schema naming its type. */
	private static final String TYPE = "type";
	/** The member of a JSON Schema, and of a tool or a pending question, holding its title. */
	private static final String TITLE = "title";
	/** The member of a JSON Schema listing an object's properties. */
	private static final String PROPERTIES = "properties";
	/** The member of a JSON Schema listing an object's required properties. */
	private static final String REQUIRED = "required";
	/** The member of a JSON Schema listing a value's choices, each a schema: here each {@value #CONST} with a {@value #TITLE}. */
	private static final String ONE_OF = "oneOf";
	/** The member of a JSON Schema naming the one value it allows. */
	private static final String CONST = "const";
	/** The tool error code of a held call the person did not confirm when asked; the transport's, not the service's. */
	static final String HUMAN_DECLINED = "humanDeclined";

	/** A legacy client's first request. */
	static final String INITIALIZE = "initialize";
	/** A liveness check. */
	static final String PING = "ping";
	/** A modern client's request for the server's versions and capabilities. */
	static final String DISCOVER = "server/discover";
	/** The request for the tools the principal may call. */
	static final String TOOLS_LIST = "tools/list";
	/** The method that lists the server's resources. */
	static final String RESOURCES_LIST = "resources/list";
	/** The method that lists the server's resource templates. */
	static final String RESOURCES_TEMPLATES_LIST = "resources/templates/list";
	/** The method that reads a resource. */
	static final String RESOURCES_READ = McpHeaders.RESOURCES_READ;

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
	/** The error data member with the seconds to wait, beside {@code Retry-After}. */
	private static final String RETRY_AFTER_SECONDS = "retryAfterSeconds";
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
		String address = request.getRemoteAddr();
		int retryAfterSeconds = FAILURES.retryAfterSeconds(address, FAILURES_PER_MINUTE, System.currentTimeMillis());
		if (retryAfterSeconds > 0) {
			// refused before the token is looked up, so that guessing tokens costs the database nothing
			String logged = OWASP.sanitiseLog(address);
			LOGGER.warn("MCP request refused: {} has failed authentication too often", logged);
			tooManyRequests(response,
								null,
								"Too many failed authentications; try again in " + retryAfterSeconds + " seconds",
								retryAfterSeconds);
			return;
		}
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			AgentPrincipal principal;
			try {
				persistence.begin();
				// the token before the body, so that a caller without a good one never makes the server read it
				principal = principal(request, response, address);
			}
			catch (RuntimeException e) {
				// the database, the token's customer or its row failed: answered as any failure, never as a page
				failed(response, null, "MCP authentication failed", e);
				return;
			}
			if (principal != null) {
				Map<String, Object> message;
				try {
					message = message(request, bodyLimit(principal));
				}
				catch (McpError e) {
					write(response, e.getStatus(), error(null, e));
					return;
				}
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
	 * there is no bearer token or the service refuses it, status 403 if the token's user may not use agents, and
	 * status 429 with {@code Retry-After} if the token's user is over the rate limit. A 401 or 403 counts as a failed
	 * authentication of the remote address; a 429 does not, as the token was good.
	 *
	 * <p>The refusals carry no id, as the body has not been read.
	 *
	 * @param request the request; must not be {@code null}
	 * @param response the response; must not be {@code null}
	 * @param address the request's remote address; must not be {@code null}
	 * @return the principal, or {@code null} if the refusal has been answered
	 * @throws IOException if a refusal cannot be written
	 */
	private static @Nullable AgentPrincipal principal(@Nonnull HttpServletRequest request,
														@Nonnull HttpServletResponse response,
														@Nonnull String address)
	throws IOException {
		String authorization = request.getHeader(AUTHORIZATION_HEADER);
		if ((authorization == null) || (! authorization.regionMatches(true, 0, BEARER, 0, BEARER.length()))) {
			FAILURES.count(address, FAILURES_PER_MINUTE, System.currentTimeMillis());
			response.setHeader(WWW_AUTHENTICATE_HEADER, CHALLENGE);
			write(response, HttpServletResponse.SC_UNAUTHORIZED, refused(null, McpError.SERVER_ERROR, "The request needs an Authorization header with a bearer token", UNAUTHORIZED));
			return null;
		}
		AgentPrincipal result;
		try {
			result = EXT.getAgentService().authenticate(authorization.substring(BEARER.length()).strip());
		}
		catch (@SuppressWarnings("unused") SecurityException e) {
			// the service has logged why
			FAILURES.count(address, FAILURES_PER_MINUTE, System.currentTimeMillis());
			write(response, HttpServletResponse.SC_FORBIDDEN, refused(null, McpError.SERVER_ERROR, "The token's user may not use agents", FORBIDDEN));
			return null;
		}
		catch (AgentRateLimitException e) {
			// the service has logged it; any request over the limit is refused, not only a tool call
			tooManyRequests(response, null, Objects.requireNonNull(e.getMessage(), "A rate limit's message"), e.getRetryAfterSeconds());
			return null;
		}
		if (result == null) {
			FAILURES.count(address, FAILURES_PER_MINUTE, System.currentTimeMillis());
			response.setHeader(WWW_AUTHENTICATE_HEADER, INVALID_TOKEN_CHALLENGE);
			write(response, HttpServletResponse.SC_UNAUTHORIZED, refused(null, McpError.SERVER_ERROR, "The token is not valid: it is unknown, expired or revoked", UNAUTHORIZED));
		}
		return result;
	}

	/**
	 * Answers status 429 with {@code Retry-After}, and a JSON-RPC error whose data has the code
	 * {@value AgentRefusal#RATE_LIMITED} and the seconds to wait.
	 *
	 * @param response the response; must not be {@code null}
	 * @param id the request's id, or {@code null} for a notification
	 * @param message the error's message; must not be {@code null}
	 * @param retryAfterSeconds the seconds the client should wait, at least 1
	 * @throws IOException if the answer cannot be written
	 */
	private static void tooManyRequests(@Nonnull HttpServletResponse response,
											@Nullable Object id,
											@Nonnull String message,
											int retryAfterSeconds)
	throws IOException {
		response.setHeader(RETRY_AFTER_HEADER, String.valueOf(retryAfterSeconds));
		Map<String, Object> data = new LinkedHashMap<>();
		data.put(CODE, AgentRefusal.RATE_LIMITED);
		data.put(RETRY_AFTER_SECONDS, Integer.valueOf(retryAfterSeconds));
		write(response, TOO_MANY_REQUESTS, error(id, McpError.SERVER_ERROR, message, data));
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
		// the name a modern request's Mcp-Name header must match: a resource's URI, or a tool's name
		Object named = params.get(McpHeaders.RESOURCES_READ.equals(method) ? URI : NAME);
		try {
			McpHeaders.check(request.getHeader(McpHeaders.PROTOCOL_VERSION),
								request.getHeader(McpHeaders.METHOD),
								request.getHeader(McpHeaders.NAME),
								method,
								(named instanceof String name) ? name : null,
								metaVersion);
			if (id == null) {
				// a notification: there is nothing to answer
				response.setStatus(HttpServletResponse.SC_ACCEPTED);
				return;
			}
			Map<String, Object> result = dispatch(method, params, principal);
			if (metaVersion != null) {
				// a tool call that asks the person for input has said so
				result.putIfAbsent(RESULT_TYPE, "complete");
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
	 * @param method the method; must not be {@code null}
	 * @param params the request's params; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 * @throws McpError status 404 with {@link McpError#METHOD_NOT_FOUND} for a method the server does not implement,
	 * 			or a refusal of {@code tools/call}
	 */
	private static @Nonnull Map<String, Object> dispatch(@Nonnull String method,
															@Nonnull Map<String, Object> params,
															@Nonnull AgentPrincipal principal)
	throws McpError {
		AgentService service = EXT.getAgentService();
		return switch (method) {
			case INITIALIZE -> initialize(params, service);
			case PING -> new LinkedHashMap<>();
			case DISCOVER -> discover(service);
			case TOOLS_LIST -> toolsList(service, principal);
			case McpHeaders.TOOLS_CALL -> call(params, service, principal);
			case RESOURCES_LIST -> resourcesList();
			case RESOURCES_TEMPLATES_LIST -> resourceTemplatesList();
			case RESOURCES_READ -> resourcesRead(params, principal);
			default -> throw new McpError(HttpServletResponse.SC_NOT_FOUND, McpError.METHOD_NOT_FOUND, "Method not found", null);
		};
	}

	/**
	 * Answers a legacy client's {@code initialize}: the protocol version it asked for if the server speaks it as a
	 * legacy version, else {@value McpHeaders#LATEST_LEGACY_VERSION}; the tools and resources capabilities; the server's name and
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
		result.put(CAPABILITIES, Map.of(TOOLS, Map.of("listChanged", Boolean.FALSE), RESOURCES, Map.of("subscribe", Boolean.FALSE, "listChanged", Boolean.FALSE)));
		result.put("serverInfo", serverInfo());
		result.put(INSTRUCTIONS, service.instructions());
		return result;
	}

	/**
	 * Answers {@code server/discover}: the protocol versions the server speaks, the tools and resources capabilities, the server's
	 * name and version, and the service's instructions, with MCP's caching hints. Nothing in it depends on the token,
	 * so its cache scope is public.
	 *
	 * @param service the agent service; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> discover(@Nonnull AgentService service) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("supportedVersions", McpHeaders.SUPPORTED_VERSIONS);
		result.put(CAPABILITIES, Map.of(TOOLS, Map.of(), RESOURCES, Map.of()));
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
	 * Answers {@code resources/list}: the expression guide, which is the same for every token, with MCP's caching
	 * hints.
	 *
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> resourcesList() {
		Map<String, Object> guide = new LinkedHashMap<>();
		guide.put(URI, ExpressionGuide.URI);
		guide.put(NAME, ExpressionGuide.NAME);
		guide.put(TITLE, ExpressionGuide.TITLE);
		guide.put("description", ExpressionGuide.DESCRIPTION);
		guide.put(MIME_TYPE, ExpressionGuide.MIME_TYPE);
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(RESOURCES, List.of(guide));
		result.put(TTL_MS, Long.valueOf(CACHE_MILLIS));
		result.put(CACHE_SCOPE, CACHE_SCOPE_PRIVATE);
		return result;
	}

	/**
	 * Answers {@code resources/templates/list}: none, as the one resource has a fixed URI.
	 *
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> resourceTemplatesList() {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(RESOURCE_TEMPLATES, List.of());
		result.put(TTL_MS, Long.valueOf(CACHE_MILLIS));
		result.put(CACHE_SCOPE, CACHE_SCOPE_PRIVATE);
		return result;
	}

	/**
	 * Answers {@code resources/read} of the expression guide ({@link ExpressionGuide#resource}), typed by the
	 * principal's customer, as Markdown text, in a transaction of the principal's user, as a tool runs, with MCP's
	 * caching hints. The guide follows the token's customer, so its cache scope is private.
	 *
	 * @param params the request's params; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 * @throws McpError status 200 with the URI if the request names no resource or one the server does not have:
	 * 			{@link McpError#INVALID_PARAMS} to a modern request, {@link McpError#RESOURCE_NOT_FOUND} to a legacy one
	 */
	private static @Nonnull Map<String, Object> resourcesRead(@Nonnull Map<String, Object> params, @Nonnull AgentPrincipal principal)
	throws McpError {
		Object uri = params.get(URI);
		if (! ExpressionGuide.URI.equals(uri)) {
			Map<String, Object> data = new LinkedHashMap<>();
			data.put(URI, uri);
			// the legacy revisions define their own code; the modern one uses JSON-RPC's
			int code = (metaVersion(params) == null) ? McpError.RESOURCE_NOT_FOUND : McpError.INVALID_PARAMS;
			throw new McpError(HttpServletResponse.SC_OK, code, "Resource not found", data);
		}
		begin(principal);
		Map<String, Object> contents = new LinkedHashMap<>();
		contents.put(URI, ExpressionGuide.URI);
		contents.put(MIME_TYPE, ExpressionGuide.MIME_TYPE);
		contents.put(TEXT, ExpressionGuide.resource(ExpressionGate.get(), principal.user().getCustomer()));
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(CONTENTS, List.of(contents));
		result.put(TTL_MS, Long.valueOf(CACHE_MILLIS));
		result.put(CACHE_SCOPE, CACHE_SCOPE_PRIVATE);
		return result;
	}

	/**
	 * Answers {@code tools/list}: the tools the principal may call, in the service's order, each with its annotations
	 * (the hints it states, which every protocol revision the server speaks has: 2025-03-26 on), with MCP's caching
	 * hints, in a transaction of the principal's user, as the surfaced tasks' tools are found through the task
	 * catalogue. The tools follow the token's scopes and its user's roles, so its cache scope is private: a cache must
	 * not share it with another token.
	 *
	 * @param service the agent service; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> toolsList(@Nonnull AgentService service, @Nonnull AgentPrincipal principal) {
		begin(principal);
		List<AgentTool> tools = service.tools(principal);
		List<Map<String, Object>> list = new ArrayList<>(tools.size());
		for (AgentTool tool : tools) {
			Map<String, Object> each = new LinkedHashMap<>();
			each.put(NAME, tool.name());
			each.put(TITLE, tool.title());
			each.put("description", tool.description());
			each.put("inputSchema", tool.inputSchema());
			each.put("outputSchema", tool.outputSchema());
			AgentToolAnnotations annotations = tool.annotations();
			if (annotations != null) {
				each.put("annotations", annotations(annotations));
			}
			list.add(each);
		}
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(TOOLS, list);
		result.put(TTL_MS, Long.valueOf(CACHE_MILLIS));
		result.put(CACHE_SCOPE, CACHE_SCOPE_PRIVATE);
		return result;
	}

	/**
	 * Returns a tool's annotations as {@code tools/list} writes them: each hint the tool states, in the protocol's
	 * order, and none it leaves to the protocol's default.
	 *
	 * @param annotations the tool's annotations; must not be {@code null}
	 * @return a new map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> annotations(@Nonnull AgentToolAnnotations annotations) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		putHint(result, "readOnlyHint", annotations.readOnlyHint());
		putHint(result, "destructiveHint", annotations.destructiveHint());
		putHint(result, "idempotentHint", annotations.idempotentHint());
		putHint(result, "openWorldHint", annotations.openWorldHint());
		return result;
	}

	/**
	 * Puts an annotation's hint when the tool states it.
	 *
	 * @param annotations the annotations being written; must not be {@code null}
	 * @param name the hint's name; must not be {@code null}
	 * @param hint the hint, or {@code null} when the tool does not state it
	 */
	private static void putHint(@Nonnull Map<String, Object> annotations, @Nonnull String name, @Nullable Boolean hint) {
		if (hint != null) {
			annotations.put(name, hint);
		}
	}

	/**
	 * Answers {@code tools/call}: runs the tool through the service in a transaction of the principal's user, which the
	 * request always rolls back (a conversation tool commits on its conversation's own persistence). A result is
	 * answered as {@code structuredContent} with its JSON in a text block too; a refusal as a text block of
	 * {@code {"error":{"code":..., "message":..., ...detail}}} with {@code isError} (and no {@code structuredContent},
	 * which would have to match the tool's output schema).
	 *
	 * <p>A call held for the person's confirmation is answered {@code input_required} when the request can ask the
	 * person (see {@link #formElicitation(Map)}), else refused with its code and message and never its id. A retry
	 * carrying a {@code requestState} is the person's answer: an {@code accept} whose form says {@code true} runs the
	 * held call through {@link AgentService#confirm}; any other answer is refused {@value #HUMAN_DECLINED}, naming the tool, without
	 * calling the service (and, for a task run's wait, naming the run, which still waits: {@link #declined}); a retry with no answer to the form asks the person again, as MCP's multi round-trip pattern
	 * says: a task run's wait is answered again as the run answered it, never by running the task afresh
	 * ({@link #unanswered}), and any other call is made again. An answer with no {@code requestState} answers nothing the server asked, so
	 * the call is made afresh, but malformed {@code inputResponses} are refused with or without one.
	 *
	 * <p>A call whose application code asked a question ({@value AgentRefusal#QUESTION_PENDING}, {@code asked}) is
	 * answered {@code input_required} the same way, with a form of the question's choices ({@link #questionRequired});
	 * the retry carrying the person's choice runs the call again through {@link AgentService#answer}, and a decline or
	 * cancel uses the question up through it, with no code, and is refused {@value #HUMAN_DECLINED}, leaving the
	 * conversation as it was before the call; a task run's question declined fails the run, whose answer (its failure,
	 * with what it saved) is the call's. A client that cannot be asked gets the refusal, with the question, and
	 * answers it with the {@code answer} tool.
	 *
	 * @param params the request's params; must not be {@code null}
	 * @param service the agent service; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 * @throws McpError {@link McpError#INVALID_PARAMS} if the request names no tool or one the principal cannot call,
	 * 			its arguments are not an object, or its {@code requestState} or {@code inputResponses} are malformed
	 */
	private static @Nonnull Map<String, Object> call(@Nonnull Map<String, Object> params,
														@Nonnull AgentService service,
														@Nonnull AgentPrincipal principal)
	throws McpError {
		String name = (params.get(NAME) instanceof String string) ? string : null;
		// a surfaced task's name is looked up through the task catalogue, which reads the customer's overrides
		begin(principal);
		if ((name == null) || (! callable(service, principal, name))) {
			throw new McpError(HttpServletResponse.SC_OK, McpError.INVALID_PARAMS, "Unknown tool", null);
		}
		Object arguments = params.get("arguments");
		if ((arguments != null) && (! (arguments instanceof Map<?, ?>))) {
			throw new McpError(HttpServletResponse.SC_OK, McpError.INVALID_PARAMS, "The tool's arguments must be an object", null);
		}
		@SuppressWarnings("unchecked")
		Map<String, Object> argumentMap = (arguments == null) ? new LinkedHashMap<>() : (Map<String, Object>) arguments;
		Object state = params.get(REQUEST_STATE);
		if ((state != null) && (! (state instanceof String))) {
			throw new McpError(HttpServletResponse.SC_OK, McpError.INVALID_PARAMS, "The requestState must be a string", null);
		}
		String requestState = (String) state;
		Object inputResponses = params.get(INPUT_RESPONSES);
		PersonsAnswer personsAnswer = personsAnswer(inputResponses);
		QuestionAnswer questionAnswer = questionAnswer(inputResponses);

		AgentAnswer answer;
		if ((requestState != null) && (questionAnswer != null)) {
			String chosen = questionAnswer.code();
			// a task run's question declined fails the run, which may have saved, so the agent hears the run's answer
			boolean conversation = (DefaultTaskRunner.runOf(principal.key(), requestState) == null);
			answer = service.answer(principal, requestState, chosen, name, argumentMap);
			if ((chosen == null) && conversation) {
				// the question is used up and nothing ran, whatever the service answered
				LOGGER.info("MCP tools/call {}: the person did not answer its question", name);
				answer = new AgentAnswer(null, HUMAN_DECLINED, "The person did not answer the question of the " + name + ", so nothing was changed");
			}
		}
		else if ((requestState != null) && (personsAnswer == PersonsAnswer.DECLINED)) {
			LOGGER.info("MCP tools/call {}: the person did not confirm it", name);
			answer = declined(principal, name, requestState);
		}
		else if ((requestState != null) && (personsAnswer == PersonsAnswer.CONFIRMED)) {
			answer = service.confirm(principal, requestState, name, argumentMap);
		}
		else if (requestState != null) {
			answer = unanswered(service, principal, name, argumentMap, requestState);
		}
		else {
			answer = service.call(principal, name, argumentMap);
		}

		String code = answer.code();
		if (code != null) {
			AgentConfirmation confirmation = answer.confirmation();
			Map<String, Object> detail = answer.detail();
			if (formElicitation(params)) {
				if (confirmation != null) {
					return inputRequired(confirmation);
				}
				AgentQuestion question = answer.question();
				if (question != null) {
					return questionRequired(question);
				}
			}
			return refusal(code, Objects.requireNonNull(answer.message()), detail);
		}
		Map<String, Object> result = new LinkedHashMap<>();
		Map<String, Object> structured = answer.result();
		List<Map<String, Object>> content = new ArrayList<>(2);
		if (AgentContent.DOWNLOAD_TOOL.equals(name) && (structured != null) && (structured.get(AgentContent.DATA_KEY) instanceof String data)) {
			// a download: its file is a block of its own, not structured content
			structured = new LinkedHashMap<>(structured);
			structured.remove(AgentContent.DATA_KEY);
			content.add(text(JSON.marshall(structured)));
			content.add(file(structured, data));
		}
		else {
			content.add(text(JSON.marshall(structured)));
		}
		result.put(CONTENT, content);
		result.put("structuredContent", structured);
		result.put(IS_ERROR, Boolean.FALSE);
		return result;
	}

	/**
	 * Answers a retry that carries a {@code requestState} but answers nothing the server asked. A task run's wait is
	 * asked again, as the run answered it, and nothing runs: making the call afresh would start the task again and
	 * commit its earlier statements twice (review 3b correctness 1). A retry of {@value AgentToolNames#RUN_TASK} or of a
	 * surfaced task's tool (a name with {@value AgentToolNames#SURFACED_SEPARATOR}) whose wait the run store no longer
	 * keeps is refused {@value AgentRefusal#CONFIRMATION_EXPIRED}, for the same reason. Any other call is made again, so
	 * that a held conversation call asks the person again.
	 *
	 * @param service the agent service; must not be {@code null}
	 * @param principal the authenticated agent; must not be {@code null}
	 * @param name the tool; must not be {@code null}
	 * @param arguments the call's arguments; must not be {@code null}
	 * @param requestState the wait's id the retry carries; must not be {@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer unanswered(@Nonnull AgentService service,
													@Nonnull AgentPrincipal principal,
													@Nonnull String name,
													@Nonnull Map<String, Object> arguments,
													@Nonnull String requestState) {
		AgentAnswer asked = DefaultTaskRunner.askedOf(principal.key(), requestState);
		if (asked != null) {
			LOGGER.info("MCP tools/call {}: the retry answers nothing, so the task run's wait is asked again", name);
			return asked;
		}
		if (AgentToolNames.RUN_TASK.equals(name) || name.contains(AgentToolNames.SURFACED_SEPARATOR)) {
			return new AgentAnswer(null,
									AgentRefusal.CONFIRMATION_EXPIRED,
									"The task run's wait this retry carries has expired, was answered or ended, and the retry answers nothing, so the task was not run again: run it afresh");
		}
		return service.call(principal, name, arguments);
	}

	/**
	 * Answers a person's decline of a confirmation, which is not passed on (FOR-MIKE-3b 2 (a)): for a held call,
	 * nothing was changed; for a task run's wait, the run did not go on and still waits, named so that the agent can
	 * end it with {@value AgentToolNames#END_TASK}.
	 *
	 * @param principal the authenticated agent; must not be {@code null}
	 * @param name the tool the person did not confirm; must not be {@code null}
	 * @param requestState the confirmation's id; must not be {@code null}
	 * @return the refusal; never {@code null}
	 */
	private static @Nonnull AgentAnswer declined(@Nonnull AgentPrincipal principal, @Nonnull String name, @Nonnull String requestState) {
		String run = DefaultTaskRunner.runOf(principal.key(), requestState);
		if (run == null) {
			return new AgentAnswer(null, HUMAN_DECLINED, "The person did not confirm the " + name + ", so nothing was changed");
		}
		Map<String, Object> detail = new LinkedHashMap<>(2);
		detail.put(AgentToolNames.RUN_KEY, run);
		return new AgentAnswer(null,
								HUMAN_DECLINED,
								"The person did not confirm the " + name + ", so the task run did not go on: it waits until it expires, " +
									"or end it now with endTask (its run, and commit false)",
								detail,
								null,
								null);
	}

	/**
	 * Makes the content block of a downloaded file: an {@code image} block for an image an MCP client shows as one,
	 * whose bytes are the image its type claims ({@link AgentContent#isImageBlock}), else an embedded {@code resource},
	 * whose URI names the field and the file under {@value #CONTENT_URI_PREFIX} ({@link AgentContent#resourcePath}), with
	 * the file's {@code text} when it is text in UTF-8 ({@link AgentContent#text}), so that a client shows a model the
	 * words, else its {@code blob}.
	 *
	 * @param structured the download's structured content: its binding, file name and media type; must not be
	 * 			{@code null}
	 * @param data the file's bytes in base64; must not be {@code null}
	 * @return a new block; never {@code null}
	 */
	static @Nonnull Map<String, Object> file(@Nonnull Map<String, Object> structured, @Nonnull String data) {
		String contentType = AgentContent.mediaType((String) structured.get(AgentContent.CONTENT_TYPE_KEY));
		byte[] bytes = Base64.getDecoder().decode(data);
		Map<String, Object> result = new LinkedHashMap<>();
		if (AgentContent.isImageBlock(contentType, bytes)) {
			result.put(TYPE, "image");
			result.put("data", data);
			result.put("mimeType", contentType);
			return result;
		}
		Map<String, Object> resource = new LinkedHashMap<>();
		resource.put("uri", CONTENT_URI_PREFIX + AgentContent.resourcePath(structured));
		resource.put("mimeType", contentType);
		String text = AgentContent.text(contentType, bytes);
		if (text == null) {
			resource.put("blob", data);
		}
		else {
			resource.put("text", text);
		}
		result.put(TYPE, "resource");
		result.put("resource", resource);
		return result;
	}

	/**
	 * Begins the transaction a tool runs in: authenticate ended its transaction, so the tool runs in another, as the
	 * principal's user, which the request rolls back (see {@link #post}).
	 *
	 * @param principal the authenticated agent; must not be {@code null}
	 */
	private static void begin(@Nonnull AgentPrincipal principal) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		persistence.begin();
		persistence.setUser(principal.user());
	}

	/**
	 * What a retry's {@code inputResponses} say the person answered to the confirmation's form.
	 */
	private enum PersonsAnswer {
		/** No answer: the call is not a retry, or the retry has no answer to the form. */
		NONE,
		/** The person accepted the form with {@code true}. */
		CONFIRMED,
		/** The person declined or cancelled the form, or accepted it without {@code true}. */
		DECLINED
	}

	/**
	 * Reads the person's answer to the confirmation's form from a retry's {@code inputResponses}: the elicitation
	 * result under {@value #CONFIRM}, {@code {"action": "accept" | "decline" | "cancel", "content": {...}}}. Members
	 * the server does not need are ignored.
	 *
	 * @param inputResponses the retry's {@code inputResponses}, or {@code null} if it has none
	 * @return the answer; never {@code null}
	 * @throws McpError {@link McpError#INVALID_PARAMS} if the responses are not an object, or the answer is not an
	 * 			elicitation result: not an object, with no action the protocol defines, or with content that is not an
	 * 			object
	 */
	private static @Nonnull PersonsAnswer personsAnswer(@Nullable Object inputResponses) throws McpError {
		if (inputResponses == null) {
			return PersonsAnswer.NONE;
		}
		if (! (inputResponses instanceof Map<?, ?> responses)) {
			throw malformedResponses();
		}
		Object response = responses.get(CONFIRM);
		if (response == null) {
			return PersonsAnswer.NONE;
		}
		Map<?, ?> fields = accepted(response);
		boolean confirmed = (fields != null) && Boolean.TRUE.equals(fields.get(CONFIRM));
		return confirmed ? PersonsAnswer.CONFIRMED : PersonsAnswer.DECLINED;
	}

	/**
	 * A person's answer to a question's form: the code of the button they chose, or {@code null} if they declined,
	 * cancelled, or accepted the form without choosing one.
	 *
	 * @param code the button's code, or {@code null} for no answer
	 */
	private record QuestionAnswer(@Nullable String code) {}

	/**
	 * Reads the person's answer to a question's form from a retry's {@code inputResponses}: the elicitation result
	 * under {@value #ANSWER}, as {@link #personsAnswer} reads a confirmation's.
	 *
	 * @param inputResponses the retry's {@code inputResponses}, or {@code null} if it has none
	 * @return the answer, or {@code null} if the retry answers no question
	 * @throws McpError {@link McpError#INVALID_PARAMS} as {@link #personsAnswer} throws it
	 */
	private static @Nullable QuestionAnswer questionAnswer(@Nullable Object inputResponses) throws McpError {
		if (! (inputResponses instanceof Map<?, ?> responses)) {
			// a malformed one is refused by personsAnswer
			return null;
		}
		Object response = responses.get(ANSWER);
		if (response == null) {
			return null;
		}
		Map<?, ?> fields = accepted(response);
		return new QuestionAnswer(((fields != null) && (fields.get(ANSWER) instanceof String code)) ? code : null);
	}

	/**
	 * Reads one elicitation result, {@code {"action": "accept" | "decline" | "cancel", "content": {...}}}.
	 *
	 * @param response the result; must not be {@code null}
	 * @return the form's fields if the person accepted it with some, else {@code null}
	 * @throws McpError {@link McpError#INVALID_PARAMS} if it is not an object, has no action the protocol defines, or
	 * 			has content that is not an object
	 */
	private static @Nullable Map<?, ?> accepted(@Nonnull Object response) throws McpError {
		// Set.of refuses to look for null, so the action is checked to be a string first
		if ((! (response instanceof Map<?, ?> result)) ||
				(! (result.get(ACTION) instanceof String action)) ||
				(! ELICITATION_ACTIONS.contains(action))) {
			throw malformedResponses();
		}
		Object content = result.get(CONTENT);
		if ((content != null) && (! (content instanceof Map<?, ?>))) {
			throw malformedResponses();
		}
		return (ACCEPT.equals(action) && (content instanceof Map<?, ?> fields)) ? fields : null;
	}

	/**
	 * Makes the refusal of a retry whose {@code inputResponses} cannot be read.
	 *
	 * @return status 200 with {@link McpError#INVALID_PARAMS}; never {@code null}
	 */
	private static @Nonnull McpError malformedResponses() {
		return new McpError(HttpServletResponse.SC_OK, McpError.INVALID_PARAMS, "The inputResponses are not an answer to the confirmation's form", null);
	}

	/**
	 * Returns whether the server may ask the person through a form: the request is of revision
	 * {@value McpHeaders#MODERN_VERSION}, where a tool call can answer {@code input_required}, and its client declares
	 * form elicitation in {@code _meta}'s client capabilities ({@code elicitation} with {@code form}, or empty, which
	 * the protocol reads as form).
	 *
	 * @param params the request's params; must not be {@code null}
	 * @return {@code true} if an {@code elicitation/create} form may be sent
	 */
	private static boolean formElicitation(@Nonnull Map<String, Object> params) {
		Map<?, ?> meta = meta(params);
		return (meta != null) &&
				McpHeaders.MODERN_VERSION.equals(meta.get(McpHeaders.PROTOCOL_VERSION_META)) &&
				(meta.get(CLIENT_CAPABILITIES_META) instanceof Map<?, ?> capabilities) &&
				(capabilities.get(ELICITATION) instanceof Map<?, ?> elicitation) &&
				(elicitation.isEmpty() || elicitation.containsKey(FORM));
	}

	/**
	 * Answers a held call as a request for the person's confirmation: {@code input_required} with one
	 * {@code elicitation/create} form, whose message names the operation, of one required boolean titled with the
	 * record it is on, and the confirmation's id as the {@code requestState} for the client to send back with the
	 * person's answer.
	 *
	 * @param confirmation what the person must confirm; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> inputRequired(@Nonnull AgentConfirmation confirmation) {
		Map<String, Object> field = new LinkedHashMap<>();
		field.put(TYPE, "boolean");
		field.put(TITLE, confirmation.title());
		Map<String, Object> schema = new LinkedHashMap<>();
		schema.put(TYPE, "object");
		schema.put(PROPERTIES, Map.of(CONFIRM, field));
		schema.put(REQUIRED, List.of(CONFIRM));
		Map<String, Object> elicitation = new LinkedHashMap<>();
		elicitation.put("mode", FORM);
		elicitation.put(MESSAGE, confirmation.message());
		elicitation.put("requestedSchema", schema);
		Map<String, Object> request = new LinkedHashMap<>();
		request.put(METHOD, ELICITATION + "/create");
		request.put(PARAMS, elicitation);
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(RESULT_TYPE, "input_required");
		result.put("inputRequests", Map.of(CONFIRM, request));
		result.put(REQUEST_STATE, confirmation.id());
		return result;
	}

	/**
	 * Answers a call that asked a question as a request for the person's answer: {@code input_required} with one
	 * {@code elicitation/create} form, whose message is the question, of one required choice titled with the record the
	 * call was on, among the question's options that go on (one that ends the call is the form's decline), each shown
	 * by its label and answered with its code, and the pending question's id as the {@code requestState} for the client
	 * to send back with the person's answer. The same form asks a task run's question ({@code ask}, a {@code find}
	 * with several candidates, or a question application code asked inside the run) and a bizlet's question, whose
	 * labels are its buttons' codes. There is always a choice: a {@link org.skyve.dialog.Question} has a positive
	 * button, which never ends the call, and a run's question has at least one option.
	 *
	 * @param question the question the call asked; must not be {@code null}
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> questionRequired(@Nonnull AgentQuestion question) {
		Map<String, Object> field = new LinkedHashMap<>();
		field.put(TYPE, "string");
		field.put(TITLE, question.title());
		// The 2025-11-25 revision's elicitation schema ("Single-select enum (with titles)") reads:
		// { "type": "string", "title": "Color Selection", "description": "Choose your favorite color",
		//   "oneOf": [ { "const": "#FF0000", "title": "Red" }, { "const": "#00FF00", "title": "Green" }, ... ] }
		// https://modelcontextprotocol.io/specification/2025-11-25/client/elicitation#requested-schema
		// Form elicitation is offered only on the modern revision, which keeps that schema.
		List<AgentQuestion.Option> options = question.goingOnOptions();
		List<Map<String, Object>> choices = new ArrayList<>(options.size());
		for (AgentQuestion.Option option : options) {
			Map<String, Object> choice = new LinkedHashMap<>(4);
			choice.put(CONST, option.code());
			choice.put(TITLE, option.label());
			choices.add(choice);
		}
		field.put(ONE_OF, choices);
		Map<String, Object> schema = new LinkedHashMap<>();
		schema.put(TYPE, "object");
		schema.put(PROPERTIES, Map.of(ANSWER, field));
		schema.put(REQUIRED, List.of(ANSWER));
		Map<String, Object> elicitation = new LinkedHashMap<>();
		elicitation.put("mode", FORM);
		elicitation.put(MESSAGE, question.message());
		elicitation.put("requestedSchema", schema);
		Map<String, Object> request = new LinkedHashMap<>();
		request.put(METHOD, ELICITATION + "/create");
		request.put(PARAMS, elicitation);
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(RESULT_TYPE, "input_required");
		result.put("inputRequests", Map.of(ANSWER, request));
		result.put(REQUEST_STATE, question.id());
		return result;
	}

	/**
	 * Answers a refusal as a tool error: a text block of {@code {"error": {"code": ..., "message": ..., ...detail}}}
	 * with {@code isError}. The detail's members follow the code and message, and never replace them.
	 *
	 * @param code the refusal's code; must not be {@code null}
	 * @param message the refusal's message; must not be {@code null}
	 * @param detail the refusal's structured extra, or {@code null} for none
	 * @return a new mutable result; never {@code null}
	 */
	private static @Nonnull Map<String, Object> refusal(@Nonnull String code,
														@Nonnull String message,
														@Nullable Map<String, Object> detail) {
		Map<String, Object> refusal = new LinkedHashMap<>();
		refusal.put(CODE, code);
		refusal.put(MESSAGE, message);
		if (detail != null) {
			for (Map.Entry<String, Object> entry : detail.entrySet()) {
				refusal.putIfAbsent(entry.getKey(), entry.getValue());
			}
		}
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(CONTENT, List.of(text(JSON.marshall(Map.of(ERROR, refusal)))));
		result.put(IS_ERROR, Boolean.TRUE);
		return result;
	}

	/**
	 * Returns whether a principal may call a tool: the one name, looked up ({@link AgentService#tool}), so that a call of
	 * a fixed tool reads no task file and one bad surfaced task fails only the calls of surfaced names.
	 *
	 * <p>Complexity: the service's lookup of one name.
	 *
	 * @param service the agent service; never {@code null}
	 * @param principal the authenticated agent; never {@code null}
	 * @param name the tool's name; never {@code null}
	 * @return {@code true} if the tool is one of the principal's
	 */
	private static boolean callable(@Nonnull AgentService service, @Nonnull AgentPrincipal principal, @Nonnull String name) {
		return service.tool(principal, name) != null;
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
	 * <p>A body that declares a length over the limit is refused without being read; one that does not declare its
	 * length is read to one byte over the limit at most.
	 *
	 * @param request the request; must not be {@code null}
	 * @param limit the most bytes the body may hold ({@link #bodyLimit(AgentPrincipal)})
	 * @return the message: an object with {@code jsonrpc} {@code "2.0"}, a string {@code method}, an {@code id} that is
	 * 			a string or an integer (a {@code Long}) or absent, and {@code params} that is an object or absent; never
	 * 			{@code null}
	 * @throws McpError status 400 with {@link McpError#INVALID_REQUEST} for a body over the limit, a batch, a number
	 * 			out of range, an id with a fraction or anything else that is not one such message, or with
	 * 			{@link McpError#PARSE_ERROR} for a body that is not one JSON value
	 * @throws IOException if the body cannot be read
	 */
	private static @Nonnull Map<String, Object> message(@Nonnull HttpServletRequest request, int limit) throws McpError, IOException {
		if (request.getContentLengthLong() > limit) {
			throw invalid("The request is larger than " + limit + " bytes");
		}
		byte[] bytes;
		try (InputStream in = request.getInputStream()) {
			bytes = in.readNBytes(limit + 1);
		}
		if (bytes.length > limit) {
			throw invalid("The request is larger than " + limit + " bytes");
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
	 * Returns the most bytes a request's body may hold for a token: {@value #MAXIMUM_BODY_BYTES}, or for a token with
	 * the {@code write} scope, enough more for an {@code attach} of a file at the content upload limit
	 * ({@code UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB}): the file's base64 (4 characters for every 3 bytes, padded), a
	 * sixteenth of that again for a JSON writer that escapes the base64's {@code /} as {@code \/} (one character in
	 * 64 on average, so four times what a file needs), and {@value #MAXIMUM_BODY_BYTES} for the rest of the request.
	 * At the default of 10 MB that is 14,920,365 bytes. A file of a category with a higher limit, such as a video,
	 * can travel only up to this size.
	 *
	 * @param principal the token's principal; must not be {@code null}
	 * @return the limit in bytes, at most {@link Integer#MAX_VALUE} less one
	 */
	static int bodyLimit(@Nonnull AgentPrincipal principal) {
		if (! principal.scopes().contains(AgentScope.write)) {
			return MAXIMUM_BODY_BYTES;
		}
		long base64 = AgentContent.maximumAttachBase64Length();
		return (int) Math.min(MAXIMUM_BODY_BYTES + base64 + (base64 / 16L), Integer.MAX_VALUE - 1L);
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
		Map<?, ?> meta = meta(params);
		return ((meta != null) && (meta.get(McpHeaders.PROTOCOL_VERSION_META) instanceof String version)) ? version : null;
	}

	/**
	 * Returns a request's {@code _meta}.
	 *
	 * @param params the request's params; must not be {@code null}
	 * @return the {@code _meta} object, or {@code null} if the params have none (or it is not an object)
	 */
	private static @Nullable Map<?, ?> meta(@Nonnull Map<String, Object> params) {
		return (params.get(META) instanceof Map<?, ?> meta) ? meta : null;
	}

	/**
	 * Writes a refusal as a JSON-RPC error.
	 *
	 * @param id the request's id, or {@code null} to write none (a message that could not be read, or a notification)
	 * @param e the refusal; must not be {@code null}
	 * @return the JSON text; never {@code null}
	 */
	private static @Nonnull String error(@Nullable Object id, @Nonnull McpError e) {
		return error(id, e.getCode(), Objects.requireNonNull(e.getMessage(), "An MCP error's message"), e.getData());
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
	 * which a client's MCP layer does not use: the {@code ttlMs} hint of a result that carries one is how long that
	 * layer may keep the result it read.
	 *
	 * @param response the response; must not be {@code null}
	 */
	private static void noCache(@Nonnull HttpServletResponse response) {
		response.addHeader(CACHE_CONTROL_HEADER, NEVER_CACHE);
		response.addDateHeader(EXPIRES_HEADER, 0); // already stale
	}
}
