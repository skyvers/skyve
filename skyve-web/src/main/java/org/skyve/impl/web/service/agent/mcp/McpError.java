package org.skyve.impl.web.service.agent.mcp;

import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Refuses an MCP request with a JSON-RPC error and the HTTP status to answer it with; {@link McpServlet} writes it.
 *
 * <p>A refusal is expected: it is answered without a stack trace. Its message is plain text for the client and names
 * no value the client sent.
 *
 * <p>Threading: immutable.
 */
final class McpError extends Exception {
	/** The exception's serial form. */
	private static final long serialVersionUID = 6620150744452839015L;

	/** JSON-RPC's code for a body that is not JSON. */
	static final int PARSE_ERROR = -32700;
	/** JSON-RPC's code for a body that is not a single request or notification. */
	static final int INVALID_REQUEST = -32600;
	/** JSON-RPC's code for a method the server does not implement. */
	static final int METHOD_NOT_FOUND = -32601;
	/** JSON-RPC's code for parameters the method does not take, such as an unknown tool. */
	static final int INVALID_PARAMS = -32602;
	/**
	 * MCP's code for a resource the server does not have, in the revisions that start with {@code initialize}; the
	 * modern revision answers {@link #INVALID_PARAMS}.
	 */
	static final int RESOURCE_NOT_FOUND = -32002;
	/** JSON-RPC's code for a failure in the server. */
	static final int INTERNAL_ERROR = -32603;
	/**
	 * JSON-RPC's code for a server-defined error: a refused origin or token, or too many calls. Its {@code data.code}
	 * says which.
	 */
	static final int SERVER_ERROR = -32000;
	/** MCP's code for request metadata headers that are missing, malformed or do not match the body. */
	static final int HEADER_MISMATCH = -32020;
	/** MCP's code for a protocol version the server does not speak; its data lists those it does. */
	static final int UNSUPPORTED_PROTOCOL_VERSION = -32022;

	/** The HTTP status to answer with. */
	private final int status;
	/** The JSON-RPC error code. */
	private final int code;
	/** The JSON-RPC error's data, or {@code null} for none; not serialised with the exception. */
	private final transient @Nullable Map<String, Object> data;

	/**
	 * Creates a refusal.
	 *
	 * @param status the HTTP status to answer with
	 * @param code the JSON-RPC error code, one of the constants of this class
	 * @param message what was refused, in plain text; never {@code null}
	 * @param data the error's data, as maps, lists and scalars, or {@code null} for none
	 */
	McpError(int status, int code, @Nonnull String message, @Nullable Map<String, Object> data) {
		super(message, null, false, false);
		this.status = status;
		this.code = code;
		this.data = data;
	}

	/**
	 * Returns the HTTP status to answer with.
	 *
	 * @return the status
	 */
	int getStatus() {
		return status;
	}

	/**
	 * Returns the JSON-RPC error code.
	 *
	 * @return the code, one of the constants of this class
	 */
	int getCode() {
		return code;
	}

	/**
	 * Returns the JSON-RPC error's data.
	 *
	 * @return the data, or {@code null} for none
	 */
	@Nullable Map<String, Object> getData() {
		return data;
	}
}
