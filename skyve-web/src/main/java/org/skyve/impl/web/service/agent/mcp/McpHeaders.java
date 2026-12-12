package org.skyve.impl.web.service.agent.mcp;

import java.net.URI;
import java.net.URISyntaxException;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.http.HttpServletResponse;

/**
 * The checks of MCP's Streamable HTTP transport on a request's headers: the {@code Origin}, and the request metadata
 * headers ({@code MCP-Protocol-Version}, {@code Mcp-Method} and {@code Mcp-Name}) against the JSON-RPC body, with the
 * protocol versions the server speaks.
 *
 * <p>A modern request (revision {@value #MODERN_VERSION}) names its version in the body's
 * {@code params._meta["io.modelcontextprotocol/protocolVersion"]}, and must send all three headers, matching the body.
 * A legacy request (an earlier revision, which starts with {@code initialize}) has no version in its body and need not
 * send them; any it sends must still match the body, and a version header must name a version the server speaks and
 * not the modern one.
 *
 * <p>Threading: stateless and thread-safe.
 */
final class McpHeaders {
	/** The header that names the request's protocol version. */
	static final String PROTOCOL_VERSION = "MCP-Protocol-Version";
	/** The header that mirrors the request's {@code method}. */
	static final String METHOD = "Mcp-Method";
	/** The header that mirrors a {@code tools/call} request's {@code params.name}, or a {@code resources/read} request's {@code params.uri}. */
	static final String NAME = "Mcp-Name";

	/** The revision of the protocol that carries its version in each request, with no {@code initialize}. */
	static final String MODERN_VERSION = "2026-07-28";
	/** The latest revision that starts with {@code initialize}, which a legacy client is answered with by default. */
	static final String LATEST_LEGACY_VERSION = "2025-11-25";
	/** The revisions the server speaks, newest first. */
	static final List<String> SUPPORTED_VERSIONS = List.of(MODERN_VERSION, LATEST_LEGACY_VERSION, "2025-06-18", "2025-03-26");

	/** The body's {@code _meta} key that names a modern request's protocol version. */
	static final String PROTOCOL_VERSION_META = "io.modelcontextprotocol/protocolVersion";
	/** A method whose requests must send {@value #NAME}, naming the tool called. */
	static final String TOOLS_CALL = "tools/call";
	/** A method whose requests must send {@value #NAME}, naming the resource read. */
	static final String RESOURCES_READ = "resources/read";

	/** What starts a header value encoded as base64. */
	private static final String BASE64_PREFIX = "=?base64?";
	/** What ends a header value encoded as base64. */
	private static final String BASE64_SUFFIX = "?=";
	/** The HTTP default port of each scheme an origin may have. */
	private static final Map<String, Integer> DEFAULT_PORTS = Map.of("http", Integer.valueOf(80), "https", Integer.valueOf(443));

	/**
	 * Prevents instances: the checks are static.
	 */
	private McpHeaders() {
	}

	/**
	 * Returns whether a request's {@code Origin} may use the endpoint: when it has none (a client that is not a
	 * browser), or it is the origin of the server's own URL (same scheme, host and port, a default port spelled or
	 * not).
	 *
	 * @param origin the request's {@code Origin} header, or {@code null} if it has none
	 * @param serverUrl the server's URL ({@code Util.getServerUrl()}), or {@code null} if it is not known, when only a
	 * 			request without an origin may use the endpoint
	 * @return {@code true} if the request may go on
	 */
	static boolean originAllowed(@Nullable String origin, @Nullable String serverUrl) {
		if (origin == null) {
			return true;
		}
		String expected = (serverUrl == null) ? null : origin(serverUrl);
		return (expected != null) && expected.equals(origin(origin));
	}

	/**
	 * Returns the origin of a URL, as {@code scheme://host:port} in lower case with the scheme's default port filled
	 * in.
	 *
	 * @param url the URL; never {@code null}
	 * @return the origin, or {@code null} if the URL has no scheme or host, or cannot be read
	 */
	private static @Nullable String origin(@Nonnull String url) {
		try {
			URI uri = new URI(url);
			String scheme = uri.getScheme();
			String host = uri.getHost();
			if ((scheme == null) || (host == null)) {
				return null;
			}
			String lowerScheme = scheme.toLowerCase(Locale.ROOT);
			int port = uri.getPort();
			if (port < 0) {
				Integer defaultPort = DEFAULT_PORTS.get(lowerScheme);
				port = (defaultPort == null) ? -1 : defaultPort.intValue();
			}
			return lowerScheme + "://" + host.toLowerCase(Locale.ROOT) + ':' + port;
		}
		catch (@SuppressWarnings("unused") URISyntaxException e) {
			return null;
		}
	}

	/**
	 * Checks a request's metadata headers against its body: for a modern request, that {@value #PROTOCOL_VERSION}
	 * names the body's version, {@value #METHOD} the body's method and, for {@value #TOOLS_CALL} and
	 * {@value #RESOURCES_READ}, {@value #NAME} the body's tool or resource; for a legacy request, that any of them it
	 * sends match.
	 *
	 * @param versionHeader the {@value #PROTOCOL_VERSION} header, or {@code null} if it is missing
	 * @param methodHeader the {@value #METHOD} header, or {@code null} if it is missing
	 * @param nameHeader the {@value #NAME} header as sent (plain, or base64 as {@code =?base64?...?=}), or
	 * 			{@code null} if it is missing
	 * @param method the body's {@code method}; never {@code null}
	 * @param name the body's {@code params.name} for {@value #TOOLS_CALL}, or {@code params.uri} for
	 * 			{@value #RESOURCES_READ}; {@code null} if it has none or it is not a string
	 * @param metaVersion the body's protocol version ({@value #PROTOCOL_VERSION_META}), or {@code null} for a legacy
	 * 			request
	 * @throws McpError status 400 with {@link McpError#UNSUPPORTED_PROTOCOL_VERSION} and the supported versions if the
	 * 			body or the version header names a version the server does not speak, or with
	 * 			{@link McpError#HEADER_MISMATCH} if a header a modern request needs is missing, or a header does not match
	 * 			the body or cannot be read
	 */
	static void check(@Nullable String versionHeader,
						@Nullable String methodHeader,
						@Nullable String nameHeader,
						@Nonnull String method,
						@Nullable String name,
						@Nullable String metaVersion)
	throws McpError {
		boolean modern = checkVersion(versionHeader, metaVersion);
		if ((modern || (methodHeader != null)) && (! method.equals(methodHeader))) {
			throw mismatch("The " + METHOD + " header must name the request's method");
		}
		if (modern || (nameHeader != null)) {
			if (TOOLS_CALL.equals(method)) {
				checkName(nameHeader, name, "the tool the request calls");
			}
			else if (RESOURCES_READ.equals(method)) {
				checkName(nameHeader, name, "the resource the request reads");
			}
		}
	}

	/**
	 * Checks the protocol version a request names in its body and in {@value #PROTOCOL_VERSION}.
	 *
	 * @param versionHeader the {@value #PROTOCOL_VERSION} header, or {@code null} if it is missing
	 * @param metaVersion the body's protocol version, or {@code null} for a legacy request
	 * @return {@code true} for a modern request (one whose body names its version)
	 * @throws McpError as {@link #check(String, String, String, String, String, String)} says
	 */
	private static boolean checkVersion(@Nullable String versionHeader, @Nullable String metaVersion) throws McpError {
		if (metaVersion != null) {
			supported(metaVersion);
			if (! metaVersion.equals(versionHeader)) {
				throw mismatch("The " + PROTOCOL_VERSION + " header must name the request's protocol version");
			}
			return true;
		}
		if (versionHeader != null) {
			supported(versionHeader);
			if (MODERN_VERSION.equals(versionHeader)) {
				throw mismatch("The " + PROTOCOL_VERSION + " header names " + MODERN_VERSION + ", but the request names no protocol version in its _meta");
			}
		}
		return false;
	}

	/**
	 * Checks that {@value #NAME} names the tool a {@value #TOOLS_CALL} request calls, or the resource a
	 * {@value #RESOURCES_READ} request reads.
	 *
	 * @param nameHeader the {@value #NAME} header as sent, or {@code null} if it is missing
	 * @param name the body's tool or resource, or {@code null} if it has none or it is not a string
	 * @param what what the header must name, for the message, such as {@code the tool the request calls}
	 * @throws McpError status 400 with {@link McpError#HEADER_MISMATCH} if the header is missing, malformed or names
	 * 			another tool or resource
	 */
	private static void checkName(@Nullable String nameHeader, @Nullable String name, @Nonnull String what) throws McpError {
		String decoded;
		try {
			decoded = decode(nameHeader);
		}
		catch (@SuppressWarnings("unused") IllegalArgumentException e) {
			// a fixed text: the decoder's message is not the client's business
			throw mismatch("The " + NAME + " header is malformed");
		}
		if ((decoded == null) || (! decoded.equals(name))) {
			throw mismatch("The " + NAME + " header must name " + what);
		}
	}

	/**
	 * Refuses a protocol version the server does not speak.
	 *
	 * @param version the version a request names; never {@code null}
	 * @throws McpError status 400 with {@link McpError#UNSUPPORTED_PROTOCOL_VERSION}, and {@code supported} and
	 * 			{@code requested} in its data, if the server does not speak the version
	 */
	private static void supported(@Nonnull String version) throws McpError {
		if (! SUPPORTED_VERSIONS.contains(version)) {
			Map<String, Object> data = new LinkedHashMap<>();
			data.put("supported", SUPPORTED_VERSIONS);
			data.put("requested", version);
			throw new McpError(HttpServletResponse.SC_BAD_REQUEST, McpError.UNSUPPORTED_PROTOCOL_VERSION, "Unsupported protocol version", data);
		}
	}

	/**
	 * Makes the refusal of a header that is missing or does not match the body.
	 *
	 * @param message what is wrong; never {@code null}
	 * @return the refusal, status 400 with {@link McpError#HEADER_MISMATCH}; never {@code null}
	 */
	private static @Nonnull McpError mismatch(@Nonnull String message) {
		return new McpError(HttpServletResponse.SC_BAD_REQUEST, McpError.HEADER_MISMATCH, "Header mismatch: " + message, null);
	}

	/**
	 * Returns a header's value as a client meant it: a value sent as {@code =?base64?...?=} decoded from base64 and
	 * UTF-8, and any other value as it is, which must then be plain ASCII (visible characters, space and tab).
	 *
	 * @param header the header's value as sent, or {@code null} if it is missing
	 * @return the value, or {@code null} if the header is missing
	 * @throws IllegalArgumentException if an encoded value is not base64 of UTF-8 text, or a plain value has a
	 * 			character other than visible ASCII, space and tab
	 */
	static @Nullable String decode(@Nullable String header) {
		if (header == null) {
			return null;
		}
		if ((header.length() >= BASE64_PREFIX.length() + BASE64_SUFFIX.length()) &&
				header.startsWith(BASE64_PREFIX) &&
				header.endsWith(BASE64_SUFFIX)) {
			byte[] bytes = Base64.getDecoder().decode(header.substring(BASE64_PREFIX.length(), header.length() - BASE64_SUFFIX.length()));
			try {
				return StandardCharsets.UTF_8.newDecoder()
												.onMalformedInput(CodingErrorAction.REPORT)
												.onUnmappableCharacter(CodingErrorAction.REPORT)
												.decode(ByteBuffer.wrap(bytes))
												.toString();
			}
			catch (CharacterCodingException e) {
				throw new IllegalArgumentException("The header's base64 value is not UTF-8 text", e);
			}
		}
		for (int i = 0, l = header.length(); i < l; i++) {
			char c = header.charAt(i);
			if ((c != '\t') && ((c < ' ') || (c > '~'))) {
				throw new IllegalArgumentException("The header's value is not plain ASCII");
			}
		}
		return header;
	}
}
