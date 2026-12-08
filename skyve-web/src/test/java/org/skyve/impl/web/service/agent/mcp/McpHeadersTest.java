package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

/**
 * Tests the header checks of {@link McpHeaders} with no server: the {@code Origin} against the server's URL, the
 * base64 form of a header value, and the request metadata headers against the body for both eras of the protocol.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class McpHeadersTest {
	private static final String SERVER_URL = "https://example.com/skyve";
	private static final String MODERN = McpHeaders.MODERN_VERSION;
	private static final String LEGACY = McpHeaders.LATEST_LEGACY_VERSION;
	private static final String CALL = McpHeaders.TOOLS_CALL;
	private static final String LIST = "tools/list";
	private static final String TOOL = "query";

	@Test
	void anOriginIsAllowedOnlyWhenAbsentOrTheServersOwn() {
		assertAll(() -> assertTrue(McpHeaders.originAllowed(null, SERVER_URL), "no origin: not a browser"),
					() -> assertTrue(McpHeaders.originAllowed(null, null), "no origin and no server URL"),
					() -> assertTrue(McpHeaders.originAllowed("https://example.com", SERVER_URL), "the same origin"),
					() -> assertTrue(McpHeaders.originAllowed("HTTPS://Example.COM", SERVER_URL), "case does not matter"),
					() -> assertTrue(McpHeaders.originAllowed("https://example.com:443", SERVER_URL), "the default port spelled"),
					() -> assertTrue(McpHeaders.originAllowed("http://localhost", "http://localhost:80/skyve"), "the default port in the server URL"),
					() -> assertTrue(McpHeaders.originAllowed("http://localhost:8720", "http://localhost:8720/skyve"), "a port"),
					() -> assertFalse(McpHeaders.originAllowed("https://evil.example.com", SERVER_URL), "another host"),
					() -> assertFalse(McpHeaders.originAllowed("http://example.com", SERVER_URL), "another scheme"),
					() -> assertFalse(McpHeaders.originAllowed("https://example.com:8443", SERVER_URL), "another port"),
					() -> assertFalse(McpHeaders.originAllowed("null", SERVER_URL), "an opaque origin"),
					() -> assertFalse(McpHeaders.originAllowed("https://exa mple.com", SERVER_URL), "not a URL"),
					() -> assertFalse(McpHeaders.originAllowed("https://example.com", null), "no server URL to compare"),
					() -> assertTrue(McpHeaders.originAllowed("ftp://example.com", "ftp://example.com/x"), "equal, with no default port"),
					() -> assertFalse(McpHeaders.originAllowed("https://example.com", "/skyve"), "a server URL with no host"));
	}

	@Test
	void aHeaderValueIsDecodedFromItsBase64Form() {
		assertAll(() -> assertNull(McpHeaders.decode(null)),
					() -> assertEquals("us-west1", McpHeaders.decode("us-west1"), "plain ASCII"),
					() -> assertEquals("a\tb c", McpHeaders.decode("a\tb c"), "a tab and a space are plain"),
					() -> assertEquals("Hello, 世界", McpHeaders.decode("=?base64?SGVsbG8sIOS4lueVjA==?="), "the spec's example"),
					() -> assertEquals(" padded ", McpHeaders.decode("=?base64?IHBhZGRlZCA=?="), "leading and trailing spaces"),
					() -> assertEquals("line1\nline2", McpHeaders.decode("=?base64?bGluZTEKbGluZTI=?="), "a newline"),
					() -> assertEquals("=?base64?literal?=", McpHeaders.decode("=?base64?PT9iYXNlNjQ/bGl0ZXJhbD89?="), "the sentinel itself"),
					() -> assertEquals("", McpHeaders.decode("=?base64??="), "an empty value"),
					() -> assertEquals("=?base64?=", McpHeaders.decode("=?base64?="), "too short to be the sentinel"),
					() -> assertEquals("=?BASE64?eA==?=", McpHeaders.decode("=?BASE64?eA==?="), "the markers are case-sensitive"));
	}

	@Test
	void aMalformedHeaderValueIsRefused() {
		String notUtf8 = "=?base64?" + Base64.getEncoder().encodeToString(new byte[] {(byte) 0xC3, (byte) 0x28}) + "?=";
		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> McpHeaders.decode("=?base64?not base64!?="), "not base64"),
					() -> assertThrows(IllegalArgumentException.class, () -> McpHeaders.decode(notUtf8), "not UTF-8"),
					() -> assertThrows(IllegalArgumentException.class, () -> McpHeaders.decode("café"), "not ASCII"),
					() -> assertThrows(IllegalArgumentException.class, () -> McpHeaders.decode("a\nb"), "a control character"),
					() -> assertThrows(IllegalArgumentException.class, () -> McpHeaders.decode("a\u007fb"), "delete"));
	}

	@Test
	void aModernRequestMustSendMatchingHeaders() {
		String base64Tool = "=?base64?" + Base64.getEncoder().encodeToString(TOOL.getBytes(StandardCharsets.UTF_8)) + "?=";
		assertAll(accepted("all three", MODERN, CALL, TOOL, CALL, TOOL, MODERN),
					accepted("a base64 name", MODERN, CALL, base64Tool, CALL, TOOL, MODERN),
					accepted("no name needed but tools/call", MODERN, LIST, null, LIST, null, MODERN),
					accepted("a name on another method is not checked", MODERN, LIST, "other", LIST, null, MODERN),
					mismatch("no version header", null, CALL, TOOL, CALL, TOOL, MODERN),
					mismatch("another version header", LEGACY, CALL, TOOL, CALL, TOOL, MODERN),
					mismatch("no method header", MODERN, null, TOOL, CALL, TOOL, MODERN),
					mismatch("another method header", MODERN, LIST, TOOL, CALL, TOOL, MODERN),
					mismatch("a method header of another case", MODERN, "TOOLS/CALL", TOOL, CALL, TOOL, MODERN),
					mismatch("no name header", MODERN, CALL, null, CALL, TOOL, MODERN),
					mismatch("another name header", MODERN, CALL, "describeSystem", CALL, TOOL, MODERN),
					mismatch("a name header for a body with no name", MODERN, CALL, TOOL, CALL, null, MODERN),
					mismatch("a malformed base64 name", MODERN, CALL, "=?base64?***?=", CALL, TOOL, MODERN),
					mismatch("a plain name that is not ASCII", MODERN, CALL, "café", CALL, "café", MODERN));
	}

	@Test
	void aLegacyRequestNeedNotSendTheHeadersButThoseItSendsMustMatch() {
		assertAll(accepted("no headers", null, null, null, CALL, TOOL, null),
					accepted("a legacy version header", LEGACY, null, null, CALL, TOOL, null),
					accepted("an older version header", "2025-03-26", null, null, LIST, null, null),
					accepted("matching method and name headers", LEGACY, CALL, TOOL, CALL, TOOL, null),
					mismatch("the modern version header with no version in the body", MODERN, CALL, TOOL, CALL, TOOL, null),
					mismatch("another method header", LEGACY, LIST, null, CALL, TOOL, null),
					mismatch("another name header", LEGACY, CALL, "describeSystem", CALL, TOOL, null));
	}

	/**
	 * A malformed {@code Mcp-Name} is refused with a fixed text: the decoder's own message is never sent.
	 */
	@Test
	void aMalformedNameIsRefusedWithAFixedText() {
		McpError e = assertThrows(McpError.class, () -> McpHeaders.check(MODERN, CALL, "=?base64?***?=", CALL, TOOL, MODERN));

		assertEquals("Header mismatch: The Mcp-Name header is malformed", e.getMessage());
	}

	@Test
	void aVersionTheServerDoesNotSpeakIsRefusedWithTheSupportedVersions() {
		McpError body = assertThrows(McpError.class, () -> McpHeaders.check("1900-01-01", CALL, TOOL, CALL, TOOL, "1900-01-01"));
		McpError header = assertThrows(McpError.class, () -> McpHeaders.check("1900-01-01", null, null, "initialize", null, null));
		Map<String, Object> data = body.getData();
		assertAll(() -> assertEquals(400, body.getStatus()),
					() -> assertEquals(McpError.UNSUPPORTED_PROTOCOL_VERSION, body.getCode()),
					() -> assertEquals(Map.of("supported", List.of(MODERN, LEGACY, "2025-06-18", "2025-03-26"), "requested", "1900-01-01"), data),
					() -> assertEquals(McpError.UNSUPPORTED_PROTOCOL_VERSION, header.getCode(), "a legacy request's header"),
					() -> assertEquals(400, header.getStatus()));
	}

	/**
	 * Returns a check that the headers are accepted.
	 */
	private static Executable accepted(String what,
										String versionHeader,
										String methodHeader,
										String nameHeader,
										String method,
										String name,
										String metaVersion) {
		return () -> assertDoesNotThrow(() -> McpHeaders.check(versionHeader, methodHeader, nameHeader, method, name, metaVersion), what);
	}

	/**
	 * Returns a check that the headers are refused as a mismatch.
	 */
	private static Executable mismatch(String what,
										String versionHeader,
										String methodHeader,
										String nameHeader,
										String method,
										String name,
										String metaVersion) {
		return () -> {
			McpError e = assertThrows(McpError.class, () -> McpHeaders.check(versionHeader, methodHeader, nameHeader, method, name, metaVersion), what);
			assertEquals(McpError.HEADER_MISMATCH, e.getCode(), what);
			assertEquals(400, e.getStatus(), what);
		};
	}
}
