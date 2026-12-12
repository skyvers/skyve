package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.BASIC_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.error;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.ExpressionGuide;
import org.skyve.metadata.user.User;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.servlet.http.HttpServletResponse;
import util.AbstractH2TestTruncate;

/**
 * Drives the real {@link McpServlet} for the expression guide's resource, {@value ExpressionGuide#URI}:
 * {@code resources/list}, {@code resources/templates/list} and {@code resources/read}, served only to a good token, with
 * the {@code Mcp-Name} header naming the resource read, and an unknown resource answered as invalid params to a modern
 * request and as resource not found to a legacy one.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class McpResourcesH2Test extends AbstractH2TestTruncate {
	private static final String RESOURCES_LIST = "resources/list";
	private static final String RESOURCES_READ = "resources/read";
	private static final String URI = "uri";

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
	}

	@AfterEach
	void switchAgentsOff() {
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			agentRoles.remove(AGENT_USER);
		}
		UtilImpl.SERVER_URL = serverUrl;
	}

	@Test
	void aGoodTokenListsTheGuide() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));

		Map<String, Object> resources = result(client.post(client.modern(RESOURCES_LIST, Map.of())));
		Map<String, Object> templates = result(client.post(client.legacy("resources/templates/list", Map.of())));

		assertAll(() -> assertEquals(List.of(Map.of(URI, ExpressionGuide.URI,
														"name", ExpressionGuide.NAME,
														"title", ExpressionGuide.TITLE,
														"description", ExpressionGuide.DESCRIPTION,
														"mimeType", ExpressionGuide.MIME_TYPE)),
										list(resources, "resources")),
					() -> assertEquals("complete", resources.get("resultType")),
					() -> assertEquals(Long.valueOf(McpServlet.CACHE_MILLIS), resources.get("ttlMs")),
					() -> assertEquals("private", resources.get("cacheScope")),
					() -> assertEquals(List.of(), templates.get("resourceTemplates")));
	}

	@Test
	void aGoodTokenReadsTheGuide() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		String expected = ExpressionGuide.resource(ExpressionGate.get(), CORE.getCustomer());

		Map<String, Object> modern = result(client.post(read(ExpressionGuide.URI, ExpressionGuide.URI)));
		Map<String, Object> legacy = result(client.post(client.legacy(RESOURCES_READ, Map.of(URI, ExpressionGuide.URI))));
		String encoded = "=?base64?" + Base64.getEncoder().encodeToString(ExpressionGuide.URI.getBytes(StandardCharsets.UTF_8)) + "?=";
		Map<String, Object> base64 = result(client.post(read(ExpressionGuide.URI, encoded)));

		assertAll(() -> assertEquals(List.of(Map.of(URI, ExpressionGuide.URI, "mimeType", ExpressionGuide.MIME_TYPE, "text", expected)), list(modern, "contents")),
					() -> assertTrue(expected.startsWith("# " + ExpressionGuide.TITLE), expected),
					() -> assertTrue(expected.contains("## Refused forms"), expected),
					() -> assertEquals(list(modern, "contents"), list(legacy, "contents"), "a legacy request needs no Mcp-Name"),
					() -> assertEquals(list(modern, "contents"), list(base64, "contents"), "an Mcp-Name in base64"));
	}

	/**
	 * A {@code resources/read} result carries MCP's caching hints, a number of milliseconds and a scope, as the
	 * protocol's result schema requires them of a modern result, and as {@code resources/list} gives them to every
	 * client, legacy included.
	 *
	 * @throws Exception if the request fails
	 */
	@Test
	void aReadOfTheGuideCarriesTheCachingHints() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));

		Map<String, Object> modern = result(client.post(read(ExpressionGuide.URI, ExpressionGuide.URI)));
		Map<String, Object> legacy = result(client.post(client.legacy(RESOURCES_READ, Map.of(URI, ExpressionGuide.URI))));
		Map<String, Object> legacyList = result(client.post(client.legacy(RESOURCES_LIST, Map.of())));

		assertAll(() -> assertEquals(Long.valueOf(McpServlet.CACHE_MILLIS), modern.get("ttlMs"), "a number of milliseconds"),
					() -> assertEquals("private", modern.get("cacheScope"), "the guide follows the token's customer"),
					() -> assertEquals("complete", modern.get("resultType")),
					() -> assertEquals(Long.valueOf(McpServlet.CACHE_MILLIS), legacyList.get("ttlMs"), "resources/list gives a legacy client the hints"),
					() -> assertEquals(legacyList.get("ttlMs"), legacy.get("ttlMs"), "as resources/list answers a legacy client"),
					() -> assertEquals(legacyList.get("cacheScope"), legacy.get("cacheScope"), "as resources/list answers a legacy client"),
					() -> assertFalse(legacy.containsKey("resultType"), "a legacy result is not marked complete"));
	}

	@Test
	void anUnknownResourceIsInvalidParams() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));

		Map<String, Object> error = error(client.post(read("skyve://nothing", "skyve://nothing")), HttpServletResponse.SC_OK, McpError.INVALID_PARAMS);
		Map<String, Object> legacy = error(client.post(client.legacy(RESOURCES_READ, Map.of(URI, "skyve://nothing"))), HttpServletResponse.SC_OK, McpError.RESOURCE_NOT_FOUND);

		assertAll(() -> assertEquals("Resource not found", error.get("message")),
					() -> assertEquals(Map.of(URI, "skyve://nothing"), error.get("data")),
					() -> assertEquals("Resource not found", legacy.get("message")),
					() -> assertEquals(Map.of(URI, "skyve://nothing"), legacy.get("data")));
	}

	@Test
	void theMcpNameHeaderMustNameTheResource() throws Exception {
		client.token(issue(user("aliceAgent", AGENT_USER, BASIC_USER)));
		MockHttpServletRequest legacyMismatch = client.legacy(RESOURCES_READ, Map.of(URI, ExpressionGuide.URI));
		legacyMismatch.addHeader(McpHeaders.NAME, "skyve://other");

		Map<String, Object> missing = error(client.post(read(ExpressionGuide.URI, null)), HttpServletResponse.SC_BAD_REQUEST, McpError.HEADER_MISMATCH);
		Map<String, Object> other = error(client.post(read(ExpressionGuide.URI, "skyve://other")), HttpServletResponse.SC_BAD_REQUEST, McpError.HEADER_MISMATCH);
		Map<String, Object> legacy = error(client.post(legacyMismatch), HttpServletResponse.SC_BAD_REQUEST, McpError.HEADER_MISMATCH);
		Map<String, Object> malformed = error(client.post(read(ExpressionGuide.URI, "=?base64?%%%?=")), HttpServletResponse.SC_BAD_REQUEST, McpError.HEADER_MISMATCH);

		assertAll(() -> assertTrue(String.valueOf(missing.get("message")).contains("must name the resource"), missing.toString()),
					() -> assertTrue(String.valueOf(other.get("message")).contains("must name the resource"), other.toString()),
					() -> assertTrue(String.valueOf(legacy.get("message")).contains("must name the resource"), legacy.toString()),
					() -> assertTrue(String.valueOf(malformed.get("message")).contains("malformed"), malformed.toString()));
	}

	@Test
	void theNameCheckLetsALegacyRequestWithoutTheHeaderThrough() {
		String version = McpHeaders.MODERN_VERSION;
		assertAll(() -> assertDoesNotThrow(() -> McpHeaders.check(null, null, null, RESOURCES_READ, ExpressionGuide.URI, null)),
					() -> assertDoesNotThrow(() -> McpHeaders.check(version, RESOURCES_READ, ExpressionGuide.URI, RESOURCES_READ, ExpressionGuide.URI, version)),
					() -> assertThrows(McpError.class, () -> McpHeaders.check(null, null, ExpressionGuide.URI, RESOURCES_READ, null, null)),
					() -> assertDoesNotThrow(() -> McpHeaders.check(null, null, "anything", "resources/list", null, null), "only a read names a resource"));
	}

	@Test
	void noTokenGetsNothing() throws Exception {
		MockHttpServletResponse list = client.post(client.modern(RESOURCES_LIST, Map.of()));
		MockHttpServletResponse read = client.post(read(ExpressionGuide.URI, ExpressionGuide.URI));

		error(list, HttpServletResponse.SC_UNAUTHORIZED, McpError.SERVER_ERROR);
		error(read, HttpServletResponse.SC_UNAUTHORIZED, McpError.SERVER_ERROR);
		assertAll(() -> assertTrue(String.valueOf(list.getHeader("WWW-Authenticate")).startsWith("Bearer")),
					() -> assertTrue(! read.getContentAsString().contains(ExpressionGuide.TITLE)));
	}

	/**
	 * Builds a modern {@code resources/read} of a URI with an {@code Mcp-Name} header.
	 *
	 * @param uri the URI to read
	 * @param name the header, or {@code null} to send none
	 */
	private MockHttpServletRequest read(String uri, String name) {
		MockHttpServletRequest result = client.modern(RESOURCES_READ, Map.of(URI, uri));
		if (name != null) {
			result.addHeader(McpHeaders.NAME, name);
		}
		return result;
	}
}
