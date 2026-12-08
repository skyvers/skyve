package org.skyve.impl.web.filter;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.File;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.cache.ConversationCacheConfig;
import org.skyve.cache.GeoIPCacheConfig;
import org.skyve.cache.SessionCacheConfig;
import org.skyve.impl.cache.DefaultCaching;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebContainer;
import org.skyve.impl.web.service.agent.mcp.McpServlet;
import org.skyve.util.logging.Category;

import jakarta.servlet.FilterChain;
import jakarta.servlet.FilterConfig;
import jakarta.servlet.ServletException;
import jakarta.servlet.ServletContext;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

@SuppressWarnings({"static-method", "boxing"})
class RequestLoggingAndStatisticsFilterTest {
	@Test
	void doFilterSkipsStaticUrlPrefixes() throws Exception {
		RequestLoggingAndStatisticsFilter filter = new RequestLoggingAndStatisticsFilter();
		FilterConfig config = mock(FilterConfig.class);
		ServletContext servletContext = mock(ServletContext.class);
		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpServletResponse response = mock(HttpServletResponse.class);
		FilterChain chain = mock(FilterChain.class);

		when(config.getServletContext()).thenReturn(servletContext);
		when(servletContext.getInitParameter("staticURLPrefixes")).thenReturn("/static");
		when(request.getServletPath()).thenReturn("/static/app.js");
		filter.init(config);

		filter.doFilter(request, response, chain);

		verify(chain).doFilter(request, response);
	}

	@Test
	void doFilterProcessesDynamicRequestWithNoSessionUser() throws Exception {
		RequestLoggingAndStatisticsFilter filter = new RequestLoggingAndStatisticsFilter();
		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpServletResponse response = mock(HttpServletResponse.class);
		FilterChain chain = mock(FilterChain.class);

		when(request.getServletPath()).thenReturn("/smartedit");
		when(request.getSession(false)).thenReturn(null);

		filter.doFilter(request, response, chain);

		verify(chain).doFilter(request, response);
		assertNull(WebContainer.getHttpServletRequestResponse());
	}

	@Test
	void doFilterClearsWebContainerWhenChainThrows() throws Exception {
		RequestLoggingAndStatisticsFilter filter = new RequestLoggingAndStatisticsFilter();
		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpServletResponse response = mock(HttpServletResponse.class);
		FilterChain chain = mock(FilterChain.class);
		ServletException failure = new ServletException("downstream");

		when(request.getServletPath()).thenReturn("/smartedit");
		when(request.getSession(false)).thenReturn(null);
		doThrow(failure).when(chain).doFilter(request, response);

		ServletException thrown = assertThrows(ServletException.class, () -> filter.doFilter(request, response, chain));

		assertSame(failure, thrown);
		assertNull(WebContainer.getHttpServletRequestResponse());
	}

	@Test
	void doFilterLogsTraceRequestDetailsWithoutChangingRequestFlow(@TempDir Path cacheDirectory) throws Throwable {
		withHttpTrace(cacheDirectory, () -> {
			RequestLoggingAndStatisticsFilter filter = new RequestLoggingAndStatisticsFilter();
			HttpServletRequest request = mock(HttpServletRequest.class);
			HttpServletResponse response = mock(HttpServletResponse.class);
			FilterChain chain = mock(FilterChain.class);

			when(request.getServletPath()).thenReturn("/smartedit");
			when(request.getSession(false)).thenReturn(null);
			when(request.getContextPath()).thenReturn("/skyve");
			when(request.getLocalAddr()).thenReturn("127.0.0.1");
			when(request.getLocalName()).thenReturn("localhost");
			when(request.getLocalPort()).thenReturn(8080);
			when(request.getMethod()).thenReturn("POST");
			when(request.getPathInfo()).thenReturn("/edit");
			when(request.getPathTranslated()).thenReturn("/tmp/edit");
			when(request.getProtocol()).thenReturn("HTTP/1.1");
			when(request.getQueryString()).thenReturn("q=1");
			when(request.getRemoteAddr()).thenReturn("127.0.0.2");
			when(request.getRemoteHost()).thenReturn("client");
			when(request.getRemotePort()).thenReturn(42000);
			when(request.getRemoteUser()).thenReturn("jane");
			when(request.getRequestedSessionId()).thenReturn("session-id");
			when(request.getRequestURI()).thenReturn("/skyve/smartedit");
			when(request.getRequestURL()).thenReturn(new StringBuffer("http://localhost:8080/skyve/smartedit"));
			when(request.getScheme()).thenReturn("http");
			when(request.getServerName()).thenReturn("localhost");
			when(request.getServerPort()).thenReturn(8080);
			when(request.getUserPrincipal()).thenReturn(() -> "jane");

			when(request.getParameterNames()).thenReturn(Collections.enumeration(Arrays.asList("password", "comment", "blob", "note")));
			when(request.getParameterValues("comment")).thenReturn(new String[] {"ordinary"});
			when(request.getParameterValues("blob")).thenReturn(new String[] {"x".repeat(51201)});
			when(request.getParameterValues("note")).thenReturn(new String[] {"contains password text"});
			when(request.getHeaderNames()).thenReturn(Collections.enumeration(Arrays.asList("User-Agent", "X-Test")));
			when(request.getHeader("User-Agent")).thenReturn("JUnit");
			when(request.getHeader("X-Test")).thenReturn("value");

			filter.doFilter(request, response, chain);

			verify(chain).doFilter(request, response);
			assertNull(WebContainer.getHttpServletRequestResponse());
		});
	}

	/**
	 * The HTTP trace that {@code doFilter} writes holds no credential: an agent token in the Authorization header, a
	 * parameter or the query string, and a cookie, are each written as {@value RequestLoggingAndStatisticsFilter#MASK}.
	 */
	@Test
	void theHttpTraceHoldsNoTokenOrCookie(@TempDir Path cacheDirectory) throws Throwable {
		String token = "skyve_" + "A".repeat(43);
		String cookie = "JSESSIONID=0123456789ABCDEF";
		HttpServletRequest request = mock(HttpServletRequest.class);
		when(request.getServletPath()).thenReturn("/smartedit");
		when(request.getQueryString()).thenReturn("token=" + token);
		when(request.getParameterNames()).thenReturn(Collections.enumeration(List.of("token")));
		when(request.getParameterValues("token")).thenReturn(new String[] {token});
		when(request.getHeaderNames()).thenReturn(Collections.enumeration(List.of("Authorization", "Cookie")));
		when(request.getHeader("Authorization")).thenReturn("Bearer " + token);
		when(request.getHeader("Cookie")).thenReturn(cookie);

		List<String> trace = new ArrayList<>();
		withHttpTrace(cacheDirectory, () -> trace.addAll(CapturingLoggerProvider.capture(Category.HTTP.getName(),
				() -> new RequestLoggingAndStatisticsFilter().doFilter(request, mock(HttpServletResponse.class), mock(FilterChain.class)))));

		String text = String.join("\n", trace);
		assertAll(() -> assertTrue(trace.contains("QueryString=token=" + RequestLoggingAndStatisticsFilter.MASK), text),
					() -> assertTrue(trace.contains("token=" + RequestLoggingAndStatisticsFilter.MASK), text),
					() -> assertTrue(trace.contains("Authorization=" + RequestLoggingAndStatisticsFilter.MASK), text),
					() -> assertTrue(trace.contains("Cookie=" + RequestLoggingAndStatisticsFilter.MASK), text),
					() -> assertFalse(text.contains(token), "the token is traced"),
					() -> assertFalse(text.contains(cookie), "the cookie is traced"));
	}

	/**
	 * Runs an action with the HTTP and command traces on and the caches that {@code doFilter}'s trace reads started,
	 * and puts everything back afterwards.
	 *
	 * @param cacheDirectory the caches' directory
	 * @param action what runs with the traces on
	 * @throws Throwable whatever the action throws
	 */
	private static void withHttpTrace(Path cacheDirectory, Executable action) throws Throwable {
		boolean originalHttpTrace = UtilImpl.HTTP_TRACE;
		boolean originalCommandTrace = UtilImpl.COMMAND_TRACE;
		boolean originalForceNonPersistentCaching = UtilImpl.FORCE_NON_PERSISTENT_CACHING;
		String originalCacheDirectory = UtilImpl.CACHE_DIRECTORY;
		ConversationCacheConfig originalConversationCache = UtilImpl.CONVERSATION_CACHE;
		GeoIPCacheConfig originalGeoIpCache = UtilImpl.GEO_IP_CACHE;
		SessionCacheConfig originalSessionCache = UtilImpl.SESSION_CACHE;
		try {
			UtilImpl.HTTP_TRACE = true;
			UtilImpl.COMMAND_TRACE = true;
			UtilImpl.FORCE_NON_PERSISTENT_CACHING = true;
			UtilImpl.CACHE_DIRECTORY = cacheDirectory.toString() + File.separator;
			UtilImpl.CONVERSATION_CACHE = new ConversationCacheConfig(10, 1);
			UtilImpl.GEO_IP_CACHE = new GeoIPCacheConfig(10, 1);
			UtilImpl.SESSION_CACHE = new SessionCacheConfig(10, 1);
			DefaultCaching.get().shutdown();
			DefaultCaching.get().startup();
			action.execute();
		}
		finally {
			DefaultCaching.get().shutdown();
			UtilImpl.HTTP_TRACE = originalHttpTrace;
			UtilImpl.COMMAND_TRACE = originalCommandTrace;
			UtilImpl.FORCE_NON_PERSISTENT_CACHING = originalForceNonPersistentCaching;
			UtilImpl.CACHE_DIRECTORY = originalCacheDirectory;
			UtilImpl.CONVERSATION_CACHE = originalConversationCache;
			UtilImpl.GEO_IP_CACHE = originalGeoIpCache;
			UtilImpl.SESSION_CACHE = originalSessionCache;
			WebContainer.clear();
		}
	}

	/**
	 * A request to the MCP endpoint, which a bearer token authenticates, neither reads the session nor counts a hit.
	 */
	@Test
	void doFilterNeitherReadsTheSessionNorCountsAHitForTheMcpEndpoint() throws Exception {
		RequestLoggingAndStatisticsFilter filter = new RequestLoggingAndStatisticsFilter();
		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpServletResponse response = mock(HttpServletResponse.class);
		FilterChain chain = mock(FilterChain.class);
		when(request.getServletPath()).thenReturn(McpServlet.PATH);

		filter.doFilter(request, response, chain);

		verify(chain).doFilter(request, response);
		verify(request, never()).getSession(anyBoolean());
		verify(request, never()).getSession();
	}

	/**
	 * The trace masks passwords and tokens in parameters, by name or by value, and cuts long values to their length.
	 */
	@Test
	void parameterValuesHidePasswordsAndTokens() {
		assertAll(() -> assertEquals("ordinary", RequestLoggingAndStatisticsFilter.parameterValue("comment", "ordinary")),
					() -> assertEquals("***PASSWORD***", RequestLoggingAndStatisticsFilter.parameterValue("newPassword", "x")),
					() -> assertEquals("***CONTAINS PASSWORD***", RequestLoggingAndStatisticsFilter.parameterValue("note", "my Password is")),
					() -> assertEquals("***", RequestLoggingAndStatisticsFilter.parameterValue("access_token", "abc")),
					() -> assertEquals("***", RequestLoggingAndStatisticsFilter.parameterValue("_csrfToken", "abc")),
					() -> assertEquals("***", RequestLoggingAndStatisticsFilter.parameterValue("q", "skyve_" + "a".repeat(43))),
					() -> assertEquals("***LENGTH 50K***", RequestLoggingAndStatisticsFilter.parameterValue("blob", "x".repeat(51201))));
	}

	/**
	 * The trace masks the headers that carry credentials, whatever their case, and logs the rest as they are.
	 */
	@Test
	void headerValuesHideCredentials() {
		assertAll(() -> assertEquals("***", RequestLoggingAndStatisticsFilter.headerValue("Authorization", "Bearer skyve_x")),
					() -> assertEquals("***", RequestLoggingAndStatisticsFilter.headerValue("authorization", "Basic eA==")),
					() -> assertEquals("***", RequestLoggingAndStatisticsFilter.headerValue("Proxy-Authorization", "Basic eA==")),
					() -> assertEquals("***", RequestLoggingAndStatisticsFilter.headerValue("Cookie", "JSESSIONID=abc; remember=def")),
					() -> assertEquals("JUnit", RequestLoggingAndStatisticsFilter.headerValue("User-Agent", "JUnit")),
					() -> assertNull(RequestLoggingAndStatisticsFilter.headerValue("X-Missing", null)));
	}

	/**
	 * The trace masks the values of password and token parameters in the query string, and keeps the rest.
	 */
	@Test
	void queryStringsHidePasswordsAndTokens() {
		assertAll(() -> assertEquals("access_token=***&q=1&password=***&next=***&flag",
										RequestLoggingAndStatisticsFilter.queryString("access_token=skyve_abc&q=1&password=x&next=skyve_def&flag")),
					() -> assertEquals("q=1&skyve_=2", RequestLoggingAndStatisticsFilter.queryString("q=1&skyve_=2")),
					() -> assertNull(RequestLoggingAndStatisticsFilter.queryString(null)));
	}
}
