package org.skyve.impl.web.spring; // NOSONAR java:S1220

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.util.UtilImpl;
import org.springframework.beans.factory.InitializingBean;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.mock.web.MockFilterChain;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.mock.web.MockHttpSession;
import org.springframework.security.authentication.AnonymousAuthenticationToken;
import org.springframework.security.authentication.AuthenticationDetailsSource;
import org.springframework.security.authentication.ProviderManager;
import org.springframework.security.authentication.RememberMeAuthenticationProvider;
import org.springframework.security.authentication.UsernamePasswordAuthenticationToken;
import org.springframework.security.authentication.dao.DaoAuthenticationProvider;
import org.springframework.security.config.Customizer;
import org.springframework.security.config.ObjectPostProcessor;
import org.springframework.security.config.annotation.authentication.builders.AuthenticationManagerBuilder;
import org.springframework.security.config.annotation.web.builders.HttpSecurity;
import org.springframework.security.core.Authentication;
import org.springframework.security.core.authority.AuthorityUtils;
import org.springframework.security.core.context.SecurityContext;
import org.springframework.security.core.context.SecurityContextHolder;
import org.springframework.security.core.context.SecurityContextImpl;
import org.springframework.security.core.userdetails.User;
import org.springframework.security.core.userdetails.UserDetailsService;
import org.springframework.security.crypto.password.NoOpPasswordEncoder;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.security.provisioning.InMemoryUserDetailsManager;
import org.springframework.security.provisioning.UserDetailsManager;
import org.springframework.security.web.DefaultSecurityFilterChain;
import org.springframework.security.web.FilterChainProxy;
import org.springframework.security.web.authentication.WebAuthenticationDetails;
import org.springframework.security.web.context.HttpSessionSecurityContextRepository;
import org.springframework.security.authentication.AuthenticationManager;
import org.springframework.security.web.authentication.rememberme.PersistentRememberMeToken;
import org.springframework.security.web.authentication.rememberme.PersistentTokenRepository;

import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.Cookie;

/**
 * Who can reach what, through the real Spring Security filter chain Skyve builds: the pages for signing in
 * and resetting a password are open, the pages and servlets behind a login send an anonymous user to the
 * login page, methods other than GET and POST are refused (but the MCP endpoint, which authenticates its own requests,
 * takes any, through a chain of its own that never uses a session or a remember-me cookie), a sign in changes the session id (so a session
 * id planted before the sign in is useless) and signing out ends the session and its cookie.
 */
class SpringSecurityConfigAccessTest {
	private String serverUrl;
	private String context;
	private String homeUri;
	@SuppressWarnings("resource") // closed in restore
	private GenericApplicationContext applicationContext;
	private FilterChainProxy proxy;
	private PersistentTokenRepository tokens;
	private UserDetailsManager users;
	private AuthenticationManager authenticationManager;

	@BeforeEach
	@SuppressWarnings("resource") // the application context is closed in restore
	void buildTheChain() throws Exception {
		serverUrl = UtilImpl.SERVER_URL;
		context = UtilImpl.SKYVE_CONTEXT;
		homeUri = UtilImpl.HOME_URI;
		UtilImpl.SERVER_URL = "";
		UtilImpl.SKYVE_CONTEXT = "";
		UtilImpl.HOME_URI = "/home";

		SkyveSpringSecurity skyve = mock(SkyveSpringSecurity.class);
		AuthenticationDetailsSource<HttpServletRequest, WebAuthenticationDetails> details = request -> new WebAuthenticationDetails(
				request.getRemoteAddr(), null);
		when(skyve.authenticationDetailsSource()).thenReturn(details);
		users = new InMemoryUserDetailsManager(
				User.withUsername("acme/mike").password("secret").authorities(AuthorityUtils.NO_AUTHORITIES).build());
		when(skyve.jdbcUserDetailsManager()).thenReturn(users);
		tokens = mock(PersistentTokenRepository.class);
		when(skyve.tokenRepository()).thenReturn(tokens);

		DaoAuthenticationProvider provider = new DaoAuthenticationProvider(users);
		provider.setPasswordEncoder(plainText());
		// and what the remember-me configuration adds to the application's manager
		authenticationManager = new ProviderManager(provider, new RememberMeAuthenticationProvider(SpringSecurityConfig.REMEMBER_ME_PARAMETER));
		applicationContext = new GenericApplicationContext();
		applicationContext.refresh();

		SpringSecurityConfig config = new SpringSecurityConfig(skyve);
		DefaultSecurityFilterChain mcpChain = (DefaultSecurityFilterChain) SpringSecurityConfig.mcpFilterChain(http());
		DefaultSecurityFilterChain chain = (DefaultSecurityFilterChain) config.filterChain(http());
		// in @Order, as Spring lists them
		proxy = new FilterChainProxy(List.of(mcpChain, chain));
	}

	/**
	 * Returns a new Spring Security builder, as @EnableWebSecurity gives each chain one.
	 */
	private HttpSecurity http() throws Exception {
		ObjectPostProcessor<Object> postProcessor = new ObjectPostProcessor<>() {
			@Override
			public <O extends Object> O postProcess(O object) {
				if (object instanceof InitializingBean bean) {
					try {
						bean.afterPropertiesSet();
					} catch (Exception e) {
						throw new IllegalStateException(e);
					}
				}
				return object;
			}
		};
		Map<Class<?>, Object> shared = new HashMap<>();
		shared.put(ApplicationContext.class, applicationContext);
		shared.put(UserDetailsService.class, users);
		HttpSecurity http = new HttpSecurity(postProcessor, new AuthenticationManagerBuilder(postProcessor), shared);
		http.authenticationManager(authenticationManager);
		// what @EnableWebSecurity applies before the application's own configuration
		http.exceptionHandling(Customizer.withDefaults())
				.securityContext(Customizer.withDefaults())
				.requestCache(Customizer.withDefaults())
				.anonymous(Customizer.withDefaults())
				.servletApi(Customizer.withDefaults());
		return http;
	}

	@SuppressWarnings("deprecation") // the in-memory user's password is plain text
	private static PasswordEncoder plainText() {
		return NoOpPasswordEncoder.getInstance();
	}

	@AfterEach
	void restore() {
		UtilImpl.SERVER_URL = serverUrl;
		UtilImpl.SKYVE_CONTEXT = context;
		UtilImpl.HOME_URI = homeUri;
		applicationContext.close();
	}

	@Test
	void theLoginAndPasswordResetPagesAreOpenToAnonymousUsers() throws Exception {
		for (String path : List.of("/login", "/loggedOut", "/pages/requestPasswordReset.jsp", "/pages/resetPassword.jsp",
				"/home.jsp", "/health")) {
			Outcome outcome = get("GET", path, null);
			assertTrue(outcome.reachedTheApplication, path + " should be open");
		}
	}

	@Test
	void theChangePasswordPageAndTheDataServletsSendAnAnonymousUserToTheLoginPage() throws Exception {
		for (String path : List.of("/pages/changePassword.jsp", "/smartedit", "/smartlist", "/smartsnap", "/smarttag", "/export",
				"/report", "/chart", "/meta", "/dynamic.png", "/loggedIn.jsp", "/sse/events", "/conversation")) {
			Outcome outcome = get("GET", path, null);
			assertFalse(outcome.reachedTheApplication, path + " must not be reachable anonymously");
			assertEquals("http://localhost/login", outcome.response.getRedirectedUrl(), path);
		}
	}

	@Test
	void aPostToAnythingElseNeedsASignIn() throws Exception {
		Outcome outcome = get("POST", "/anything", null);

		assertFalse(outcome.reachedTheApplication);
		assertEquals("http://localhost/login", outcome.response.getRedirectedUrl());
	}

	@Test
	void methodsOtherThanGetAndPostAreRefusedEvenWhenSignedIn() throws Exception {
		for (String method : List.of("PUT", "DELETE", "PATCH")) {
			Outcome anonymous = get(method, "/anything", null);
			assertFalse(anonymous.reachedTheApplication, method);

			Outcome signedIn = get(method, "/anything", signedInSession());
			assertFalse(signedIn.reachedTheApplication, method);
			assertEquals(403, signedIn.response.getStatus(), method);
		}
	}

	@Test
	void aSignedInUserReachesTheServletsAndThePasswordChangePage() throws Exception {
		for (String path : List.of("/pages/changePassword.jsp", "/smartedit", "/smartlist")) {
			assertTrue(get("GET", path, signedInSession()).reachedTheApplication, path);
		}
		assertTrue(get("POST", "/smartedit", signedInSession()).reachedTheApplication);
	}

	@Test
	void theCockpitAnswersOnlyASignedInGetOrPost() throws Exception {
		for (String path : List.of("/cockpit/counts", "/cockpit/notifications", "/cockpit/reminders")) {
			Outcome anonymous = get("GET", path, null);
			assertFalse(anonymous.reachedTheApplication, path + " must not be reachable anonymously");
			assertEquals("http://localhost/login", anonymous.response.getRedirectedUrl(), path);
			assertTrue(get("GET", path, signedInSession()).reachedTheApplication, path);
		}
		for (String path : List.of("/cockpit/notifications/read", "/cockpit/notifications/n1/read", "/cockpit/notifications/n1/remind",
				"/cockpit/reminders", "/cockpit/reminders/r1/delete")) {
			Outcome anonymous = get("POST", path, null);
			assertFalse(anonymous.reachedTheApplication, path + " must not be reachable anonymously");
			assertEquals("http://localhost/login", anonymous.response.getRedirectedUrl(), path);
			assertTrue(get("POST", path, signedInSession()).reachedTheApplication, path);
		}
		for (String method : List.of("PUT", "DELETE", "PATCH", "HEAD", "OPTIONS")) {
			Outcome signedIn = get(method, "/cockpit/counts", signedInSession());
			assertFalse(signedIn.reachedTheApplication, method);
			assertEquals(403, signedIn.response.getStatus(), method);
		}
	}

	/**
	 * The agent service's MCP endpoint reaches its servlet with any method and no sign in, as McpServlet authenticates
	 * its bearer token itself and answers GET and DELETE with 405; the chain neither sends it to the login page nor makes
	 * a session for it.
	 */
	@Test
	void theMcpEndpointReachesItsServletWithNoSignInAndNoSession() throws Exception {
		for (String method : List.of("POST", "GET", "DELETE")) {
			MockHttpServletRequest request = new MockHttpServletRequest(method, "/mcp");
			request.setServletPath("/mcp");
			request.addHeader("Authorization", "Bearer skyve_token");
			MockHttpServletResponse response = new MockHttpServletResponse();
			MockFilterChain end = new MockFilterChain();
			proxy.doFilter(request, response, end);

			assertNotNull(end.getRequest(), method + " reaches the servlet");
			assertNull(response.getRedirectedUrl(), method);
			assertNull(request.getSession(false), method + " makes no session");
		}
	}

	/**
	 * A remember-me cookie sent to the MCP endpoint signs nobody in, rotates no token and makes no session, though the
	 * same cookie signs its user in anywhere else.
	 */
	@Test
	void aRememberMeCookieOnTheMcpEndpointSignsNobodyInAndMakesNoSession() throws Exception {
		when(tokens.getTokenForSeries("series")).thenReturn(new PersistentRememberMeToken("acme/mike", "series", "value", new Date()));
		Cookie rememberMe = new Cookie(SpringSecurityConfig.REMEMBER_ME_PARAMETER,
										Base64.getEncoder().encodeToString("series:value".getBytes(StandardCharsets.UTF_8)));

		Reached mcp = reach("POST", "/mcp", null, rememberMe);
		verify(tokens, never()).updateToken(anyString(), anyString(), any(Date.class));
		Reached elsewhere = reach("POST", "/smartedit", null, rememberMe);

		assertAll(() -> assertTrue(mcp.reachedTheServlet, "the MCP servlet"),
					() -> assertFalse(signedIn(mcp.authentication), "nobody is signed in at the MCP endpoint"),
					() -> assertNull(mcp.request.getSession(false), "no session for the MCP endpoint"),
					() -> assertTrue(signedIn(elsewhere.authentication), "the cookie signs its user in elsewhere"),
					() -> verify(tokens).updateToken(eq("series"), anyString(), any(Date.class)));
	}

	/**
	 * A signed-in session that a request to the MCP endpoint carries is not loaded: the endpoint never sees its user.
	 */
	@Test
	void aSessionSentToTheMcpEndpointIsNotLoaded() throws Exception {
		MockHttpSession session = signedInSession();

		Reached mcp = reach("POST", "/mcp", session, null);
		Reached elsewhere = reach("POST", "/smartedit", signedInSession(), null);

		assertAll(() -> assertTrue(mcp.reachedTheServlet, "the MCP servlet"),
					() -> assertFalse(signedIn(mcp.authentication), "the session's user is not loaded"),
					() -> assertTrue(signedIn(elsewhere.authentication), "the session's user is loaded elsewhere"),
					() -> assertEquals(List.of(HttpSessionSecurityContextRepository.SPRING_SECURITY_CONTEXT_KEY),
										Collections.list(session.getAttributeNames()), "the session is untouched"));
	}

	/**
	 * Sends a request through the chains to a servlet that notes who Spring Security says is signed in.
	 */
	private Reached reach(String method, String path, MockHttpSession session, Cookie cookie) throws IOException, ServletException {
		MockHttpServletRequest request = new MockHttpServletRequest(method, path);
		request.setServletPath(path);
		if (session != null) {
			request.setSession(session);
		}
		if (cookie != null) {
			request.setCookies(cookie);
		}
		AtomicReference<Authentication> authentication = new AtomicReference<>();
		AtomicBoolean reached = new AtomicBoolean();
		proxy.doFilter(request, new MockHttpServletResponse(), (servletRequest, servletResponse) -> {
			reached.set(true);
			authentication.set(SecurityContextHolder.getContext().getAuthentication());
		});
		return new Reached(request, reached.get(), authentication.get());
	}

	/**
	 * Returns whether an authentication is a signed-in user, not nobody or the anonymous user.
	 */
	private static boolean signedIn(Authentication authentication) {
		return (authentication != null) && (! (authentication instanceof AnonymousAuthenticationToken));
	}

	/**
	 * What a request met in the chains: whether it reached the servlet, and who was signed in there.
	 */
	private record Reached(MockHttpServletRequest request, boolean reachedTheServlet, Authentication authentication) {
		// what a request met
	}

	/**
	 * The push stream's client relies on this to ask whether it may open its stream again (SseClientHandler.streamAllowed).
	 */
	@Test
	void theStreamCanBeAskedForByASignedInUserOnly() throws Exception {
		assertTrue(get("OPTIONS", "/sse/stream", signedInSession()).reachedTheApplication, "signed in");

		Outcome anonymous = get("OPTIONS", "/sse/stream", null);
		assertFalse(anonymous.reachedTheApplication, "anonymous");
		assertEquals("http://localhost/login", anonymous.response.getRedirectedUrl());
	}

	/**
	 * With Spring Security's CSRF protection off, as here, requests of every method are saved, but not one that accepts
	 * an event stream.
	 */
	@Test
	void askingForTheStreamIsNotWhereTheNextSignInGoes() throws Exception {
		MockHttpSession session = new MockHttpSession();
		MockHttpServletRequest request = new MockHttpServletRequest("OPTIONS", "/sse/stream");
		request.setServletPath("/sse/stream");
		request.setSession(session);
		request.addHeader("Accept", "text/event-stream");
		proxy.doFilter(request, new MockHttpServletResponse(), new MockFilterChain());
		assertNull(session.getAttribute("SPRING_SECURITY_SAVED_REQUEST"), "with the stream's Accept header");

		get("OPTIONS", "/sse/stream", session);
		assertNotNull(session.getAttribute("SPRING_SECURITY_SAVED_REQUEST"), "without it");
	}

	@Test
	void signingInChangesTheSessionIdSoAPlantedSessionIdIsUseless() throws Exception {
		MockHttpSession planted = new MockHttpSession();
		String plantedId = planted.getId();
		MockHttpServletRequest request = new MockHttpServletRequest("POST", "/loginAttempt");
		request.setServletPath("/loginAttempt");
		request.setSession(planted);
		request.setParameter("username", "acme/mike");
		request.setParameter("password", "secret");
		MockHttpServletResponse response = new MockHttpServletResponse();

		proxy.doFilter(request, response, new MockFilterChain());

		assertEquals("/home", response.getRedirectedUrl());
		assertNotEquals(plantedId, request.getSession().getId());
		SecurityContext securityContext = (SecurityContext) request.getSession()
				.getAttribute(HttpSessionSecurityContextRepository.SPRING_SECURITY_CONTEXT_KEY);
		assertNotNull(securityContext);
		assertEquals("acme/mike", securityContext.getAuthentication().getName());
	}

	@Test
	void aWrongPasswordGoesBackToTheLoginPageWithAnErrorAndNoSignedInSession() throws Exception {
		MockHttpServletRequest request = new MockHttpServletRequest("POST", "/loginAttempt");
		request.setServletPath("/loginAttempt");
		request.setParameter("username", "acme/mike");
		request.setParameter("password", "not-the-password");
		MockHttpServletResponse response = new MockHttpServletResponse();

		proxy.doFilter(request, response, new MockFilterChain());

		assertEquals("/login?error", response.getRedirectedUrl());
		MockHttpSession session = (MockHttpSession) request.getSession(false);
		assertTrue((session == null)
				|| (session.getAttribute(HttpSessionSecurityContextRepository.SPRING_SECURITY_CONTEXT_KEY) == null));
	}

	@Test
	void signingOutEndsTheSessionAndClearsTheSessionCookie() throws Exception {
		MockHttpSession session = signedInSession();
		MockHttpServletRequest request = new MockHttpServletRequest("POST", "/logout");
		request.setServletPath("/logout");
		request.setSession(session);
		MockHttpServletResponse response = new MockHttpServletResponse();

		proxy.doFilter(request, response, new MockFilterChain());

		assertEquals("/loggedOut", response.getRedirectedUrl());
		assertTrue(session.isInvalid());
		Cookie cookie = response.getCookie("JSESSIONID");
		assertNotNull(cookie);
		assertEquals(0, cookie.getMaxAge());
	}

	private static MockHttpSession signedInSession() {
		MockHttpSession result = new MockHttpSession();
		SecurityContext context = new SecurityContextImpl(
				UsernamePasswordAuthenticationToken.authenticated("acme/mike", "secret", AuthorityUtils.NO_AUTHORITIES));
		result.setAttribute(HttpSessionSecurityContextRepository.SPRING_SECURITY_CONTEXT_KEY, context);
		return result;
	}

	private Outcome get(String method, String path, MockHttpSession session) throws IOException, ServletException {
		MockHttpServletRequest request = new MockHttpServletRequest(method, path);
		request.setServletPath(path);
		if (session != null) {
			request.setSession(session);
		}
		MockHttpServletResponse response = new MockHttpServletResponse();
		MockFilterChain end = new MockFilterChain();
		proxy.doFilter(request, response, end);
		return new Outcome(response, end.getRequest() != null);
	}

	private record Outcome(MockHttpServletResponse response, boolean reachedTheApplication) {
		// what a request met in the chain
	}
}
