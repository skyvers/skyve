package org.skyve.impl.web.faces;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.startsWith;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.lang.reflect.Field;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.AccessException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.util.Util;

import jakarta.faces.FacesException;
import jakarta.servlet.FilterChain;
import jakarta.servlet.FilterConfig;
import jakarta.servlet.RequestDispatcher;
import jakarta.servlet.ServletContext;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

@SuppressWarnings("static-method")
class SkyveFacesFilterTest {
	@AfterEach
	void tearDown() throws Exception {
		clearThreadPersistence();
	}

	@Test
	void doFilterDelegatesImmediatelyForNonFacesRequest() throws Exception {
		AbstractPersistence persistence = bindThreadPersistence();
		SkyveFacesFilter filter = new SkyveFacesFilter();
		filter.init(filterConfig(null, null, null, null, null));
		HttpServletRequest request = requestForPath("/images/logo.png");
		HttpServletResponse response = mock(HttpServletResponse.class);
		FilterChain chain = mock(FilterChain.class);

		filter.doFilter(request, response, chain);

		verify(chain).doFilter(request, response);
		verify(persistence).commit(true);
	}

	@Test
	void doFilterDelegatesImmediatelyForConfiguredUnsecuredFacesRequest() throws Exception {
		AbstractPersistence persistence = bindThreadPersistence();
		SkyveFacesFilter filter = new SkyveFacesFilter();
		filter.init(filterConfig("/login", "/error", "/expired", "/public", null));
		HttpServletRequest request = requestForPath("/public/page.jsf");
		HttpServletResponse response = mock(HttpServletResponse.class);
		FilterChain chain = mock(FilterChain.class);

		filter.doFilter(request, response, chain);

		verify(chain).doFilter(request, response);
		verify(persistence).commit(true);
	}

	@Test
	void initUsesConfiguredFacesSuffixWhenPresent() throws Exception {
		AbstractPersistence persistence = bindThreadPersistence();
		SkyveFacesFilter filter = new SkyveFacesFilter();
		filter.init(filterConfig("/login", "/error", "/expired", "/public", ".xhtml"));
		HttpServletRequest request = requestForPath("/public/page.xhtml");
		HttpServletResponse response = mock(HttpServletResponse.class);
		FilterChain chain = mock(FilterChain.class);

		filter.doFilter(request, response, chain);

		verify(chain).doFilter(request, response);
		verify(persistence).commit(true);
	}

	// ----- a refused request -----

	@Test
	void aRefusedRequestIsForwardedToTheRefusedPageWhichHasItsParameters() throws Exception {
		AbstractPersistence persistence = bindThreadPersistence();
		HttpServletRequest request = requestForPath("/home.jsp");
		RequestDispatcher dispatcher = mock(RequestDispatcher.class);
		when(request.getRequestDispatcher("/refused")).thenReturn(dispatcher);
		HttpServletResponse response = mock(HttpServletResponse.class);

		doFilterThatThrows("/refused", request, response, mock(AccessException.class));

		verify(response).resetBuffer();
		verify(dispatcher).forward(request, response);
		verify(response, never()).sendRedirect(anyString());
		verify(persistence).commit(true);
	}

	@Test
	@SuppressWarnings("resource") // the mocked response's writer is the test's own, which it closes
	void aRefusedAjaxRequestIsRedirectedToTheRefusedPage() throws Exception {
		bindThreadPersistence();
		HttpServletRequest request = requestForPath("/home.jsp");
		when(request.getHeader("X-Requested-With")).thenReturn("XMLHttpRequest");
		StringWriter body = new StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		try (PrintWriter writer = new PrintWriter(body)) {
			doReturn(writer).when(response).getWriter();

			doFilterThatThrows("/refused", request, response, mock(AccessException.class));
		}

		verify(response).setContentType(MimeType.xml.toString());
		assertEquals(FacesUtil.xmlPartialRedirect(Util.getSkyveContextUrl() + "/refused"), body.toString());
		verify(request, never()).getRequestDispatcher(anyString());
	}

	@Test
	@SuppressWarnings("resource") // the mocked response's writer is the test's own, which it closes
	void aRefusedAjaxRequestIsRedirectedToTheErrorPageWithAReferenceWithoutARefusedPage() throws Exception {
		bindThreadPersistence();
		HttpServletRequest request = requestForPath("/home.jsp");
		when(request.getHeader("X-Requested-With")).thenReturn("XMLHttpRequest");
		StringWriter body = new StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		try (PrintWriter writer = new PrintWriter(body)) {
			doReturn(writer).when(response).getWriter();

			doFilterThatThrows(null, request, response, mock(AccessException.class));
		}

		String page = Util.getSkyveContextUrl() + "/error?" + WebErrorUtil.ERROR_REFERENCE_PARAMETER + '=';
		assertTrue(body.toString().contains("<redirect url=\"" + page), body.toString());
	}

	@Test
	void aRefusedRequestGoesToTheErrorPageWithAReferenceWithoutARefusedPage() throws Exception {
		assertSentToTheErrorPage(null, false, mock(AccessException.class));
	}

	@Test
	void aRefusedRequestThatHasRespondedGoesToTheErrorPageAsItDid() throws Exception {
		assertSentToTheErrorPage("/refused", true, mock(AccessException.class));
	}

	@Test
	void anyOtherFailureGoesToTheErrorPageAsItDid() throws Exception {
		assertSentToTheErrorPage("/refused", false, mock(SecurityException.class));
		assertSentToTheErrorPage("/refused", false, new IllegalStateException("secret"));
	}

	private static void assertSentToTheErrorPage(String refused, boolean committed, Exception failure) throws Exception {
		bindThreadPersistence();
		HttpServletRequest request = requestForPath("/home.jsp");
		HttpServletResponse response = mock(HttpServletResponse.class);
		when(Boolean.valueOf(response.isCommitted())).thenReturn(Boolean.valueOf(committed));

		doFilterThatThrows(refused, request, response, failure);

		verify(response).sendRedirect(startsWith(Util.getSkyveContextUrl() + "/error?" + WebErrorUtil.ERROR_REFERENCE_PARAMETER + '='));
		verify(request, never()).getRequestDispatcher(anyString());
	}

	/**
	 * Filters a request that fails as a JSP that forwards to a Faces page fails, with the exception wrapped.
	 */
	private static void doFilterThatThrows(String refused, HttpServletRequest request, HttpServletResponse response, Exception failure)
	throws Exception {
		FilterConfig config = filterConfig("/login", "/error", "/expired", null, ".xhtml");
		when(config.getInitParameter("refused")).thenReturn(refused);
		SkyveFacesFilter filter = new SkyveFacesFilter();
		filter.init(config);
		FilterChain chain = mock(FilterChain.class);
		doThrow(new ServletException(new FacesException(failure))).when(chain).doFilter(any(), any());

		filter.doFilter(request, response, chain);
	}

	private static HttpServletRequest requestForPath(String servletPath) {
		HttpServletRequest request = mock(HttpServletRequest.class);
		when(request.getServletPath()).thenReturn(servletPath);
		return request;
	}

	private static FilterConfig filterConfig(String forward,
												String error,
												String expired,
												String unsecured,
												String facesSuffix) {
		ServletContext servletContext = mock(ServletContext.class);
		when(servletContext.getInitParameter("jakarta.faces.DEFAULT_SUFFIX")).thenReturn(facesSuffix);

		FilterConfig config = mock(FilterConfig.class);
		when(config.getInitParameter("forward")).thenReturn(forward);
		when(config.getInitParameter("error")).thenReturn(error);
		when(config.getInitParameter("expired")).thenReturn(expired);
		when(config.getInitParameter("unsecured")).thenReturn(unsecured);
		when(config.getServletContext()).thenReturn(servletContext);
		return config;
	}

	private static AbstractPersistence bindThreadPersistence() {
		AbstractPersistence persistence = mock(AbstractPersistence.class, CALLS_REAL_METHODS);
		persistence.setForThread();
		return persistence;
	}

	@SuppressWarnings("unchecked")
	private static void clearThreadPersistence() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
		threadLocal.remove();
	}
}
