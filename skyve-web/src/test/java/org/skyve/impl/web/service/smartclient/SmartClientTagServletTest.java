package org.skyve.impl.web.service.smartclient;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.security.Principal;
import java.util.Locale;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.mockito.Mockito;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;

@SuppressWarnings({"static-method", "resource"})
class SmartClientTagServletTest {
	private final ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();

	@AfterEach
	void tearDown() throws Exception {
		ProvidedRepositoryFactory.set(originalRepository);
		clearThreadPersistence();
	}

	@Test
	void doGetWarnsWhenUserCannotBeResolved() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithoutUser("L");
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);

		assertDoesNotThrow(() -> servlet.doGet(request, response));
	}

	@Test
	void doPostWarnsWhenUserCannotBeResolved() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithoutUser("L");
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);

		assertDoesNotThrow(() -> servlet.doPost(request, response));
	}

	@Test
	void doGetWarnsWhenActionIsMissing() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithoutUser(null);
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);

		assertDoesNotThrow(() -> servlet.doGet(request, response));
	}

	@Test
	void doGetWarnsWhenListActionHasExistingCsrfToken() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithoutUser("L");
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);
		when(request.getParameter(org.skyve.impl.web.AbstractWebContext.CSRF_TOKEN_NAME)).thenReturn("7");

		assertDoesNotThrow(() -> servlet.doGet(request, response));
	}

	@Test
	void doGetHandlesUnknownActionWhenUserIsResolved() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithSessionUser("X");
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);
		when(request.getParameter(org.skyve.impl.web.AbstractWebContext.CSRF_TOKEN_NAME)).thenReturn("7");

		assertDoesNotThrow(() -> servlet.doGet(request, response));
	}

	@Test
	void doPostHandlesUnknownActionWhenUserIsResolved() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithSessionUser("X");
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);
		when(request.getParameter(org.skyve.impl.web.AbstractWebContext.CSRF_TOKEN_NAME)).thenReturn("7");

		assertDoesNotThrow(() -> servlet.doPost(request, response));
	}

	@Test
	void doGetHandlesListActionWhenUserIsResolved() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithSessionUser("L");
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);
		when(request.getParameter(org.skyve.impl.web.AbstractWebContext.CSRF_TOKEN_NAME)).thenReturn("7");

		assertDoesNotThrow(() -> servlet.doGet(request, response));
	}

	@Test
	void doPostHandlesListActionWhenUserIsResolved() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithSessionUser("L");
		HttpServletResponse response = mock(HttpServletResponse.class);
		PrintWriter writer = mock(PrintWriter.class, Mockito.RETURNS_SELF);
		when(response.getWriter()).thenReturn(writer);
		when(request.getParameter(org.skyve.impl.web.AbstractWebContext.CSRF_TOKEN_NAME)).thenReturn("7");

		assertDoesNotThrow(() -> servlet.doPost(request, response));
	}

	@Test
	void mutatingActionsRenderWarningWhenRuntimeStateIsUnavailable() throws Exception {
		for (String action : new String[] {"T", "U", "C", "N", "D"}) {
			SmartClientTagServlet servlet = new SmartClientTagServlet();
			HttpServletRequest request = newRequestWithSessionUser(action);
			StringWriter sink = new StringWriter();
			HttpServletResponse response = mock(HttpServletResponse.class);
			when(response.getWriter()).thenReturn(new PrintWriter(sink));
			when(request.getParameter(org.skyve.impl.web.AbstractWebContext.CSRF_TOKEN_NAME)).thenReturn("7");
			when(request.getParameter("ID")).thenReturn("menu");
			when(request.getParameter("t")).thenReturn("tag-1");
			when(request.getParameter("n")).thenReturn("Tag");
			when(request.getParameter("c")).thenReturn("{}");
			when(request.getParameter("d")).thenReturn("admin_User");

			assertDoesNotThrow(() -> servlet.doGet(request, response));

			assertTrue(sink.toString().contains("The tag operation was unsuccessful."));
		}
	}

	@Test
	void aRefusalIsWarnedAsTheSanitisedMarkupInAJavaScriptString() throws Exception {
		SmartClientTagServlet servlet = new SmartClientTagServlet();
		HttpServletRequest request = newRequestWithSessionUser("L");
		doThrow(new ValidationException(new Message(SmartClientEditServletErrorResponseTest.MESSAGE))).when(AbstractPersistence.get()).begin();
		StringWriter sink = new StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		when(response.getWriter()).thenReturn(new PrintWriter(sink));

		servlet.doPost(request, response);

		assertEquals("isc.warn('" + OWASP.escapeJsString("The tag operation was unsuccessful<br/><ul><li>" +
															SmartClientEditServletErrorResponseTest.MESSAGE_MARKUP +
															"</li></ul>") + "');",
						sink.toString());
	}

	@Test
	void appendUnexpectedWarningIncludesFailurePrefix() {
		StringWriter sink = new StringWriter();
		PrintWriter writer = new PrintWriter(sink);

		SmartClientTagServlet.appendUnexpectedWarning("REF-31", writer);
		writer.flush();

		assertTrue(sink.toString().contains("The tag operation was unsuccessful."));
	}

	@Test
	@SuppressWarnings("boxing")
	void iteratingAModelWithoutADrivingDocumentIsAnInvariantFailure() throws Exception {
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		Document document = mock(Document.class);
		ListModel<Bean> model = mock(ListModel.class); // getDrivingDocument() returns null
		when(user.canAccess(any(UserAccess.class), anyString())).thenReturn(true);
		when(customer.getModule("mod")).thenReturn(module);
		when(module.getDocument(customer, "Doc")).thenReturn(document);
		when(document.getListModel(customer, "Model", true)).thenReturn(model);
		Method iterate = SmartClientTagServlet.class.getDeclaredMethod("iterate",
																		String.class,
																		String.class,
																		String.class,
																		Bean.class,
																		User.class,
																		Customer.class,
																		UxUi.class);
		iterate.setAccessible(true);

		InvocationTargetException e = assertThrows(InvocationTargetException.class,
													() -> iterate.invoke(null,
																			"tag-1",
																			"mod_Doc__Model",
																			"{}",
																			null,
																			user,
																			customer,
																			UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Cerulean", "omega")));

		IllegalStateException cause = assertInstanceOf(IllegalStateException.class, e.getCause());
		assertEquals("List model Model in document Doc has no driving document", cause.getMessage());
	}

	private static HttpServletRequest newRequestWithoutUser(String action) {
		AbstractPersistence persistence = mock(AbstractPersistence.class, CALLS_REAL_METHODS);
		persistence.setForThread();

		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpSession session = mock(HttpSession.class);
		when(request.getParameter("a")).thenReturn(action);
		when(request.getParameter(org.skyve.impl.web.AbstractWebContext.CSRF_TOKEN_NAME)).thenReturn(null);
		when(request.getSession()).thenReturn(session);
		when(request.getSession(false)).thenReturn(session);
		when(request.getUserPrincipal()).thenReturn(null);
		when(request.getLocale()).thenReturn(Locale.ENGLISH);
		when(session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME)).thenReturn(null);
		return request;
	}

	private static HttpServletRequest newRequestWithSessionUser(String action) {
		ProvidedRepository repository = mock(ProvidedRepository.class);
		UserImpl user = new UserImpl();
		user.setId("apiUserId");
		user.setCustomerName("demo");
		user.setName("apiUser");
		when(repository.retrieveUser("apiUser")).thenReturn(user);
		ProvidedRepositoryFactory.set(repository);

		AbstractPersistence persistence = mock(AbstractPersistence.class, CALLS_REAL_METHODS);
		persistence.setUser(user);
		persistence.setForThread();

		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpSession session = mock(HttpSession.class);
		Principal principal = mock(Principal.class);
		when(principal.getName()).thenReturn("apiUser");
		when(request.getParameter("a")).thenReturn(action);
		when(request.getSession()).thenReturn(session);
		when(request.getSession(false)).thenReturn(session);
		when(request.getSession(true)).thenReturn(session);
		when(request.getUserPrincipal()).thenReturn(principal);
		when(request.getLocale()).thenReturn(Locale.ENGLISH);
		when(session.getId()).thenReturn("session-tag-38");
		when(session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME)).thenReturn(null);
		return request;
	}

	@SuppressWarnings("unchecked")
	private static void clearThreadPersistence() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
		threadLocal.remove();
	}
}
