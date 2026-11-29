package org.skyve.impl.web.service.smartclient;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.security.Principal;
import java.util.Collections;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.util.DataBuilder;
import org.skyve.util.OWASP;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebContext;

import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;
import modules.test.AbstractSkyveTest;

@SuppressWarnings("resource")
class SmartClientTagServletH2Test extends AbstractSkyveTest {
	@AfterEach
	void restorePersistenceUser() {
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void doGetListsTagMenuActions() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.param("a", "L")
				.param("ID", "tagButton")).doGet();

		assertBaseTagMenu(response.body());
		verify(response.response).setHeader(eq("X-CSRF-TOKEN"), anyString());
	}

	@Test
	void doPostDelegatesToListTagMenuActions() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.param("a", "L")
				.param("ID", "tagButton")).doPost();

		assertBaseTagMenu(response.body());
		verify(response.response).setHeader(eq("X-CSRF-TOKEN"), anyString());
	}

	@Test
	void aTagWithoutTheSessionsCsrfTokenTellsThePageToReload() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.param("a", "T")
				.param("t", "missing-tag")
				.param("d", "malformed")).doPost();

		assertEquals(SmartClientListServlet.LOGIN_REQUIRED_MARKER, response.body());
	}

	@Test
	void aNewTagSentAsAGetIsRefusedEvenWithTheSessionsCsrfToken() throws Exception {
		String name = "get-tag-" + System.nanoTime();
		CapturedResponse refused = service(newRequest(u)
				.withCsrfToken()
				.param("a", "N")
				.param("n", name)).doGet();

		assertEquals(SmartClientListServlet.LOGIN_REQUIRED_MARKER, refused.body());
		AbstractPersistence.get().setUser(u);
		assertNull(EXT.getTagManager().getTagId(name));
	}

	@Test
	@SuppressWarnings("java:S5976") // each tag action's missing-parameter error reads better as its own named test
	void listWithoutAMenuButtonIdIsAnError() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.param("a", "L")).doGet();

		assertUnexpectedWarning(response.body());
	}

	@Test
	void untagWithoutCriteriaIsAnError() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.withCsrfToken()
				.param("a", "U")
				.param("t", "tag-1")
				.param("d", "admin_qContacts")).doPost();

		assertUnexpectedWarning(response.body());
	}

	/**
	 * A tag or untag of all in a list filtered by a criterion the server can't apply is refused, rather than taking in
	 * rows filtered out; with the criterion supported it goes ahead.
	 */
	@Test
	void tagAndUntagAllRefuseUnsupportedCriteria() throws Exception {
		Contact listed = AbstractPersistence.get().save(contact());
		Contact filteredOut = AbstractPersistence.get().save(contact());
		String tagId = EXT.getTagManager().create("unsupported-" + System.nanoTime(), true);

		// supported, and commits the contacts and the tag
		tagAll("T", tagId, "iEquals", listed.getName());
		assertTrue(tagged(tagId, listed));
		assertFalse(tagged(tagId, filteredOut));

		assertUnsupportedRefused(tagAll("T", tagId, "iEqualsField", "email1"));
		assertFalse(tagged(tagId, filteredOut));

		assertUnsupportedRefused(tagAll("U", tagId, "iEqualsField", "email1"));
		assertTrue(tagged(tagId, listed));
	}

	private static Contact contact() {
		Contact result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		result.setName("tag-unsupported-" + System.nanoTime());
		return result;
	}

	private String tagAll(String action, String tagId, String operator, String value) throws Exception {
		// as login does: the menus grant list access, in the desktop UX/UI
		ProvidedRepositoryFactory.getNullSafe().resetMenus(u);
		HttpServletRequest request = newRequest(u)
				.withCsrfToken()
				.param("a", action)
				.param("t", tagId)
				.param("d", "admin_qContacts")
				.param("c", "{\"operator\":\"and\",\"criteria\":[{\"fieldName\":\"name\",\"operator\":\"" + operator +
								"\",\"value\":\"" + value + "\"}]}")
				.build();
		when(request.getAttribute(UserAgent.class.getName() + ".selection")).thenReturn(
				new RequestUxUiSelection(UserAgentType.desktop,
											false,
											UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Cerulean", "omega")));
		String body = new ServletHarness(request, new CapturedResponse()).doPost().body();
		// the servlet ended its transaction
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(u);
		persistence.begin();
		return body;
	}

	private static boolean tagged(String tagId, Contact contact) throws Exception {
		try (AutoClosingIterable<Bean> beans = EXT.getTagManager().iterate(tagId)) {
			for (Bean bean : beans) {
				if (contact.getBizId().equals(bean.getBizId())) {
					return true;
				}
			}
		}
		return false;
	}

	private static void assertUnsupportedRefused(String body) {
		assertEquals("isc.warn('The tag operation was unsuccessful<br\\/><ul><li>" +
						"The filter on Name isn\\x26#39;t supported. Remove it and try again.<\\/li><\\/ul>');",
						body);
	}

	@Test
	void clearWithoutATagIsAnError() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.withCsrfToken()
				.param("a", "C")).doPost();

		assertUnexpectedWarning(response.body());
	}

	/**
	 * A tag name is text. SmartClient shows a menu title as HTML, so the menu title is the name HTML-escaped in
	 * the client with asHTML(), as setTag() does for the button title; both get the name escaped only for its
	 * JavaScript string. Before, a stored name with markup in it was rendered as HTML in the menu.
	 */
	@Test
	void tagNamesAreHtmlEscapedInMenuTitlesAndPassedToSetTagAsText() throws Exception {
		String markupId = EXT.getTagManager().create("<b>bold</b>", true);
		String apostropheId = EXT.getTagManager().create("Mike's tag", true);
		String entityId = EXT.getTagManager().create("Say \"R&amp;D\"", true);

		String body = service(newRequest(u)
				.param("a", "L")
				.param("ID", "tagButton")).doGet().body();

		// in these JavaScript strings \/ is / and \x26 is &; the name is not HTML-escaped (or decoded) on the server
		assertTrue(body.contains("{title:'<b>bold<\\/b>'.asHTML(),"), body);
		assertTrue(body.contains("tagButton.setTag('" + OWASP.escapeJsString(markupId) + "','<b>bold<\\/b>')"), body);
		assertTrue(body.contains("{title:'Mike\\'s tag'.asHTML(),"), body);
		assertTrue(body.contains("tagButton.setTag('" + OWASP.escapeJsString(apostropheId) + "','Mike\\'s tag')"), body);
		assertTrue(body.contains("{title:'Say \\\"R\\x26amp;D\\\"'.asHTML(),"), body);
		assertTrue(body.contains("tagButton.setTag('" + OWASP.escapeJsString(entityId) + "','Say \\\"R\\x26amp;D\\\"')"), body);
	}

	/**
	 * A new tag's name is stored as the text the user typed, not as the sanitiser's HTML.
	 */
	@Test
	void aNewTagIsNamedWithThePlainText() throws Exception {
		String name = "Tom & Jerry's \"R&D\" " + System.nanoTime();
		service(newRequest(u)
				.withCsrfToken()
				.param("a", "N")
				.param("n", name)).doPost();

		AbstractPersistence.get().setUser(u);
		assertNotNull(EXT.getTagManager().getTagId(name));
	}

	@Test
	void aNewTagWithoutTheSessionsCsrfTokenIsRefusedAndNotCreated() throws Exception {
		String name = "refused-tag-" + System.nanoTime();
		CapturedResponse refused = service(newRequest(u)
				.param(AbstractWebContext.CSRF_TOKEN_NAME, StateUtil.createToken())
				.param("a", "N")
				.param("n", name)).doPost();

		assertEquals(SmartClientListServlet.LOGIN_REQUIRED_MARKER, refused.body());
		AbstractPersistence.get().setUser(u);
		assertNull(EXT.getTagManager().getTagId(name));
	}

	@Test
	void newTagWithoutANameIsAnErrorAndCreatesNoTag() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.withCsrfToken()
				.param("a", "N")).doPost();

		assertUnexpectedWarning(response.body());
		assertFalse(response.body().contains("{bizId:'"), response.body());
	}

	@Test
	void deleteWithoutATagIsAnError() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.withCsrfToken()
				.param("a", "D")).doPost();

		assertUnexpectedWarning(response.body());
	}

	/**
	 * Asserts the request failed unexpectedly, so the warning shows the generic message with a support reference.
	 */
	private static void assertUnexpectedWarning(String body) {
		assertTrue(body.startsWith("isc.warn('The tag operation was unsuccessful."), body);
		assertTrue(body.contains(" Reference: "), body);
	}

	private static void assertBaseTagMenu(String body) {
		assertTrue(body.contains("New Tag"), body);
		assertTrue(body.contains("{title:isc.i18nMessages.bizListGrid_ToolbarMenuNoTag,"), body);
		assertTrue(body.contains("tagButton.newTag()"), body);
		assertTrue(body.contains("tagButton.setTag(null)"), body);
		assertFalse(body.contains("No Tag"), body); // the i18n message, not English
	}

	private static ServletHarness service(RequestBuilder request) throws IOException {
		CapturedResponse response = new CapturedResponse();
		return new ServletHarness(request.build(), response);
	}

	private static RequestBuilder newRequest(User user) {
		return new RequestBuilder(user);
	}

	private static final class ServletHarness {
		private final TestableSmartClientTagServlet servlet = new TestableSmartClientTagServlet();
		private final HttpServletRequest request;
		private final CapturedResponse response;

		private ServletHarness(HttpServletRequest request, CapturedResponse response) {
			this.request = request;
			this.response = response;
		}

		private CapturedResponse doGet() throws ServletException, IOException {
			when(request.getMethod()).thenReturn("GET");
			servlet.doGet(request, response.response);
			return response;
		}

		private CapturedResponse doPost() throws ServletException, IOException {
			when(request.getMethod()).thenReturn("POST");
			servlet.doPost(request, response.response);
			return response;
		}
	}

	private static final class TestableSmartClientTagServlet extends SmartClientTagServlet {
		private static final long serialVersionUID = 1L;

		@Override
		public void doGet(HttpServletRequest request, HttpServletResponse response) throws ServletException, IOException {
			super.doGet(request, response);
		}

		@Override
		public void doPost(HttpServletRequest request, HttpServletResponse response) throws ServletException, IOException {
			super.doPost(request, response);
		}
	}

	private static final class RequestBuilder {
		private final Map<String, String[]> parameters = new LinkedHashMap<>();
		// the session keeps its attributes, as a container's does, so its CSRF token stays the same
		private final Map<String, Object> attributes = new HashMap<>();
		private final HttpSession session = mock(HttpSession.class);

		private RequestBuilder(User user) {
			when(session.getId()).thenReturn("smart-client-tag-session-" + System.nanoTime());
			attributes.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
			when(session.getAttribute(anyString())).thenAnswer(i -> attributes.get(i.getArgument(0)));
			doAnswer(i -> attributes.put(i.getArgument(0), i.getArgument(1))).when(session).setAttribute(anyString(), any());
			StateUtil.addSession(user.getId(), session);
		}

		private RequestBuilder param(String name, String value) {
			parameters.put(name, new String[] { value });
			return this;
		}

		/**
		 * Sends the session's CSRF token, as the client does with a mutating request.
		 */
		private RequestBuilder withCsrfToken() {
			return param(AbstractWebContext.CSRF_TOKEN_NAME, StateUtil.getSessionToken(session));
		}

		private HttpServletRequest build() {
			HttpServletRequest request = mock(HttpServletRequest.class);
			when(request.getParameterNames()).thenReturn(parameterNames());
			when(request.getParameterMap()).thenReturn(Collections.unmodifiableMap(parameters));
			when(request.getSession()).thenReturn(session);
			when(request.getSession(false)).thenReturn(session);
			when(request.getUserPrincipal()).thenReturn((Principal) null);
			when(request.getLocale()).thenReturn(java.util.Locale.ENGLISH);
			when(request.getHeader("User-Agent")).thenReturn("Mozilla/5.0");
			for (Map.Entry<String, String[]> entry : parameters.entrySet()) {
				when(request.getParameter(entry.getKey())).thenReturn(entry.getValue()[0]);
				when(request.getParameterValues(entry.getKey())).thenReturn(entry.getValue());
			}
			return request;
		}

		private Enumeration<String> parameterNames() {
			return Collections.enumeration(List.copyOf(parameters.keySet()));
		}
	}

	private static final class CapturedResponse {
		private final StringWriter sink = new StringWriter();
		private final HttpServletResponse response = mock(HttpServletResponse.class);

		private CapturedResponse() throws IOException {
			when(response.getWriter()).thenReturn(new PrintWriter(sink, true));
		}

		private String body() {
			return sink.toString();
		}
	}
}
