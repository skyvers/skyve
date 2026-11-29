package org.skyve.impl.web.service;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.security.Principal;
import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.content.MimeType;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebContext;

import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import jakarta.servlet.http.HttpServletRequest;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;
import modules.test.AbstractSkyveTest;

@SuppressWarnings({ "static-method", "resource" })
class ChartServletH2Test extends AbstractSkyveTest {
	@AfterEach
	void restorePersistenceUser() {
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void processListModelReturnsEmptyResponseForModelDatasource() throws Exception {
		String config = invokeProcessListModel(chartRequest("test_AllAttributesPersistent__SomeModel", null, null));

		assertEquals("{}", config);
	}

	@Test
	void processListModelBuildsEmptyResponseBeforeReadingChartParametersForModelDatasource() throws Exception {
		String config = invokeProcessListModel(
				chartRequest("test_AllAttributesPersistent__AnotherModel", "not-json", "not-a-chart"));

		assertEquals("{}", config);
	}

	@Test
	void doGetReturnsEmptyJsonForAuthenticatedModelDatasource() throws Exception {
		ChartServlet servlet = new ChartServlet();
		java.io.StringWriter body = new java.io.StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		when(response.getWriter()).thenReturn(new PrintWriter(body, true));

		servlet.doGet(authenticatedChartRequest(u, "test_AllAttributesPersistent__SomeModel"), response);

		assertEquals("{}", body.toString());
		verify(response).setContentType(MimeType.json.toString());
		verify(response).setCharacterEncoding(java.nio.charset.StandardCharsets.UTF_8.name());
		verify(response).addHeader("Cache-control", "private,no-cache,no-store");
		verify(response).addDateHeader("Expires", 0);
	}

	@Test
	void doPostDelegatesToAuthenticatedModelDatasourceResponse() throws Exception {
		ChartServlet servlet = new ChartServlet();
		java.io.StringWriter body = new java.io.StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		when(response.getWriter()).thenReturn(new PrintWriter(body, true));

		servlet.doPost(authenticatedChartRequest(u, "test_AllAttributesPersistent__SomeModel"), response);

		assertEquals("{}", body.toString());
	}

	@Test
	void doGetReturnsEmptyJsonWhenDatasourceIsMissingAndConversationHasNoBean() throws Exception {
		ChartServlet servlet = new ChartServlet();
		java.io.StringWriter body = new java.io.StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		when(response.getWriter()).thenReturn(new PrintWriter(body, true));

		servlet.doGet(authenticatedChartRequest(u, null), response);

		assertEquals("{}", body.toString());
	}

	@Test
	void doGetReturnsEmptyJsonWhenDatasourceCannotBeParsed() throws Exception {
		ChartServlet servlet = new ChartServlet();
		java.io.StringWriter body = new java.io.StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		when(response.getWriter()).thenReturn(new PrintWriter(body, true));

		servlet.doGet(authenticatedChartRequest(u, "malformed"), response);

		assertEquals("{}", body.toString());
	}

	/**
	 * A chart filtered by a criterion the server can't apply is refused, with a message for the client to show.
	 */
	@Test
	void doGetReturnsTheMessageOfAnUnsupportedCriterion() throws Exception {
		@SuppressWarnings("unchecked")
		Map<String, Object> json = (Map<String, Object>) JSON.unmarshall(contactsChart("iEqualsField", "email1"));

		assertEquals(Map.of("message", "The filter on Name isn&#39;t supported. Remove it and try again."), json);
	}

	/**
	 * A chart filtered by a supported criterion charts only the rows it lists.
	 */
	@Test
	void doGetChartsTheRowsOfASupportedCriterion() throws Exception {
		Contact listed = contact();
		Contact filteredOut = contact();

		String config = contactsChart("iEquals", listed.getName());

		assertTrue(config.contains(listed.getName()), config);
		assertFalse(config.contains(filteredOut.getName()), config);
	}

	private Contact contact() {
		Contact result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		result.setName("chart" + System.nanoTime());
		return p.save(result);
	}

	/** A bar chart of the contacts with the name criterion, as the desktop's chart dialog asks for one. */
	private String contactsChart(String operator, String value) throws Exception {
		// as login does: the menus grant list access, in the desktop UX/UI
		ProvidedRepositoryFactory.getNullSafe().resetMenus(u);
		StringWriter body = new StringWriter();
		HttpServletResponse response = mock(HttpServletResponse.class);
		when(response.getWriter()).thenReturn(new PrintWriter(body, true));
		HttpServletRequest request = authenticatedChartRequest(u, "admin_qContacts");
		when(request.getAttribute(UserAgent.class.getName() + ".selection")).thenReturn(
				new RequestUxUiSelection(UserAgentType.desktop,
											false,
											UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Cerulean", "omega")));
		when(request.getParameter("criteria")).thenReturn(
				"{\"operator\":\"and\",\"criteria\":[{\"fieldName\":\"name\",\"operator\":\"" + operator + "\",\"value\":\"" + value + "\"}]}");
		when(request.getParameter("b")).thenReturn(
				"{\"label\":\"Contacts\",\"categoryBinding\":\"name\",\"valueBinding\":\"name\",\"valueFunction\":\"Count\"}");

		new ChartServlet().doGet(request, response);
		return body.toString();
	}

	private static HttpServletRequest chartRequest(String dataSourceName, String criteriaJson, String builderJson) {
		HttpServletRequest request = mock(HttpServletRequest.class);
		when(request.getParameter("ds")).thenReturn(dataSourceName);
		when(request.getParameter("criteria")).thenReturn(criteriaJson);
		when(request.getParameter("b")).thenReturn(builderJson);
		when(request.getParameter("t")).thenReturn("bar");
		return request;
	}

	private static HttpServletRequest authenticatedChartRequest(User user, String dataSourceName) {
		HttpSession session = mock(HttpSession.class);
		when(session.getId()).thenReturn("chart-session-" + System.nanoTime());
		when(session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME)).thenReturn(user);
		StateUtil.addSession(user.getId(), session);

		HttpServletRequest request = chartRequest(dataSourceName, null, null);
		when(request.getSession()).thenReturn(session);
		when(request.getSession(false)).thenReturn(session);
		when(request.getUserPrincipal()).thenReturn((Principal) null);
		when(request.getLocale()).thenReturn(java.util.Locale.ENGLISH);
		when(request.getHeader("User-Agent")).thenReturn("Mozilla/5.0");
		return request;
	}

	private static String invokeProcessListModel(HttpServletRequest request) throws Exception {
		Method processListModel = ChartServlet.class.getDeclaredMethod("processListModel", HttpServletRequest.class);
		processListModel.setAccessible(true);
		try {
			return (String) processListModel.invoke(null, request);
		} catch (InvocationTargetException e) {
			Throwable cause = e.getCause();
			if (cause instanceof Exception exception) {
				throw exception;
			}
			throw e;
		}
	}

}
