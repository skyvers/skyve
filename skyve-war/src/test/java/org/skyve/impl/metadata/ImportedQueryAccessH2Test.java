package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.skyve.impl.metadata.repository.TestRepository.refer;

import java.io.ByteArrayOutputStream;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MenuImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryReferenceImpl;
import org.skyve.impl.metadata.user.DocumentPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.report.jasperreports.JasperReportUtil;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.ReportServlet;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.service.ChartServlet;
import org.skyve.impl.web.service.MapServlet;
import org.skyve.impl.web.service.smartclient.SmartClientListServlet;
import org.skyve.impl.web.service.smartclient.SmartClientTagServlet;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.fluent.FluentDocument;
import org.skyve.metadata.model.document.fluent.FluentText;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebContext;

import jakarta.servlet.ServletOutputStream;
import jakarta.servlet.WriteListener;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;

/**
 * Tests that the list of a query that a module imports from another is read by the privilege of the query's document. The
 * importing module can have another document of its name, or none, or refer to it.
 */
class ImportedQueryAccessH2Test extends AbstractDocumentHierarchyH2Test {
	private static final String DOCUMENT = "Contact";
	private static final String QUERY = "qImportedContacts";
	private static final String DATASOURCE = "test_" + QUERY;
	private static final UxUi DESKTOP = UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Cerulean", "omega");

	private User superUser;
	private Contact contact;

	@BeforeEach
	void keepTheUser() {
		superUser = CORE.getPersistence().getUser();
		contact = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		contact.setName("imported" + UUID.randomUUID());
		contact = CORE.getPersistence().save(contact);
	}

	@AfterEach
	void restoreTheUser() {
		AbstractPersistence.get().setUser(superUser);
	}

	@Test
	void aReportsListIsReadByThePrivilegeOfTheQuerysDocument() {
		isReadByThePrivilegeOfTheQuerysDocument(() -> JasperReportUtil.getQueryListModel(test, QUERY, UxUi.DESKTOP_NAME));
	}

	@Test
	void aMapIsReadByThePrivilegeOfTheQuerysDocument() {
		isReadByThePrivilegeOfTheQuerysDocument(() -> {
			HttpServletRequest request = request();
			when(request.getParameter(AbstractWebContext.MODULE_NAME)).thenReturn("test");
			when(request.getParameter(AbstractWebContext.QUERY_NAME)).thenReturn(QUERY);
			invoke(MapServlet.class, "processQuery", request);
		});
	}

	@Test
	void aChartIsReadByThePrivilegeOfTheQuerysDocument() {
		isReadByThePrivilegeOfTheQuerysDocument(() -> {
			HttpServletRequest request = request();
			when(request.getParameter("ds")).thenReturn(DATASOURCE);
			when(request.getParameter("t")).thenReturn("bar");
			when(request.getParameter("b")).thenReturn(
					"{\"label\":\"Contacts\",\"categoryBinding\":\"name\",\"valueBinding\":\"name\",\"valueFunction\":\"Count\"}");
			invoke(ChartServlet.class, "processListModel", request);
		});
	}

	private void isReadByThePrivilegeOfTheQuerysDocument(Executable read) {
		withEachOfTheNames(names -> {
			importTheQuery(names);

			AbstractPersistence.get().setUser(userWhoReads("test"));
			assertTrue(isRefused(read));
			AbstractPersistence.get().setUser(userWhoReads("admin"));
			assertFalse(isRefused(read));
		});
	}

	/** Whether a user is refused, however what is read turns out. */
	private static boolean isRefused(Executable read) {
		try {
			read.execute();
			return false;
		}
		catch (Throwable t) {
			return t instanceof SecurityException;
		}
	}

	@Test
	void anExportIsReadByThePrivilegeOfTheQuerysDocument() {
		withEachOfTheNames(names -> {
			importTheQuery(names);

			AbstractPersistence.get().setUser(userWhoReads("test"));
			String csv = export();
			assertFalse(csv.contains("imported"), csv);
			assertTrue(csv.contains("<html>"), csv); // an error
			AbstractPersistence.get().setUser(userWhoReads("admin"));
			csv = export();
			assertTrue(csv.contains(contact.getName()), csv);
		});
	}

	@Test
	void aGridIsReadByThePrivilegeOfTheQuerysDocument() {
		withEachOfTheNames(names -> {
			importTheQuery(names);

			String rows = fetch(userWhoReads("test"));
			assertTrue(rows.contains("\"status\":-"), rows);
			rows = fetch(userWhoReads("admin"));
			assertTrue(rows.contains("\"status\":0"), rows);
		});
	}

	/** The rows tagged are those of the criteria, which are of the query's document. */
	@Test
	void theRowsTaggedAreThoseOfTheCriteriaOfTheQuerysDocument() {
		withEachOfTheNames(names -> {
			importTheQuery(names);
			User user = userWhoReads("admin");
			AbstractPersistence.get().setUser(user);
			Method iterate = SmartClientTagServlet.class.getDeclaredMethod("iterate",
																			String.class,
																			String.class,
																			String.class,
																			Bean.class,
																			User.class,
																			Customer.class,
																			UxUi.class);
			iterate.setAccessible(true);

			List<String> tagged = new ArrayList<>();
			try (AutoClosingIterable<?> rows = (AutoClosingIterable<?>) iterate.invoke(null,
																						null,
																						DATASOURCE,
																						"{\"email1\":\"" + contact.getEmail1() + "\"}",
																						null,
																						user,
																						customer,
																						DESKTOP)) {
				for (Object row : rows) {
					tagged.add(((Bean) row).getBizId());
				}
			}
			assertTrue(tagged.contains(contact.getBizId()));
		});
	}

	/** A row that is tagged is read again by the module it is tagged by. */
	@Test
	void aRowTaggedIsOfTheQuerysDocument() {
		withEachOfTheNames(names -> {
			importTheQuery(names);
			ListModel<Bean> model = EXT.newListModel(Objects.requireNonNull(test.getMetaDataQuery(QUERY)));
			String tagId = EXT.getTagManager().create(UUID.randomUUID().toString(), true);
			Class<?>[] types = {User.class, Customer.class, Module.class, ListModel.class, String.class, Map.class, PrintWriter.class};
			Map<String, Object> parameters = Map.of(Bean.DOCUMENT_ID, contact.getBizId());
			Method tag = SmartClientListServlet.class.getDeclaredMethod("tag", types);
			tag.setAccessible(true);
			Method untag = SmartClientListServlet.class.getDeclaredMethod("untag", types);
			untag.setAccessible(true);

			tag.invoke(null, superUser, customer, test, model, tagId, parameters, new PrintWriter(new StringWriter()));
			List<String> tagged = new ArrayList<>();
			try (AutoClosingIterable<Bean> rows = EXT.getTagManager().iterate(tagId)) {
				for (Bean row : rows) {
					tagged.add(row.getBizId());
				}
			}
			assertEquals(List.of(contact.getBizId()), tagged);

			// by the module's own name for the document, if it refers to it
			assertEquals(List.of((names == Names.REFERRED_TO) ? "test" : "admin"), taggedModules(tagId));

			untag.invoke(null, superUser, customer, test, model, tagId, parameters, new PrintWriter(new StringWriter()));
			assertEquals(0, taggedModules(tagId).size());
		});
	}

	private static List<String> taggedModules(String tagId) {
		return CORE.getPersistence().newSQL("select taggedModule from ADM_Tagged where tag_id = :tag")
									.putParameter("tag", tagId, false)
									.scalarResults(String.class);
	}

	/** Imports a query of admin's contacts into the test module, for which the name of the document can be another's. */
	private void importTheQuery(Names names) {
		if (names == Names.ITS_OWN) { // not persistent, as Hibernate has no filters for it
			repository.putDocument(test, new FluentDocument().name(DOCUMENT)
																.singularAlias(DOCUMENT)
																.pluralAlias(DOCUMENT)
																.addText(new FluentText().name("name").displayName("Name").length(100))
																.get());
			refer(test, DOCUMENT, null);
		}
		else if (names == Names.REFERRED_TO) {
			refer(test, DOCUMENT, "admin");
		}
		MetaDataQueryReferenceImpl query = new MetaDataQueryReferenceImpl(QUERY, "admin", "qContacts");
		query.setOwningModule(test);
		((ModuleImpl) test).putQuery(query);
	}

	/** Makes a user with the query's menu item who reads a module's document of the name. */
	private UserImpl userWhoReads(String moduleName) {
		DocumentPrivilege privilege = new DocumentPrivilege();
		privilege.setName(DOCUMENT);
		privilege.setPermission(DocumentPermission._R__C);
		RoleImpl role = new RoleImpl();
		role.setName("Imported " + moduleName);
		role.setOwningModule(customer.getModule(moduleName));
		role.getPrivileges().add(privilege);
		ListItem item = new ListItem();
		item.setName("Imported");
		item.setQueryName(QUERY);
		MenuImpl menu = new MenuImpl();
		menu.getItems().add(item);

		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("fred");
		result.setId("fred");
		result.addRole(role);
		result.putModuleMenu(test, menu);
		return result;
	}

	private static HttpServletRequest request() {
		HttpServletRequest result = mock(HttpServletRequest.class);
		HttpSession session = mock(HttpSession.class);
		when(result.getSession()).thenReturn(session);
		when(result.getSession(false)).thenReturn(session);
		when(result.getLocale()).thenReturn(Locale.ENGLISH);
		when(result.getParameterNames()).thenReturn(Collections.emptyEnumeration());
		when(result.getAttribute(UserAgent.class.getName() + ".selection")).thenReturn(
				new RequestUxUiSelection(UserAgentType.desktop, false, DESKTOP));
		return result;
	}

	private static void invoke(Class<?> servlet, String methodName, Object... arguments) throws Throwable {
		Class<?>[] types = (arguments.length == 1) ?
							new Class<?>[] {HttpServletRequest.class} :
							new Class<?>[] {HttpServletRequest.class, HttpServletResponse.class};
		Method method = servlet.getDeclaredMethod(methodName, types);
		method.setAccessible(true);
		try {
			method.invoke(null, arguments);
		}
		catch (InvocationTargetException e) {
			throw e.getCause();
		}
	}

	@SuppressWarnings("resource") // keeps what is written
	private static String export() throws Throwable {
		HttpServletRequest request = request();
		when(request.getParameter("values")).thenReturn("""
				{"ds":"%s","reportFormat":"csv","style":"tabular","width":595,"height":842,
				"isPaginated":false,"isPretty":false,"showSummary":false,"top":10,"bottom":10,"left":10,"right":10,
				"columns":[{"name":"name","line":0,"title":"Text","width":100,"align":"left"}],
				"fileNameNoSuffix":"contacts"}
				""".formatted(DATASOURCE));
		HttpServletResponse response = mock(HttpServletResponse.class);
		ByteArrayOutputStream bytes = new ByteArrayOutputStream();
		when(response.getOutputStream()).thenReturn(new ServletOutputStream() {
			@Override
			public void write(int b) {
				bytes.write(b);
			}

			@Override
			public boolean isReady() {
				return true;
			}

			@Override
			public void setWriteListener(WriteListener listener) {
				// not asynchronous
			}
		});
		invoke(ReportServlet.class, "doExport", request, response);
		return bytes.toString(StandardCharsets.UTF_8);
	}

	@SuppressWarnings("resource") // keeps what is written
	private static String fetch(User user) throws Throwable {
		HttpServletRequest request = request();
		HttpSession session = request.getSession();
		when(session.getId()).thenReturn(UUID.randomUUID().toString());
		when(session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME)).thenReturn(user);
		StateUtil.addSession(user.getId(), session);
		when(request.getParameter("_dataSource")).thenReturn(DATASOURCE);
		when(request.getParameter("_operationType")).thenReturn("fetch");
		HttpServletResponse response = mock(HttpServletResponse.class);
		StringWriter result = new StringWriter();
		when(response.getWriter()).thenReturn(new PrintWriter(result, true));
		invoke(SmartClientListServlet.class, "processRequest", request, response);
		return result.toString();
	}
}
