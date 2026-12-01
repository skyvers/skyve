package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.router.UxUi;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebAction;
import org.skyve.web.WebContext;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpSession;

import jakarta.annotation.Nonnull;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;
import jakarta.faces.context.PartialViewContext;
import modules.test.AbstractSkyveTest;

/**
 * Nobody is locked out of their home by access control: a user whose only menu item is for one UX/UI opens the module's
 * home (a URL with no action, module, document or query) in the other, in PrimeFaces and in SmartClient, whether the
 * home is a list, the list of a document with a default query, or a record. The refusal page's Go home leads there.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class HomeAccessH2Test extends AbstractSkyveTest {
	private static final String EXTERNAL = "external";
	private static final String LIST_HOME_MODULE = "test";
	private static final String LIST_HOME_DOCUMENT = "AllAttributesPersistent";
	private static final String EDIT_HOME_MODULE = "kitchensink";

	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	private boolean accessControl;
	private FacesContext fc;

	@BeforeEach
	void switchAccessControlOn() {
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = true;
	}

	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = accessControl;
		FacesContextBridge.setCurrent(null);
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void aListHomeOpensInPrimeFacesWhenTheOnlyMenuItemIsForSmartClient() {
		FacesView view = primeFacesHome(user(LIST_HOME_MODULE, UxUi.DESKTOP_NAME));

		assertEquals(WebAction.l, view.getWebActionParameter());
		assertEquals(LIST_HOME_DOCUMENT, view.getBizDocumentParameter());
	}

	@Test
	void aListHomeOpensInSmartClientWhenTheOnlyMenuItemIsForPrimeFaces() {
		String script = smartClientHome(user(LIST_HOME_MODULE, EXTERNAL));

		assertTrue(script.endsWith("isc.ListView.setGridDataSource('test_AllAttributesPersistent');"), script);
	}

	@Test
	void aListHomeWithADefaultQueryOpensInBoth() {
		Module.DocumentRef ref = Objects.requireNonNull(c.getModule(LIST_HOME_MODULE).getDocumentRefs().get(LIST_HOME_DOCUMENT));
		ref.setDefaultQueryName("qAssociations");
		try {
			assertEquals(LIST_HOME_DOCUMENT, primeFacesHome(user(LIST_HOME_MODULE, UxUi.DESKTOP_NAME)).getBizDocumentParameter());

			String script = smartClientHome(user(LIST_HOME_MODULE, EXTERNAL));
			assertTrue(script.endsWith("isc.ListView.setGridDataSource('test_qAssociations');"), script);
		}
		finally {
			ref.setDefaultQueryName(null);
		}
	}

	@Test
	void anEditHomeOpensInPrimeFacesWhenTheOnlyMenuItemIsForSmartClient() {
		FacesView view = primeFacesHome(user(EDIT_HOME_MODULE, UxUi.DESKTOP_NAME));

		assertEquals(WebAction.e, view.getWebActionParameter());
		assertNotNull(view.getBean());
	}

	@Test
	void anEditHomeOpensInSmartClientWhenTheOnlyMenuItemIsForPrimeFaces() {
		String script = smartClientHome(user(EDIT_HOME_MODULE, EXTERNAL));

		assertTrue(script.startsWith("isc.BizUtil.getEditView('kitchensink','KitchenSink',"), script);
	}

	/**
	 * Opens the home in PrimeFaces, without an error.
	 */
	private FacesView primeFacesHome(UserImpl user) {
		startFacesRequest(user, UxUi.newPrimeFaces(EXTERNAL, "editorial", "skyve"));
		FacesView result = new FacesView();

		result.preRender();

		verify(fc, never()).addMessage(any(), any());
		return result;
	}

	/**
	 * Opens the home in SmartClient, without an error, and returns the script that shows it.
	 */
	private String smartClientHome(UserImpl user) {
		startFacesRequest(user, UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Tahoe", "casablanca"));
		DesktopView view = new ScriptsDesktopView();

		view.preRender();

		verify(fc, never()).addMessage(any(), any());
		return Objects.requireNonNull(view.getUiScript());
	}

	private void startFacesRequest(UserImpl user, UxUi uxui) {
		AbstractPersistence.get().setUser(user);
		MockHttpServletRequest request = new MockHttpServletRequest("GET", "/home.jsp");
		request.setUserPrincipal(() -> CUSTOMER + '/' + user.getName());
		MockHttpSession httpSession = new MockHttpSession();
		httpSession.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		StateUtil.addSession(user.getId(), httpSession);
		request.setSession(httpSession);
		request.setAttribute(UserAgent.class.getName() + ".selection", new RequestUxUiSelection(UserAgentType.desktop, false, uxui));
		ExternalContext external = mock(ExternalContext.class);
		when(external.getRequest()).thenReturn(request);
		when(external.getSessionMap()).thenReturn(new HashMap<>(Map.of(WebContext.USER_SESSION_ATTRIBUTE_NAME, user)));
		PartialViewContext partial = mock(PartialViewContext.class);
		when(partial.getRenderIds()).thenReturn(new ArrayList<>());
		fc = mock(FacesContext.class);
		when(fc.getExternalContext()).thenReturn(external);
		when(fc.getPartialViewContext()).thenReturn(partial);
		FacesContextBridge.setCurrent(fc);
	}

	/**
	 * A user whose only menu item, of any module, is a list in the module for one UX/UI, and who can read and make the
	 * kitchen sink's documents.
	 */
	private UserImpl user(String moduleName, String uxui) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("fred");
		result.setId("fred");
		result.setContactName("Fred");
		result.addRole((RoleImpl) Objects.requireNonNull(c.getModule(EDIT_HOME_MODULE).getRole("dev")));
		ProvidedRepositoryFactory.getNullSafe().resetMenus(result);
		for (Module module : c.getModules()) {
			List<MenuItem> items = Objects.requireNonNull(result.getModuleMenu(module.getName())).getItems();
			items.clear();
			if (moduleName.equals(module.getName())) {
				ListItem item = new ListItem();
				item.setName("A list");
				item.setDocumentName(LIST_HOME_MODULE.equals(moduleName) ? "Hierarchical" : "ListAttributes");
				item.getUxUis().add(uxui);
				items.add(item);
			}
		}
		return result;
	}

	/**
	 * A desktop view without the web application's resources.
	 */
	private static final class ScriptsDesktopView extends DesktopView {
		private static final long serialVersionUID = 1L;

		@Override
		boolean webResourceExists(@Nonnull String resourcePath) {
			return false;
		}
	}
}
