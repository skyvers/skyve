package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.AccessException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebAction;
import org.springframework.mock.web.MockHttpServletRequest;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;
import modules.admin.domain.AdminRole;
import modules.test.AbstractSkyveTest;

/**
 * SmartClient's page is refused before it renders when the record or list its URL opens would be: the admin module's
 * Reports list is for PrimeFaces only, and an ordinary user has neither the Data Maintenance view nor the sign in history.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class DesktopViewAccessH2Test extends AbstractSkyveTest {
	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	private boolean accessControl;
	private UserImpl user;

	@BeforeEach
	void signInWithAccessControl() {
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = true;
		user = new UserImpl();
		user.setCustomerName(CUSTOMER);
		user.setName("fred");
		user.setId("fred");
		user.addRole((RoleImpl) Objects.requireNonNull(c.getModule("admin").getRole(AdminRole.BASIC_USER.roleName())));
		ProvidedRepositoryFactory.getNullSafe().resetMenus(user);
	}

	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = accessControl;
		FacesContextBridge.setCurrent(null);
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void aListOpens() {
		assertTrue(uiScript(WebAction.l, null, "qTags").endsWith("isc.ListView.setGridDataSource('admin_qTags');"));
	}

	@Test
	void aListOfADocumentOpensWithTheAccessOfItsDefaultQueryWhichItsRowsNeed() {
		assertTrue(uiScript(WebAction.l, null, "Tag").endsWith("isc.ListView.setGridDataSource('admin_qTags');"));
	}

	@Test
	void aListThatTheMenuShowsInAnotherUxUiOnlyIsRefused() {
		assertRefused(WebAction.l, null, "qEnabledReports");
	}

	@Test
	void aListThatNoUxUiShowsIsRefused() {
		assertRefused(WebAction.l, null, "qLoginHistory");
	}

	@Test
	void aModelListIsRefused() {
		assertRefused(WebAction.l, "MessageChannelList", "MessageChannelListModel");
	}

	@Test
	void aRecordOpens() {
		assertTrue(uiScript(WebAction.e, "Snapshots", null).startsWith("isc.BizUtil.getEditView('admin','Snapshots',"));
	}

	@Test
	void aRecordIsRefused() {
		assertRefused(WebAction.e, "DataMaintenance", null);
	}

	private void assertRefused(WebAction action, @Nullable String documentName, @Nullable String queryName) {
		DesktopView view = view(action, documentName, queryName);

		assertThrows(AccessException.class, () -> preRender(view));
		assertNull(view.getUiScript());
	}

	private String uiScript(WebAction action, @Nullable String documentName, @Nullable String queryName) {
		DesktopView view = view(action, documentName, queryName);
		preRender(view);
		return Objects.requireNonNull(view.getUiScript());
	}

	private DesktopView view(WebAction action, @Nullable String documentName, @Nullable String queryName) {
		DesktopView result = new SignedInDesktopView(user);
		result.setWebActionParameter(action);
		result.setBizModuleParameter("admin");
		result.setBizDocumentParameter(documentName);
		result.setQueryNameParameter(queryName);
		return result;
	}

	private void preRender(DesktopView view) {
		AbstractPersistence.get().setUser(user);
		MockHttpServletRequest request = new MockHttpServletRequest("GET", "/desktop/home.xhtml");
		request.setAttribute(UserAgent.class.getName() + ".selection",
								new RequestUxUiSelection(UserAgentType.desktop, false, UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Tahoe", "casablanca")));
		ExternalContext external = mock(ExternalContext.class);
		when(external.getRequest()).thenReturn(request);
		FacesContext fc = mock(FacesContext.class);
		when(fc.getExternalContext()).thenReturn(external);
		FacesContextBridge.setCurrent(fc);
		view.preRender();
	}

	/**
	 * A desktop view of a user, without the request's locale, the user's contact or the customer's images.
	 */
	private static final class SignedInDesktopView extends DesktopView {
		private static final long serialVersionUID = 1L;

		private final transient UserImpl sessionUser;

		private SignedInDesktopView(UserImpl sessionUser) {
			this.sessionUser = sessionUser;
		}

		@Override
		public void initialise() {
			// not needed
		}

		@Override
		public @Nullable User getUser() {
			return sessionUser;
		}

		@Override
		boolean webResourceExists(@Nonnull String resourcePath) {
			return false;
		}
	}
}
