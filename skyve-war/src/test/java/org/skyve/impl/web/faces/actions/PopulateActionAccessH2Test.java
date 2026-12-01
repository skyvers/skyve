package org.skyve.impl.web.faces.actions;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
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
import org.skyve.impl.web.faces.views.FacesView;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.router.UxUi;
import org.skyve.web.UserAgentType;
import org.springframework.mock.web.MockHttpServletRequest;

import jakarta.annotation.Nullable;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;
import modules.admin.domain.AdminRole;
import modules.test.AbstractSkyveTest;

/**
 * A PrimeFaces list is refused before it renders, by access, for a query, a document's default query and a
 * model: the admin module's Tags list is for the desktop UX/UI only, and its Data Groups list for every UX/UI but phone.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class PopulateActionAccessH2Test extends AbstractSkyveTest {
	private static final String EXTERNAL = "external";
	private static final String PHONE = "phone";

	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	private final MockHttpServletRequest request = new MockHttpServletRequest("GET", "/external/list.xhtml");
	private boolean accessControl;

	@BeforeEach
	void startFacesRequestWithAccessControl() {
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = true;
		request.setUserPrincipal(() -> CUSTOMER + "/fred");
		ExternalContext external = mock(ExternalContext.class);
		when(external.getRequest()).thenReturn(request);
		FacesContext fc = mock(FacesContext.class);
		when(fc.getExternalContext()).thenReturn(external);
		FacesContextBridge.setCurrent(fc);
	}

	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = accessControl;
		FacesContextBridge.setCurrent(null);
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void aQueryListIsPopulatedWhereTheUserHasTheAccess() throws Exception {
		FacesView view = view(null, "qTags");

		populate(view, UxUi.DESKTOP_NAME, user(AdminRole.BASIC_USER));

		assertEquals("Tag", view.getBizDocumentParameter());
		assertNotNull(view.getTitle());
	}

	@Test
	void aQueryListIsRefusedWhereTheUserDoesNotHaveTheAccess() {
		assertRefused(view(null, "qTags"), EXTERNAL, user(AdminRole.BASIC_USER));
	}

	@Test
	void aDocumentListIsPopulatedWhereTheUserHasTheAccess() throws Exception {
		FacesView view = view(null, "DataGroup");

		populate(view, EXTERNAL, user(AdminRole.SECURITY_ADMINISTRATOR));

		assertEquals("DataGroup", view.getBizDocumentParameter());
	}

	@Test
	void aDocumentListIsRefusedWhereTheUserDoesNotHaveTheAccess() {
		assertRefused(view(null, "DataGroup"), PHONE, user(AdminRole.SECURITY_ADMINISTRATOR));
	}

	@Test
	void aModelListIsPopulatedWhenTheUserHasTheAccess() throws Exception {
		FacesView view = view("MessageChannelList", "MessageChannelListModel");

		populate(view, EXTERNAL, user(AdminRole.SECURITY_ADMINISTRATOR));

		assertEquals("MessageChannelListModel", view.getModelName());
		assertNull(view.getQueryNameParameter());
	}

	/**
	 * The kitchen sink's menu item of a list model, whose document has a default query.
	 */
	@Test
	void aModelListIsPopulatedWhenTheMenuItemsDocumentHasADefaultQuery() throws Exception {
		assertNotNull(c.getModule("kitchensink").getDocumentRefs().get("ConvertersFixture").getDefaultQueryName());
		FacesView view = view("ConvertersFixture", "ConvertersNumbersModel");
		view.setBizModuleParameter("kitchensink");
		UserImpl user = user(AdminRole.BASIC_USER);
		user.addRole((RoleImpl) Objects.requireNonNull(c.getModule("kitchensink").getRole("dev")));
		ProvidedRepositoryFactory.getNullSafe().resetMenus(user);

		populate(view, EXTERNAL, user);

		assertEquals("ConvertersNumbersModel", view.getModelName());
	}

	@Test
	void aModelListIsRefusedWhenTheUserDoesNotHaveTheAccess() {
		assertRefused(view("MessageChannelList", "MessageChannelListModel"), EXTERNAL, user(AdminRole.BASIC_USER));
	}

	/**
	 * Not refused here, or a user who cannot read their home list would be locked out of the menu: each fetch of the
	 * rows refuses (see SmartClientListServletH2Test).
	 */
	@Test
	void aListWhoseDocumentTheUserCannotReadStillRenders() throws Exception {
		UserImpl user = spy(user(AdminRole.SECURITY_ADMINISTRATOR));
		doReturn(Boolean.FALSE).when(user).canReadDocument(any(Document.class));

		FacesView list = view(null, "DataGroup");
		populate(list, EXTERNAL, user);
		assertEquals("DataGroup", list.getBizDocumentParameter());

		FacesView modelList = view("MessageChannelList", "MessageChannelListModel");
		populate(modelList, EXTERNAL, user);
		assertEquals("MessageChannelListModel", modelList.getModelName());
	}

	@Test
	void aPublicUsersListIsPopulatedWhereThePublicUserHasTheAccess() throws Exception {
		request.setUserPrincipal(null);
		FacesView view = view(null, "DataGroup");

		populate(view, EXTERNAL, user(AdminRole.SECURITY_ADMINISTRATOR));

		assertEquals("DataGroup", view.getBizDocumentParameter());
	}

	@Test
	void everyListIsPopulatedWhenAccessControlIsOff() throws Exception {
		UtilImpl.ACCESS_CONTROL = false;
		FacesView view = view(null, "qTags");

		populate(view, EXTERNAL, user(AdminRole.BASIC_USER));

		assertEquals("Tag", view.getBizDocumentParameter());
	}

	/**
	 * The list is refused, and nothing of it is put in the view.
	 */
	private void assertRefused(FacesView view, String uxui, UserImpl user) {
		assertInstanceOf(AccessException.class, assertThrows(Exception.class, () -> populate(view, uxui, user)));
		assertNull(view.getTitle());
		assertNull(view.getModelName());
	}

	private void populate(FacesView view, String uxui, UserImpl user) throws Exception {
		AbstractPersistence.get().setUser(user);
		request.setAttribute(UserAgent.class.getName() + ".selection",
								new RequestUxUiSelection(UserAgentType.desktop, false, UxUi.newPrimeFaces(uxui, "editorial", "skyve")));
		new PopulateAction(view).callback();
	}

	private static FacesView view(@Nullable String documentName, String queryOrModelName) {
		FacesView result = new FacesView();
		result.setBizModuleParameter("admin");
		result.setBizDocumentParameter(documentName);
		result.setQueryNameParameter(queryOrModelName);
		return result;
	}

	private UserImpl user(AdminRole role) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("fred");
		result.setId("fred");
		result.addRole((RoleImpl) Objects.requireNonNull(c.getModule("admin").getRole(role.roleName())));
		ProvidedRepositoryFactory.getNullSafe().resetMenus(result);
		return result;
	}
}
