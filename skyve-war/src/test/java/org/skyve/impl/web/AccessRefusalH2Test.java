package org.skyve.impl.web;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.spy;

import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.router.UxUiSelector;
import org.skyve.util.Util;
import org.skyve.web.UserAgentType;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpSession;

import jakarta.annotation.Nonnull;
import jakarta.servlet.DispatcherType;
import jakarta.servlet.http.HttpServletRequest;
import modules.admin.domain.AdminRole;
import util.AbstractH2Test;

/**
 * What the refusal page offers and does, with the application's own selector, router and menus: the admin module's Tags
 * list is for the desktop UX/UI only, its Data Groups list for every UX/UI but phone.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AccessRefusalH2Test extends AbstractH2Test {
	private static final String EXTERNAL = "external";
	private static final String PHONE = "phone";
	private static final List<String> NONE = List.of();

	private final MockHttpSession session = new MockHttpSession();
	private boolean accessControl;

	@BeforeEach
	void switchAccessControlOn() {
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = true;
	}

	@AfterEach
	void restoreAccessControl() {
		UtilImpl.ACCESS_CONTROL = accessControl;
	}

	// ----- what is offered -----

	@Test
	void offersTheOneUxUiThatHasTheAccess() {
		AccessRefusal refusal = new AccessRefusal(get(EXTERNAL, "a", "l", "m", "admin", "q", "qTags"), user(AdminRole.BASIC_USER));

		assertEquals(List.of(UxUi.DESKTOP_NAME), refusal.getUxUis());
		assertEquals(Map.of("a", "l", "m", "admin", "q", "qTags"), refusal.getParameters());
	}

	@Test
	void offersEveryUxUiThatHasTheAccessInTheSelectorsOrder() {
		AccessRefusal refusal = new AccessRefusal(get(PHONE, "a", "l", "m", "admin", "q", "DataGroup"), user(AdminRole.SECURITY_ADMINISTRATOR));

		assertEquals(List.of(UxUi.DESKTOP_NAME, EXTERNAL), refusal.getUxUis(), "tablet has the access but is not switchable");
	}

	@Test
	void doesNotOfferASwitchOnAPhone() {
		MockHttpServletRequest request = get(PHONE, "a", "l", "m", "admin", "q", "DataGroup");
		request.setAttribute(UserAgent.class.getName() + ".selection",
								new RequestUxUiSelection(UserAgentType.phone, false, UxUi.newPrimeFaces(PHONE, "editorial", "skyve")));

		assertEquals(NONE, offered(request, user(AdminRole.SECURITY_ADMINISTRATOR)));
	}

	@Test
	void offersARecordsUxUi() {
		AccessRefusal refusal = new AccessRefusal(get(EXTERNAL, "a", "e", "m", "admin", "d", "Snapshots", "i", "some-id"), user(AdminRole.BASIC_USER));

		assertEquals(List.of(UxUi.DESKTOP_NAME), refusal.getUxUis());
		assertEquals(Map.of("a", "e", "m", "admin", "d", "Snapshots", "i", "some-id"), refusal.getParameters());
	}

	@Test
	void offersAModelListsUxUi() {
		AccessRefusal refusal = new AccessRefusal(get(EXTERNAL, "a", "l", "m", "admin", "d", "MessageChannelList", "q", "MessageChannelListModel"),
													user(AdminRole.SECURITY_ADMINISTRATOR));

		assertEquals(List.of(UxUi.DESKTOP_NAME), refusal.getUxUis());
		assertEquals(Map.of("a", "l", "m", "admin", "d", "MessageChannelList", "q", "MessageChannelListModel"), refusal.getParameters());
	}

	@Test
	void theActionDefaultsAsThePageDefaultsIt() {
		UserImpl user = user(AdminRole.BASIC_USER);

		AccessRefusal list = new AccessRefusal(get(EXTERNAL, "m", "admin", "q", "qTags"), user);
		assertEquals(List.of(UxUi.DESKTOP_NAME), list.getUxUis());
		assertEquals("l", list.getParameters().get("a"));

		AccessRefusal edit = new AccessRefusal(get(EXTERNAL, "m", "admin", "d", "Snapshots"), user);
		assertEquals(List.of(UxUi.DESKTOP_NAME), edit.getUxUis());
		assertEquals("e", edit.getParameters().get("a"));
	}

	@Test
	void doesNotOfferTheUxUiInUse() {
		assertEquals(NONE, offered(get(UxUi.DESKTOP_NAME, "a", "l", "m", "admin", "q", "qTags"), user(AdminRole.BASIC_USER)));
	}

	@Test
	void doesNotOfferAUxUiWithoutTheAccess() {
		assertEquals(NONE, offered(get(EXTERNAL, "a", "l", "m", "admin", "q", "qLoginHistory"), user(AdminRole.BASIC_USER)));
	}

	@Test
	void doesNotOfferASwitchToWhatTheUserHasNoPermissionOn() {
		UserImpl user = user(AdminRole.BASIC_USER);
		doReturn(Boolean.FALSE).when(user).canReadDocument(any());
		assertEquals(NONE, offered(get(EXTERNAL, "a", "l", "m", "admin", "q", "qTags"), user));

		user = user(AdminRole.BASIC_USER);
		doReturn(Boolean.FALSE).when(user).canAccessDocument(any());
		assertEquals(NONE, offered(get(EXTERNAL, "a", "e", "m", "admin", "d", "Snapshots"), user));
	}

	@Test
	void doesNotOfferASwitchToAUserWhoMayNotSwitchModes() {
		UserImpl user = user(AdminRole.BASIC_USER);
		doReturn(Boolean.FALSE).when(user).canSwitchMode();

		assertEquals(NONE, offered(get(EXTERNAL, "a", "l", "m", "admin", "q", "qTags"), user));
	}

	@Test
	void doesNotOfferASwitchWithoutAUserOrAPrincipal() {
		assertEquals(NONE, new AccessRefusal(get(EXTERNAL, "a", "l", "m", "admin", "q", "qTags"), null).getUxUis());

		MockHttpServletRequest request = get(EXTERNAL, "a", "l", "m", "admin", "q", "qTags");
		request.setUserPrincipal(null);
		assertEquals(NONE, offered(request, user(AdminRole.BASIC_USER)));
	}

	@Test
	void doesNotOfferASwitchInADevicePreviewWhichTakesNoNoticeOfIt() {
		MockHttpServletRequest request = get(EXTERNAL, "a", "l", "m", "admin", "q", "qTags");
		select(request, EXTERNAL, true);

		assertEquals(NONE, offered(request, user(AdminRole.BASIC_USER)));
	}

	@Test
	void doesNotOfferASwitchWithoutARouter() {
		UserImpl user = user(AdminRole.BASIC_USER);
		MockHttpServletRequest request = get(EXTERNAL, "a", "l", "m", "admin", "q", "qTags");
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository withoutRouter = spy(repository);
		doReturn(null).when(withoutRouter).getRouter();
		ProvidedRepositoryFactory.set(withoutRouter);
		try {
			assertEquals(NONE, offered(request, user));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	@Test
	void doesNotOfferASwitchWhenTheSelectorHasNone() {
		boolean showSetup = UtilImpl.SHOW_SETUP;
		UtilImpl.SHOW_SETUP = true;
		try {
			UserImpl user = user(AdminRole.SECURITY_ADMINISTRATOR);
			session.setAttribute(org.skyve.web.WebContext.USER_SESSION_ATTRIBUTE_NAME, user);

			assertEquals(NONE, offered(get("startup", "a", "l", "m", "admin", "q", "DataGroup"), user), "the startup page is shown");
		}
		finally {
			UtilImpl.SHOW_SETUP = showSetup;
		}
	}

	/**
	 * An application's own selector decides what is switchable, and still offers nothing on a public page.
	 */
	@Test
	void anApplicationsSelectorDecidesWhatIsSwitchable() {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		Router router = spy(Objects.requireNonNull(repository.getRouter()));
		doReturn(new UxUiSelector() {
			private static final long serialVersionUID = 1L;

			@Override
			public @Nonnull UxUi select(@Nonnull UserAgentType userAgentType, @Nonnull HttpServletRequest request) {
				throw new IllegalStateException("The selection is made already");
			}

			@Override
			public @Nonnull List<String> switchable(@Nonnull UserAgentType userAgentType, @Nonnull HttpServletRequest request) {
				return List.of("tablet", PHONE);
			}
		}).when(router).getUxuiSelector();
		ProvidedRepository routedRepository = spy(repository);
		doReturn(router).when(routedRepository).getRouter();
		MockHttpServletRequest request = get(EXTERNAL, "a", "l", "m", "admin", "q", "DataGroup");
		UserImpl user = user(AdminRole.SECURITY_ADMINISTRATOR);
		ProvidedRepositoryFactory.set(routedRepository);
		try {
			assertEquals(List.of("tablet"), offered(request, user), "phone is switchable but does not have the access");

			request.setUserPrincipal(null);
			assertEquals(NONE, offered(request, user), "a public page");
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	/**
	 * A selector that does not say what it can switch to switches to nothing.
	 */
	@Test
	void aSelectorSwitchesToNothingUntilItSaysOtherwise() {
		UxUiSelector selector = (type, request) -> UxUi.newPrimeFaces(EXTERNAL, "editorial", "skyve");

		assertEquals(NONE, selector.switchable(UserAgentType.desktop, get(EXTERNAL)));
	}

	@Test
	void offersNothingForParametersThatNameNoRecordOrList() {
		UserImpl user = user(AdminRole.BASIC_USER);
		for (String[] parameters : new String[][] {
				{},
				{"a", "l"},
				{"a", "l", "q", "qTags"},
				{"a", "l", "m", "admin"},
				{"a", "l", "m", "nope", "q", "qTags"},
				{"a", "l", "m", "admin", "q", "nope"},
				{"a", "l", "m", "admin", "d", "nope", "q", "qTags"},
				{"a", "e", "m", "admin"},
				{"a", "e", "m", "admin", "d", "nope"},
				{"a", "m", "m", "admin", "q", "qTags"}, // a map needs its geometry binding
				{"a", "nope", "m", "admin", "q", "qTags"}}) {
			AccessRefusal refusal = new AccessRefusal(get(EXTERNAL, parameters), user);
			assertEquals(NONE, refusal.getUxUis(), String.join(" ", parameters));
			assertTrue(refusal.getParameters().isEmpty(), String.join(" ", parameters));
		}
	}

	/**
	 * The model is the URL's, so it is not loaded to see whether there is one.
	 */
	@Test
	void offersNothingForAModelThatIsInNoAccess() {
		assertEquals(NONE, offered(get(EXTERNAL, "a", "l", "m", "admin", "d", "Tag", "q", "nope"), user(AdminRole.BASIC_USER)));
		assertEquals(NONE, offered(get(EXTERNAL, "a", "l", "m", "admin", "d", "MessageChannelList", "q", "MessageChannelListModel"),
									user(AdminRole.BASIC_USER)));
	}

	// ----- the switch -----

	@Test
	void aPostSwitchesTheSessionAndOpensWhatWasRefused() {
		MockHttpServletRequest request = post("a", "l", "m", "admin", "q", "qTags", "uxui", UxUi.DESKTOP_NAME);

		assertEquals(Util.getBaseUrl() + "?a=l&m=admin&q=qTags", switchUxUi(request));
		assertEquals(UxUi.DESKTOP_NAME, preference());
	}

	@Test
	void aMaskedTokenIsTheSessionsToken() {
		MockHttpServletRequest request = post("a", "l", "m", "admin", "q", "qTags", "uxui", UxUi.DESKTOP_NAME);
		request.setParameter(AccessRefusal.CSRF_TOKEN_PARAMETER, StateUtil.maskToken(StateUtil.getSessionToken(session)));

		assertEquals(Util.getBaseUrl() + "?a=l&m=admin&q=qTags", switchUxUi(request));
		assertEquals(UxUi.DESKTOP_NAME, preference());
	}

	@Test
	void theUrlIsThisApplicationsWhateverTheParametersSay() {
		MockHttpServletRequest request = post("a", "e", "m", "admin", "d", "Snapshots",
												"i", "//evil.example.com/?x=1&uxui=startup#f", "uxui", UxUi.DESKTOP_NAME,
												"target", "https://evil.example.com");

		String url = switchUxUi(request);

		assertTrue((url != null) && url.startsWith(Util.getBaseUrl() + "?a=e&m=admin&d=Snapshots&i=%2F%2Fevil.example.com%2F%3F"), url);
		assertEquals(-1, url.indexOf('#'), url);
		assertEquals(4, url.split("[?&]").length - 1, url);
	}

	@Test
	void aPostWithoutTheSessionsTokenDoesNothing() {
		MockHttpServletRequest request = post("a", "l", "m", "admin", "q", "qTags", "uxui", UxUi.DESKTOP_NAME);
		request.removeParameter(AccessRefusal.CSRF_TOKEN_PARAMETER);
		assertNothingSwitched(request, "no token");

		request.setParameter(AccessRefusal.CSRF_TOKEN_PARAMETER, "0123456789abcdef0123456789abcdef");
		assertNothingSwitched(request, "another token");

		request = post("a", "l", "m", "admin", "q", "qTags", "uxui", UxUi.DESKTOP_NAME);
		request.setSession(null);
		assertNothingSwitched(request, "no session");
	}

	@Test
	void aPostThatNamesAUxUiThatIsNotOfferedDoesNothing() {
		for (String uxui : List.of("startup", "tablet", PHONE, EXTERNAL, "nope", "")) {
			assertNothingSwitched(post("a", "l", "m", "admin", "q", "qTags", "uxui", uxui), uxui);
		}
		assertNothingSwitched(post("a", "l", "m", "admin", "q", "qTags"), "no UX/UI");
		assertNothingSwitched(post("a", "l", "m", "admin", "q", "qLoginHistory", "uxui", UxUi.DESKTOP_NAME), "no access there");
		assertNothingSwitched(post("uxui", UxUi.DESKTOP_NAME), "nothing to open");
	}

	@Test
	void aGetDoesNothing() {
		MockHttpServletRequest request = post("a", "l", "m", "admin", "q", "qTags", "uxui", UxUi.DESKTOP_NAME);
		request.setMethod("GET");

		assertNothingSwitched(request, "GET");
	}

	@Test
	void aPostForwardedToThePageDoesNothing() {
		MockHttpServletRequest request = post("a", "l", "m", "admin", "q", "qTags", "uxui", UxUi.DESKTOP_NAME);
		for (DispatcherType type : List.of(DispatcherType.FORWARD, DispatcherType.ERROR)) {
			request.setDispatcherType(type);

			assertNothingSwitched(request, type.toString());
		}
	}

	private void assertNothingSwitched(MockHttpServletRequest request, String message) {
		assertNull(switchUxUi(request), message);
		assertNull(preference(), message);
	}

	private static String switchUxUi(MockHttpServletRequest request) {
		return new AccessRefusal(request, user(AdminRole.BASIC_USER)).switchUxUi(request);
	}

	private Object preference() {
		return session.getAttribute(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME);
	}

	private static List<String> offered(MockHttpServletRequest request, UserImpl user) {
		return new AccessRefusal(request, user).getUxUis();
	}

	/**
	 * A signed-in GET in a UX/UI, with parameters given as names and values in turn.
	 */
	private MockHttpServletRequest get(String uxui, String... parameters) {
		MockHttpServletRequest result = new MockHttpServletRequest("GET", "/skyve/");
		result.setSession(session);
		result.setUserPrincipal(() -> CUSTOMER + "/fred");
		for (int i = 0; i < parameters.length; i += 2) {
			result.setParameter(parameters[i], parameters[i + 1]);
		}
		select(result, uxui, false);
		return result;
	}

	/**
	 * A signed-in post of the refusal page in the external UX/UI, with the session's CSRF token.
	 */
	private MockHttpServletRequest post(String... parameters) {
		MockHttpServletRequest result = get(EXTERNAL, parameters);
		result.setMethod("POST");
		result.setParameter(AccessRefusal.CSRF_TOKEN_PARAMETER, StateUtil.getSessionToken(session));
		return result;
	}

	private static void select(MockHttpServletRequest request, String uxui, boolean emulated) {
		request.setAttribute(UserAgent.class.getName() + ".selection",
								new RequestUxUiSelection(UserAgentType.desktop, emulated, UxUi.newPrimeFaces(uxui, "editorial", "skyve")));
	}

	/**
	 * A user with a role, its menus and the right to switch modes, which no role of the test customer has.
	 */
	private static UserImpl user(AdminRole role) {
		UserImpl user = new UserImpl();
		user.setCustomerName(CUSTOMER);
		user.setName("fred");
		user.setId("fred");
		user.addRole((RoleImpl) Objects.requireNonNull(CORE.getCustomer().getModule("admin").getRole(role.roleName())));
		UserImpl result = spy(user);
		doReturn(Boolean.TRUE).when(result).canSwitchMode();
		ProvidedRepositoryFactory.getNullSafe().resetMenus(result);
		return result;
	}
}
