package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

import java.security.Principal;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpSession;

@SuppressWarnings({ "static-method", "java:S5960" }) // Assertions are intentionally test-only.
class HarnessViewTest {
	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	@AfterEach
	void clearFacesContext() {
		FacesContextBridge.setCurrent(null);
	}

	@Test
	@SuppressWarnings("boxing")
	void setUxUiChangesOnlyNextRequestSessionPreference() {
		User user = mock(User.class);
		when(user.canSwitchMode()).thenReturn(true);
		Map<String, Object> sessionMap = new HashMap<>();
		sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		UxUi currentSelection = UxUi.newPrimeFaces("external", "editorial", "skyve", "blue");
		Map<String, Object> requestMap = new HashMap<>();
		requestMap.put(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME, currentSelection);
		installContext(sessionMap, requestMap);

		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};
		view.setUxUi("desktop");

		assertEquals("desktop", sessionMap.get(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME));
		assertSame(currentSelection, requestMap.get(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME));
		assertEquals(1, requestMap.size());
	}

	@Test
	void setUserRetrievesTheCustomerQualifiedPrincipalAndLeavesTheSessionAloneWhenThereIsNoSuchUser() {
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = mock(ProvidedRepository.class);
		FacesContext facesContext = mock(FacesContext.class);
		ExternalContext externalContext = mock(ExternalContext.class);
		HttpServletRequest request = mock(HttpServletRequest.class);
		HttpSession session = mock(HttpSession.class);
		when(facesContext.getExternalContext()).thenReturn(externalContext);
		when(externalContext.getRequest()).thenReturn(request);
		when(request.getSession(true)).thenReturn(session);
		FacesContextBridge.setCurrent(facesContext);
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};

		ProvidedRepositoryFactory.set(repository);
		try {
			view.setUser("demo", "admin");
		}
		finally {
			ProvidedRepositoryFactory.set(originalRepository);
		}

		verify(repository).retrieveUser("demo/admin");
		verifyNoInteractions(session);
	}

	@Test
	@SuppressWarnings("boxing")
	void canUseCockpitNeedsASignedInUserWithACockpitRoleWhoIsNotThePublicUser() {
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.retrievePublicUserName("demo")).thenReturn("public");
		Map<String, Object> sessionMap = new HashMap<>();
		ExternalContext externalContext = installContext(sessionMap, new HashMap<>());
		Principal principal = mock(Principal.class);
		when(externalContext.getUserPrincipal()).thenReturn(principal);
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};
		ProvidedRepositoryFactory.set(repository);
		try {
			assertFalse(view.isCanUseCockpit(), "no session user");

			User user = mock(User.class);
			when(user.getCustomerName()).thenReturn("demo");
			when(user.getName()).thenReturn("alice");
			sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
			assertFalse(view.isCanUseCockpit(), "signed-in user without a cockpit role");

			when(user.canUseCockpit()).thenReturn(true);
			assertTrue(view.isCanUseCockpit(), "signed-in user with a cockpit role");
			assertTrue(view.isCanUseCockpit(), "asked again");

			// no principal (a public page), as when PublicFacesView has installed the public user
			when(externalContext.getUserPrincipal()).thenReturn(null);
			assertFalse(view.isCanUseCockpit(), "no principal (a public page), though the user holds a cockpit role");

			// signed in with the public user's own credentials
			when(externalContext.getUserPrincipal()).thenReturn(principal);
			User publicUser = mock(User.class);
			when(publicUser.getCustomerName()).thenReturn("demo");
			when(publicUser.getName()).thenReturn("public");
			when(publicUser.canUseCockpit()).thenReturn(true);
			sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, publicUser);
			assertFalse(view.isCanUseCockpit(), "the public user, signed in, though it holds a cockpit role");
			assertFalse(view.isCanUseCockpit(), "the public user, asked again");
		}
		finally {
			ProvidedRepositoryFactory.set(originalRepository);
		}
		// once per user for the view's life
		verify(repository, times(2)).retrievePublicUserName("demo");
	}

	/**
	 * A public-user check that fails hides the cockpit rather than fail the page, and is not remembered, so the next
	 * evaluation asks again (plan decision 65).
	 */
	@Test
	@SuppressWarnings("boxing")
	void aPublicUserCheckThatFailsHidesTheCockpitAndIsAskedAgain() {
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.retrievePublicUserName("demo")).thenThrow(new DomainException("The public user query failed")).thenReturn("public");
		Map<String, Object> sessionMap = new HashMap<>();
		ExternalContext externalContext = installContext(sessionMap, new HashMap<>());
		Principal principal = mock(Principal.class);
		when(externalContext.getUserPrincipal()).thenReturn(principal);
		User user = mock(User.class);
		when(user.getCustomerName()).thenReturn("demo");
		when(user.getName()).thenReturn("alice");
		when(user.canUseCockpit()).thenReturn(true);
		sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};
		ProvidedRepositoryFactory.set(repository);
		try {
			assertFalse(view.isCanUseCockpit(), "no cockpit while the check fails");
			assertTrue(view.isCanUseCockpit(), "asked again once the check works");
		}
		finally {
			ProvidedRepositoryFactory.set(originalRepository);
		}
		verify(repository, times(2)).retrievePublicUserName("demo");
	}

	@Test
	void cockpitMountIsNullWithNoSessionUser() {
		installContext(new HashMap<>(), new HashMap<>());
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};

		assertNull(view.getCockpitMount());
	}

	/**
	 * The mount options carry every cockpit string and the session user, as a script literal that a value cannot break
	 * out of. This module's test bundle has no cockpit keys, so each string is its key; {@code CockpitStringsTest}
	 * (skyve-war) checks the texts and the keys against the panel's list.
	 */
	@Test
	void cockpitMountGivesTheStringsAndTheUserEscapedForAScript() {
		User user = mock(User.class);
		when(user.getId()).thenReturn("user'1");
		when(user.getContactName()).thenReturn("O'Brien </script><script>alert(1)</script>");
		Map<String, Object> sessionMap = new HashMap<>();
		sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		installContext(sessionMap, new HashMap<>());
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};

		String mount = Objects.requireNonNull(view.getCockpitMount());

		assertTrue(mount.startsWith("{strings:{'cockpit.title':'cockpit.title','cockpit.close':'cockpit.close',"), mount);
		assertTrue(mount.contains(",'cockpit.remindAgain.past':'cockpit.remindAgain.past','cockpit.messages.threads':"), mount);
		assertTrue(mount.contains(",'cockpit.tab.unread':'cockpit.tab.unread','cockpit.tab.attention':'cockpit.tab.attention',"), mount);
		assertTrue(mount.contains(",'cockpit.messages.someone':'cockpit.messages.someone','cockpit.inbox.none':"), mount);
		assertTrue(mount.contains(",'cockpit.record':'cockpit.record','cockpit.link.elsewhere':'cockpit.link.elsewhere','cockpit.link.nowhere':"), mount);
		assertTrue(mount.contains(",'cockpit.inbox.truncated':'cockpit.inbox.truncated'},user:{"), mount);
		assertTrue(mount.endsWith("user:{id:'" + OWASP.escapeJsString("user'1") + "',name:'"
									+ OWASP.escapeJsString("O'Brien </script><script>alert(1)</script>") + "'}}"), mount);
		assertFalse(mount.contains("</script>"), mount);
		assertFalse(mount.contains("O'Brien"), mount);
	}

	/**
	 * A name with HTML's special characters is escaped for a script string only, not for HTML: the pages write the
	 * literal with h:outputScript, unescaped, so the panel gets the name as it is. {@code CockpitTemplateStructureTest}
	 * checks that the pages use h:outputScript.
	 */
	@Test
	void cockpitMountEscapesANameForAScriptNotForHtml() {
		User user = mock(User.class);
		when(user.getId()).thenReturn("user1");
		when(user.getContactName()).thenReturn("A<B & C>");
		Map<String, Object> sessionMap = new HashMap<>();
		sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		installContext(sessionMap, new HashMap<>());
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};

		String mount = Objects.requireNonNull(view.getCockpitMount());

		assertTrue(mount.endsWith("name:'" + OWASP.escapeJsString("A<B & C>") + "'}}"), mount);
		assertFalse(mount.contains("&lt;") || mount.contains("&amp;"), mount);
	}

	@Test
	void cockpitMountGivesANullNameForAUserWithNoContactName() {
		User user = mock(User.class);
		when(user.getId()).thenReturn("user1");
		Map<String, Object> sessionMap = new HashMap<>();
		sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		installContext(sessionMap, new HashMap<>());
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};

		assertTrue(Objects.requireNonNull(view.getCockpitMount()).endsWith("user:{id:'user1',name:null}}"));
	}

	private static ExternalContext installContext(Map<String, Object> sessionMap, Map<String, Object> requestMap) {
		FacesContext facesContext = mock(FacesContext.class);
		ExternalContext externalContext = mock(ExternalContext.class);
		when(facesContext.getExternalContext()).thenReturn(externalContext);
		when(externalContext.getSessionMap()).thenReturn(sessionMap);
		when(externalContext.getRequestMap()).thenReturn(requestMap);
		FacesContextBridge.setCurrent(facesContext);
		return externalContext;
	}
}
