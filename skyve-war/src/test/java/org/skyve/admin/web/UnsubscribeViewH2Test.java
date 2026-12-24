package org.skyve.admin.web;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.admin.Communication;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.mock.MockFacesContext;
import org.skyve.impl.util.UtilImpl;
import org.skyve.util.CommunicationUtil;
import org.skyve.web.WebContext;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import modules.admin.Subscription.SubscriptionService;
import util.AbstractH2TestTruncate;

/**
 * Tests that the unsubscribe page works whatever menus and home page the public user has.
 * The page's work is committed, so the database is truncated after each test.
 */
class UnsubscribeViewH2Test extends AbstractH2TestTruncate {
	private static final String RECEIVER = "receiver@example.com";

	private final SubscriptionService service = new SubscriptionService();

	@Test
	void preRenderUnsubscribesWhenThePublicUserHasNoMenu() throws Exception {
		UserImpl publicUser = userWith("Anonymous");
		assertEquals(Set.of(), publicUser.getAccessibleModuleNames());

		assertUnsubscribes(publicUser);
	}

	@Test
	void preRenderUnsubscribesWhenThePublicUserHasAHomePage() throws Exception {
		UserImpl publicUser = userWith("BasicUser");
		assertEquals(Set.of("admin"), publicUser.getAccessibleModuleNames());

		assertUnsubscribes(publicUser);
	}

	private void assertUnsubscribes(UserImpl publicUser) throws Exception {
		AbstractPersistence persistence = AbstractPersistence.get();
		Communication communication = CommunicationUtil.initialiseSystemCommunication("Unsubscribe test", "{email}", null, "Subject", "Body");
		// create the subscription user up front, as doing so commits
		assertTrue(service.anonymouslyCheckSubscriptionPublicUser(persistence, CUSTOMER));
		persistence.commit(false);
		persistence.begin();
		assertFalse(unsubscribed(communication));

		persistence.setUser(publicUser);
		UnsubscribeView view = new UnsubscribeView();
		UtilImpl.inject(view);
		view.setBizCustomerParameter(CUSTOMER);
		view.setBizIdParameter(communication.getBizId());

		MockHttpServletRequest request = new MockHttpServletRequest();
		request.addParameter("r", RECEIVER);
		try (MockFacesContext context = MockFacesContext.get(request, new MockHttpServletResponse())) {
			context.getExternalContext().getSessionMap().put(WebContext.USER_SESSION_ATTRIBUTE_NAME, publicUser);
			view.preRender();
			assertFalse(context.getMessages().hasNext(), "The page shows an error");
		}

		assertTrue(view.isSuccess());
		// the end of the request commits, which loses the unsubscribe if anything set the transaction rollback-only
		persistence.commit(false);
		persistence.begin();
		assertTrue(unsubscribed(communication));
	}

	private boolean unsubscribed(Communication communication) {
		return service.anonymouslySubscriptionExists(CORE.getPersistence(), CUSTOMER, communication.getBizId(), RECEIVER);
	}

	private static UserImpl userWith(String roleName) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("public-" + roleName);
		result.setId("public-" + roleName);
		result.addRole((RoleImpl) Objects.requireNonNull(CORE.getCustomer().getModule("admin").getRole(roleName)));
		ProvidedRepositoryFactory.getNullSafe().resetMenus(result);
		return result;
	}
}
