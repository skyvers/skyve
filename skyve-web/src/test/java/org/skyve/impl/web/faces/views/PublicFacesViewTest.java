package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.sail.mock.MockFacesContext;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

@SuppressWarnings("static-method")
class PublicFacesViewTest {
	@Test
	void customerParameterGetterAndSetterRoundTrip() {
		PublicFacesView view = new PublicFacesView();

		view.setBizCustomerParameter("acme");

		assertEquals("acme", view.getBizCustomerParameter());
	}

	@Test
	void preRenderThrowsWhenCustomerParameterMissing() {
		PublicFacesView view = new PublicFacesView();

		try (MockFacesContext ignored = MockFacesContext.get()) {
			IllegalStateException ex = assertThrows(IllegalStateException.class, view::preRender);
			assertEquals("Malformed URL - this URL must have a 'c' parameter", ex.getMessage());
		}
	}

	@Test
	void preRenderRedirectsToTheNoPublicUserPageWhenTheCustomerHasNoPublicUser() {
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		String originalCustomer = UtilImpl.CUSTOMER;
		ProvidedRepository repository = mock(ProvidedRepository.class);
		Customer customer = mock(Customer.class);
		when(repository.getCustomer("acme")).thenReturn(customer);
		when(repository.retrievePublicUserName("acme")).thenReturn(null);
		MockHttpServletResponse response = new MockHttpServletResponse();
		PublicFacesView view = new PublicFacesView();
		view.setBizCustomerParameter("acme");

		ProvidedRepositoryFactory.set(repository);
		UtilImpl.CUSTOMER = null;
		try (MockFacesContext ignored = MockFacesContext.get(new MockHttpServletRequest(), response)) {
			view.preRender();
		}
		finally {
			UtilImpl.CUSTOMER = originalCustomer;
			ProvidedRepositoryFactory.set(originalRepository);
		}

		verify(repository).retrievePublicUserName("acme");
		String redirectedUrl = response.getRedirectedUrl();
		assertTrue((redirectedUrl != null) && redirectedUrl.endsWith("/pages/noPublicUser.jsp"), redirectedUrl);
	}

	/**
	 * A public-user lookup that fails fails the page visibly rather than show it without a public user (plan decision
	 * 65).
	 */
	@Test
	void preRenderFailsWhenThePublicUserCannotBeFoundOut() {
		ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
		String originalCustomer = UtilImpl.CUSTOMER;
		ProvidedRepository repository = mock(ProvidedRepository.class);
		Customer customer = mock(Customer.class);
		when(repository.getCustomer("acme")).thenReturn(customer);
		DomainException failure = new DomainException("The public user query failed");
		when(repository.retrievePublicUserName("acme")).thenThrow(failure);
		MockHttpServletResponse response = new MockHttpServletResponse();
		PublicFacesView view = new PublicFacesView();
		view.setBizCustomerParameter("acme");

		ProvidedRepositoryFactory.set(repository);
		UtilImpl.CUSTOMER = null;
		try (MockFacesContext ignored = MockFacesContext.get(new MockHttpServletRequest(), response)) {
			assertSame(failure, assertThrows(DomainException.class, view::preRender));
		}
		finally {
			UtilImpl.CUSTOMER = originalCustomer;
			ProvidedRepositoryFactory.set(originalRepository);
		}

		assertNull(response.getRedirectedUrl(), "not sent to the no-public-user page");
		verify(repository, never()).retrieveUser(anyString());
	}
}
