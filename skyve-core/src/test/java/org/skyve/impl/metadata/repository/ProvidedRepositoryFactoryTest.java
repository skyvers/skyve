package org.skyve.impl.metadata.repository;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.repository.ProvidedRepository;

class ProvidedRepositoryFactoryTest {

	@Test
	@SuppressWarnings("static-method")
	void setCustomerAndUserFromPrincipalWithSlash() {
		var user = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal("acme/mike");
		assertNotNull(user);
		assertThat(user.getCustomerName(), is("acme"));
		assertThat(user.getName(), is("mike"));
	}

	@Test
	@SuppressWarnings("static-method")
	void setCustomerAndUserFromPrincipalWithoutSlash() {
		var user = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal("mike");
		assertNotNull(user);
		assertThat(user.getName(), is("mike"));
	}

	@Test
	@SuppressWarnings("static-method")
	void setCustomerAndUserFromPrincipalNullReturnsNull() {
		var user = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal(null);
		assertNull(user);
	}

	@Test
	@SuppressWarnings("static-method")
	void withoutARepositoryGetIsNullAndTheNullSafeAccessorsThrow() {
		ProvidedRepository previous = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.clear();
		try {
			assertFalse(ProvidedRepositoryFactory.isConfigured());
			assertNull(ProvidedRepositoryFactory.get());
			assertThrows(IllegalStateException.class, ProvidedRepositoryFactory::getNullSafe);
			assertThrows(IllegalStateException.class, CORE::getRepository);
		}
		finally {
			ProvidedRepositoryFactory.set(previous);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void withARepositoryEveryAccessorReturnsIt() {
		ProvidedRepository previous = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = mock(ProvidedRepository.class);
		ProvidedRepositoryFactory.set(repository);
		try {
			assertTrue(ProvidedRepositoryFactory.isConfigured());
			assertSame(repository, ProvidedRepositoryFactory.get());
			assertSame(repository, ProvidedRepositoryFactory.getNullSafe());
			assertSame(repository, CORE.getRepository());
		}
		finally {
			ProvidedRepositoryFactory.set(previous);
		}
	}

	/**
	 * The public user is the one the customer's configuration names; a user of no customer, or of a customer with no
	 * public user, is not.
	 */
	@Test
	@SuppressWarnings("static-method")
	void thePublicUserIsTheUserTheCustomerNames() {
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.retrievePublicUserName("demo")).thenReturn("public");
		when(repository.retrievePublicUserName("acme")).thenReturn(null);

		assertTrue(ProvidedRepositoryFactory.isPublicUser(user("demo", "public"), repository));
		assertFalse(ProvidedRepositoryFactory.isPublicUser(user("demo", "admin"), repository));
		assertFalse(ProvidedRepositoryFactory.isPublicUser(user("acme", "public"), repository));
		assertFalse(ProvidedRepositoryFactory.isPublicUser(user(null, "public"), repository));
	}

	/**
	 * A repository that cannot find out the public user fails the check rather than have the user taken for an
	 * ordinary one (plan decision 65).
	 */
	@Test
	@SuppressWarnings("static-method")
	void aRepositoryThatCannotFindOutFailsTheCheck() {
		ProvidedRepository repository = mock(ProvidedRepository.class);
		DomainException failure = new DomainException("The public user query failed");
		when(repository.retrievePublicUserName("demo")).thenThrow(failure);

		UserImpl user = user("demo", "public");
		assertSame(failure, assertThrows(DomainException.class, () -> ProvidedRepositoryFactory.isPublicUser(user, repository)));
	}

	/**
	 * A user of this customer and name.
	 */
	private static UserImpl user(String customerName, String name) {
		UserImpl result = new UserImpl();
		result.setCustomerName(customerName);
		result.setName(name);
		return result;
	}
}
