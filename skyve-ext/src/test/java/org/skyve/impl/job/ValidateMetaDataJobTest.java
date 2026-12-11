package org.skyve.impl.job;

import static org.hamcrest.CoreMatchers.instanceOf;
import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.arrayWithSize;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.quartz.JobExecutionException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.repository.ProvidedRepository;

/**
 * Verifies that the metadata validation job validates each customer in the installed repository.
 */
@SuppressWarnings("static-method")
class ValidateMetaDataJobTest {
	private ProvidedRepository originalRepository;

	@BeforeEach
	void rememberRepository() {
		originalRepository = ProvidedRepositoryFactory.get();
	}

	@AfterEach
	void restoreRepository() {
		ProvidedRepositoryFactory.set(originalRepository);
	}

	@Test
	void executeValidatesEachCustomerInTheRepository() throws Exception {
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.getAllCustomerNames()).thenReturn(List.of());
		ProvidedRepositoryFactory.set(repository);

		new ValidateMetaDataJob().execute(null);

		verify(repository).getAllCustomerNames();
	}

	/**
	 * Every customer is validated, and the job fails once naming each customer whose metadata is not valid, with the
	 * first failure as its cause and the others suppressed by it; a valid customer between them is not named.
	 */
	@Test
	void executeValidatesEveryCustomerAndNamesEachThatFails() {
		ProvidedRepository repository = mock(ProvidedRepository.class);
		when(repository.getAllCustomerNames()).thenReturn(List.of("first", "valid", "second"));
		Customer valid = mock(Customer.class);
		when(valid.getModules()).thenReturn(List.of());
		when(repository.getCustomer("valid")).thenReturn(valid);
		Router globalRouter = mock(Router.class);
		when(globalRouter.getUxuiSelectorClassName()).thenReturn("router.DefaultUxUiSelector");
		when(repository.getGlobalRouter()).thenReturn(globalRouter);
		when(repository.getModuleRouters()).thenReturn(List.of());
		Router router = mock(Router.class);
		when(repository.getRouter()).thenReturn(router);
		ProvidedRepositoryFactory.set(repository);

		JobExecutionException e = assertThrows(JobExecutionException.class, () -> new ValidateMetaDataJob().execute(null));
		Throwable cause = e.getCause();
		Throwable[] suppressed = cause.getSuppressed();

		assertAll(() -> assertThat(e.getMessage(), is("""
														Error encountered whilst validating metadata of 2 customer(s):
														first: first does not exist.
														second: second does not exist.""")),
					() -> assertThat(cause, instanceOf(MetaDataException.class)),
					() -> assertThat(cause.getMessage(), is("first does not exist.")),
					() -> assertThat(suppressed, arrayWithSize(1)),
					() -> assertThat(suppressed[0].getMessage(), is("second does not exist.")));
	}

	@Test
	void executeFailsWhenThereIsNoRepository() {
		ProvidedRepositoryFactory.clear();

		JobExecutionException e = assertThrows(JobExecutionException.class, () -> new ValidateMetaDataJob().execute(null));

		assertThat(e.getMessage(), is("Error encountered whilst validating metadata"));
		assertThat(e.getCause(), instanceOf(IllegalStateException.class));
	}
}
