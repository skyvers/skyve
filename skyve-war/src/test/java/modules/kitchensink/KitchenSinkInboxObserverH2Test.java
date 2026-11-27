package modules.kitchensink;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.DefaultCockpit;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;

import jakarta.servlet.http.HttpSession;
import util.AbstractH2Test;

/**
 * Tests the kitchen sink's inbox observer as Skyve calls it: through the real {@code demo} customer, whose customer XML
 * declares it, with {@code notifyStartup} and {@code notifyShutdown}. The {@code demo} customer then has the kitchen
 * sink's provider, once, and the harness customer has none.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class KitchenSinkInboxObserverH2Test extends AbstractH2Test {
	private static final String DEMO_NAME = "demo";

	private CustomerImpl demo;

	@BeforeEach
	void startWithNoProviders() {
		CockpitStaticSingleton.setDefault();
		demo = (CustomerImpl) ProvidedRepositoryFactory.getNullSafe().getCustomer(DEMO_NAME);
	}

	@AfterEach
	@SuppressWarnings("static-method") // JUnit calls it on the instance
	void forgetTheProviders() {
		CockpitStaticSingleton.setDefault();
	}

	@Test
	void startupRegistersTheProviderForDemoOnly() throws Exception {
		demo.notifyStartup();

		assertEquals(List.of(KitchenSinkInbox.INSTANCE), providers(DEMO_NAME));
		assertEquals(List.of(), providers(CUSTOMER), "the harness customer declares no observer");
	}

	@Test
	void aSecondStartupLeavesOneProvider() throws Exception {
		demo.notifyStartup();
		demo.notifyStartup();

		assertEquals(List.of(KitchenSinkInbox.INSTANCE), providers(DEMO_NAME));
	}

	@Test
	void shutdownRemovesTheProvider() throws Exception {
		demo.notifyStartup();

		demo.notifyShutdown();

		assertEquals(List.of(), providers(DEMO_NAME));
	}

	@Test
	void theOtherCallbacksNeitherRegisterNorRemove() throws Exception {
		KitchenSinkInboxObserver observer = new KitchenSinkInboxObserver();

		callTheOtherCallbacks(observer);
		assertEquals(List.of(), providers(DEMO_NAME), "nothing registered");

		demo.notifyStartup();
		callTheOtherCallbacks(observer);
		assertEquals(List.of(KitchenSinkInbox.INSTANCE), providers(DEMO_NAME), "nothing removed");
	}

	/**
	 * Calls each of the observer's callbacks but {@code startup} and {@code shutdown}, for the demo customer.
	 */
	private void callTheOtherCallbacks(KitchenSinkInboxObserver observer) {
		UserImpl user = new UserImpl();
		user.setCustomerName(DEMO_NAME);
		user.setName("alice");
		user.setId(UUID.randomUUID().toString());
		HttpSession session = mock(HttpSession.class);

		observer.dataTierReady(demo);
		observer.beforeBackup(demo);
		observer.afterBackup(demo);
		observer.beforeRestore(demo);
		observer.afterRestore(demo);
		observer.login(user, session);
		observer.logout(user, session);
	}

	/**
	 * Reads a customer's providers from the inbox registry of the installed {@link DefaultCockpit}.
	 */
	@SuppressWarnings("java:S3011") // the registry is private to the cockpit, read here rather than through a test seam
	private static List<?> providers(String customerName) throws Exception {
		Field field = DefaultCockpit.class.getDeclaredField("inboxRegistry");
		field.setAccessible(true);
		Object registry = field.get(CockpitStaticSingleton.get());
		Method providers = registry.getClass().getDeclaredMethod("providers", String.class);
		providers.setAccessible(true);
		return (List<?>) providers.invoke(registry, customerName);
	}
}
