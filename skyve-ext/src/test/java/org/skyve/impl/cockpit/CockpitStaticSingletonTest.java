package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.cockpit.InboxProvider;
import org.skyve.metadata.customer.Customer;

/**
 * Tests the cockpit singleton that startup initialises and tests replace.
 */
@SuppressWarnings("static-method")
class CockpitStaticSingletonTest {
	@AfterEach
	void restoreDefault() {
		CockpitStaticSingleton.setDefault();
	}

	@Test
	void getFailsBeforeStartupHasSetAnImplementation() throws Exception {
		Field instance = CockpitStaticSingleton.class.getDeclaredField("instance");
		instance.setAccessible(true);
		instance.set(null, null);

		IllegalStateException e = assertThrows(IllegalStateException.class, CockpitStaticSingleton::get);
		assertTrue(e.getMessage().contains("not been initialised"), e.getMessage());
		assertThrows(IllegalStateException.class, EXT::getCockpit);
	}

	@Test
	void setDefaultInstallsSkyvesImplementation() {
		CockpitStaticSingleton.setDefault();

		assertTrue(CockpitStaticSingleton.get() instanceof DefaultCockpit);
		assertSame(CockpitStaticSingleton.get(), EXT.getCockpit());
	}

	@Test
	void setDefaultStartsWithNoInboxProvider() throws Exception {
		Customer customer = mock(Customer.class);
		when(customer.getName()).thenReturn("demo");
		InboxProvider provider = mock(InboxProvider.class);
		when(provider.name()).thenReturn("Timesheets");
		CockpitStaticSingleton.setDefault();
		InternalCockpit before = CockpitStaticSingleton.get();
		EXT.getCockpit().addInboxProvider(customer, provider);
		assertEquals(List.of(provider), inboxRegistry(before).providers("demo"));

		CockpitStaticSingleton.setDefault();

		InternalCockpit after = CockpitStaticSingleton.get();
		assertNotSame(before, after);
		assertEquals(List.of(), inboxRegistry(after).providers("demo"));
	}

	@Test
	void setInstallsAnotherImplementation() {
		InternalCockpit replacement = mock(InternalCockpit.class);

		CockpitStaticSingleton.set(replacement);

		assertSame(replacement, EXT.getCockpit());
	}

	/**
	 * Reads the inbox registry a {@link DefaultCockpit} holds.
	 */
	@SuppressWarnings("java:S3011") // the registry is a private field, read here rather than through a test seam
	private static InboxRegistry inboxRegistry(InternalCockpit cockpit) throws Exception {
		Field field = DefaultCockpit.class.getDeclaredField("inboxRegistry");
		field.setAccessible(true);
		return (InboxRegistry) field.get(cockpit);
	}
}
