package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.lang.reflect.Field;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;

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
	void setInstallsAnotherImplementation() {
		Cockpit replacement = mock(Cockpit.class);

		CockpitStaticSingleton.set(replacement);

		assertSame(replacement, EXT.getCockpit());
	}
}
