package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

import java.lang.reflect.Field;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.agent.AgentService;

/**
 * Tests the agent service singleton that startup sets: it fails loudly until set, then answers what was set, through
 * {@link EXT#getAgentService()} too.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentServiceStaticSingletonTest {
	private Object previous;

	@BeforeEach
	void rememberTheService() throws Exception {
		previous = instance().get(null);
	}

	@AfterEach
	void restoreTheService() throws Exception {
		instance().set(null, previous);
	}

	@Test
	void getFailsBeforeStartupHasSetAService() throws Exception {
		instance().set(null, null);

		IllegalStateException e = assertThrows(IllegalStateException.class, AgentServiceStaticSingleton::get);
		String message = e.getMessage();
		assertAll(() -> assertTrue(message.contains("not been initialised"), message),
					() -> assertThrows(IllegalStateException.class, EXT::getAgentService));
	}

	@Test
	void getAnswersTheServiceSet() {
		AgentService service = mock(AgentService.class);

		AgentServiceStaticSingleton.set(service);

		assertAll(() -> assertSame(service, AgentServiceStaticSingleton.get()),
					() -> assertSame(service, EXT.getAgentService()));
	}

	private static Field instance() throws Exception {
		Field result = AgentServiceStaticSingleton.class.getDeclaredField("instance");
		result.setAccessible(true);
		return result;
	}
}
