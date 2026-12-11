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
import org.skyve.agent.TaskRunner;

/**
 * Tests the task runner singleton that startup sets: it fails loudly until set, then answers what was set, through
 * {@link EXT#getTaskRunner()} too.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class TaskRunnerStaticSingletonTest {
	private Object previous;

	/**
	 * Remembers the runner installed before the test.
	 */
	@BeforeEach
	void rememberTheRunner() throws Exception {
		previous = instance().get(null);
	}

	/**
	 * Puts back the runner installed before the test.
	 */
	@AfterEach
	void restoreTheRunner() throws Exception {
		instance().set(null, previous);
	}

	/**
	 * With no runner set, {@code get} and {@link EXT#getTaskRunner()} fail, saying so.
	 */
	@Test
	void getFailsBeforeStartupHasSetARunner() throws Exception {
		instance().set(null, null);

		IllegalStateException e = assertThrows(IllegalStateException.class, TaskRunnerStaticSingleton::get);
		String message = e.getMessage();
		assertAll(() -> assertTrue(message.contains("not been initialised"), message),
					() -> assertThrows(IllegalStateException.class, EXT::getTaskRunner));
	}

	/**
	 * {@code get} and {@link EXT#getTaskRunner()} answer the runner set.
	 */
	@Test
	void getAnswersTheRunnerSet() {
		TaskRunner runner = mock(TaskRunner.class);

		TaskRunnerStaticSingleton.set(runner);

		assertAll(() -> assertSame(runner, TaskRunnerStaticSingleton.get()),
					() -> assertSame(runner, EXT.getTaskRunner()));
	}

	/**
	 * Returns the singleton's private field.
	 */
	@SuppressWarnings("java:S3011") // the singleton has no way to clear itself; the test clears it to see the failure
	private static Field instance() throws Exception {
		Field result = TaskRunnerStaticSingleton.class.getDeclaredField("instance");
		result.setAccessible(true);
		return result;
	}
}
