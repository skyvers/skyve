package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;

import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.sail.execution.Executor;

/**
 * Tests the example call, which gives back its text or fails as it is asked to.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // test-only assertions
class EchoCallTest {
	private static final Executor EXECUTOR = mock(Executor.class);

	@Test
	void itGivesBackItsTextOrNothing() {
		assertAll(() -> assertEquals("hello", new EchoCall().call(Map.of("text", "hello"), EXECUTOR)),
					() -> assertNull(new EchoCall().call(Map.of(), EXECUTOR)));
	}

	@Test
	void itFailsAsItIsAskedTo() {
		AssertionError asserted = assertThrows(AssertionError.class, () -> new EchoCall().call(Map.of("text", "x", "fail", "assert"), EXECUTOR));
		IllegalStateException errored = assertThrows(IllegalStateException.class, () -> new EchoCall().call(Map.of("text", "x", "fail", "error"), EXECUTOR));
		IllegalArgumentException unknown = assertThrows(IllegalArgumentException.class, () -> new EchoCall().call(Map.of("fail", "sulk"), EXECUTOR));
		assertAll(() -> assertEquals("EchoCall was asked to fail an assertion on x", asserted.getMessage()),
					() -> assertEquals("EchoCall was asked to throw on x", errored.getMessage()),
					() -> assertEquals("EchoCall's fail parameter is assert or error, not sulk", unknown.getMessage()));
	}
}
