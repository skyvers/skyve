package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;

import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.DomainException;

/**
 * Tests what {@link Selenide} does for every renderer without a browser: its default message description, its trace
 * and its pause.
 */
@SuppressWarnings({"static-method", "java:S5960", "rawtypes"}) // test-only assertions
class SelenideBaseTest {
	/** Returns the base class's own behaviour: no constructor runs, and every method that a renderer overrides is not called. */
	private static Selenide base() {
		return mock(Selenide.class, CALLS_REAL_METHODS);
	}

	@Test
	void aRendererThatDescribesNoMessagesSaysSo() {
		assertEquals("(no message details available)", base().describeMessages());
	}

	@Test
	void aTraceIsPrintedOnTheConsole() {
		PrintStream original = System.out;
		ByteArrayOutputStream captured = new ByteArrayOutputStream();
		try (PrintStream capture = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
			System.setOut(capture);
			base().trace("a comment on the console");
		}
		finally {
			System.setOut(original);
		}
		assertTrue(captured.toString(StandardCharsets.UTF_8).contains("a comment on the console"));
	}

	@Test
	void aPauseOfNoTimeReturnsAndAnInterruptedOneFails() {
		Selenide base = base();
		base.pause(0L);
		Thread.currentThread().interrupt();
		try {
			DomainException e = assertThrows(DomainException.class, () -> base.pause(60_000L));
			assertAll(() -> assertEquals("Couldn't pause", e.getMessage()),
						() -> assertTrue(e.getCause() instanceof InterruptedException));
		}
		finally {
			Thread.interrupted(); // the sleep cleared it; this makes sure of it for the tests that follow
		}
	}

	/** The timeout that the class fixes as it loads is the settings', or the default when a setting is invalid. */
	@Test
	void theTimeoutFixedAtLoadIsTheSettingsOrTheDefaultWhenTheSettingIsInvalid() throws Exception {
		assertAll(() -> assertEquals("timeout=45", probe("-Dsail.timeoutSeconds=45")),
					() -> assertEquals("timeout=" + SailSettings.DEFAULT_TIMEOUT_SECONDS, probe("-Dsail.timeoutSeconds=soon")));
	}

	/** Runs the probe in a JVM of its own with the property given, and returns what it printed. */
	private static String probe(String property) throws Exception {
		String javaBin = java.nio.file.Path.of(System.getProperty("java.home"), "bin", "java").toString();
		java.nio.file.Path home = java.nio.file.Files.createTempDirectory("sail-probe-home");
		ProcessBuilder builder = new ProcessBuilder(javaBin, "-Duser.home=" + home, property,
														"-cp", System.getProperty("java.class.path"), SelenideTimeoutProbe.class.getName());
		builder.environment().keySet().removeIf(name -> name.startsWith("SAIL_"));
		builder.redirectErrorStream(true);
		Process process = builder.start();
		String output;
		try (java.io.BufferedReader reader = new java.io.BufferedReader(new java.io.InputStreamReader(process.getInputStream(), StandardCharsets.UTF_8))) {
			output = String.join("\n", reader.lines().toList());
		}
		assertTrue(process.waitFor(60, java.util.concurrent.TimeUnit.SECONDS), "the probe JVM did not finish: " + output);
		return output.lines().filter(line -> line.startsWith("timeout=")).findFirst().orElse(output);
	}
}
