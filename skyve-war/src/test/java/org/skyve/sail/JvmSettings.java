package org.skyve.sail;

import java.nio.file.Path;
import java.util.HashMap;
import java.util.Map;
import java.util.function.Supplier;

import jakarta.annotation.Nonnull;

/**
 * Runs something that resolves SAIL settings from this JVM's own sources (the code's default, with no environment
 * given) so that the developer's {@code -Dsail.*} properties and properties file do not reach it. Every {@code sail.*}
 * system property is taken away, {@code user.home} is a folder of the test's, and both are put back afterwards,
 * whatever the action set in between.
 * <p>
 * The {@code SAIL_*} environment variables cannot be cleared in a running JVM, so a test that asserts a value that one
 * of them can override (for example {@code SAIL_LOAD_USERS}) fails where that variable is set. The tests that need
 * the environment itself run a child JVM, as {@code SailSettingsTest} does.
 */
final class JvmSettings {
	/** Prefix of the system properties that are SAIL settings. */
	private static final String PREFIX = "sail.";

	private JvmSettings() {
		// a holder of one method
	}

	/**
	 * Runs an action with no {@code sail.*} system properties and a user home of the test's.
	 *
	 * @param <T>	the action's result
	 * @param home	the user home to give the action
	 * @param action	the action
	 * @return what the action returned
	 */
	static <T> T isolated(@Nonnull Path home, @Nonnull Supplier<T> action) {
		Map<String, String> before = sailProperties();
		String userHome = System.getProperty("user.home");
		try {
			before.keySet().forEach(System::clearProperty);
			System.setProperty("user.home", home.toString());
			return action.get();
		}
		finally {
			System.setProperty("user.home", userHome);
			sailProperties().keySet().forEach(System::clearProperty);
			before.forEach(System::setProperty);
		}
	}

	/**
	 * Returns the {@code sail.*} system properties as they are now.
	 *
	 * @return the properties
	 */
	private static @Nonnull Map<String, String> sailProperties() {
		Map<String, String> result = new HashMap<>();
		for (String name : System.getProperties().stringPropertyNames()) {
			if (name.startsWith(PREFIX)) {
				result.put(name, System.getProperty(name));
			}
		}
		return result;
	}
}
