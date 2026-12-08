package org.skyve.sail;

/**
 * Run in a JVM of its own by {@link SailSettingsTest}: prints what {@link SailSettings} resolves from that JVM's real
 * sources (its {@code -D} properties, its environment variables and its home directory), one {@code name=value} to a
 * line.
 */
public final class SailSettingsEnvironmentProbe {
	private SailSettingsEnvironmentProbe() {
		// a main class only
	}

	/**
	 * Prints the resolved base URL, headless mode, browser and variables.
	 *
	 * @param args	none
	 */
	public static void main(String[] args) {
		SailSettings settings = SailSettings.resolve();
		System.out.println("baseUrl=" + settings.requireBaseUrl());
		System.out.println("headless=" + settings.headless());
		System.out.println("browser=" + settings.browser());
		System.out.println("variables=" + new java.util.TreeMap<>(settings.variables()));
	}
}
