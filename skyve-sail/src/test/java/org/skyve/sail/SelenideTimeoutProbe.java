package org.skyve.sail;

/**
 * Run in a JVM of its own by {@link SelenideBaseTest}: prints the timeout that {@link Selenide} fixed when its class
 * was loaded.
 */
public final class SelenideTimeoutProbe {
	private SelenideTimeoutProbe() {
		// a main class only
	}

	/**
	 * Prints the timeout, in seconds.
	 *
	 * @param args	none
	 */
	@SuppressWarnings("deprecation") // the constant is what the probe reads
	public static void main(String[] args) {
		System.out.println("timeout=" + Selenide.TIMEOUT.toSeconds());
	}
}
