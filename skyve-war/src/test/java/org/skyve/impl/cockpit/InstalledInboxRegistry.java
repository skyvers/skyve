package org.skyve.impl.cockpit;

import java.lang.reflect.Field;

/**
 * Reads, for the tests of this package, the inbox registry a {@link DefaultCockpit} holds in its private field,
 * rather than through a test seam in the cockpit.
 */
final class InstalledInboxRegistry {
	private InstalledInboxRegistry() {
		// static methods only
	}

	/**
	 * Returns the inbox registry of the installed {@link DefaultCockpit}.
	 */
	@SuppressWarnings("java:S3011") // the registry is a private field, read here rather than through a test seam
	static InboxRegistry inboxRegistry() throws ReflectiveOperationException {
		Field field = DefaultCockpit.class.getDeclaredField("inboxRegistry");
		field.setAccessible(true);
		return (InboxRegistry) field.get(CockpitStaticSingleton.get());
	}
}
