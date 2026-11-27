package org.skyve.impl.cockpit;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;

import org.skyve.cockpit.InboxProvider;
import org.skyve.impl.cockpit.InboxRegistry.Registered;

/**
 * Reads, for the tests of this package, the inbox registry a {@link DefaultCockpit} holds in its private field,
 * rather than through a test seam in the cockpit.
 */
final class InboxRegistryReader {
	private InboxRegistryReader() {
		// static methods only
	}

	/**
	 * Returns the inbox registry of a {@link DefaultCockpit}.
	 */
	@SuppressWarnings("java:S3011") // the registry is a private field, read here rather than through a test seam
	static InboxRegistry inboxRegistry(InternalCockpit cockpit) throws ReflectiveOperationException {
		Field field = DefaultCockpit.class.getDeclaredField("inboxRegistry");
		field.setAccessible(true);
		return (InboxRegistry) field.get(cockpit);
	}

	/**
	 * Returns a customer's registered providers, without their names, in order.
	 */
	static List<InboxProvider> providers(InboxRegistry registry, String customerName) {
		List<Registered> registered = registry.providers(customerName);
		List<InboxProvider> result = new ArrayList<>(registered.size());
		for (Registered entry : registered) {
			result.add(entry.provider());
		}
		return result;
	}
}
