package org.skyve.impl.cockpit;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.apache.commons.lang3.StringUtils;
import org.skyve.cockpit.InboxProvider;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Holds the inbox providers registered for each customer, in registration order, and a per-user cache of the inbox
 * count, for this node. {@link DefaultCockpit} holds one for its life, so a new {@code DefaultCockpit} starts empty.
 *
 * <p>Providers are kept by customer name, never with the {@code Customer}, and found by the signed-in user's customer
 * name, so a provider is never offered to another customer's users.
 *
 * <p>Thread-safe. The providers are an immutable snapshot in an {@link AtomicReference}: reads take no lock, and
 * the rare writers ({@link #add(String, InboxProvider)} and {@link #remove(String, String)}, at startup and shutdown)
 * build a new snapshot while holding {@code lock}. The count cache is a {@link ConcurrentHashMap} of immutable
 * {@link Cached} records, with no lock. A count computed with the providers of before a change can be stored after
 * the change cleared the cache; it is used for at most {@value #COUNT_LIFETIME_SECONDS} seconds.
 */
final class InboxRegistry {
	/** How long a cached count is used. */
	private static final int COUNT_LIFETIME_SECONDS = 60;

	/** The most users whose count is cached; the cache is cleared before a store would pass it. */
	private static final int MAX_CACHED_USERS = 10_000;

	/** Guards the replacing of {@link #providers}. */
	private final Object lock = new Object();

	/**
	 * Each customer's providers in registration order, by customer name: an immutable map of immutable lists,
	 * replaced whole while holding {@link #lock}. A customer with no provider has no entry.
	 */
	private final AtomicReference<Map<String, List<InboxProvider>>> providers = new AtomicReference<>(Map.of());

	/** Each user's cached inbox count, by user id. */
	private final ConcurrentHashMap<String, Cached> counts = new ConcurrentHashMap<>();

	/**
	 * Holds a user's inbox count as it was computed: immutable, and replaced whole.
	 *
	 * @param total	The sum of the providers' counts.
	 * @param madeNanos	When it was computed, by {@link System#nanoTime()}.
	 */
	record Cached(long total, long madeNanos) {
		/**
		 * Tells whether this count may still be used, which it may for {@value InboxRegistry#COUNT_LIFETIME_SECONDS}
		 * seconds after it was made.
		 *
		 * @param nowNanos	Now, by {@link System#nanoTime()}.
		 * @return	{@code true} until it expires.
		 */
		boolean isFresh(long nowNanos) {
			return (nowNanos - madeNanos) < TimeUnit.SECONDS.toNanos(COUNT_LIFETIME_SECONDS);
		}
	}

	/**
	 * Registers a provider for a customer, replacing in place one registered under the same name, or adding it after
	 * the others. Then forgets every cached count, so that a replaced provider's count is not served.
	 *
	 * <p>Complexity: O(c + p) in the number of customers with providers and of this customer's providers; each of
	 * the customer's providers is asked its name.
	 *
	 * @param customerName	The customer's name.
	 * @param provider	The provider.
	 * @throws IllegalArgumentException	when the provider's name is blank; nothing changes.
	 */
	void add(@Nonnull String customerName, @Nonnull InboxProvider provider) {
		String name = provider.name();
		if (StringUtils.isBlank(name)) {
			throw new IllegalArgumentException("An inbox provider's name must not be blank: " + provider.getClass().getName());
		}
		synchronized (lock) {
			List<InboxProvider> registered = providers(customerName);
			List<InboxProvider> changed = new ArrayList<>(registered.size() + 1);
			boolean replaced = false;
			for (InboxProvider existing : registered) {
				if ((! replaced) && name.equals(existing.name())) {
					changed.add(provider);
					replaced = true;
				}
				else {
					changed.add(existing);
				}
			}
			if (! replaced) {
				changed.add(provider);
			}
			publish(customerName, changed);
		}
	}

	/**
	 * Removes a customer's provider by name; an unknown name changes nothing. When one was removed, forgets every
	 * cached count, so that its count is not served.
	 *
	 * <p>Complexity: O(c + p), as for {@link #add(String, InboxProvider)}.
	 *
	 * @param customerName	The customer's name.
	 * @param name	The provider's name.
	 * @throws IllegalArgumentException	when the name is blank.
	 */
	void remove(@Nonnull String customerName, @Nonnull String name) {
		if (StringUtils.isBlank(name)) {
			throw new IllegalArgumentException("An inbox provider's name must not be blank");
		}
		synchronized (lock) {
			List<InboxProvider> registered = providers.get().get(customerName);
			if (registered != null) {
				List<InboxProvider> changed = new ArrayList<>(registered.size());
				for (InboxProvider existing : registered) {
					if (! name.equals(existing.name())) {
						changed.add(existing);
					}
				}
				if (changed.size() < registered.size()) {
					publish(customerName, changed);
				}
			}
		}
	}

	/**
	 * Returns a customer's providers.
	 *
	 * <p>Complexity: O(1); takes no lock.
	 *
	 * @param customerName	The customer's name: the signed-in user's {@code getCustomer().getName()}.
	 * @return	The providers in registration order, as of the last change; immutable, and empty when the customer has
	 * 			none.
	 */
	@Nonnull List<InboxProvider> providers(@Nonnull String customerName) {
		return providers.get().getOrDefault(customerName, List.of());
	}

	/**
	 * Finds one of a customer's providers by name.
	 *
	 * <p>Complexity: O(p) in the number of the customer's providers, each asked its name; takes no lock.
	 *
	 * @param customerName	The customer's name: the signed-in user's {@code getCustomer().getName()}.
	 * @param name	The provider's name.
	 * @return	The provider, or {@code null} when the customer has none of that name.
	 */
	@Nullable InboxProvider provider(@Nonnull String customerName, @Nonnull String name) {
		for (InboxProvider provider : providers(customerName)) {
			if (name.equals(provider.name())) {
				return provider;
			}
		}
		return null;
	}

	/**
	 * Returns the user's cached count, fresh or not: the caller checks {@link Cached#isFresh(long)}.
	 *
	 * @param userId	The user's id.
	 * @return	The cached count, or {@code null} when there is none.
	 */
	@Nullable Cached cachedCount(@Nonnull String userId) {
		return counts.get(userId);
	}

	/**
	 * Caches a user's count, replacing any the cache held. When the cache already holds
	 * {@value #MAX_CACHED_USERS} other users' counts, it is cleared first.
	 *
	 * @param userId	The user's id.
	 * @param count	The count, made with {@link System#nanoTime()}.
	 */
	void cacheCount(@Nonnull String userId, @Nonnull Cached count) {
		if ((counts.size() >= MAX_CACHED_USERS) && (! counts.containsKey(userId))) {
			counts.clear();
		}
		counts.put(userId, count);
	}

	/**
	 * Forgets a user's cached count, if the cache holds one.
	 *
	 * @param userId	The user's id.
	 */
	void forgetCount(@Nonnull String userId) {
		counts.remove(userId);
	}

	/**
	 * Replaces a customer's providers in the snapshot and forgets every cached count. Called while holding
	 * {@link #lock}.
	 *
	 * <p>The snapshot is copied so that readers, which take no lock, never see a list or map being changed.
	 *
	 * @param customerName	The customer's name.
	 * @param changed	The customer's providers now, in order; when empty, the customer's entry is removed.
	 */
	private void publish(@Nonnull String customerName, @Nonnull List<InboxProvider> changed) {
		Map<String, List<InboxProvider>> snapshot = new HashMap<>(providers.get());
		if (changed.isEmpty()) {
			snapshot.remove(customerName);
		}
		else {
			snapshot.put(customerName, List.copyOf(changed));
		}
		providers.set(Map.copyOf(snapshot));
		counts.clear();
	}
}
