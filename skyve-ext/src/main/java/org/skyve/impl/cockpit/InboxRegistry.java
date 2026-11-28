package org.skyve.impl.cockpit;

import java.util.ArrayList;
import java.util.Collections;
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
 * name, so a provider is never offered to another customer's users. Each is kept with the name it gave when it was
 * registered, so a provider's {@link InboxProvider#name()} is read once, and a name that changed later neither hides
 * the provider nor makes it be found under another name.
 *
 * <p>Thread-safe. The providers are an unmodifiable snapshot in an {@link AtomicReference}: reads take no lock, and
 * the rare writers ({@link #add(String, InboxProvider)} and {@link #remove(String, String)}, at startup and shutdown)
 * build a new snapshot while holding {@code lock}. The count cache is a {@link ConcurrentHashMap} of immutable
 * {@link Cached} records, with no lock. A count computed with the providers of before a change can be stored after
 * the change cleared the cache; it is used for at most {@value #COUNT_LIFETIME_SECONDS} seconds. Two stores that find
 * the cache full at once can both prune it, which costs time and loses nothing that is fresh.
 */
final class InboxRegistry {
	/** How long a cached count is used. */
	private static final int COUNT_LIFETIME_SECONDS = 60;

	/**
	 * The most users whose count is cached: before a store would pass it, the expired counts are dropped, and then
	 * every count if it is still full.
	 */
	private static final int MAX_CACHED_USERS = 10_000;

	/** Guards the replacing of {@link #providers}. */
	private final Object lock = new Object();

	/**
	 * Each customer's providers in registration order, by customer name: an unmodifiable map of unmodifiable lists,
	 * replaced whole while holding {@link #lock}. A customer with no provider has no entry.
	 */
	private final AtomicReference<Map<String, List<Registered>>> providers = new AtomicReference<>(Map.of());

	/** Each user's cached inbox count, by user id. */
	private final ConcurrentHashMap<String, Cached> counts = new ConcurrentHashMap<>();

	/**
	 * Holds a registered provider with the name it gave when it was registered, which the registry keys it by and
	 * the inbox shows: immutable.
	 *
	 * @param name	The provider's {@link InboxProvider#name()}, read once, when it was registered; not blank.
	 * @param provider	The provider.
	 */
	record Registered(@Nonnull String name, @Nonnull InboxProvider provider) {
		// the values only
	}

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
	 * <p>Complexity: O(c + p) in the number of customers with providers and of this customer's providers; only the
	 * new provider is asked its name.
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
		Registered added = new Registered(name, provider);
		synchronized (lock) {
			List<Registered> registered = providers(customerName);
			List<Registered> changed = new ArrayList<>(registered.size() + 1);
			boolean replaced = false;
			for (Registered existing : registered) {
				if ((! replaced) && name.equals(existing.name())) {
					changed.add(added);
					replaced = true;
				}
				else {
					changed.add(existing);
				}
			}
			if (! replaced) {
				changed.add(added);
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
			List<Registered> registered = providers.get().get(customerName);
			if (registered != null) {
				List<Registered> changed = new ArrayList<>(registered.size());
				for (Registered existing : registered) {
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
	 * @return	The providers with their names, in registration order, as of the last change; immutable, and empty when
	 * 			the customer has none.
	 */
	@Nonnull List<Registered> providers(@Nonnull String customerName) {
		return providers.get().getOrDefault(customerName, List.of());
	}

	/**
	 * Finds one of a customer's providers by name.
	 *
	 * <p>Complexity: O(p) in the number of the customer's providers; takes no lock and asks no provider its name.
	 *
	 * @param customerName	The customer's name: the signed-in user's {@code getCustomer().getName()}.
	 * @param name	The provider's name, as it was registered.
	 * @return	The provider, or {@code null} when the customer has none of that name.
	 */
	@Nullable InboxProvider provider(@Nonnull String customerName, @Nonnull String name) {
		for (Registered registered : providers(customerName)) {
			if (name.equals(registered.name())) {
				return registered.provider();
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
	 * {@value #MAX_CACHED_USERS} other users' counts, the expired ones are dropped first, and then every count if
	 * that left it full.
	 *
	 * <p>Complexity: O(1), but O(n) in the {@value #MAX_CACHED_USERS} counts held when it is full.
	 *
	 * @param userId	The user's id.
	 * @param count	The count, made with {@link System#nanoTime()}.
	 */
	void cacheCount(@Nonnull String userId, @Nonnull Cached count) {
		if ((counts.size() >= MAX_CACHED_USERS) && (! counts.containsKey(userId))) {
			long now = System.nanoTime();
			counts.values().removeIf(cached -> ! cached.isFresh(now));
			if (counts.size() >= MAX_CACHED_USERS) {
				counts.clear();
			}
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
	 * <p>Readers take no lock, so a published snapshot never changes: the map is a new one, and the list is the new one
	 * the writer built, which nothing else holds; both are published as unmodifiable views, so each write copies the
	 * map once and the list not at all.
	 *
	 * @param customerName	The customer's name.
	 * @param changed	The customer's providers now, in order, in a new list that nothing else holds or changes; when
	 * 					empty, the customer's entry is removed.
	 */
	private void publish(@Nonnull String customerName, @Nonnull List<Registered> changed) {
		Map<String, List<Registered>> snapshot = new HashMap<>(providers.get());
		if (changed.isEmpty()) {
			snapshot.remove(customerName);
		}
		else {
			snapshot.put(customerName, Collections.unmodifiableList(changed));
		}
		providers.set(Collections.unmodifiableMap(snapshot));
		counts.clear();
	}
}
