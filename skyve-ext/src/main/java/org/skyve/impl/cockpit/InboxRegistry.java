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
 * entries, changed atomically per user, with no lock.
 *
 * <p>Each user's entry has a generation, which every {@link #forgetCount(String)} raises. A caller reads it before it
 * computes a count and stores the count with it ({@link #cacheCount(String, Cached, long)}), which stores nothing
 * when the count was forgotten meanwhile: a count computed from rows read before a change committed is never stored
 * after the change's forget. A forgotten entry is kept, without a count, for {@value #COUNT_LIFETIME_SECONDS}
 * seconds, so that it holds the generation for the counts being computed then. Clearing the whole cache (a provider
 * added, replaced or removed, or a full cache) drops the generations too: a count computed with the providers of
 * before a change can then be stored after the change; it is used for at most {@value #COUNT_LIFETIME_SECONDS}
 * seconds. Two callers that find the cache full at once can both prune it, which costs time and loses nothing fresh.
 */
final class InboxRegistry {
	/** How long a cached count is used. */
	private static final int COUNT_LIFETIME_SECONDS = 60;

	/**
	 * The most users with an entry: before a store or a forget would pass it, the expired entries are dropped, and
	 * then every entry if it is still full.
	 */
	private static final int MAX_CACHED_USERS = 10_000;

	/** Guards the replacing of {@link #providers}. */
	private final Object lock = new Object();

	/**
	 * Each customer's providers in registration order, by customer name: an unmodifiable map of unmodifiable lists,
	 * replaced whole while holding {@link #lock}. A customer with no provider has no entry.
	 */
	private final AtomicReference<Map<String, List<Registered>>> providers = new AtomicReference<>(Map.of());

	/** Each user's cached inbox count and its generation, by user id. */
	private final ConcurrentHashMap<String, Entry> counts = new ConcurrentHashMap<>();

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
			return withinLifetime(madeNanos, nowNanos);
		}
	}

	/**
	 * Holds a user's entry in the count cache: immutable, and replaced whole.
	 *
	 * @param count	The cached count, or {@code null} when it was forgotten.
	 * @param generation	How many times the user's count was forgotten since the entry was first made.
	 * @param madeNanos	When the count was computed, or forgotten, by {@link System#nanoTime()}; the entry expires
	 * 					{@value #COUNT_LIFETIME_SECONDS} seconds after.
	 */
	private record Entry(@Nullable Cached count, long generation, long madeNanos) {
		// the values only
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
		Entry entry = counts.get(userId);
		return (entry == null) ? null : entry.count();
	}

	/**
	 * Returns the generation of the user's count, which a caller reads before it computes a count to store with
	 * {@link #cacheCount(String, Cached, long)}.
	 *
	 * @param userId	The user's id.
	 * @return	The generation: 0 for a user with no entry.
	 */
	long generation(@Nonnull String userId) {
		Entry entry = counts.get(userId);
		return (entry == null) ? 0L : entry.generation();
	}

	/**
	 * Caches a user's count, replacing any the cache held, unless the user's count was forgotten since the caller
	 * read the generation: then nothing is stored, as the count may have been computed from rows read before the
	 * change that forgot it. When the cache already holds {@value #MAX_CACHED_USERS} other users' entries, the expired
	 * ones are dropped first, and then every entry if that left it full.
	 *
	 * <p>Complexity: O(1), but O(n) in the {@value #MAX_CACHED_USERS} entries held when it is full.
	 *
	 * @param userId	The user's id.
	 * @param count	The count, made with {@link System#nanoTime()}.
	 * @param generation	The user's {@link #generation(String)}, read before the count was computed.
	 * @return	Whether the count was stored.
	 */
	boolean cacheCount(@Nonnull String userId, @Nonnull Cached count, long generation) {
		makeRoomFor(userId);
		Entry stored = counts.compute(userId, (id, held) -> {
			long current = (held == null) ? 0L : held.generation();
			return (current == generation) ? new Entry(count, generation, count.madeNanos()) : held;
		});
		return (stored != null) && (stored.count() == count);
	}

	/**
	 * Forgets a user's cached count and raises the user's generation, so that a count being computed now is not
	 * stored.
	 *
	 * <p>Complexity: O(1), but O(n) in the {@value #MAX_CACHED_USERS} entries held when it is full.
	 *
	 * @param userId	The user's id.
	 */
	void forgetCount(@Nonnull String userId) {
		makeRoomFor(userId);
		long now = System.nanoTime();
		counts.compute(userId, (id, held) -> new Entry(null, (held == null) ? 1L : (held.generation() + 1L), now));
	}

	/**
	 * Makes room for a user's entry: when the cache holds {@value #MAX_CACHED_USERS} other users' entries, drops the
	 * expired ones, and then every entry if that left it full.
	 *
	 * @param userId	The user's id.
	 */
	private void makeRoomFor(@Nonnull String userId) {
		if ((counts.size() >= MAX_CACHED_USERS) && (! counts.containsKey(userId))) {
			long now = System.nanoTime();
			counts.values().removeIf(entry -> ! withinLifetime(entry.madeNanos(), now));
			if (counts.size() >= MAX_CACHED_USERS) {
				counts.clear();
			}
		}
	}

	/**
	 * Tells whether something made at one time is still within the count's lifetime of
	 * {@value #COUNT_LIFETIME_SECONDS} seconds, by differences of {@link System#nanoTime()}, which survive its wrapping.
	 *
	 * @param madeNanos	When it was made.
	 * @param nowNanos	Now.
	 * @return	{@code true} until it expires.
	 */
	private static boolean withinLifetime(long madeNanos, long nowNanos) {
		return (nowNanos - madeNanos) < TimeUnit.SECONDS.toNanos(COUNT_LIFETIME_SECONDS);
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
