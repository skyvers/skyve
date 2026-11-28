package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.skyve.impl.cockpit.InboxRegistryReader.inboxRegistry;
import static org.skyve.impl.cockpit.InboxRegistryReader.providers;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.Test;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxPage;
import org.skyve.cockpit.InboxProvider;
import org.skyve.impl.cockpit.InboxRegistry.Cached;
import org.skyve.impl.cockpit.InboxRegistry.Registered;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

/**
 * Tests the inbox registry: the providers of each customer, in order, and the per-user count cache.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // assertions are test-only
class InboxRegistryTest {
	private static final String DEMO = "demo";
	private static final String OTHER = "other";
	private static final long SIXTY_SECONDS = TimeUnit.SECONDS.toNanos(60);

	private final InboxRegistry registry = new InboxRegistry();

	@Test
	void providersAreKeptInRegistrationOrder() {
		InboxProvider timesheets = provider("Timesheets");
		InboxProvider orders = provider("Purchase orders");
		InboxProvider tasks = provider("Flow tasks");

		registry.add(DEMO, timesheets);
		registry.add(DEMO, orders);
		registry.add(DEMO, tasks);

		assertEquals(List.of(timesheets, orders, tasks), providers(registry, DEMO));
		assertSame(orders, registry.provider(DEMO, "Purchase orders"));
	}

	@Test
	void aProviderRegisteredAgainUnderItsNameReplacesTheEarlierOneInItsPlace() {
		InboxProvider timesheets = provider("Timesheets");
		InboxProvider orders = provider("Purchase orders");
		InboxProvider tasks = provider("Flow tasks");
		registry.add(DEMO, timesheets);
		registry.add(DEMO, orders);
		registry.add(DEMO, tasks);

		InboxProvider newOrders = provider("Purchase orders");
		registry.add(DEMO, newOrders);

		assertEquals(List.of(timesheets, newOrders, tasks), providers(registry, DEMO));
		assertSame(newOrders, registry.provider(DEMO, "Purchase orders"));
	}

	@Test
	void removeTakesOutOnlyTheNamedProvider() {
		InboxProvider timesheets = provider("Timesheets");
		InboxProvider orders = provider("Purchase orders");
		InboxProvider tasks = provider("Flow tasks");
		registry.add(DEMO, timesheets);
		registry.add(DEMO, orders);
		registry.add(DEMO, tasks);

		registry.remove(DEMO, "Purchase orders");

		assertEquals(List.of(timesheets, tasks), providers(registry, DEMO));
		assertNull(registry.provider(DEMO, "Purchase orders"));
	}

	@Test
	void removingTheLastProviderLeavesTheCustomerWithNone() {
		registry.add(DEMO, provider("Timesheets"));

		registry.remove(DEMO, "Timesheets");

		assertEquals(List.of(), providers(registry, DEMO));
		assertNull(registry.provider(DEMO, "Timesheets"));
	}

	@Test
	void anUnknownNameOrCustomerRemovesNothing() {
		InboxProvider timesheets = provider("Timesheets");
		registry.add(DEMO, timesheets);

		registry.remove(DEMO, "Purchase orders");
		registry.remove(OTHER, "Timesheets");

		assertEquals(List.of(timesheets), providers(registry, DEMO));
		assertEquals(List.of(), providers(registry, OTHER));
	}

	@Test
	void aCustomerWithNoProviderHasAnEmptyList() {
		assertEquals(List.of(), providers(registry, DEMO));
		assertNull(registry.provider(DEMO, "Timesheets"));
	}

	@Test
	void theProvidersListCannotBeChanged() {
		registry.add(DEMO, provider("Timesheets"));
		List<Registered> providers = registry.providers(DEMO);
		Registered another = new Registered("Purchase orders", provider("Purchase orders"));

		assertThrows(UnsupportedOperationException.class, () -> providers.add(another));
		assertEquals(1, providers(registry, DEMO).size());
	}

	@Test
	void aBlankNameIsRefusedAndChangesNothing() {
		InboxProvider timesheets = provider("Timesheets");
		registry.add(DEMO, timesheets);
		registry.cacheCount("alice", new Cached(3, System.nanoTime()), registry.generation("alice"));

		for (String blank : new String[] {null, "", "  "}) {
			InboxProvider unnamed = provider(blank);
			IllegalArgumentException add = assertThrows(IllegalArgumentException.class, () -> registry.add(DEMO, unnamed));
			assertTrue(add.getMessage().contains("must not be blank"), add.getMessage());
		}
		IllegalArgumentException remove = assertThrows(IllegalArgumentException.class, () -> registry.remove(DEMO, " "));
		assertTrue(remove.getMessage().contains("must not be blank"), remove.getMessage());
		IllegalArgumentException removeEmpty = assertThrows(IllegalArgumentException.class, () -> registry.remove(DEMO, ""));
		assertTrue(removeEmpty.getMessage().contains("must not be blank"), removeEmpty.getMessage());

		assertEquals(List.of(timesheets), providers(registry, DEMO));
		assertNotNull(registry.cachedCount("alice"), "a refused change forgets no count");
	}

	@Test
	void twoCustomersAreKeptApart() {
		InboxProvider demoTimesheets = provider("Timesheets");
		InboxProvider otherTimesheets = provider("Timesheets");
		InboxProvider otherOrders = provider("Purchase orders");
		registry.add(DEMO, demoTimesheets);
		registry.add(OTHER, otherTimesheets);
		registry.add(OTHER, otherOrders);

		assertEquals(List.of(demoTimesheets), providers(registry, DEMO));
		assertEquals(List.of(otherTimesheets, otherOrders), providers(registry, OTHER));
		assertSame(demoTimesheets, registry.provider(DEMO, "Timesheets"));
		assertSame(otherTimesheets, registry.provider(OTHER, "Timesheets"));
		assertNull(registry.provider(DEMO, "Purchase orders"), "another customer's provider is not found by name");

		registry.remove(OTHER, "Timesheets");

		assertEquals(List.of(demoTimesheets), providers(registry, DEMO));
		assertEquals(List.of(otherOrders), providers(registry, OTHER));
	}

	@Test
	void concurrentAddsRemovesAndReadsEndConsistent() throws Exception {
		int writers = 4;
		int perWriter = 200;
		ExecutorService threads = Executors.newFixedThreadPool(writers + 2);
		try {
			CountDownLatch start = new CountDownLatch(1);
			List<Future<?>> work = new ArrayList<>();
			for (int w = 0; w < writers; w++) {
				int writer = w;
				work.add(threads.submit(() -> {
					start.await();
					// each writer adds its own names, then removes the odd ones
					for (int i = 0; i < perWriter; i++) {
						registry.add(DEMO, provider(writer + "-" + i));
					}
					for (int i = 1; i < perWriter; i += 2) {
						registry.remove(DEMO, writer + "-" + i);
					}
					return null;
				}));
			}
			for (int r = 0; r < 2; r++) {
				work.add(threads.submit(() -> {
					start.await();
					// every snapshot a reader sees holds each name once
					for (int i = 0; i < 2_000; i++) {
						List<Registered> seen = registry.providers(DEMO);
						Set<String> names = new HashSet<>();
						for (Registered provider : seen) {
							assertTrue(names.add(provider.name()), "a name seen twice in one snapshot");
						}
					}
					return null;
				}));
			}
			start.countDown();
			for (Future<?> done : work) {
				done.get(60, TimeUnit.SECONDS);
			}
		}
		finally {
			threads.shutdownNow();
		}

		List<Registered> providers = registry.providers(DEMO);
		assertEquals(writers * perWriter / 2, providers.size());
		for (int w = 0; w < writers; w++) {
			// each writer's even names remain, in the order it added them
			List<String> names = new ArrayList<>();
			for (Registered provider : providers) {
				if (provider.name().startsWith(w + "-")) {
					names.add(provider.name());
				}
			}
			List<String> expected = new ArrayList<>();
			for (int i = 0; i < perWriter; i += 2) {
				expected.add(w + "-" + i);
			}
			assertEquals(expected, names, "writer " + w);
		}
	}

	@Test
	void aCountIsFreshForSixtySeconds() {
		Cached count = new Cached(5, 1_000L);

		assertTrue(count.isFresh(1_000L));
		assertTrue(count.isFresh(1_000L + SIXTY_SECONDS - 1));
		assertFalse(count.isFresh(1_000L + SIXTY_SECONDS));
		assertFalse(count.isFresh(1_000L + SIXTY_SECONDS + 1));
	}

	@Test
	void freshnessSurvivesTheNanoClockWrappingRound() {
		Cached count = new Cached(5, Long.MAX_VALUE - 10);

		assertTrue(count.isFresh(Long.MIN_VALUE + 10), "21 nanoseconds later, past the wrap");
		assertFalse(count.isFresh(Long.MAX_VALUE - 10 + SIXTY_SECONDS));
	}

	@Test
	void aCountIsCachedReplacedAndForgottenByUser() {
		Cached alices = new Cached(3, 1L);
		Cached bobs = new Cached(4, 2L);
		registry.cacheCount("alice", alices, registry.generation("alice"));
		registry.cacheCount("bob", bobs, registry.generation("bob"));

		assertSame(alices, registry.cachedCount("alice"));
		assertSame(bobs, registry.cachedCount("bob"));

		Cached alicesAgain = new Cached(7, 3L);
		registry.cacheCount("alice", alicesAgain, registry.generation("alice"));
		assertSame(alicesAgain, registry.cachedCount("alice"));

		registry.forgetCount("alice");
		registry.forgetCount("carol");
		assertNull(registry.cachedCount("alice"));
		assertSame(bobs, registry.cachedCount("bob"));
	}

	@Test
	void aCountComputedBeforeAForgetIsNotStored() {
		long before = registry.generation("alice");
		registry.forgetCount("alice");
		long after = registry.generation("alice");

		assertFalse(registry.cacheCount("alice", new Cached(3, System.nanoTime()), before), "computed before the forget");
		assertNull(registry.cachedCount("alice"));
		assertEquals(before + 1, after, "a forget raises the generation, also for a user with no count");

		Cached fresh = new Cached(5, System.nanoTime());
		assertTrue(registry.cacheCount("alice", fresh, after), "computed after the forget");
		assertSame(fresh, registry.cachedCount("alice"));
		assertEquals(after, registry.generation("alice"), "a store keeps the generation");
	}

	@Test
	void theCacheIsClearedBeforeAStoreWouldPassTenThousandFreshUsers() {
		long now = System.nanoTime();
		for (int i = 0; i < 10_000; i++) {
			registry.cacheCount("user" + i, new Cached(i, now), registry.generation("user" + i));
		}
		Cached replaced = new Cached(42, now);
		registry.cacheCount("user0", replaced, registry.generation("user0"));
		assertSame(replaced, registry.cachedCount("user0"), "replacing a held user's count when full clears nothing");
		assertNotNull(registry.cachedCount("user9999"));

		Cached newcomer = new Cached(1, now);
		registry.cacheCount("newcomer", newcomer, registry.generation("newcomer"));

		assertSame(newcomer, registry.cachedCount("newcomer"));
		assertNull(registry.cachedCount("user0"));
		assertNull(registry.cachedCount("user9999"));
	}

	@Test
	void aFullCacheDropsItsExpiredCountsAndKeepsTheFreshOnes() {
		long now = System.nanoTime();
		long expired = now - SIXTY_SECONDS - 1;
		for (int i = 0; i < 10_000; i++) {
			// every tenth user's count is fresh
			registry.cacheCount("user" + i, new Cached(i, ((i % 10) == 0) ? now : expired), 0L);
		}

		Cached newcomer = new Cached(1, now);
		registry.cacheCount("newcomer", newcomer, registry.generation("newcomer"));

		assertSame(newcomer, registry.cachedCount("newcomer"));
		assertNotNull(registry.cachedCount("user0"), "a fresh count is kept");
		assertNotNull(registry.cachedCount("user9990"), "a fresh count is kept");
		assertNull(registry.cachedCount("user1"), "an expired count is dropped");
		assertNull(registry.cachedCount("user9999"), "an expired count is dropped");
	}

	@Test
	void aProviderIsKeptWithTheNameItGaveWhenItWasRegistered() {
		InboxProvider drifting = mock(InboxProvider.class);
		when(drifting.name()).thenReturn("Timesheets", "Something else");

		registry.add(DEMO, drifting);

		assertEquals("Timesheets", registry.providers(DEMO).get(0).name());
		assertSame(drifting, registry.provider(DEMO, "Timesheets"));
		assertNull(registry.provider(DEMO, "Something else"));
		registry.remove(DEMO, "Timesheets");
		assertEquals(List.of(), registry.providers(DEMO));
		verify(drifting, times(1)).name();
	}

	@Test
	void addingAProviderForgetsEveryCount() {
		registry.cacheCount("alice", new Cached(3, 1L), registry.generation("alice"));
		registry.cacheCount("bob", new Cached(4, 1L), registry.generation("bob"));

		registry.add(OTHER, provider("Timesheets"));

		assertNull(registry.cachedCount("alice"));
		assertNull(registry.cachedCount("bob"));
	}

	@Test
	void replacingAProviderForgetsEveryCount() {
		registry.add(DEMO, provider("Timesheets"));
		registry.cacheCount("alice", new Cached(3, 1L), registry.generation("alice"));

		registry.add(DEMO, provider("Timesheets"));

		assertNull(registry.cachedCount("alice"));
	}

	@Test
	void removingAProviderForgetsEveryCountButRemovingNothingForgetsNone() {
		registry.add(DEMO, provider("Timesheets"));
		registry.cacheCount("alice", new Cached(3, 1L), registry.generation("alice"));

		registry.remove(DEMO, "Purchase orders");
		registry.remove(OTHER, "Timesheets");
		assertNotNull(registry.cachedCount("alice"), "an unknown name does nothing");

		registry.remove(DEMO, "Timesheets");
		assertNull(registry.cachedCount("alice"));
	}

	@Test
	void theCockpitRegistersAndRemovesByTheCustomersName() throws Exception {
		DefaultCockpit cockpit = new DefaultCockpit();
		InboxRegistry cockpitRegistry = inboxRegistry(cockpit);
		Customer demo = customer(DEMO);
		Customer other = customer(OTHER);
		InboxProvider timesheets = provider("Timesheets");

		cockpit.addInboxProvider(demo, timesheets);
		assertEquals(List.of(timesheets), providers(cockpitRegistry, DEMO));
		assertEquals(List.of(), providers(cockpitRegistry, OTHER));

		cockpitRegistry.cacheCount("alice", new Cached(3, 1L), cockpitRegistry.generation("alice"));
		cockpit.removeInboxProvider(other, "Timesheets");
		assertEquals(List.of(timesheets), providers(cockpitRegistry, DEMO), "another customer's removal leaves it");
		assertNotNull(cockpitRegistry.cachedCount("alice"));

		cockpit.removeInboxProvider(demo, "Timesheets");
		assertEquals(List.of(), providers(cockpitRegistry, DEMO));
		assertNull(cockpitRegistry.cachedCount("alice"));
	}

	/**
	 * Makes a customer of a name.
	 */
	private static Customer customer(String name) {
		Customer result = mock(Customer.class);
		when(result.getName()).thenReturn(name);
		return result;
	}

	/**
	 * Makes a provider of a name, which counts nothing.
	 */
	private static InboxProvider provider(String name) {
		return new InboxProvider() {
			@Override
			public String name() {
				return name;
			}

			@Override
			public long count(User user) {
				return 0;
			}

			@Override
			public List<InboxItem> items(User user, InboxPage page) {
				return List.of();
			}
		};
	}
}
