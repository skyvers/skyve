package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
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

		assertEquals(List.of(timesheets, orders, tasks), registry.providers(DEMO));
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

		assertEquals(List.of(timesheets, newOrders, tasks), registry.providers(DEMO));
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

		assertEquals(List.of(timesheets, tasks), registry.providers(DEMO));
		assertNull(registry.provider(DEMO, "Purchase orders"));
	}

	@Test
	void removingTheLastProviderLeavesTheCustomerWithNone() {
		registry.add(DEMO, provider("Timesheets"));

		registry.remove(DEMO, "Timesheets");

		assertEquals(List.of(), registry.providers(DEMO));
		assertNull(registry.provider(DEMO, "Timesheets"));
	}

	@Test
	void anUnknownNameOrCustomerRemovesNothing() {
		InboxProvider timesheets = provider("Timesheets");
		registry.add(DEMO, timesheets);

		registry.remove(DEMO, "Purchase orders");
		registry.remove(OTHER, "Timesheets");

		assertEquals(List.of(timesheets), registry.providers(DEMO));
		assertEquals(List.of(), registry.providers(OTHER));
	}

	@Test
	void aCustomerWithNoProviderHasAnEmptyList() {
		assertEquals(List.of(), registry.providers(DEMO));
		assertNull(registry.provider(DEMO, "Timesheets"));
	}

	@Test
	void theProvidersListCannotBeChanged() {
		registry.add(DEMO, provider("Timesheets"));
		List<InboxProvider> providers = registry.providers(DEMO);
		InboxProvider another = provider("Purchase orders");

		assertThrows(UnsupportedOperationException.class, () -> providers.add(another));
		assertEquals(1, registry.providers(DEMO).size());
	}

	@Test
	void aBlankNameIsRefusedAndChangesNothing() {
		InboxProvider timesheets = provider("Timesheets");
		registry.add(DEMO, timesheets);
		registry.cacheCount("alice", new Cached(3, System.nanoTime()));

		for (String blank : new String[] {null, "", "  "}) {
			InboxProvider unnamed = provider(blank);
			IllegalArgumentException add = assertThrows(IllegalArgumentException.class, () -> registry.add(DEMO, unnamed));
			assertTrue(add.getMessage().contains("must not be blank"), add.getMessage());
		}
		IllegalArgumentException remove = assertThrows(IllegalArgumentException.class, () -> registry.remove(DEMO, " "));
		assertTrue(remove.getMessage().contains("must not be blank"), remove.getMessage());
		IllegalArgumentException removeEmpty = assertThrows(IllegalArgumentException.class, () -> registry.remove(DEMO, ""));
		assertTrue(removeEmpty.getMessage().contains("must not be blank"), removeEmpty.getMessage());

		assertEquals(List.of(timesheets), registry.providers(DEMO));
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

		assertEquals(List.of(demoTimesheets), registry.providers(DEMO));
		assertEquals(List.of(otherTimesheets, otherOrders), registry.providers(OTHER));
		assertSame(demoTimesheets, registry.provider(DEMO, "Timesheets"));
		assertSame(otherTimesheets, registry.provider(OTHER, "Timesheets"));
		assertNull(registry.provider(DEMO, "Purchase orders"), "another customer's provider is not found by name");

		registry.remove(OTHER, "Timesheets");

		assertEquals(List.of(demoTimesheets), registry.providers(DEMO));
		assertEquals(List.of(otherOrders), registry.providers(OTHER));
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
						List<InboxProvider> seen = registry.providers(DEMO);
						Set<String> names = new HashSet<>();
						for (InboxProvider provider : seen) {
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

		List<InboxProvider> providers = registry.providers(DEMO);
		assertEquals(writers * perWriter / 2, providers.size());
		for (int w = 0; w < writers; w++) {
			// each writer's even names remain, in the order it added them
			List<String> names = new ArrayList<>();
			for (InboxProvider provider : providers) {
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

		assertTrue(count.isFresh(Long.MIN_VALUE + 10), "20 nanoseconds later, past the wrap");
		assertFalse(count.isFresh(Long.MAX_VALUE - 10 + SIXTY_SECONDS));
	}

	@Test
	void aCountIsCachedReplacedAndForgottenByUser() {
		Cached alices = new Cached(3, 1L);
		Cached bobs = new Cached(4, 2L);
		registry.cacheCount("alice", alices);
		registry.cacheCount("bob", bobs);

		assertSame(alices, registry.cachedCount("alice"));
		assertSame(bobs, registry.cachedCount("bob"));

		Cached alicesAgain = new Cached(7, 3L);
		registry.cacheCount("alice", alicesAgain);
		assertSame(alicesAgain, registry.cachedCount("alice"));

		registry.forgetCount("alice");
		registry.forgetCount("carol");
		assertNull(registry.cachedCount("alice"));
		assertSame(bobs, registry.cachedCount("bob"));
	}

	@Test
	void theCacheIsClearedBeforeAStoreWouldPassTenThousandUsers() {
		for (int i = 0; i < 10_000; i++) {
			registry.cacheCount("user" + i, new Cached(i, 1L));
		}
		Cached replaced = new Cached(42, 2L);
		registry.cacheCount("user0", replaced);
		assertSame(replaced, registry.cachedCount("user0"), "replacing a held user's count when full clears nothing");
		assertNotNull(registry.cachedCount("user9999"));

		Cached newcomer = new Cached(1, 3L);
		registry.cacheCount("newcomer", newcomer);

		assertSame(newcomer, registry.cachedCount("newcomer"));
		assertNull(registry.cachedCount("user0"));
		assertNull(registry.cachedCount("user9999"));
	}

	@Test
	void addingAProviderForgetsEveryCount() {
		registry.cacheCount("alice", new Cached(3, 1L));
		registry.cacheCount("bob", new Cached(4, 1L));

		registry.add(OTHER, provider("Timesheets"));

		assertNull(registry.cachedCount("alice"));
		assertNull(registry.cachedCount("bob"));
	}

	@Test
	void replacingAProviderForgetsEveryCount() {
		registry.add(DEMO, provider("Timesheets"));
		registry.cacheCount("alice", new Cached(3, 1L));

		registry.add(DEMO, provider("Timesheets"));

		assertNull(registry.cachedCount("alice"));
	}

	@Test
	void removingAProviderForgetsEveryCountButRemovingNothingForgetsNone() {
		registry.add(DEMO, provider("Timesheets"));
		registry.cacheCount("alice", new Cached(3, 1L));

		registry.remove(DEMO, "Purchase orders");
		registry.remove(OTHER, "Timesheets");
		assertNotNull(registry.cachedCount("alice"), "an unknown name does nothing");

		registry.remove(DEMO, "Timesheets");
		assertNull(registry.cachedCount("alice"));
	}

	@Test
	void theCockpitRegistersAndRemovesByTheCustomersName() throws Exception {
		DefaultCockpit cockpit = new DefaultCockpit();
		InboxRegistry cockpits = inboxRegistry(cockpit);
		Customer demo = customer(DEMO);
		Customer other = customer(OTHER);
		InboxProvider timesheets = provider("Timesheets");

		cockpit.addInboxProvider(demo, timesheets);
		assertEquals(List.of(timesheets), cockpits.providers(DEMO));
		assertEquals(List.of(), cockpits.providers(OTHER));

		cockpits.cacheCount("alice", new Cached(3, 1L));
		cockpit.removeInboxProvider(other, "Timesheets");
		assertEquals(List.of(timesheets), cockpits.providers(DEMO), "another customer's removal leaves it");
		assertNotNull(cockpits.cachedCount("alice"));

		cockpit.removeInboxProvider(demo, "Timesheets");
		assertEquals(List.of(), cockpits.providers(DEMO));
		assertNull(cockpits.cachedCount("alice"));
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
	 * Reads the inbox registry a {@link DefaultCockpit} holds.
	 */
	@SuppressWarnings("java:S3011") // the registry is a private field, read here rather than through a test seam
	private static InboxRegistry inboxRegistry(DefaultCockpit cockpit) throws Exception {
		Field field = DefaultCockpit.class.getDeclaredField("inboxRegistry");
		field.setAccessible(true);
		return (InboxRegistry) field.get(cockpit);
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
