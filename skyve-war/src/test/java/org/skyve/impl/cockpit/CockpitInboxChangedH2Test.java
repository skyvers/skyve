package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.cockpit.InstalledInboxRegistry.inboxRegistry;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.impl.cockpit.InboxRegistry.Cached;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.user.User;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;

import util.AbstractH2Test;

/**
 * Tests {@code inboxChanged}, as application code calls it through {@link EXT#getCockpit()}: it forgets the users'
 * cached inbox counts and then pushes the content-free {@code inbox} item to those users only.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class CockpitInboxChangedH2Test extends AbstractH2Test {
	/** The push item {@code inboxChanged} sends. */
	private static final List<Map<String, Object>> INBOX_ITEM = List.of(Map.of("type", "c", "what", "inbox"));

	private User alice;
	private User bob;
	private User carol;
	private InboxRegistry registry;

	@BeforeEach
	void startWithNoReceiverAndAnEmptyCache() throws Exception {
		CockpitStaticSingleton.setDefault();
		PushMessage.RECEIVERS.clear();
		alice = user("alice");
		bob = user("bob");
		carol = user("carol");
		registry = inboxRegistry();
	}

	@AfterEach
	@SuppressWarnings("static-method") // JUnit calls it on the instance
	void forgetTheReceivers() {
		PushMessage.RECEIVERS.clear();
		CockpitStaticSingleton.setDefault();
	}

	@Test
	void inboxChangedPushesTheInboxItemToThatUserOnly() {
		Receiver alices = receiver(alice);
		Receiver bobs = receiver(bob);

		EXT.getCockpit().inboxChanged(alice);

		assertEquals(1, alices.messages.size());
		assertEquals(INBOX_ITEM, alices.messages.get(0).getItems(), "no thread and no content");
		assertEquals(Set.of(alice.getId()), alices.messages.get(0).getUserIds());
		assertEquals(0, bobs.messages.size());
	}

	@Test
	void inboxChangedForgetsTheUsersCountBeforeItPushes() {
		cache(alice, 3);
		cache(bob, 4);
		Receiver alices = receiver(alice);

		EXT.getCockpit().inboxChanged(alice);

		assertEquals(1, alices.messages.size());
		assertEquals(List.of("none"), alices.cachedWhenPushed, "the count was forgotten before the push arrived");
		assertNotNull(registry.cachedCount(bob.getId()), "another user's count is kept");
	}

	@Test
	void inboxChangedForSeveralUsersForgetsEachCountAndPushesToEachOnce() {
		cache(alice, 3);
		cache(bob, 4);
		cache(carol, 5);
		Receiver alices = receiver(alice);
		Receiver bobs = receiver(bob);
		Receiver carols = receiver(carol);

		EXT.getCockpit().inboxChanged(List.of(alice.getId(), bob.getId()));

		for (Receiver receiver : List.of(alices, bobs)) {
			assertEquals(1, receiver.messages.size());
			assertEquals(INBOX_ITEM, receiver.messages.get(0).getItems());
			assertEquals(Set.of(alice.getId(), bob.getId()), receiver.messages.get(0).getUserIds());
			assertEquals(List.of("none"), receiver.cachedWhenPushed);
		}
		assertEquals(0, carols.messages.size());
		assertNotNull(registry.cachedCount(carol.getId()), "a user not named keeps their count");
	}

	@Test
	void inboxChangedForNoUserDoesNothing() {
		cache(alice, 3);
		Receiver alices = receiver(alice);

		EXT.getCockpit().inboxChanged(List.of());

		assertEquals(0, alices.messages.size());
		assertNotNull(registry.cachedCount(alice.getId()));
	}

	@Test
	void inboxChangedTakesAThousandUsersAndRefusesMore() {
		cache(alice, 3);
		Receiver alices = receiver(alice);
		List<String> thousand = otherIds(999);
		thousand.add(alice.getId());

		EXT.getCockpit().inboxChanged(thousand);

		assertEquals(1, alices.messages.size());
		assertEquals(1_000, alices.messages.get(0).getUserIds().size());

		cache(alice, 3);
		List<String> tooMany = otherIds(1_000);
		tooMany.add(alice.getId());

		Cockpit cockpit = EXT.getCockpit();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> cockpit.inboxChanged(tooMany));

		assertTrue(e.getMessage().contains("at most 1000"), e.getMessage());
		assertEquals(1, alices.messages.size(), "nothing more was pushed");
		assertNotNull(registry.cachedCount(alice.getId()), "nothing was forgotten");
	}

	@Test
	void inboxChangedRefusesANullOrBlankIdBeforeItForgetsOrPushesAnything() {
		cache(alice, 3);
		Receiver alices = receiver(alice);
		Cockpit cockpit = EXT.getCockpit();

		for (String bad : new String[] {null, "", "  "}) {
			// the bad id last, so a check made as the ids are forgotten would have forgotten Alice's count first
			List<String> ids = Arrays.asList(alice.getId(), bad);
			IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> cockpit.inboxChanged(ids));
			assertTrue(e.getMessage().contains("must not be null or blank"), e.getMessage());
		}

		assertEquals(0, alices.messages.size(), "nothing was pushed");
		assertNotNull(registry.cachedCount(alice.getId()), "nothing was forgotten");
	}

	@Test
	void inboxChangedForAUserWithNoReceiverReachesNobody() {
		Receiver alices = receiver(alice);
		cache(carol, 5);

		EXT.getCockpit().inboxChanged(carol);

		assertEquals(0, alices.messages.size());
		assertNull(registry.cachedCount(carol.getId()), "the count is forgotten all the same");
	}

	/**
	 * Makes a user of the test customer, in memory only.
	 */
	private static User user(String name) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName(name);
		result.setId(UUID.randomUUID().toString());
		return result;
	}

	/**
	 * Makes some new user ids.
	 */
	private static List<String> otherIds(int count) {
		List<String> result = new ArrayList<>(count + 1);
		for (int i = 0; i < count; i++) {
			result.add(UUID.randomUUID().toString());
		}
		return result;
	}

	/**
	 * Caches a fresh inbox count for a user.
	 */
	private void cache(User user, long total) {
		registry.cacheCount(user.getId(), new Cached(total, System.nanoTime()));
	}

	/**
	 * Adds a push receiver for a user.
	 */
	private Receiver receiver(User user) {
		Receiver result = new Receiver(user.getId());
		PushMessage.RECEIVERS.add(result);
		return result;
	}

	/**
	 * A push receiver that records each message and, when it arrives, whether the registry still held its user's
	 * cached count.
	 */
	private final class Receiver implements PushMessageReceiver {
		private final String userId;
		private final List<PushMessage> messages = new ArrayList<>();
		private final List<String> cachedWhenPushed = new ArrayList<>();

		private Receiver(String userId) {
			this.userId = userId;
		}

		@Override
		public String forUserId() {
			return userId;
		}

		@Override
		public void sendMessage(PushMessage message) {
			messages.add(message);
			Cached cached = registry.cachedCount(userId);
			cachedWhenPushed.add((cached == null) ? "none" : Long.toString(cached.total()));
		}
	}
}
