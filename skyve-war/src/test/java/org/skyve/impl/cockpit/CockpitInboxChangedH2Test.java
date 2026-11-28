package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.cockpit.InstalledInboxRegistry.inboxRegistry;
import static util.PushRecorder.INBOX_ITEM;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.impl.cockpit.InboxRegistry.Cached;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.util.PushMessage;

import jakarta.persistence.EntityManager;
import util.AbstractH2Test;
import util.PushRecorder;

/**
 * Tests {@code inboxChanged}, as application code calls it through {@link EXT#getCockpit()}: it checks the ids and
 * forgets the users' cached inbox counts at once, and pushes the content-free {@code inbox} item to those users only,
 * once the thread's transaction commits, or at once outside a transaction. Each test starts in the harness's active
 * transaction, as an action or a Bizlet runs.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class CockpitInboxChangedH2Test extends AbstractH2Test {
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

	// ======== in a transaction: the push waits for the commit ========

	@Test
	void inboxChangedPushesTheInboxItemToThatUserOnlyOnceTheTransactionCommits() {
		cache(alice, 3);
		PushRecorder alices = receiver(alice);
		PushRecorder bobs = receiver(bob);

		EXT.getCockpit().inboxChanged(alice);

		assertEquals(0, alices.messages.size(), "nothing is pushed before the commit");
		assertNull(registry.cachedCount(alice.getId()), "the count is forgotten at once");

		commitAndBegin();

		assertEquals(1, alices.messages.size());
		assertEquals(INBOX_ITEM, alices.messages.get(0).getItems(), "no thread and no content");
		assertEquals(Set.of(alice.getId()), alices.messages.get(0).getUserIds());
		assertEquals(0, bobs.messages.size());
	}

	@Test
	void aRollbackSendsNoPushButTheCountStaysForgotten() {
		cache(alice, 3);
		PushRecorder alices = receiver(alice);

		EXT.getCockpit().inboxChanged(alice);
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.rollback();
		persistence.begin();
		commitAndBegin();

		assertEquals(0, alices.messages.size(), "the rollback dropped the push");
		assertNull(registry.cachedCount(alice.getId()));
	}

	@Test
	void aRollbackOnlyTransactionSendsNoPush() {
		PushRecorder alices = receiver(alice);

		AbstractPersistence.get().setRollbackOnly();
		EXT.getCockpit().inboxChanged(alice);
		commitAndBegin();

		assertEquals(0, alices.messages.size(), "the commit that rolled back dropped the push");
	}

	@Test
	void aCountCachedBeforeTheCommitIsForgottenAgainBeforeThePush() {
		PushRecorder alices = receiver(alice);

		EXT.getCockpit().inboxChanged(alice);
		// a count fetched by another request between the call and the commit, which read the rows from before the change
		cache(alice, 3);
		commitAndBegin();

		assertEquals(List.of("none"), alices.seenWhenPushed, "the panel's fetch after the push counts again");
		assertNull(registry.cachedCount(alice.getId()));
	}

	@Test
	void theDeferredPushRunsInAPersistenceOfItsOwnWithNoTransaction() {
		AbstractPersistence harness = AbstractPersistence.get();
		PushRecorder alices = PushRecorder.add(alice.getId(), () -> {
			AbstractPersistence pushing = AbstractPersistence.get();
			@SuppressWarnings("resource") // the persistence owns its entity manager
			EntityManager em = pushing.getEntityManager();
			return ((pushing == harness) ? "the caller's" : "its own") + ", " + (em.getTransaction().isActive() ? "in a transaction" : "no transaction");
		});

		EXT.getCockpit().inboxChanged(alice);
		commitAndBegin();

		assertEquals(List.of("its own, no transaction"), alices.seenWhenPushed, "a push takes no database connection");
	}

	@Test
	void inboxChangedForSeveralUsersForgetsEachCountAndPushesToEachOnce() {
		cache(alice, 3);
		cache(bob, 4);
		cache(carol, 5);
		PushRecorder alices = receiver(alice);
		PushRecorder bobs = receiver(bob);
		PushRecorder carols = receiver(carol);
		List<String> ids = new ArrayList<>(List.of(alice.getId(), bob.getId()));

		EXT.getCockpit().inboxChanged(ids);
		ids.add(carol.getId());
		commitAndBegin();

		for (PushRecorder receiver : List.of(alices, bobs)) {
			assertEquals(1, receiver.messages.size());
			assertEquals(INBOX_ITEM, receiver.messages.get(0).getItems());
			assertEquals(Set.of(alice.getId(), bob.getId()), receiver.messages.get(0).getUserIds(), "the ids as they were at the call");
			assertEquals(List.of("none"), receiver.seenWhenPushed);
		}
		assertEquals(0, carols.messages.size());
		assertNotNull(registry.cachedCount(carol.getId()), "a user not named keeps their count");
	}

	@Test
	void inboxChangedForNoUserDoesNothing() {
		cache(alice, 3);
		PushRecorder alices = receiver(alice);

		EXT.getCockpit().inboxChanged(List.of());
		commitAndBegin();

		assertEquals(0, alices.messages.size());
		assertNotNull(registry.cachedCount(alice.getId()));
	}

	@Test
	void inboxChangedTakesAThousandUsersAndRefusesMore() {
		cache(alice, 3);
		PushRecorder alices = receiver(alice);
		List<String> thousand = otherIds(999);
		thousand.add(alice.getId());

		EXT.getCockpit().inboxChanged(thousand);
		commitAndBegin();

		assertEquals(1, alices.messages.size());
		assertEquals(1_000, alices.messages.get(0).getUserIds().size());

		cache(alice, 3);
		List<String> tooMany = otherIds(1_000);
		tooMany.add(alice.getId());

		Cockpit cockpit = EXT.getCockpit();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> cockpit.inboxChanged(tooMany));
		commitAndBegin();

		assertTrue(e.getMessage().contains("at most 1000"), e.getMessage());
		assertEquals(1, alices.messages.size(), "nothing more was pushed");
		assertNotNull(registry.cachedCount(alice.getId()), "nothing was forgotten");
	}

	@Test
	void inboxChangedRefusesANullOrBlankIdBeforeItForgetsOrPushesAnything() {
		cache(alice, 3);
		PushRecorder alices = receiver(alice);
		Cockpit cockpit = EXT.getCockpit();

		for (String bad : new String[] {null, "", "  "}) {
			// the bad id last, so a check made as the ids are forgotten would have forgotten Alice's count first
			List<String> ids = Arrays.asList(alice.getId(), bad);
			IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> cockpit.inboxChanged(ids));
			assertTrue(e.getMessage().contains("must not be null or blank"), e.getMessage());
		}
		commitAndBegin();

		assertEquals(0, alices.messages.size(), "nothing was pushed");
		assertNotNull(registry.cachedCount(alice.getId()), "nothing was forgotten");
	}

	@Test
	void inboxChangedForAUserWithNoReceiverReachesNobody() {
		PushRecorder alices = receiver(alice);
		cache(carol, 5);

		EXT.getCockpit().inboxChanged(carol);
		commitAndBegin();

		assertEquals(0, alices.messages.size());
		assertNull(registry.cachedCount(carol.getId()), "the count is forgotten all the same");
	}

	// ======== outside a transaction: the push is sent at once ========

	@Test
	void outsideATransactionThePushIsSentAtOnce() {
		cache(alice, 3);
		PushRecorder alices = receiver(alice);
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.commit(false);

		try {
			EXT.getCockpit().inboxChanged(alice);

			assertEquals(1, alices.messages.size(), "no transaction is active, so nothing waits for a commit");
			assertEquals(List.of("none"), alices.seenWhenPushed, "the count was forgotten before the push");
		}
		finally {
			persistence.begin();
		}
	}

	@Test
	void withNoPersistenceOnTheThreadThePushIsSentAtOnceAndNoneIsMade() {
		PushRecorder alices = receiver(alice);
		AbstractPersistence persistence = AbstractPersistence.get();
		User harnessUser = persistence.getUser();
		persistence.commit(true);

		try {
			EXT.getCockpit().inboxChanged(alice);

			assertEquals(1, alices.messages.size());
			assertFalse(AbstractPersistence.isPresent(), "inboxChanged made no persistence");
		}
		finally {
			// give the test harness a persistence with the user again
			AbstractPersistence again = AbstractPersistence.get();
			again.setUser(harnessUser);
			again.begin();
		}
	}

	@Test
	void aTransactionWithNoUserCannotWaitSoThePushIsSentAtOnce() {
		PushRecorder alices = receiver(alice);
		AbstractPersistence harness = AbstractPersistence.get();
		AbstractPersistence noUser = AbstractPersistence.newInstance();
		noUser.setForThread();

		try {
			noUser.begin();
			EXT.getCockpit().inboxChanged(alice);

			assertEquals(1, alices.messages.size(), "an after-commit action needs a user to run as, so the push is not deferred");
		}
		finally {
			noUser.rollback();
			// closes it and unbinds it from the thread
			noUser.commit(true);
			harness.setForThread();
		}
	}

	/**
	 * Commits the thread's transaction, which sends the pushes waiting for it, and begins another for the test.
	 */
	private static void commitAndBegin() {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.commit(false);
		persistence.begin();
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
		registry.cacheCount(user.getId(), new Cached(total, System.nanoTime()), registry.generation(user.getId()));
	}

	/**
	 * Adds a push receiver for a user that records, as each push arrives, the user's cached count or "none".
	 */
	private PushRecorder receiver(User user) {
		String userId = user.getId();
		return PushRecorder.add(userId, () -> {
			Cached cached = registry.cachedCount(userId);
			return (cached == null) ? "none" : Long.toString(cached.total());
		});
	}
}
