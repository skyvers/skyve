package modules.kitchensink.KitchenSink;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static util.PushRecorder.INBOX_ITEM;

import java.util.List;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxLink;
import org.skyve.cockpit.InboxPage;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.Role;
import org.skyve.metadata.user.User;
import org.skyve.util.PushMessage;

import modules.kitchensink.KitchenSinkInbox;
import modules.kitchensink.KitchenSink.actions.BreakInbox;
import modules.kitchensink.KitchenSink.actions.ClearInbox;
import modules.kitchensink.KitchenSink.actions.FillInbox;
import modules.kitchensink.domain.KitchenSink;
import util.AbstractH2Test;
import util.PushRecorder;

/**
 * Tests the kitchen sink's Fill My Inbox, Clear My Inbox and Break My Inbox actions, which the cockpit's inbox SAIL
 * tests drive: each changes the signed-in user's items in {@link KitchenSinkInbox}, and only theirs, and then pushes
 * {@code inbox} to that user once the action's transaction commits, by which time the change is visible.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class InboxActionsH2Test extends AbstractH2Test {
	/** A page that holds every item. */
	private static final InboxPage EVERY_ITEM = new InboxPage(0, 100);

	private User superUser;
	/** Alice's contact's bizId. */
	private final String alicesContactId = UUID.randomUUID().toString();
	private UserImpl alice;
	private UserImpl bob;
	private PushRecorder alices;
	private PushRecorder bobs;

	@BeforeEach
	void signInAsAlice() {
		CockpitStaticSingleton.setDefault();
		PushMessage.RECEIVERS.clear();
		superUser = CORE.getPersistence().getUser();
		alice = user(alicesContactId);
		bob = user(UUID.randomUUID().toString());
		alices = receiver(alice);
		bobs = receiver(bob);
		AbstractPersistence.get().setUser(alice);
	}

	@AfterEach
	void signOut() {
		PushMessage.RECEIVERS.clear();
		KitchenSinkInbox.INSTANCE.clear(alice);
		KitchenSinkInbox.INSTANCE.clear(bob);
		if (superUser != null) {
			AbstractPersistence.get().setUser(superUser);
		}
		CockpitStaticSingleton.setDefault();
	}

	@Test
	void fillGivesTheUserTwentyFiveTasksAndPushesToThemOnly() {
		KitchenSink bean = KitchenSink.newInstance();
		long before = System.currentTimeMillis();

		assertSame(bean, new FillInbox().execute(bean, null).getBean());

		long after = System.currentTimeMillis();
		assertEquals(0, alices.messages.size(), "nothing is pushed before the action's transaction commits");
		commitAndBegin();
		List<InboxItem> items = KitchenSinkInbox.INSTANCE.items(alice, EVERY_ITEM);
		assertEquals(25, items.size());
		for (int n = 1; n <= 25; n++) {
			InboxItem item = items.get(n - 1);
			assertEquals("task" + n, item.id());
			assertEquals((n == 2) ? ("Kitchen sink task 2 " + FillInbox.MARKUP) : ("Kitchen sink task " + n), item.title());
			assertEquals("Waiting in the kitchen sink", item.subtitle());
			long offset = (long) ((n - 4.5) * 3_600_000L);
			long due = item.due().getTime();
			assertTrue((before + offset - 1_000L < due) && (due <= after + offset), "task " + n + " is due n - 4.5 hours from now, to the second");
		}
		assertEquals("<img src=x onerror=\"window.sailInboxXss = 1\"> **bold**", FillInbox.MARKUP);
		assertTrue(items.get(3).due().getTime() < before, "task 4 is overdue");
		assertTrue(items.get(4).due().getTime() > after, "task 5 is not");
		assertEquals(0, KitchenSinkInbox.INSTANCE.count(bob), "another user is given nothing");
		assertPushedOnce(alices, "25");
		assertEquals(0, bobs.messages.size());
	}

	@Test
	void fillLinksEachKindOfLink() {
		new FillInbox().execute(KitchenSink.newInstance(), null);

		List<InboxItem> items = KitchenSinkInbox.INSTANCE.items(alice, EVERY_ITEM);
		InboxLink contact = InboxLink.edit("admin", "Contact", alicesContactId);
		assertEquals(contact, items.get(0).link(), "task 1: the user's contact");
		assertEquals(contact, items.get(1).link(), "task 2: the user's contact");
		assertEquals(InboxLink.list("admin", "Contact"), items.get(2).link(), "task 3: the contacts list");
		assertEquals(InboxLink.query("admin", "qTags"), items.get(3).link(), "task 4: the tags query's list");
		assertEquals(InboxLink.edit("noSuchModule", "Contact", alicesContactId), items.get(4).link(), "task 5: a module that does not exist");
		assertEquals(InboxLink.edit("admin", "Notification", "no-notification"), items.get(5).link(), "task 6: a document no role has permission on");
		for (InboxItem item : items.subList(6, 25)) {
			assertEquals(contact, item.link(), item.id() + ": the user's contact");
		}
	}

	/**
	 * Task 6 is the one that every user is shown as having no access to, whether or not access control is on.
	 */
	@Test
	void noRoleOpensTask6sRecord() {
		new FillInbox().execute(KitchenSink.newInstance(), null);
		InboxLink link = KitchenSinkInbox.INSTANCE.items(alice, EVERY_ITEM).get(5).link();
		UserImpl everyone = user(null);
		for (Module module : CORE.getCustomer().getModules()) {
			for (Role role : module.getRoles()) {
				everyone.addRole((RoleImpl) role);
			}
		}
		boolean accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		try {
			assertTrue(EXT.getCockpit().canOpen(everyone, InboxLink.query("admin", "qTags")));
			assertFalse(EXT.getCockpit().canOpen(everyone, link));
		}
		finally {
			UtilImpl.ACCESS_CONTROL = accessControl;
		}
	}

	@Test
	@SuppressWarnings("static-method") // JUnit calls it on the instance
	void fillRefusesAUserWithNoContact() {
		UserImpl noContact = user(null);
		receiver(noContact);
		AbstractPersistence.get().setUser(noContact);
		FillInbox action = new FillInbox();
		KitchenSink bean = KitchenSink.newInstance();

		try {
			assertThrows(ValidationException.class, () -> action.execute(bean, null));

			assertEquals(0, KitchenSinkInbox.INSTANCE.count(noContact), "nothing is given");
			commitAndBegin();
			assertTrue(PushMessage.RECEIVERS.stream().allMatch(r -> ((PushRecorder) r).messages.isEmpty()), "nothing is pushed");
		}
		finally {
			KitchenSinkInbox.INSTANCE.clear(noContact);
		}
	}

	@Test
	void breakFailsTheUsersInboxOnlyAndPushes() {
		new FillInbox().execute(KitchenSink.newInstance(), null);
		commitAndBegin();
		KitchenSinkInbox.INSTANCE.fill(bob, KitchenSinkInbox.INSTANCE.items(alice, EVERY_ITEM));
		alices.messages.clear();
		alices.seenWhenPushed.clear();
		KitchenSink bean = KitchenSink.newInstance();

		assertSame(bean, new BreakInbox().execute(bean, null).getBean());
		commitAndBegin();

		assertThrows(IllegalStateException.class, () -> KitchenSinkInbox.INSTANCE.count(alice));
		assertEquals(25, KitchenSinkInbox.INSTANCE.count(bob), "another user's inbox still works");
		assertPushedOnce(alices, "failed");
		assertEquals(0, bobs.messages.size());
	}

	@Test
	void clearEmptiesAndMendsTheUsersInboxOnlyAndPushes() {
		new FillInbox().execute(KitchenSink.newInstance(), null);
		new BreakInbox().execute(KitchenSink.newInstance(), null);
		commitAndBegin();
		KitchenSinkInbox.INSTANCE.fill(bob, List.of(new InboxItem("b", "Bob's", null, null, InboxLink.list("admin", "Contact"))));
		alices.messages.clear();
		alices.seenWhenPushed.clear();
		KitchenSink bean = KitchenSink.newInstance();

		assertSame(bean, new ClearInbox().execute(bean, null).getBean());
		commitAndBegin();

		assertEquals(0, KitchenSinkInbox.INSTANCE.count(alice));
		assertEquals(1, KitchenSinkInbox.INSTANCE.count(bob), "another user's items are kept");
		assertPushedOnce(alices, "0");
		assertEquals(0, bobs.messages.size());
	}

	/**
	 * Checks that the receiver got the one {@code inbox} push, addressed to its user only, and what its user's count
	 * was when it arrived.
	 */
	private static void assertPushedOnce(PushRecorder receiver, String countWhenPushed) {
		assertEquals(1, receiver.messages.size());
		assertEquals(INBOX_ITEM, receiver.messages.get(0).getItems(), "no thread and no content");
		assertEquals(Set.of(receiver.forUserId()), receiver.messages.get(0).getUserIds());
		assertEquals(List.of(countWhenPushed), receiver.seenWhenPushed, "the change was visible when the push arrived");
	}

	/**
	 * Makes a user of the harness customer, in memory only.
	 */
	private static UserImpl user(String contactId) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("alice");
		result.setId(UUID.randomUUID().toString());
		result.setContactId(contactId);
		return result;
	}

	/**
	 * Commits the thread's transaction, which sends the pushes waiting for it, as Skyve commits after an action, and
	 * begins another for the test.
	 */
	private static void commitAndBegin() {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.commit(false);
		persistence.begin();
	}

	/**
	 * Adds a push receiver for a user that records, as each push arrives, the user's count in the kitchen sink inbox,
	 * or "failed" when it is broken.
	 */
	private static PushRecorder receiver(User user) {
		return PushRecorder.add(user.getId(), () -> {
			try {
				return Long.toString(KitchenSinkInbox.INSTANCE.count(user));
			}
			catch (@SuppressWarnings("unused") IllegalStateException e) {
				return "failed";
			}
		});
	}
}
