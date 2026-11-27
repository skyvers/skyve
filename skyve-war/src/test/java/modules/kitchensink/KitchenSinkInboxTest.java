package modules.kitchensink;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.ArrayList;
import java.util.List;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxLink;
import org.skyve.cockpit.InboxPage;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.user.User;

/**
 * Tests the kitchen sink's inbox provider's state: each user's items, held in memory, paged by offset and limit, and
 * broken, mended and emptied by user.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class KitchenSinkInboxTest {
	private static final KitchenSinkInbox INBOX = KitchenSinkInbox.INSTANCE;

	private final User alice = user();
	private final User bob = user();

	@AfterEach
	void forgetTheUsers() {
		INBOX.clear(alice);
		INBOX.clear(bob);
	}

	@Test
	@SuppressWarnings("static-method") // JUnit calls it on the instance
	void isNamedAsItsGroupIsHeaded() {
		assertEquals("Kitchen sink inbox", INBOX.name());
	}

	@Test
	void holdsNothingForAUserByDefault() {
		assertEquals(0, INBOX.count(alice));
		assertEquals(List.of(), INBOX.items(alice, new InboxPage(0, 20)));
	}

	@Test
	void fillGivesThatUserTheItemsInOrder() {
		List<InboxItem> items = items("a", "b", "c");

		INBOX.fill(alice, items);

		assertEquals(3, INBOX.count(alice));
		assertEquals(items, INBOX.items(alice, new InboxPage(0, 20)));
		assertEquals(0, INBOX.count(bob), "another user holds nothing");
	}

	@Test
	void fillReplacesTheItemsAndKeepsACopy() {
		INBOX.fill(alice, items("a", "b", "c"));
		List<InboxItem> items = new ArrayList<>(items("d"));

		INBOX.fill(alice, items);
		items.add(item("e"));

		assertEquals(items("d"), INBOX.items(alice, new InboxPage(0, 20)), "the earlier items are gone, and a later change to the list is not seen");
	}

	@Test
	void itemsAreAPageByOffsetAndLimit() {
		INBOX.fill(alice, items("a", "b", "c", "d", "e"));

		assertEquals(items("a", "b"), INBOX.items(alice, new InboxPage(0, 2)));
		assertEquals(items("c", "d"), INBOX.items(alice, new InboxPage(2, 2)));
		assertEquals(items("e"), INBOX.items(alice, new InboxPage(4, 2)), "the last page is short");
		assertEquals(List.of(), INBOX.items(alice, new InboxPage(5, 2)), "an offset at the end gives no items");
		assertEquals(List.of(), INBOX.items(alice, new InboxPage(1_000, 2)), "an offset past the end gives no items");
		assertEquals(items("b", "c", "d", "e"), INBOX.items(alice, new InboxPage(1, Integer.MAX_VALUE)), "a limit that would overflow");
	}

	@Test
	void failBreaksThatUsersInboxOnlyAndKeepsTheirItems() {
		INBOX.fill(alice, items("a", "b"));
		INBOX.fill(bob, items("c"));

		INBOX.fail(alice);

		assertThrows(IllegalStateException.class, () -> INBOX.count(alice));
		InboxPage page = new InboxPage(0, 20);
		assertThrows(IllegalStateException.class, () -> INBOX.items(alice, page));
		assertEquals(1, INBOX.count(bob), "another user's inbox still works");

		INBOX.fill(alice, items("d"));
		assertThrows(IllegalStateException.class, () -> INBOX.count(alice), "a fill does not mend it");
	}

	@Test
	void failOfAUserWithNoItemsBreaksTheirInbox() {
		INBOX.fail(alice);

		assertThrows(IllegalStateException.class, () -> INBOX.count(alice));
	}

	@Test
	void clearEmptiesAndMendsTheUsersInbox() {
		INBOX.fill(alice, items("a", "b"));
		INBOX.fail(alice);
		INBOX.fill(bob, items("c"));

		INBOX.clear(alice);

		assertEquals(0, INBOX.count(alice));
		assertEquals(List.of(), INBOX.items(alice, new InboxPage(0, 20)));
		assertEquals(1, INBOX.count(bob), "another user's items are kept");
	}

	/**
	 * Makes a user, in memory only.
	 */
	private static User user() {
		UserImpl result = new UserImpl();
		result.setName("someone");
		result.setId(UUID.randomUUID().toString());
		return result;
	}

	/**
	 * Makes an item for each id.
	 */
	private static List<InboxItem> items(String... ids) {
		List<InboxItem> result = new ArrayList<>(ids.length);
		for (String id : ids) {
			result.add(item(id));
		}
		return result;
	}

	/**
	 * Makes an item, equal to any other made with the same id.
	 */
	private static InboxItem item(String id) {
		return new InboxItem(id, "Task " + id, null, null, InboxLink.list("admin", "Contact"));
	}
}
