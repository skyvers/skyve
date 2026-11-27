package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import java.util.function.Supplier;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Message;
import modules.admin.domain.MessageThreadMember;
import util.AbstractH2Test;

/**
 * Tests the database side of {@link DefaultMessageStore} over H2, where no archive is configured: a thread's pages are
 * newest first and continue strictly after the last row shown, also through a run of equal created times longer than a
 * page; only the customer's rows are read, whatever the thread id; and the auditors' search narrows by each criterion.
 * The H2 base sets no {@code UtilImpl.CUSTOMER}, so the customer filter is on. The archive side is
 * {@code MessageArchiveH2Test}'s.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class MessageStoreH2Test extends AbstractH2Test {
	private static final String OTHER_CUSTOMER = "test2";

	private final DefaultMessageStore store = new DefaultMessageStore();

	@Test
	void aThreadPagesNewestFirstThroughARunOfEqualTimesLongerThanAPage() {
		String threadId = id();
		Timestamp tied = minutesAgo(10);
		List<String> expected = new ArrayList<>();
		expected.add(message(threadId, "author", "newest", minutesAgo(1)).getBizId());
		List<Message> sameSecond = new ArrayList<>();
		for (int i = 0; i < 7; i++) {
			sameSecond.add(message(threadId, "author", "tied " + i, tied));
		}
		sameSecond.sort((a, b) -> b.getBizId().compareTo(a.getBizId()));
		for (Message message : sameSecond) {
			expected.add(message.getBizId());
		}
		expected.add(message(threadId, "author", "oldest", minutesAgo(20)).getBizId());
		message(id(), "author", "another thread", minutesAgo(5));

		List<String> paged = new ArrayList<>();
		List<MessageRow> page = store.page(CUSTOMER, threadId, null, null, 3);
		while (! page.isEmpty()) {
			assertTrue(page.size() <= 3);
			for (MessageRow row : page) {
				paged.add(row.bizId());
			}
			MessageRow last = page.get(page.size() - 1);
			page = store.page(CUSTOMER, threadId, last.createdTime(), last.bizId(), 3);
		}

		assertEquals(expected, paged, "every message once, in (created, bizId) order, descending");
	}

	/**
	 * A page continues after the last row shown whatever the case of the id the client sends, as the archive's terms
	 * are lower case.
	 */
	@Test
	void aPageContinuesAfterTheSameRowWhateverTheCaseOfItsId() {
		String threadId = id();
		Timestamp tied = minutesAgo(10);
		List<String> ids = new ArrayList<>();
		for (int i = 0; i < 3; i++) {
			ids.add(message(threadId, "author", "tied " + i, tied).getBizId());
		}
		ids.sort((a, b) -> b.compareTo(a));
		String first = ids.get(0);

		List<String> lower = store.page(CUSTOMER, threadId, tied, first, 10).stream().map(MessageRow::bizId).toList();
		List<String> upper = store.page(CUSTOMER, threadId, tied, first.toUpperCase(java.util.Locale.ROOT), 10).stream().map(MessageRow::bizId).toList();

		assertEquals(ids.subList(1, 3), lower);
		assertEquals(lower, upper);
	}

	@Test
	void aRowHoldsTheMessagesFieldsAndWhetherItWasExported() {
		String threadId = id();
		Message unsaved = message(threadId, "author1", "Hello *there*", minutesAgo(3));
		unsaved.setAuthorName("Alice Author");
		unsaved.setMentionedUserIds("u1,u2");
		unsaved.setAboutModuleName("admin");
		unsaved.setAboutDocumentName("Contact");
		unsaved.setAboutBizId("c1");
		unsaved.setAboutBizKey("Contact 1");
		unsaved.setEditedTime(minutesAgo(2));
		unsaved.setArchiveTimestamp(minutesAgo(1));
		Message message = CORE.getPersistence().save(unsaved);

		MessageRow row = store.page(CUSTOMER, threadId, null, null, 10).get(0);

		assertAll(() -> assertEquals(message.getBizId(), row.bizId()),
					() -> assertEquals(threadId, row.threadId()),
					() -> assertEquals("author1", row.authorUserId()),
					() -> assertEquals("Alice Author", row.authorName()),
					() -> assertEquals("Hello *there*", row.text()),
					() -> assertEquals("u1,u2", row.mentionedUserIds()),
					() -> assertEquals("admin", row.aboutModuleName()),
					() -> assertEquals("Contact", row.aboutDocumentName()),
					() -> assertEquals("c1", row.aboutBizId()),
					() -> assertEquals("Contact 1", row.aboutBizKey()),
					() -> assertEquals(message.getCreatedTime(), row.createdTime()),
					() -> assertEquals(message.getEditedTime(), row.editedTime()),
					() -> assertTrue(row.archived(), "a row with an archive timestamp was exported"),
					() -> assertNull(row.deletedByUserId(), "no overlay"),
					() -> assertNull(row.deletedByName()),
					() -> assertNull(row.deletedTime()));
	}

	@Test
	void anotherCustomersThreadIdReadsNothing() {
		String threadId = id();
		Message theirs = runAs(OTHER_CUSTOMER, () -> message(threadId, "author", "Theirs", minutesAgo(1)));
		assertEquals(OTHER_CUSTOMER, theirs.getBizCustomer());

		assertEquals(List.of(), store.page(CUSTOMER, threadId, null, null, 10));
		assertEquals(List.of(), store.search(CUSTOMER, new MessageAuditService.Criteria(null, null, threadId, null, null, null), null, null, 10));
		assertNull(DefaultMessageStore.find(CUSTOMER, theirs.getBizId(), "author"));
		// as the store reads on the persistence, whose user is of the customer it reads
		assertEquals(1, runAs(OTHER_CUSTOMER, () -> store.page(OTHER_CUSTOMER, threadId, null, null, 10)).size(), "its own customer reads it");
	}

	@Test
	void findReadsOneDatabaseMessageOfTheCustomerWhoeverAsks() {
		Message message = message(id(), "author", "Found", minutesAgo(1));

		MessageRow row = DefaultMessageStore.find(CUSTOMER, message.getBizId(), "someone else");

		assertNotNull(row);
		assertEquals("Found", row.text());
		assertFalse(row.archived());
		assertNull(DefaultMessageStore.find(CUSTOMER, id(), "author"));
	}

	@Test
	void theSearchNarrowsByEachCriterion() {
		String thread1 = id();
		String thread2 = id();
		Timestamp twenty = minutesAgo(20);
		Message byAlice = message(thread1, "alice", "Invoice 100% paid_now", new Timestamp(twenty.getTime() - 600_000L));
		Message byBob = message(thread1, "bob", "Lunch?", twenty);
		Message elsewhere = message(thread2, "alice", "Another invoice", new Timestamp(twenty.getTime() + 600_000L));
		member(thread2, "carol");

		assertAll(() -> assertEquals(ids(elsewhere, byBob, byAlice), search(new MessageAuditService.Criteria(null, null, null, null, null, null))),
					() -> assertEquals(ids(elsewhere, byAlice), search(new MessageAuditService.Criteria("alice", null, null, null, null, null))),
					() -> assertEquals(ids(elsewhere), search(new MessageAuditService.Criteria(null, "carol", null, null, null, null))),
					() -> assertEquals(List.of(), search(new MessageAuditService.Criteria(null, "nobody", null, null, null, null))),
					() -> assertEquals(ids(byBob, byAlice), search(new MessageAuditService.Criteria(null, null, thread1, null, null, null))),
					() -> assertEquals(ids(elsewhere, byBob), search(new MessageAuditService.Criteria(null, null, null, twenty, null, null))),
					() -> assertEquals(ids(byBob, byAlice), search(new MessageAuditService.Criteria(null, null, null, null, twenty, null))),
					() -> assertEquals(ids(elsewhere, byAlice), search(new MessageAuditService.Criteria(null, null, null, null, null, "INVOICE"))),
					// % and _ are matched as typed, not as wildcards
					() -> assertEquals(ids(byAlice), search(new MessageAuditService.Criteria(null, null, null, null, null, "100% paid_"))),
					() -> assertEquals(List.of(), search(new MessageAuditService.Criteria(null, null, null, null, null, "100%%"))),
					() -> assertEquals(ids(elsewhere, byBob, byAlice), search(new MessageAuditService.Criteria(null, null, null, null, null, "  "))),
					() -> assertEquals(ids(byAlice), search(new MessageAuditService.Criteria("alice", null, thread1, null, new Timestamp(twenty.getTime() - 300_000L), "paid"))));
	}

	@Test
	void theSearchPagesAfterTheLastRowShown() {
		Message newest = message(id(), "alice", "one", minutesAgo(1));
		Message middle = message(id(), "alice", "two", minutesAgo(2));
		Message oldest = message(id(), "alice", "three", minutesAgo(3));
		MessageAuditService.Criteria all = new MessageAuditService.Criteria("alice", null, null, null, null, null);

		List<MessageRow> first = store.search(CUSTOMER, all, null, null, 2);
		MessageRow last = first.get(1);
		List<MessageRow> second = store.search(CUSTOMER, all, last.createdTime(), last.bizId(), 2);

		assertEquals(List.of(newest.getBizId(), middle.getBizId()), first.stream().map(MessageRow::bizId).toList());
		assertEquals(List.of(oldest.getBizId()), second.stream().map(MessageRow::bizId).toList());
	}

	@Test
	void aPageNeedsBothOrNeitherOfItsKeysAndALimitOfAtLeastOne() {
		MessageAuditService.Criteria none = new MessageAuditService.Criteria(null, null, null, null, null, null);
		Timestamp now = new Timestamp();

		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> store.page(CUSTOMER, "t", now, null, 1)),
					() -> assertThrows(IllegalArgumentException.class, () -> store.page(CUSTOMER, "t", null, "m", 1)),
					() -> assertThrows(IllegalArgumentException.class, () -> store.page(CUSTOMER, "t", null, null, 0)),
					() -> assertThrows(IllegalArgumentException.class, () -> store.search(CUSTOMER, none, now, null, 1)),
					() -> assertThrows(IllegalArgumentException.class, () -> store.search(CUSTOMER, none, null, null, 0)));
	}

	@Test
	void aContainsPatternEscapesItsWildcardsAndEscape() {
		assertEquals("%a!%b!_c!!d%", DefaultMessageStore.likeContaining("A%b_C!d"));
	}

	private List<String> search(MessageAuditService.Criteria criteria) {
		return store.search(CUSTOMER, criteria, null, null, 10).stream().map(MessageRow::bizId).toList();
	}

	private static List<String> ids(Message... messages) {
		List<String> result = new ArrayList<>(messages.length);
		for (Message message : messages) {
			result.add(message.getBizId());
		}
		return result;
	}

	/**
	 * Saves a message of a thread in the persistence user's customer.
	 */
	private static Message message(String threadId, String authorUserId, String text, Timestamp created) {
		Message result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE);
		result.setThreadId(threadId);
		result.setAuthorUserId(authorUserId);
		result.setText(text);
		result.setMentionedUserIds(null);
		result.setAboutModuleName(null);
		result.setAboutDocumentName(null);
		result.setAboutBizId(null);
		result.setAboutBizKey(null);
		result.setCreatedTime(created);
		result.setEditedTime(null);
		result.setArchiveTimestamp(null);
		result.setArchiveFilename(null);
		return CORE.getPersistence().save(result);
	}

	private static void member(String threadId, String userId) {
		MessageThreadMember result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_THREAD_MEMBER);
		result.setThreadId(threadId);
		result.setUserId(userId);
		CORE.getPersistence().save(result);
	}

	private static String id() {
		return UUID.randomUUID().toString();
	}

	private static Timestamp minutesAgo(long minutes) {
		return new Timestamp(System.currentTimeMillis() - (minutes * 60_000L));
	}

	/**
	 * Does some work as a super user of another customer, then goes back to the persistence's user.
	 */
	private static <T> T runAs(String customerName, Supplier<T> work) {
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = persistence.getUser();
		SuperUser other = new SuperUser();
		other.setCustomerName(customerName);
		other.setName(USER);
		other.setId(USER);
		persistence.setUser(other);
		try {
			return work.get();
		}
		finally {
			persistence.setUser(user);
		}
	}
}
