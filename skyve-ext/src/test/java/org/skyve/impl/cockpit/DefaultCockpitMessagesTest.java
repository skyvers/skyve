package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.app.admin.MessageThread;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

/**
 * Tests the stubs that stand for the messaging service, message auditing and the merged read until they are built:
 * the default cockpit returns the messaging stub, every call of it throws {@link UnsupportedOperationException} except
 * {@code audit}, which returns the audit stub for its auditor with the default store, and every read of those throws
 * too. S10 owns this test once S10a has merged, and replaces it as it builds the service.
 */
@SuppressWarnings("static-method")
class DefaultCockpitMessagesTest {
	private static final String ID = "t1";

	@Test
	void theDefaultCockpitsMessagesAreTheStub() {
		assertInstanceOf(DefaultCockpitMessages.class, new DefaultCockpit().messages());
	}

	@Test
	void everyCallOfTheMessagingStubThrows() {
		CockpitMessages messages = new DefaultCockpit().messages();
		User user = mock(User.class);
		Timestamp now = new Timestamp();
		CockpitMessages.RecordReference contact = new CockpitMessages.RecordReference("admin", "Contact", "c1");
		List<String> ids = List.of("u2");

		List<Executable> calls = List.of(() -> messages.countUnreadMessages(user),
											() -> messages.threads(user, "q", now, ID, 30),
											() -> messages.thread(user, ID),
											() -> messages.recordThread(user, contact),
											() -> messages.createThread(user, MessageThread.Kind.channel, "Team", ids),
											() -> messages.messages(user, ID, now, "m1", 30),
											() -> messages.markRead(user, ID),
											() -> messages.post(user, ID, null, "Hello", ids, contact),
											() -> messages.edit(user, "m1", "Hello again"),
											() -> messages.delete(user, "m1"),
											() -> messages.settings(user, ID, Boolean.TRUE, null),
											() -> messages.join(user, ID),
											() -> messages.leave(user, ID),
											() -> messages.members(user, ID),
											() -> messages.changeMembers(user, ID, ids, List.of()),
											() -> messages.handOver(user, ID, "u2"),
											() -> messages.users(user, "al", ID, null),
											() -> messages.preferences(user),
											() -> messages.changePreferences(user, false));

		assertEquals(19, calls.size(), "every call but audit");
		assertAll(calls.stream().map(call -> () -> assertThrows(UnsupportedOperationException.class, call)));
	}

	@Test
	void auditGivesTheAuditStubForItsAuditorAndEveryReadThrows() {
		User auditor = mock(User.class);
		MessageAuditService.Criteria criteria = new MessageAuditService.Criteria("u1", "u2", ID, null, new Timestamp(), "invoice");

		MessageAuditService audit = new DefaultCockpit().messages().audit(auditor);

		MessageAuditServiceImpl impl = assertInstanceOf(MessageAuditServiceImpl.class, audit);
		assertSame(auditor, impl.auditor);
		assertInstanceOf(DefaultMessageStore.class, impl.store, "it reads through the default store");
		assertThrows(UnsupportedOperationException.class, () -> audit.search(criteria, null, null, 30));
		assertThrows(UnsupportedOperationException.class, () -> audit.openThread(ID, null, null, 30));
	}

	@Test
	void everyReadOfTheStoreStubThrows() {
		MessageStore store = new DefaultMessageStore();
		MessageAuditService.Criteria criteria = new MessageAuditService.Criteria(null, null, ID, null, null, null);

		assertThrows(UnsupportedOperationException.class, () -> store.page("demo", ID, null, null, 31));
		assertThrows(UnsupportedOperationException.class, () -> store.search("demo", criteria, null, null, 31));
	}
}
