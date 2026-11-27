package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;

import java.lang.reflect.Field;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

/**
 * Tests what {@link DefaultCockpitMessages} decides before it reads anything: the default cockpit's messages are it,
 * {@code audit} gives the audit service for its auditor with the default store, and a page that names only one of its
 * keys, or asks for a size outside 1 to {@link MessageLimits#MAX_PAGE_SIZE}, is a programming error (the servlet
 * refuses a bad page itself). The calls' rules are tested over H2 in skyve-war ({@code CockpitMessagesH2Test}).
 */
@SuppressWarnings("static-method")
class DefaultCockpitMessagesTest {
	private static final String ID = "t1";

	@Test
	void theDefaultCockpitsMessagesAreTheMessagingService() {
		assertInstanceOf(DefaultCockpitMessages.class, new DefaultCockpit().messages());
	}

	@Test
	void auditGivesTheAuditServiceForItsAuditorWithTheDefaultStore() throws ReflectiveOperationException {
		User auditor = mock(User.class);

		MessageAuditService audit = new DefaultCockpit().messages().audit(auditor);

		MessageAuditServiceImpl impl = assertInstanceOf(MessageAuditServiceImpl.class, audit);
		assertSame(auditor, field(impl, "auditor"));
		assertInstanceOf(DefaultMessageStore.class, field(impl, "store"), "it reads through the default store");
	}

	/**
	 * Reads a private field of the audit service, which keeps its auditor and store to itself.
	 */
	private static Object field(MessageAuditServiceImpl impl, String name) throws ReflectiveOperationException {
		Field field = MessageAuditServiceImpl.class.getDeclaredField(name);
		field.setAccessible(true);
		return field.get(impl);
	}

	@Test
	void aPageWithOneKeyOrALimitOutOfRangeIsRefusedBeforeAnythingIsRead() {
		CockpitMessages messages = new DefaultCockpit().messages();
		User user = mock(User.class);
		Timestamp now = new Timestamp();

		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> messages.threads(user, null, now, null, 30)),
					() -> assertThrows(IllegalArgumentException.class, () -> messages.threads(user, null, null, ID, 30)),
					() -> assertThrows(IllegalArgumentException.class, () -> messages.threads(user, null, null, null, 0)),
					() -> assertThrows(IllegalArgumentException.class, () -> messages.threads(user, null, null, null, MessageLimits.MAX_PAGE_SIZE + 1)),
					() -> assertThrows(IllegalArgumentException.class, () -> messages.messages(user, ID, now, null, 30)),
					() -> assertThrows(IllegalArgumentException.class, () -> messages.messages(user, ID, null, "m1", 30)),
					() -> assertThrows(IllegalArgumentException.class, () -> messages.messages(user, ID, null, null, 0)),
					() -> assertThrows(IllegalArgumentException.class, () -> messages.messages(user, ID, null, null, MessageLimits.MAX_PAGE_SIZE + 1)));
	}
}
