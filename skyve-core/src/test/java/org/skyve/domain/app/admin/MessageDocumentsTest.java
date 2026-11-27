package org.skyve.domain.app.admin;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.function.Function;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.MessageAuditLog.Action;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.domain.messages.DomainException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

/**
 * Tests the messaging documents' interfaces: the creation of each new bean, and the {@link MessageThread} kinds and
 * {@link MessageAuditLog} actions.
 */
class MessageDocumentsTest {
	/**
	 * Each interface's {@code newInstance}, with the document name it looks up and the type it returns.
	 */
	private record Case(String documentName, Class<? extends PersistentBean> type, Function<User, PersistentBean> newInstance) {
	}

	private static final List<Case> CASES = List.of(
			new Case(AppConstants.MESSAGE_THREAD_DOCUMENT_NAME, MessageThread.class, MessageThread::newInstance),
			new Case(AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME, MessageThreadMember.class, MessageThreadMember::newInstance),
			new Case(AppConstants.MESSAGE_DOCUMENT_NAME, Message.class, Message::newInstance),
			new Case(AppConstants.MESSAGE_DELETION_DOCUMENT_NAME, MessageDeletion.class, MessageDeletion::newInstance),
			new Case(AppConstants.MESSAGE_AUDIT_LOG_DOCUMENT_NAME, MessageAuditLog.class, MessageAuditLog::newInstance));

	@Test
	@SuppressWarnings("static-method")
	void theDocumentNamesAreTheAdminDocuments() {
		assertEquals(List.of("MessageThread", "MessageThreadMember", "Message", "MessageDeletion", "MessageAuditLog"),
						CASES.stream().map(Case::documentName).toList());
	}

	@Test
	@SuppressWarnings("static-method")
	void newInstanceCreatesTheAdminDocumentForTheUser() {
		assertAll(CASES.stream().map(c -> (Executable) () -> {
			User user = mock(User.class);
			PersistentBean bean = mock(c.type());
			Document document = mockDocument(user, c.documentName());
			when(document.newInstance(user)).thenReturn(bean);

			assertSame(bean, c.newInstance().apply(user), c.documentName());
		}));
	}

	@Test
	@SuppressWarnings("static-method")
	void newInstanceWrapsAFailureInADomainException() {
		assertAll(CASES.stream().map(c -> (Executable) () -> {
			User user = mock(User.class);
			Document document = mockDocument(user, c.documentName());
			IllegalStateException cause = new IllegalStateException("no domain class");
			when(document.newInstance(user)).thenThrow(cause);

			Function<User, PersistentBean> newInstance = c.newInstance();
			DomainException e = assertThrows(DomainException.class, () -> newInstance.apply(user), c.documentName());
			assertEquals("Could not instantiate a new " + c.documentName(), e.getMessage());
			assertSame(cause, e.getCause(), c.documentName());
		}));
	}

	@Test
	@SuppressWarnings("static-method")
	void kindCodesAreThePersistedNames() {
		assertEquals(List.of("direct", "channel", "record"), Stream.of(Kind.values()).map(Kind::toCode).toList());
	}

	@Test
	@SuppressWarnings("static-method")
	void kindFromCodeAndDescriptionFindEachKindAndNullForAnUnknownOne() {
		for (Kind kind : Kind.values()) {
			assertSame(kind, Kind.fromCode(kind.toCode()));
			assertSame(kind, Kind.fromLocalisedDescription(kind.toLocalisedDescription()));
		}
		assertNull(Kind.fromCode("unknown"));
		assertNull(Kind.fromCode(null));
		assertNull(Kind.fromLocalisedDescription("no such description"));
		// no bundle is loaded in skyve-core, so the description is the key
		assertEquals("admin.messageThread.kind.channel", Kind.channel.toLocalisedDescription());
	}

	@Test
	@SuppressWarnings("static-method")
	void kindDomainValuesListEveryKindInOrder() {
		List<DomainValue> values = Kind.toDomainValues();
		assertEquals(3, values.size());
		assertSame(Kind.record.toDomainValue(), values.get(2));
		assertEquals("record", values.get(2).getCode());
	}

	@Test
	@SuppressWarnings("static-method")
	void actionCodesAreThePersistedNames() {
		assertEquals(List.of("search", "openThread"), Stream.of(Action.values()).map(Action::toCode).toList());
	}

	@Test
	@SuppressWarnings("static-method")
	void actionFromCodeAndDescriptionFindEachActionAndNullForAnUnknownOne() {
		for (Action action : Action.values()) {
			assertSame(action, Action.fromCode(action.toCode()));
			assertSame(action, Action.fromLocalisedDescription(action.toLocalisedDescription()));
		}
		assertNull(Action.fromCode("unknown"));
		assertNull(Action.fromCode(null));
		assertNull(Action.fromLocalisedDescription("no such description"));
		assertEquals("admin.messageAuditLog.action.openThread", Action.openThread.toLocalisedDescription());
	}

	@Test
	@SuppressWarnings("static-method")
	void actionDomainValuesListEveryActionInOrder() {
		List<DomainValue> values = Action.toDomainValues();
		assertEquals(2, values.size());
		assertSame(Action.openThread.toDomainValue(), values.get(1));
		assertEquals("openThread", values.get(1).getCode());
	}

	/**
	 * Gives the user a customer whose admin module has the named document, and returns that document.
	 */
	private static Document mockDocument(User user, String documentName) {
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		Document result = mock(Document.class);
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule(AppConstants.ADMIN_MODULE_NAME)).thenReturn(module);
		when(module.getDocument(customer, documentName)).thenReturn(result);
		return result;
	}
}
