package org.skyve.domain.app.admin;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.lang.reflect.Field;
import java.util.List;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

/**
 * Tests the {@link Notification} kinds and the creation of new notifications.
 */
class NotificationTest {
	@Test
	@SuppressWarnings("static-method")
	void kindCodesAreThePersistedNames() {
		assertEquals(List.of("mention", "message", "inbox", "reminder", "system"),
						Stream.of(Kind.values()).map(Kind::toCode).toList());
	}

	@Test
	@SuppressWarnings("static-method")
	void kindFromCodeFindsEachKindAndNullForAnUnknownCode() {
		for (Kind kind : Kind.values()) {
			assertSame(kind, Kind.fromCode(kind.toCode()));
		}
		assertNull(Kind.fromCode("unknown"));
		assertNull(Kind.fromCode(null));
	}

	@Test
	@SuppressWarnings("static-method")
	void kindDescriptionsAreI18nKeys() {
		// no bundle is loaded in skyve-core, so the description is the key
		assertEquals("admin.notification.kind.mention", Kind.mention.toLocalisedDescription());
		assertSame(Kind.system, Kind.fromLocalisedDescription(Kind.system.toLocalisedDescription()));
		assertNull(Kind.fromLocalisedDescription("no such description"));
	}

	@Test
	@SuppressWarnings("static-method")
	void kindDomainValuesListEveryKindInOrder() {
		List<DomainValue> values = Kind.toDomainValues();
		assertEquals(5, values.size());
		assertSame(Kind.reminder.toDomainValue(), values.get(3));
		assertEquals("reminder", values.get(3).getCode());
	}

	@Test
	@SuppressWarnings("static-method")
	void newInstanceCreatesTheAdminNotificationForTheUser() throws Exception {
		User user = mock(User.class);
		Notification notification = mock(Notification.class);
		Document document = mockDocument(user);
		when(document.newInstance(user)).thenReturn(notification);

		assertSame(notification, Notification.newInstance(user));
	}

	@Test
	@SuppressWarnings("static-method")
	void newInstanceWithNoUserUsesTheCurrentUser() throws Exception {
		User user = mock(User.class);
		Notification notification = mock(Notification.class);
		Document document = mockDocument(user);
		when(document.newInstance(user)).thenReturn(notification);
		AbstractPersistence persistence = mock(AbstractPersistence.class, withSettings().defaultAnswer(CALLS_REAL_METHODS));
		persistence.setUser(user);
		persistence.setForThread();
		try {
			assertSame(notification, Notification.newInstance());
		}
		finally {
			clearThreadPersistence();
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void newInstanceWrapsAFailureInADomainException() throws Exception {
		User user = mock(User.class);
		Document document = mockDocument(user);
		IllegalStateException cause = new IllegalStateException("no domain class");
		when(document.newInstance(user)).thenThrow(cause);

		DomainException e = assertThrows(DomainException.class, () -> Notification.newInstance(user));
		assertEquals("Could not instantiate a new Notification", e.getMessage());
		assertSame(cause, e.getCause());
	}

	/**
	 * Gives the user a customer whose admin module has the Notification document, and returns that document.
	 */
	private static Document mockDocument(User user) {
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		Document result = mock(Document.class);
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule(AppConstants.ADMIN_MODULE_NAME)).thenReturn(module);
		when(module.getDocument(customer, AppConstants.NOTIFICATION_DOCUMENT_NAME)).thenReturn(result);
		return result;
	}

	@SuppressWarnings({"unchecked", "java:S3011"}) // Test cleanup must access the framework-owned thread-local
	static void clearThreadPersistence() throws ReflectiveOperationException {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		((ThreadLocal<AbstractPersistence>) field.get(null)).remove();
	}
}
