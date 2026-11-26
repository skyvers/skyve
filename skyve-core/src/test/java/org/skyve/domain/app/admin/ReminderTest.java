package org.skyve.domain.app.admin;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import org.junit.jupiter.api.Test;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

/**
 * Tests the creation of new {@link Reminder}s.
 */
class ReminderTest {
	@Test
	@SuppressWarnings("static-method")
	void newInstanceCreatesTheAdminReminderForTheUser() throws Exception {
		User user = mock(User.class);
		Reminder reminder = mock(Reminder.class);
		Document document = mockDocument(user);
		when(document.newInstance(user)).thenReturn(reminder);

		assertSame(reminder, Reminder.newInstance(user));
	}

	@Test
	@SuppressWarnings("static-method")
	void newInstanceWithNoUserUsesTheCurrentUser() throws Exception {
		User user = mock(User.class);
		Reminder reminder = mock(Reminder.class);
		Document document = mockDocument(user);
		when(document.newInstance(user)).thenReturn(reminder);
		AbstractPersistence persistence = mock(AbstractPersistence.class, withSettings().defaultAnswer(CALLS_REAL_METHODS));
		persistence.setUser(user);
		persistence.setForThread();
		try {
			assertSame(reminder, Reminder.newInstance());
		}
		finally {
			NotificationTest.clearThreadPersistence();
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void newInstanceWrapsAFailureInADomainException() throws Exception {
		User user = mock(User.class);
		Document document = mockDocument(user);
		IllegalStateException cause = new IllegalStateException("no domain class");
		when(document.newInstance(user)).thenThrow(cause);

		DomainException e = assertThrows(DomainException.class, () -> Reminder.newInstance(user));
		assertEquals("Could not instantiate a new Reminder", e.getMessage());
		assertSame(cause, e.getCause());
	}

	/**
	 * Gives the user a customer whose admin module has the Reminder document, and returns that document.
	 */
	private static Document mockDocument(User user) {
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		Document result = mock(Document.class);
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule(AppConstants.ADMIN_MODULE_NAME)).thenReturn(module);
		when(module.getDocument(customer, AppConstants.REMINDER_DOCUMENT_NAME)).thenReturn(result);
		return result;
	}
}
