package org.skyve.domain.messages;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.Date;
import java.util.HashMap;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.messages.OptimisticLockException.OperationType;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.model.document.field.TextFormat;
import org.skyve.impl.util.ValidationUtil;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Group.GroupExtension;
import modules.admin.domain.AdminDocument;
import util.AbstractH2Test;

/**
 * Error messages are shown as markup, so Skyve's own messages escape a value the user typed in them: the values are
 * HTML-escaped (so {@code <b>} shows as text) and the rest of the message is as it was. These need the i18n bundle,
 * which only skyve-war has, and the uniqueness message needs the admin module's metadata.
 */
class UserDataInMessagesH2Test extends AbstractH2Test {
	private static final String TYPED = "<b>typed</b>";
	private static final String ESCAPED = "&lt;b&gt;typed&lt;/b&gt;";

	@Test
	@SuppressWarnings("static-method")
	void aReferentialConstraintMessageEscapesTheBizKeyButTheLoggedMessageDoesNot() {
		ReferentialConstraintViolationException e = new ReferentialConstraintViolationException("Invoice", TYPED, "Line");

		assertEquals("Cannot delete Invoice \"" + ESCAPED + "\" as it is referenced by a/an Line.", e.getMessages().get(0).getText());
		assertEquals("Cannot delete Invoice \"" + TYPED + "\" as it is referenced by a/an Line.", e.getMessage());
	}

	@Test
	@SuppressWarnings("static-method")
	void anOptimisticLockMessageEscapesTheOtherUsersName() {
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		Converter<org.skyve.domain.types.Timestamp> converter = mock(Converter.class);
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getDefaultTimestampConverter()).thenReturn(converter);
		when(converter.toDisplayValue(any())).thenReturn("10:00");
		OptimisticLock lock = new OptimisticLock(TYPED, new Date());

		String update = new OptimisticLockException(user, OperationType.update, lock).getMessages().get(0).getText();
		String delete = new OptimisticLockException(user, OperationType.delete, lock).getMessages().get(0).getText();

		assertTrue(update.startsWith("Failed to update this information as it was updated by user " + ESCAPED + " at 10:00 "), update);
		assertTrue(delete.startsWith("Failed to delete this information as it was updated by user " + ESCAPED + " at 10:00 "), delete);
	}

	@Test
	@SuppressWarnings("static-method")
	void aFormatMessageEscapesTheTypedValue() {
		Text text = mock(Text.class);
		when(text.getAttributeType()).thenReturn(AttributeType.text);
		when(text.getName()).thenReturn("code");
		when(text.getLocalisedDisplayName()).thenReturn("Code");
		// a mock's length is 0, and not required is its default
		doReturn(Integer.valueOf(Integer.MAX_VALUE)).when(text).getLength();
		TextFormat format = new TextFormat();
		format.setMask("###");
		when(text.getFormat()).thenReturn(format);
		Map<String, Object> properties = new HashMap<>();
		properties.put("code", TYPED);
		ValidationException e = new ValidationException();

		ValidationUtil.validateBeanPropertyAgainstAttribute(CORE.getUser(), text, new DynamicBean("admin", "Contact", properties), e);

		assertEquals("Code value " + ESCAPED + " does not match the format ### (A = alphanumeric, L = alpha, # = numeric).",
						e.getMessages().get(0).getText());
	}

	@Test
	@SuppressWarnings({"static-method", "java:S1854"}) // the saved group is not read again
	void anAdminUniquenessMessageEscapesTheTypedName() {
		Persistence p = CORE.getPersistence();
		DataBuilder db = new DataBuilder().fixture(FixtureType.crud);
		GroupExtension first = db.build(AdminDocument.GROUP);
		first.setName(TYPED);
		first = p.save(first);
		GroupExtension second = db.build(AdminDocument.GROUP);
		second.setName(TYPED);

		UniqueConstraintViolationException e = assertThrows(UniqueConstraintViolationException.class, () -> p.save(second));

		assertEquals("The group " + ESCAPED + " already exists.", e.getMessages().get(0).getText());
	}
}
