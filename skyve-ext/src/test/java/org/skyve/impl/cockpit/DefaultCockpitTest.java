package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;

/**
 * Tests how the default cockpit shortens text to fit its fields and what it refuses before any query; its persistence
 * is tested by H2 tests in skyve-war.
 */
@SuppressWarnings("static-method")
class DefaultCockpitTest {
	@Test
	void textThatFitsIsKeptAsItIs() {
		assertEquals("12345", DefaultCockpit.shorten("12345", 5));
		assertNull(DefaultCockpit.shorten(null, 5));
	}

	@Test
	void textThatIsTooLongIsShortenedToTheLengthWithAnEllipsis() {
		assertEquals("1234…", DefaultCockpit.shorten("123456", 5));
	}

	@Test
	void theLengthIsTheOneTheDocumentDeclares() {
		Text title = new Text();
		title.setLength(200);
		Document document = mock(Document.class);
		when(document.getAttribute("title")).thenReturn(title);

		assertEquals(200, DefaultCockpit.length(document, "title"));
	}

	/**
	 * A customer's override of the document that renames or retypes a shortened attribute fails loudly, rather than
	 * turning the shortening off.
	 */
	@Test
	void anAttributeTheDocumentLacksOrThatHasNoLengthFailsLoudly() {
		Document document = mock(Document.class);
		when(document.getOwningModuleName()).thenReturn("admin");
		when(document.getName()).thenReturn("Notification");
		Attribute kind = mock(Attribute.class);
		when(document.getAttribute("kind")).thenReturn(kind);

		IllegalStateException missing = assertThrows(IllegalStateException.class, () -> DefaultCockpit.length(document, "title"));
		IllegalStateException noLength = assertThrows(IllegalStateException.class, () -> DefaultCockpit.length(document, "kind"));

		assertEquals("admin.Notification has no text attribute title", missing.getMessage());
		assertEquals("admin.Notification has no text attribute kind", noLength.getMessage());
	}

	@Test
	void aPageAfterANotificationNeedsBothItsCreatedTimeAndItsId() {
		DefaultCockpit cockpit = new DefaultCockpit();
		User user = mock(User.class);
		Timestamp time = new Timestamp();

		assertThrows(IllegalArgumentException.class, () -> cockpit.getNotifications(user, time, null, 5));
		assertThrows(IllegalArgumentException.class, () -> cockpit.getNotifications(user, null, "n1", 5));
	}
}
