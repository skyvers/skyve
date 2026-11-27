package modules.admin.Message.job.support;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;

import org.apache.lucene.document.Document;
import org.apache.lucene.util.BytesRef;
import org.junit.jupiter.api.Test;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.MessageLimits;
import org.skyve.persistence.DocumentFilter;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Message;

/**
 * Tests {@link MessageDocumentConverter}: it handles {@code admin.Message} alone, indexes the fields the cockpit's
 * merged read and the auditors' search use (the customer among them, as the index is shared), with sort fields for the
 * created time and the bizId, leaves the rest out, and holds messages younger than the export delay back from export.
 */
@SuppressWarnings("static-method")
class MessageDocumentConverterTest {
	@Test
	void itHandlesAdminMessageOnly() {
		MessageDocumentConverter converter = new MessageDocumentConverter();

		assertTrue(converter.handles(AdminDocument.MESSAGE));
		assertFalse(converter.handles(AdminDocument.MAIL_LOG));
		assertFalse(converter.handles("crm", "Message"));
	}

	@Test
	void itIndexesTheFieldsTheReadAndTheSearchUse() {
		Message message = message("Alice");

		Document document = new MessageDocumentConverter().convert(message);

		Timestamp created = message.getCreatedTime();
		assertNotNull(created);
		String createdText = DocumentConverter.dateToString(created);
		assertEquals("m1", document.get(Bean.DOCUMENT_ID));
		assertEquals("bizhub", document.get(Bean.CUSTOMER_NAME));
		assertEquals("t1", document.get(Message.threadIdPropertyName));
		assertEquals("u1", document.get(Message.authorUserIdPropertyName));
		assertEquals("Alice", document.get(Message.authorNamePropertyName));
		assertEquals(createdText, document.get(Message.createdTimePropertyName));
		assertEquals("Hello *there*", document.get(Message.textPropertyName));
		assertEquals(new BytesRef(createdText), document.getBinaryValue(DocumentConverter.toSortBinding(Message.createdTimePropertyName)));
		assertEquals(new BytesRef("m1"), document.getBinaryValue(DocumentConverter.toSortBinding(Bean.DOCUMENT_ID)));
		assertNull(document.get(Message.mentionedUserIdsPropertyName));
		assertNull(document.get(Message.aboutBizIdPropertyName));
		assertNull(document.get(Message.editedTimePropertyName));
	}

	@Test
	void aMessageWithNoStoredAuthorNameHasNoNameField() {
		Document document = new MessageDocumentConverter().convert(message(null));

		assertNull(document.get(Message.authorNamePropertyName));
		assertEquals("u1", document.get(Message.authorUserIdPropertyName));
	}

	@Test
	void onlyMessagesOlderThanTheExportDelayAreExported() {
		DocumentFilter filter = mock(DocumentFilter.class);
		Timestamp now = new Timestamp();

		new MessageDocumentConverter().restrictExport(filter, now);

		verify(filter).addLessThan(eq(Message.createdTimePropertyName), eq(new Timestamp(now.getTime() - MessageLimits.EXPORT_DELAY_MILLIS)));
		verifyNoMoreInteractions(filter);
	}

	private static Message message(String authorName) {
		Message result = new Message();
		result.setBizId("m1");
		result.setBizCustomer("bizhub");
		result.setThreadId("t1");
		result.setAuthorUserId("u1");
		result.setAuthorName(authorName);
		result.setText("Hello *there*");
		result.setMentionedUserIds("u2,u3");
		result.setAboutBizId("c1");
		result.setCreatedTime(new Timestamp());
		result.setEditedTime(new Timestamp());
		return result;
	}
}
