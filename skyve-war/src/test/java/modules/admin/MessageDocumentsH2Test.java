package modules.admin;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.AppConstants;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.UniqueConstraint;

import util.AbstractH2Test;

/**
 * Pins the messaging documents' names and unique constraints: the five {@link AppConstants} names resolve to the
 * admin module's persistent documents, and the constraints that keep one direct thread per pair of users, one record
 * thread per record and one membership per user and thread have their fields and customer scope.
 */
@SuppressWarnings("static-method")
class MessageDocumentsH2Test extends AbstractH2Test {
	@Test
	void theDocumentNamesResolveToTheAdminDocumentsAndTheirTables() {
		Map<String, String> expected = new TreeMap<>();
		expected.put(AppConstants.MESSAGE_THREAD_DOCUMENT_NAME, "ADM_MessageThread");
		expected.put(AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME, "ADM_MessageThreadMember");
		expected.put(AppConstants.MESSAGE_DOCUMENT_NAME, "ADM_Message");
		expected.put(AppConstants.MESSAGE_DELETION_DOCUMENT_NAME, "ADM_MessageDeletion");
		expected.put(AppConstants.MESSAGE_AUDIT_LOG_DOCUMENT_NAME, "ADM_MessageAuditLog");

		Map<String, String> actual = new TreeMap<>();
		for (String name : expected.keySet()) {
			Document document = document(name);
			assertEquals(name, document.getName());
			actual.put(name, Objects.requireNonNull(document.getPersistent(), name).getPersistentIdentifier());
		}
		assertEquals(expected, actual);
	}

	@Test
	void theUniqueConstraintsHaveTheirFieldsAndCustomerScope() {
		Map<String, String> expected = new TreeMap<>();
		expected.put("MessageThread.UniqueDirectThread", "customer [directKey]");
		expected.put("MessageThread.UniqueRecordThread", "customer [aboutModuleName, aboutDocumentName, aboutBizId]");
		expected.put("MessageThreadMember.UniqueMember", "customer [threadId, userId]");
		expected.put("MessageDeletion.UniqueMessageDeletion", "customer [messageId]");

		Map<String, String> actual = new TreeMap<>();
		for (String name : List.of(AppConstants.MESSAGE_THREAD_DOCUMENT_NAME,
									AppConstants.MESSAGE_THREAD_MEMBER_DOCUMENT_NAME,
									AppConstants.MESSAGE_DOCUMENT_NAME,
									AppConstants.MESSAGE_DELETION_DOCUMENT_NAME,
									AppConstants.MESSAGE_AUDIT_LOG_DOCUMENT_NAME)) {
			for (UniqueConstraint constraint : document(name).getUniqueConstraints()) {
				actual.put(name + '.' + constraint.getName(), constraint.getScope() + " " + constraint.getFieldNames());
			}
		}
		assertEquals(expected, actual);
	}

	private static Document document(String name) {
		Customer customer = CORE.getCustomer();
		Document result = customer.getModule(AppConstants.ADMIN_MODULE_NAME).getDocument(customer, name);
		assertNotNull(result, name);
		return result;
	}
}
