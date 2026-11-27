package modules.admin;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Field.IndexType;
import org.skyve.impl.metadata.model.document.field.LengthField;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.Role;

import util.AbstractH2Test;

/**
 * Pins the metadata of the cockpit's admin documents: no role in any module gets privileges on them (users reach
 * them only through the cockpit's servlet), and their fields keep the required flags, lengths, indexes and
 * sensitivities that the cockpit's queries and backup redaction rely on.
 */
@SuppressWarnings("static-method")
class CockpitDocumentsH2Test extends AbstractH2Test {
	private static final List<String> DOCUMENTS = List.of(AppConstants.NOTIFICATION_DOCUMENT_NAME, AppConstants.REMINDER_DOCUMENT_NAME);

	@Test
	void noRoleInAnyModuleHasPrivilegesOnTheCockpitDocuments() {
		Customer customer = CORE.getCustomer();
		int roles = 0;
		for (Module module : customer.getModules()) {
			for (Role role : module.getRoles()) {
				roles++;
				UserImpl user = userWith((RoleImpl) role);
				for (String document : DOCUMENTS) {
					assertEquals(DocumentPermissionScope.none, user.getScope(AppConstants.ADMIN_MODULE_NAME, document),
									role.getName() + " on " + document);
					assertFalse(user.canReadDocument(document(document)), role.getName() + " reads " + document);
				}
			}
		}
		assertTrue(roles > 0);
	}

	@Test
	void notificationFieldsHaveTheirRequiredFlagsLengthsIndexesAndSensitivity() {
		Document notification = document(AppConstants.NOTIFICATION_DOCUMENT_NAME);
		assertEquals("ADM_Notification", Objects.requireNonNull(notification.getPersistent()).getPersistentIdentifier());
		assertFalse(notification.isAudited());
		assertEquals(Sensitivity.personal, notification.getBizKeySensitity());

		Map<String, String> expected = new TreeMap<>();
		expected.put("recipientUserId", "required id database none");
		expected.put("kind", "required enumeration null none");
		expected.put("title", "required 200 null personal");
		expected.put("text", "optional 500 null personal");
		expected.put("linkModuleName", "optional 128 null none");
		expected.put("linkDocumentName", "optional 128 null none");
		expected.put("linkBizId", "optional id null none");
		expected.put("linkThreadId", "optional id null none");
		expected.put("linkMessageId", "optional id database none");
		expected.put("fromUserId", "optional id null none");
		expected.put("fromName", "optional 200 null personal");
		expected.put("createdTime", "required timestamp database none");
		expected.put("readTime", "optional timestamp database none");
		expected.put("digestedTime", "optional timestamp null none");
		assertEquals(expected, shape(notification));
	}

	@Test
	void reminderFieldsHaveTheirRequiredFlagsLengthsIndexesAndSensitivity() {
		Document reminder = document(AppConstants.REMINDER_DOCUMENT_NAME);
		assertEquals("ADM_Reminder", Objects.requireNonNull(reminder.getPersistent()).getPersistentIdentifier());
		assertFalse(reminder.isAudited());
		assertEquals(Sensitivity.personal, reminder.getBizKeySensitity());

		Map<String, String> expected = new TreeMap<>();
		expected.put("ownerUserId", "required id database none");
		expected.put("dueTime", "required timestamp null none");
		expected.put("text", "required 500 null personal");
		expected.put("aboutModuleName", "optional 128 null none");
		expected.put("aboutDocumentName", "optional 128 null none");
		expected.put("aboutBizId", "optional id null none");
		expected.put("aboutBizKey", "optional 1024 null personal");
		expected.put("firedTime", "optional timestamp database none");
		assertEquals(expected, shape(reminder));
	}

	/**
	 * Describes each attribute as "required|optional length-or-type index sensitivity".
	 */
	private static Map<String, String> shape(Document document) {
		Map<String, String> result = new TreeMap<>();
		for (Attribute attribute : document.getAttributes()) {
			String length = (attribute instanceof LengthField lengthField) ? String.valueOf(lengthField.getLength()) : attribute.getAttributeType().name();
			IndexType index = (attribute instanceof Field field) ? field.getIndex() : null;
			Sensitivity sensitivity = attribute.getSensitivity();
			result.put(attribute.getName(), (attribute.isRequired() ? "required " : "optional ") + length + ' ' + index + ' ' +
												((sensitivity == null) ? Sensitivity.none : sensitivity));
		}
		return result;
	}

	private static Document document(String name) {
		Customer customer = CORE.getCustomer();
		Document result = customer.getModule(AppConstants.ADMIN_MODULE_NAME).getDocument(customer, name);
		assertNotNull(result);
		return result;
	}

	private static UserImpl userWith(RoleImpl role) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("role-" + role.getName());
		result.setId("role-" + role.getName());
		result.addRole(role);
		return result;
	}
}
