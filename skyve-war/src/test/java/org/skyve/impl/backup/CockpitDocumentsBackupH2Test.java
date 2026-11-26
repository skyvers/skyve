package org.skyve.impl.backup;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.Sensitivity;

import util.AbstractH2Test;

/**
 * Checks that the personal sensitivity of the cockpit's admin documents, their bizKey copies included, reaches the
 * backup {@link Table} that {@code BackupJob} redacts from, and that their ids stay unmarked.
 */
@SuppressWarnings("static-method")
class CockpitDocumentsBackupH2Test extends AbstractH2Test {
	@Test
	void notificationBackupFieldsCarryTheirSensitivity() {
		Table table = table(AppConstants.NOTIFICATION_DOCUMENT_NAME);

		assertEquals(Sensitivity.personal, table.fields.get(Bean.BIZ_KEY).getSensitivity());
		assertEquals(Sensitivity.personal, table.fields.get("title").getSensitivity());
		assertEquals(Sensitivity.personal, table.fields.get("text").getSensitivity());
		assertEquals(Sensitivity.personal, table.fields.get("fromName").getSensitivity());
		assertEquals(Sensitivity.none, table.fields.get("recipientUserId").getSensitivity());
		assertEquals(Sensitivity.none, table.fields.get("linkBizId").getSensitivity());
	}

	@Test
	void reminderBackupFieldsCarryTheirSensitivity() {
		Table table = table(AppConstants.REMINDER_DOCUMENT_NAME);

		assertEquals(Sensitivity.personal, table.fields.get(Bean.BIZ_KEY).getSensitivity());
		assertEquals(Sensitivity.personal, table.fields.get("text").getSensitivity());
		assertEquals(Sensitivity.personal, table.fields.get("aboutBizKey").getSensitivity());
		assertEquals(Sensitivity.none, table.fields.get("ownerUserId").getSensitivity());
		assertEquals(Sensitivity.none, table.fields.get("aboutBizId").getSensitivity());
	}

	/**
	 * Builds the backup table of an admin document as the backup job does.
	 */
	private static Table table(String documentName) {
		Customer customer = CORE.getCustomer();
		Table result = new Table("ADM_" + documentName, "ADM_" + documentName);
		result.addFieldsFromDocument(customer, customer.getModule(AppConstants.ADMIN_MODULE_NAME).getDocument(customer, documentName));
		return result;
	}
}
