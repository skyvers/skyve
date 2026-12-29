package modules.admin.Subscription;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.admin.Communication;
import org.skyve.persistence.Persistence;
import org.skyve.util.CommunicationUtil;

import util.AbstractH2TestTruncate;

/**
 * Tests anonymous unsubscribes against a real transaction. The first unsubscribe for a customer creates
 * and commits the public subscription user, so the database is truncated after each test.
 */
class SubscriptionServiceH2Test extends AbstractH2TestTruncate {
	private static final String FIRST_RECEIVER = "first@example.com";
	private static final String SECOND_RECEIVER = "second@example.com";

	private final SubscriptionService service = new SubscriptionService();

	@Test
	void anonymouslyUnsubscribeStoresTheFirstAndLaterUnsubscribes() throws Exception {
		Communication communication = CommunicationUtil.initialiseSystemCommunication("Unsubscribe test", "{email}", null, "Subject", "Body");
		assertFalse(unsubscribed(communication, FIRST_RECEIVER));

		// the public subscription user does not exist yet
		unsubscribe(communication, FIRST_RECEIVER);

		assertTrue(unsubscribed(communication, FIRST_RECEIVER));
		assertFalse(unsubscribed(communication, SECOND_RECEIVER));

		// the public subscription user exists now
		unsubscribe(communication, SECOND_RECEIVER);

		assertTrue(unsubscribed(communication, SECOND_RECEIVER));
	}

	private void unsubscribe(Communication communication, String receiver) throws Exception {
		Persistence persistence = CORE.getPersistence();
		service.anonymouslyUnsubscribe(persistence, communication.getBizCustomer(), communication.getBizId(), receiver);
	}

	private boolean unsubscribed(Communication communication, String receiver) {
		return service.anonymouslySubscriptionExists(CORE.getPersistence(), communication.getBizCustomer(), communication.getBizId(), receiver);
	}
}
