package modules.kitchensink.KitchenSink;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Notification;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.Contact;
import modules.admin.domain.AdminDocument;
import modules.kitchensink.KitchenSink.actions.NotifyMe;
import modules.kitchensink.domain.KitchenSink;
import util.AbstractH2TestTruncate;

/**
 * The kitchen sink's Notify Me action, the cockpit SAIL tests' server-side push: it notifies the signed-in user, linking
 * to their contact when they have one.
 */
class NotifyMeH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";

	private User superUser;
	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;

	@BeforeEach
	void switchTheCockpitOn() {
		CockpitStaticSingleton.setDefault();
		superUser = CORE.getPersistence().getUser();
		cockpitRoles = ((CustomerImpl) superUser.getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
	}

	@AfterEach
	void switchTheCockpitOff() {
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
		if (superUser != null) {
			AbstractPersistence.get().setUser(superUser);
		}
	}

	@Test
	void notifiesTheSignedInUserWithALinkToTheirContact() {
		Contact contact = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		contact = CORE.getPersistence().save(contact);
		UserImpl user = cockpitUser(contact.getBizId());
		AbstractPersistence.get().setUser(user);
		KitchenSink bean = KitchenSink.newInstance();

		assertSame(bean, new NotifyMe().execute(bean, null).getBean());
		AbstractPersistence.get().setUser(superUser);

		Notification notification = onlyNotificationOf(user);
		assertEquals(NotifyMe.TITLE, notification.getTitle());
		assertEquals(AppConstants.ADMIN_MODULE_NAME, notification.getLinkModuleName());
		assertEquals(Contact.DOCUMENT_NAME, notification.getLinkDocumentName());
		assertEquals(contact.getBizId(), notification.getLinkBizId());
	}

	@Test
	void notifiesAUserWithNoContactWithoutALink() {
		UserImpl user = cockpitUser(null);
		AbstractPersistence.get().setUser(user);

		new NotifyMe().execute(KitchenSink.newInstance(), null);
		AbstractPersistence.get().setUser(superUser);

		Notification notification = onlyNotificationOf(user);
		assertEquals(NotifyMe.TITLE, notification.getTitle());
		assertNull(notification.getLinkBizId());
	}

	private UserImpl cockpitUser(String contactId) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("alice");
		result.setId(UUID.randomUUID().toString());
		result.setContactId(contactId);
		result.setContactName("alice Contact");
		result.addRole((RoleImpl) Objects.requireNonNull(superUser.getCustomer().getModule(AppConstants.ADMIN_MODULE_NAME).getRole("BasicUser")));
		return result;
	}

	/**
	 * The recipient's one notification, read as the super user.
	 */
	private static Notification onlyNotificationOf(User recipient) {
		List<Notification> result = CORE.getPersistence().newBizQL("select bean from {admin.Notification} as bean where bean.recipientUserId = :userId")
																.putParameter("userId", recipient.getId())
																.beanResults();
		assertEquals(1, result.size());
		return result.get(0);
	}
}
