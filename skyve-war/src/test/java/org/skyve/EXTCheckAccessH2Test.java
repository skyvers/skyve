package org.skyve;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.AccessException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.mail.CaptureMailService;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.UserAccess;
import org.skyve.util.Mail;

import jakarta.annotation.Nonnull;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AdminQuery;
import modules.admin.domain.AdminRole;
import modules.admin.domain.SecurityLog;
import modules.test.AbstractSkyveTest;

/**
 * What {@link EXT#checkAccess} logs and emails for a refusal, for the admin module's Tags menu item, which is for the
 * desktop UX/UI only.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class EXTCheckAccessH2Test extends AbstractSkyveTest {
	private static final UserAccess TAGS = UserAccess.queryAggregate(AdminQuery.Q_TAGS);
	private static final UserAccess DATA_MAINTENANCE = UserAccess.singular(AdminDocument.DATA_MAINTENANCE); // not an ordinary user's
	private static final String EVENT_TYPE = "Access Exception";

	private final BlockingQueue<Mail> mails = new LinkedBlockingQueue<>();
	private final CaptureMailService mailService = new CaptureMailService() {
		@Override
		public void sendMail(@Nonnull Mail mail) {
			mails.add(mail);
		}
	};
	private boolean accessControl;
	private boolean accessNotifications;
	private boolean securityNotifications;
	private String smtp;
	private String sender;
	private String notificationAddress;
	private UserImpl user;
	/** The ids of what was logged before the test, as a security log is committed and another class's can be left. */
	private Set<String> loggedBefore;

	@BeforeEach
	void emailRefusals() {
		loggedBefore = allSecurityLogs().stream().map(SecurityLog::getBizId).collect(Collectors.toSet());
		accessControl = UtilImpl.ACCESS_CONTROL;
		accessNotifications = UtilImpl.ACCESS_EXCEPTION_NOTIFICATIONS;
		securityNotifications = UtilImpl.SECURITY_EXCEPTION_NOTIFICATIONS;
		smtp = UtilImpl.SMTP;
		sender = UtilImpl.SMTP_SENDER;
		notificationAddress = UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS;
		UtilImpl.ACCESS_CONTROL = true;
		UtilImpl.ACCESS_EXCEPTION_NOTIFICATIONS = true;
		UtilImpl.SECURITY_EXCEPTION_NOTIFICATIONS = true;
		UtilImpl.SMTP = "mail.example.com";
		UtilImpl.SMTP_SENDER = "skyve@example.com";
		UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = "security@example.com";
		mailService.install();

		user = new UserImpl();
		user.setCustomerName(CUSTOMER);
		user.setName("fred");
		user.setId("fred");
		user.addRole((RoleImpl) Objects.requireNonNull(c.getModule("admin").getRole(AdminRole.BASIC_USER.roleName())));
		ProvidedRepositoryFactory.getNullSafe().resetMenus(user);
	}

	@AfterEach
	void restore() {
		mailService.uninstall();
		UtilImpl.ACCESS_CONTROL = accessControl;
		UtilImpl.ACCESS_EXCEPTION_NOTIFICATIONS = accessNotifications;
		UtilImpl.SECURITY_EXCEPTION_NOTIFICATIONS = securityNotifications;
		UtilImpl.SMTP = smtp;
		UtilImpl.SMTP_SENDER = sender;
		UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = notificationAddress;
	}

	@Test
	void anAllowedAccessIsNeitherRefusedNorLogged() {
		assertDoesNotThrow(() -> EXT.checkAccess(user, TAGS, UxUi.DESKTOP_NAME));

		assertEquals(List.of(), securityLogs());
	}

	@Test
	void aRefusalIsLoggedAndEmailedWhenTheUserHasTheAccessInNoUxUi() throws Exception {
		AccessException e = assertThrows(AccessException.class, () -> EXT.checkAccess(user, DATA_MAINTENANCE, UxUi.DESKTOP_NAME));

		assertEquals("fred does not have access to this view", e.getMessage());
		assertLogged("fred does not have access to this view");
		assertEmailed("fred does not have access to this view");
	}

	@Test
	void aRefusalIsLoggedButNotEmailedWhenTheUserHasTheAccessInAnotherUxUi() throws Exception {
		AccessException e = assertThrows(AccessException.class, () -> EXT.checkAccess(user, TAGS, "external"));

		assertEquals("fred does not have access to this query", e.getMessage());
		assertLogged("fred does not have access to this query");

		// A mail is sent off this thread, so wait for the next refusal's, which would come after this one's
		assertThrows(AccessException.class, () -> EXT.checkAccess(user, DATA_MAINTENANCE, "external"));
		assertEmailed("fred does not have access to this view");
		assertTrue(mails.isEmpty(), "Only the second refusal was emailed");
	}

	@Test
	void aRefusalOfPrivilegeIsStillLoggedAndEmailedAsItWas() throws Exception {
		SecurityException e = new SecurityException("read this data", "fred");

		assertEquals("fred does not have access to read this data", e.getMessage());
		assertEquals(List.of("Security Exception"), securityLogs().stream().map(SecurityLog::getEventType).toList());
		assertEmailed("fred does not have access to read this data");
	}

	private void assertLogged(String message) {
		List<SecurityLog> logs = securityLogs();
		assertEquals(1, logs.size());
		SecurityLog log = logs.get(0);
		assertEquals(EVENT_TYPE, log.getEventType());
		assertEquals(message, log.getEventMessage());
		assertTrue(Objects.requireNonNull(log.getProvenance()).startsWith("org.skyve.EXT.checkAccess("), log.getProvenance());
	}

	/**
	 * Waits for the next mail, which another thread sends.
	 */
	private void assertEmailed(String message) throws InterruptedException {
		Mail mail = mails.poll(10, TimeUnit.SECONDS);
		assertTrue((mail != null) && Objects.requireNonNull(mail.getBody()).contains(message), () -> "No mail, or " + mail);
	}

	/**
	 * What the test has logged.
	 */
	private List<SecurityLog> securityLogs() {
		return allSecurityLogs().stream().filter(log -> ! loggedBefore.contains(log.getBizId())).toList();
	}

	private List<SecurityLog> allSecurityLogs() {
		return p.newDocumentQuery(AdminDocument.SECURITY_LOG).beanResults();
	}
}
