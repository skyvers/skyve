package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.quartz.JobDataMap;
import org.quartz.JobExecutionContext;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.cockpit.Cockpit.NotificationBuilder;
import org.skyve.cockpit.Cockpit.ReminderBuilder;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.customer.InterceptorMetaDataImpl;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.RDBMSDynamicPersistence;
import org.skyve.impl.persistence.hibernate.HibernateContentPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.controller.Interceptor;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DynamicPersistence;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.UserRole;
import modules.admin.domain.Contact;
import modules.admin.domain.AdminDocument;
import util.AbstractH2TestTruncate;

/**
 * Tests the default cockpit through its public API and the real job: that {@code send()} and {@code save()} commit
 * on their own and push only after the commit, that a failure throws and pushes nothing, and that the job fires due
 * reminders and purges old notifications and fired reminders. Rows' times are written directly rather than through a
 * clock seam.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class DefaultCockpitH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";
	private static final String NOTIFICATIONS = "{admin.Notification} as bean";
	private static final String REMINDERS = "{admin.Reminder} as bean";

	private User superUser;
	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private int originalRetentionDays;
	private int originalUnreadRetentionDays;
	/** The ids of the security users this test moved to another customer. */
	private final List<String> movedUserIds = new ArrayList<>();

	@BeforeEach
	void switchTheCockpitOn() {
		superUser = CORE.getPersistence().getUser();
		cockpitRoles = ((CustomerImpl) superUser.getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
		originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		originalUnreadRetentionDays = UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS;
		PushMessage.RECEIVERS.clear();
	}

	@AfterEach
	void switchTheCockpitOff() {
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
		UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = originalUnreadRetentionDays;
		PushMessage.RECEIVERS.clear();
		// The job commits and removes the thread's persistence, so the truncate after each test needs another
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(superUser);
		persistence.begin();
		// back to the test's customer, so that the truncate deletes them with their contacts
		for (String userId : movedUserIds) {
			sql("update ADM_SecurityUser set bizCustomer = '" + CUSTOMER + "' where bizId = '" + userId + "'");
		}
	}

	@Test
	void sendCommitsOnItsOwnAndPushesOnlyAfterTheCommit() {
		User recipient = cockpitUser("alice", null);
		Receiver receiver = receiver(recipient);

		EXT.getCockpit().notify(recipient).title("Timesheet approved").text("Week ending 22 November").send();

		assertEquals(1, receiver.messages.size());
		assertEquals(List.of(Map.of("type", "c", "what", "activity")), receiver.messages.get(0).getItems());
		assertEquals(Set.of(recipient.getId()), receiver.messages.get(0).getUserIds());
		assertEquals(List.of(Long.valueOf(1)), receiver.committedNotifications, "the push came after the commit");
		Notification notification = onlyNotificationOf(recipient);
		assertEquals(Kind.system, notification.getKind());
		assertEquals("Timesheet approved", notification.getTitle());
		assertEquals("Week ending 22 November", notification.getText());
		assertNotNull(notification.getCreatedTime());
		assertNull(notification.getReadTime());
	}

	@Test
	void sendLeavesTheCallersPersistenceBoundAndUsableAndOutlivesItsRollback() {
		User recipient = cockpitUser("alice", null);
		AbstractPersistence caller = AbstractPersistence.get();
		Reminder uncommitted = CockpitStaticSingleton.get().newReminder(recipient);
		uncommitted.setDueTime(new Timestamp());
		uncommitted.setText("not committed");
		caller.save(uncommitted);

		EXT.getCockpit().notify(recipient).title("Sent").send();

		assertSame(caller, AbstractPersistence.get());
		assertEquals(1L, count(caller, REMINDERS, recipient), "the caller's own uncommitted work is still there");
		caller.rollback();
		caller.begin();
		assertEquals(0L, count(caller, REMINDERS, recipient));
		assertEquals(1L, count(caller, NOTIFICATIONS, recipient), "the notification is not undone by the caller's rollback");
	}

	@Test
	void aNotificationThatFailsToSaveThrowsAndPushesNothing() {
		User recipient = cockpitUser("alice", null);
		Receiver receiver = receiver(recipient);
		var builder = EXT.getCockpit().notify(recipient).text("no title");

		assertThrows(ValidationException.class, builder::send);

		assertTrue(receiver.messages.isEmpty());
		assertEquals(0L, count(CORE.getPersistence(), NOTIFICATIONS, recipient));
	}

	@Test
	void aNotificationTakesItsRecipientsIdsLinkAndSender() {
		User sender = cockpitUser("bobby", "groupA");
		User recipient = cockpitUser("alice", "groupB");
		Contact contact = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);

		EXT.getCockpit().notify(recipient).title("Mentioned").link(contact).from(sender).send();

		Notification notification = onlyNotificationOf(recipient);
		assertEquals(recipient.getId(), notification.getRecipientUserId());
		assertEquals(recipient.getId(), notification.getBizUserId());
		assertEquals("groupB", notification.getBizDataGroupId());
		assertEquals(recipient.getCustomerName(), notification.getBizCustomer());
		assertEquals(AppConstants.ADMIN_MODULE_NAME, notification.getLinkModuleName());
		assertEquals(Contact.DOCUMENT_NAME, notification.getLinkDocumentName());
		assertEquals(contact.getBizId(), notification.getLinkBizId());
		assertEquals(sender.getId(), notification.getFromUserId());
		assertEquals("bobby Contact", notification.getFromName());
	}

	@Test
	void textOverAFieldsLimitIsShortenedNotRefused() {
		User recipient = cockpitUser("alice", null);
		UserImpl sender = cockpitUser("bobby", null);
		sender.setContactName("n".repeat(300));

		EXT.getCockpit().notify(recipient).title("t".repeat(300)).text("x".repeat(600)).from(sender).send();

		Notification notification = onlyNotificationOf(recipient);
		assertEquals("t".repeat(199) + '…', notification.getTitle());
		assertEquals("x".repeat(499) + '…', notification.getText());
		assertEquals("n".repeat(199) + '…', notification.getFromName());
	}

	@Test
	void aUserWhoCannotUseTheCockpitIsNeitherNotifiedNorReminded() {
		User recipient = user("carol", null, false);
		Receiver receiver = receiver(recipient);

		EXT.getCockpit().notify(recipient).title("Unseen").send();
		EXT.getCockpit().remind(recipient).at(new Timestamp()).text("Unseen").save();

		assertTrue(receiver.messages.isEmpty());
		assertEquals(0L, count(CORE.getPersistence(), NOTIFICATIONS, recipient));
		assertEquals(0L, count(CORE.getPersistence(), REMINDERS, recipient));
	}

	@Test
	void aReminderIsSavedOnItsOwnForItsOwnerAboutItsRecordAndPushedAfterTheCommit() {
		User owner = cockpitUser("alice", "groupB");
		Receiver receiver = receiver(owner);
		Contact contact = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		Timestamp due = new Timestamp(System.currentTimeMillis() + TimeUnit.HOURS.toMillis(1));

		EXT.getCockpit().remind(owner).at(due).text("r".repeat(600)).about(contact).save();

		assertEquals(1, receiver.messages.size());
		assertEquals(List.of(Long.valueOf(1)), receiver.committedReminders, "the push came after the commit");
		Reminder reminder = CORE.getPersistence().newBizQL("select bean from " + REMINDERS + " where bean.ownerUserId = :userId")
										.putParameter("userId", owner.getId())
										.beanResult();
		assertNotNull(reminder);
		assertEquals(owner.getId(), reminder.getBizUserId());
		assertEquals("groupB", reminder.getBizDataGroupId());
		assertEquals(due, reminder.getDueTime());
		assertEquals("r".repeat(499) + '…', reminder.getText());
		assertEquals(Contact.DOCUMENT_NAME, reminder.getAboutDocumentName());
		assertEquals(contact.getBizId(), reminder.getAboutBizId());
		assertEquals(contact.getBizKey(), reminder.getAboutBizKey());
		assertNull(reminder.getFiredTime());
	}

	@Test
	void aReminderThatFailsToSaveThrowsAndPushesNothing() {
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		var builder = EXT.getCockpit().remind(owner).at(minutesAgo(-60));

		assertThrows(ValidationException.class, builder::save);

		assertTrue(receiver.messages.isEmpty());
		assertEquals(0L, count(CORE.getPersistence(), REMINDERS, owner));
	}

	/**
	 * After a failure at the database Hibernate's transaction is rollback-only, which Skyve's rollback() leaves active:
	 * send() ends it before it closes its persistence, so that the connection does not go back mid-transaction.
	 */
	@Test
	void aSendThatFailsAtTheDatabaseEndsItsTransactionBeforeItClosesAndPushesNothing() {
		User recipient = cockpitUser("alice", null);
		Receiver receiver = receiver(recipient);
		var builder = EXT.getCockpit().notify(recipient).title("Fails at the database");
		RecordingPersistence.reset();
		// the database refuses the notification at the flush, after Skyve's validation has passed it
		sql("alter table ADM_Notification add constraint cockpit_test_notification check (title <> 'Fails at the database')");
		Class<? extends AbstractPersistence> originalClass = AbstractPersistence.IMPLEMENTATION_CLASS;
		AbstractPersistence.IMPLEMENTATION_CLASS = RecordingPersistence.class;
		try {
			assertThrows(RuntimeException.class, builder::send);
		}
		finally {
			AbstractPersistence.IMPLEMENTATION_CLASS = originalClass;
			sql("alter table ADM_Notification drop constraint cockpit_test_notification");
		}

		List<Boolean> activeAtClose = RecordingPersistence.ACTIVE_AT_CLOSE;
		assertEquals(List.of(Boolean.FALSE), activeAtClose, "no transaction was left open at the close");
		assertTrue(receiver.messages.isEmpty());
		assertEquals(0L, count(CORE.getPersistence(), NOTIFICATIONS, recipient));
	}

	/**
	 * A failure to end the failed transaction, or to close, is logged and not thrown over the save's failure, and the
	 * close is still made after the first.
	 */
	@Test
	void aFailureToEndOrCloseAfterAFailedSaveDoesNotHideTheSavesFailure() {
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		var builder = EXT.getCockpit().remind(owner).at(minutesAgo(-60));
		RecordingPersistence.reset();
		RecordingPersistence.failClose = true;
		FailingRollbackDynamicPersistence.rollbacks.set(0);
		Class<? extends AbstractPersistence> originalClass = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicClass = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		AbstractPersistence.IMPLEMENTATION_CLASS = RecordingPersistence.class;
		AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = FailingRollbackDynamicPersistence.class;
		try {
			// no text: the save fails validation, and then ending its transaction and closing fail too
			assertThrows(ValidationException.class, builder::save);
		}
		finally {
			AbstractPersistence.IMPLEMENTATION_CLASS = originalClass;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicClass;
			RecordingPersistence.failClose = false;
		}

		assertEquals(1, FailingRollbackDynamicPersistence.rollbacks.get(), "ending the transaction failed");
		List<Boolean> activeAtClose = RecordingPersistence.ACTIVE_AT_CLOSE;
		assertEquals(List.of(Boolean.FALSE), activeAtClose, "the close was still made, and failed");
		assertTrue(receiver.messages.isEmpty());
		assertEquals(0L, count(CORE.getPersistence(), REMINDERS, owner));
	}

	@Test
	void theCustomersPublicUserIsNeitherNotifiedNorReminded() {
		UserImpl publicUser = cockpitUser("public." + System.nanoTime(), null);
		makePublicUser(publicUser);
		UserImpl other = cockpitUser("alice", null);
		Receiver receiver = receiver(publicUser);

		EXT.getCockpit().notify(publicUser).title("Unseen").send();
		EXT.getCockpit().remind(publicUser).at(new Timestamp()).text("Unseen").save();
		EXT.getCockpit().notify(other).title("Seen").send();

		assertTrue(receiver.messages.isEmpty());
		assertEquals(0L, count(CORE.getPersistence(), NOTIFICATIONS, publicUser));
		assertEquals(0L, count(CORE.getPersistence(), REMINDERS, publicUser));
		assertEquals("Seen", onlyNotificationOf(other).getTitle());
	}

	/**
	 * When the public user cannot be found out, sending and saving throw and write and push nothing, rather than take
	 * the user for an ordinary one (plan decision 65).
	 */
	@Test
	void aPublicUserCheckThatFailsWritesNothing() {
		UserImpl alice = cockpitUser("alice", null);
		Receiver receiver = receiver(alice);
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository failing = spy(original);
		doThrow(new DomainException("The public user query failed")).when(failing).retrievePublicUserName(CUSTOMER);
		ProvidedRepositoryFactory.set(failing);
		try {
			NotificationBuilder notification = EXT.getCockpit().notify(alice).title("Unsent");
			assertThrows(DomainException.class, notification::send);
			ReminderBuilder reminder = EXT.getCockpit().remind(alice).at(minutesAgo(-60)).text("Unsaved");
			assertThrows(DomainException.class, reminder::save);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		assertTrue(receiver.messages.isEmpty());
		assertEquals(0L, count(CORE.getPersistence(), NOTIFICATIONS, alice));
		assertEquals(0L, count(CORE.getPersistence(), REMINDERS, alice));
	}

	/**
	 * A reminder whose owner's public-user check fails stays unfired for the next run, with no notification or push,
	 * rather than be marked fired without one (plan decision 65).
	 */
	@Test
	void aReminderWhoseOwnersPublicUserCheckFailsStaysUnfired() {
		UserImpl alice = cockpitUser("alice", null);
		Receiver receiver = receiver(alice);
		Reminder due = commit(reminder(alice, "Due", minutesAgo(1), null));
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository failing = spy(original);
		doThrow(new DomainException("The public user query failed")).when(failing).retrievePublicUserName(CUSTOMER);
		ProvidedRepositoryFactory.set(failing);
		try {
			runJob();
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		Persistence p = reopen();
		assertNull(reminder(p, due).getFiredTime(), "left for the next run");
		assertEquals(0L, count(p, NOTIFICATIONS, alice));
		assertTrue(receiver.messages.isEmpty());
	}

	/**
	 * A reminder due longer ago than unread notifications are kept (made with a past due time, or imported) fires, and
	 * its notification, created when it fires, outlives the purge of the same run.
	 */
	@Test
	void aReminderOverdueByMoreThanTheUnreadRetentionFiresAndItsNotificationOutlivesTheRunsPurge() {
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 90;
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		Reminder overdue = commit(reminder(owner, "Due 400 days ago", daysAgo(400), null));
		long before = System.currentTimeMillis() - 1000L;

		runJob();

		Persistence p = reopen();
		Notification notification = onlyNotificationOf(owner);
		assertEquals("Due 400 days ago", notification.getTitle());
		assertTrue(Objects.requireNonNull(notification.getCreatedTime()).getTime() >= before, "created when it fired");
		assertEquals(reminder(p, overdue).getFiredTime(), notification.getCreatedTime());
		assertEquals(1, receiver.messages.size());
	}

	/**
	 * Plan decision 67: a reminder whose owner can no longer use the cockpit (no cockpit role any more, the public
	 * user, inactive, or gone) is marked fired without a notification, pushes nothing, and is not a failure: the run
	 * goes on past more of them in a row than the failures that stop it.
	 */
	@Test
	void aReminderWhoseOwnerCanNoLongerUseTheCockpitIsMarkedFiredWithoutANotification() {
		UserImpl lostRole = user("carol", null, false);
		UserImpl publicOwner = cockpitUser("public." + System.nanoTime(), null);
		makePublicUser(publicOwner);
		UserImpl inactive = cockpitUser("ivan", null);
		sql("update ADM_SecurityUser set inactive = true where bizId = '" + inactive.getId() + "'");
		UserImpl gone = new UserImpl();
		gone.setCustomerName(CUSTOMER);
		gone.setName("gone");
		gone.setId(UUID.randomUUID().toString());
		UserImpl alice = cockpitUser("alice", null);
		List<Receiver> receivers = new ArrayList<>();
		List<Reminder> unseen = new ArrayList<>();
		List<UserImpl> owners = List.of(lostRole, publicOwner, inactive, gone);
		for (int i = 0; i < owners.size(); i++) {
			UserImpl owner = owners.get(i);
			receivers.add(receiver(owner));
			// due before alice's, earliest first
			unseen.add(commit(reminder(owner, "Unseen", minutesAgo(10L - i), null)));
		}
		Receiver alicesReceiver = receiver(alice);
		Reminder seen = commit(reminder(alice, "Seen", minutesAgo(1), null));

		runJob();

		Persistence p = reopen();
		for (Reminder reminder : unseen) {
			assertNotNull(reminder(p, reminder).getFiredTime(), "marked fired, so it is not tried again");
		}
		for (UserImpl owner : owners) {
			assertEquals(0L, count(p, NOTIFICATIONS, owner));
		}
		for (Receiver receiver : receivers) {
			assertTrue(receiver.messages.isEmpty());
		}
		assertNotNull(reminder(p, seen).getFiredTime(), "not failures, so the run went on");
		assertEquals("Seen", onlyNotificationOf(alice).getTitle());
		assertEquals(1, alicesReceiver.messages.size());
	}

	/**
	 * Plan decision 67: the job fires reminders only in the customers it was given at startup, without scanning the
	 * customers again on each run.
	 */
	@Test
	void aRunFiresOnlyInTheCustomersWorkedOutAtStartup() {
		UserImpl bizhubOwner = cockpitUser("alice", null);
		UserImpl demoOwner = cockpitUser("dave", null);
		moveToCustomer(demoOwner, "demo");
		Reminder bizhubReminder = commit(reminder(bizhubOwner, "In bizhub", minutesAgo(1), null));
		Reminder demoReminder = commit(reminder(demoOwner, "In demo", minutesAgo(1), null));
		assertTrue(CockpitJob.getCockpitCustomerNames().contains("demo"), "demo has cockpit roles now");

		runJob(List.of(CUSTOMER));

		Persistence p = reopen();
		assertNotNull(reminder(p, bizhubReminder).getFiredTime());
		assertNull(reminder(p, demoReminder).getFiredTime(), "demo was not among the customers given at startup");
	}

	/**
	 * A job detail without the customers in its data (kept by a persistent job store from an older build, or scheduled
	 * by hand) works them out from the metadata, as before, rather than fail every minute.
	 */
	@Test
	void aJobWithoutTheCustomersInItsDataWorksThemOutAsBefore() {
		User owner = cockpitUser("alice", null);
		Reminder first = commit(reminder(owner, "With no job data", minutesAgo(2), null));
		JobExecutionContext context = mock(JobExecutionContext.class);
		when(context.getMergedJobDataMap()).thenReturn(new JobDataMap());

		new CockpitJob().execute(context);

		Persistence p = reopen();
		assertNotNull(reminder(p, first).getFiredTime());
		Reminder second = commit(reminder(owner, "With no context", minutesAgo(1), null));

		new CockpitJob().execute(null);

		p = reopen();
		assertNotNull(reminder(p, second).getFiredTime());
		assertEquals(2L, count(p, NOTIFICATIONS, owner));
	}

	/**
	 * A transaction made rollback-only without a throw (here by an interceptor) is not taken for a commit: the fire is
	 * a failure, so the reminder is marked fired without a notification, and nothing is pushed.
	 */
	@Test
	void aFireWhoseTransactionWasMadeRollbackOnlyMarksTheReminderFiredWithoutANotification() throws Exception {
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		Reminder dueReminder = commit(reminder(owner, "Rolled back", minutesAgo(1), null));
		CustomerImpl customer = (CustomerImpl) superUser.getCustomer();
		InterceptorMetaDataImpl interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RollbackOnlyInterceptor.class.getName());
		customer.putInterceptor(interceptor);
		try {
			runJob();
		}
		finally {
			removeInterceptor(customer, interceptor);
		}

		Persistence p = reopen();
		assertNotNull(reminder(p, dueReminder).getFiredTime(), "marked fired, so not tried again");
		assertEquals(0L, count(p, NOTIFICATIONS, owner));
		assertTrue(receiver.messages.isEmpty());
	}

	@Test
	void theJobFiresDueRemindersIntoNotificationsAndPushesToTheirOwnersAfterTheCommit() {
		User owner = cockpitUser("alice", "groupB");
		Receiver receiver = receiver(owner);
		Timestamp due = minutesAgo(1);
		Reminder dueReminder = reminder(owner, "Chase the invoice", due, null);
		dueReminder.setAboutModuleName(AppConstants.ADMIN_MODULE_NAME);
		dueReminder.setAboutDocumentName(Contact.DOCUMENT_NAME);
		dueReminder.setAboutBizId(UUID.randomUUID().toString());
		dueReminder.setAboutBizKey("INV-2291");
		dueReminder = commit(dueReminder);
		Reminder laterReminder = commit(reminder(owner, "Later", minutesAgo(-60), null));

		runJob();

		Persistence p = reopen();
		assertNotNull(Objects.requireNonNull(p.<Reminder>retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, dueReminder.getBizId())).getFiredTime());
		assertNull(Objects.requireNonNull(p.<Reminder>retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, laterReminder.getBizId())).getFiredTime());
		Notification notification = onlyNotificationOf(owner);
		assertEquals(Kind.reminder, notification.getKind());
		assertEquals("Chase the invoice", notification.getTitle());
		assertEquals("INV-2291", notification.getText());
		assertEquals(AppConstants.ADMIN_MODULE_NAME, notification.getLinkModuleName());
		assertEquals(Contact.DOCUMENT_NAME, notification.getLinkDocumentName());
		assertEquals(dueReminder.getAboutBizId(), notification.getLinkBizId());
		assertEquals(reminder(p, dueReminder).getFiredTime(), notification.getCreatedTime(), "created when it fired, not when it was due");
		assertEquals(owner.getId(), notification.getRecipientUserId());
		assertEquals(owner.getId(), notification.getBizUserId());
		assertEquals("groupB", notification.getBizDataGroupId());
		assertNull(notification.getReadTime());
		assertEquals(1, receiver.messages.size());
		assertEquals(List.of(Map.of("type", "c", "what", "activity")), receiver.messages.get(0).getItems());
		assertEquals(List.of(Long.valueOf(1)), receiver.committedNotifications, "the push came after the commit");
	}

	@Test
	void theJobPurgesNotificationsReadBeforeTheRetentionAndKeepsYoungerUnreadOnes() {
		// 30 days, so int days * 86,400,000 would overflow and purge every read notification
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 365;
		User owner = cockpitUser("alice", null);
		Notification readLongAgo = commit(notification(owner, "read 31 days ago", daysAgo(40), daysAgo(31)));
		Notification readRecently = commit(notification(owner, "read 29 days ago", daysAgo(40), daysAgo(29)));
		Notification unreadLongAgo = commit(notification(owner, "unread for most of a year", daysAgo(364), null));

		runJob();

		Persistence p = reopen();
		assertNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readLongAgo.getBizId()));
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readRecently.getBizId()));
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, unreadLongAgo.getBizId()));
	}

	@Test
	void theJobPurgesUnreadNotificationsCreatedBeforeTheirRetention() {
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 90;
		User owner = cockpitUser("alice", null);
		Notification unreadOld = commit(notification(owner, "unread for 91 days", daysAgo(91), null));
		Notification unreadYounger = commit(notification(owner, "unread for 89 days", daysAgo(89), null));
		// read recently, so the read rule keeps it, though created before the unread limit
		Notification readRecently = commit(notification(owner, "created 100 days ago, read 29 days ago", daysAgo(100), daysAgo(29)));
		Notification readLongAgo = commit(notification(owner, "created 40 days ago, read 31 days ago", daysAgo(40), daysAgo(31)));
		UserImpl elsewhere = cockpitUser("alice in test", null);
		elsewhere.setCustomerName("test");
		Notification otherCustomers = commit(notification(elsewhere, "another customer's, unread for 91 days", daysAgo(91), null));

		runJob();

		Persistence p = reopen();
		assertNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, unreadOld.getBizId()));
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, unreadYounger.getBizId()));
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readRecently.getBizId()));
		assertNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readLongAgo.getBizId()), "the read rule still purges");
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, otherCustomers.getBizId()),
						"another customer's notification is kept: the purge deletes only in the customer it runs for");
	}

	@Test
	void theJobDeletesRemindersFiredBeforeTheRetention() {
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		User owner = cockpitUser("alice", null);
		Reminder firedLongAgo = commit(reminder(owner, "fired 31 days ago", daysAgo(40), daysAgo(31)));
		Reminder firedRecently = commit(reminder(owner, "fired 29 days ago", daysAgo(40), daysAgo(29)));

		runJob();

		Persistence p = reopen();
		assertNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, firedLongAgo.getBizId()));
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, firedRecently.getBizId()));
		assertEquals(0L, count(p, NOTIFICATIONS, owner), "only reminders that had not fired fire");
	}

	@Test
	void theJobLeavesACustomerWithNoCockpitRolesAlone() {
		User owner = cockpitUser("alice", null);
		Reminder dueReminder = commit(reminder(owner, "Due", minutesAgo(1), null));
		Notification readLongAgo = commit(notification(owner, "read long ago", daysAgo(400), daysAgo(399)));
		cockpitRoles.remove(COCKPIT_ROLE);

		// worked out as at startup, the customers with cockpit roles no longer include this one, so it is not run
		runJob();

		Persistence p = reopen();
		assertNull(Objects.requireNonNull(p.<Reminder>retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, dueReminder.getBizId())).getFiredTime());
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readLongAgo.getBizId()));
	}

	@Test
	void aReminderThatFailsValidationIsMarkedFiredOnceAndTheOthersAndThePurgeStillRun() {
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		Reminder failing = commit(reminder(owner, "Fails", minutesAgo(2), null));
		Reminder fine = commit(reminder(owner, "Fires", minutesAgo(1), null));
		Notification readLongAgo = commit(notification(owner, "read 31 days ago", daysAgo(40), daysAgo(31)));
		// a reminder with no text cannot make a notification, which needs a title: Skyve's validation refuses it
		sql("update ADM_Reminder set text = null where bizId = '" + failing.getBizId() + "'");

		runJob();
		runJob();

		Persistence p = reopen();
		assertNotNull(reminder(p, failing).getFiredTime(), "marked fired, so not tried again");
		assertNotNull(reminder(p, fine).getFiredTime());
		assertEquals("Fires", onlyNotificationOf(owner).getTitle());
		assertEquals(1, receiver.messages.size(), "only the reminder that fired pushed, and only once");
		assertNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readLongAgo.getBizId()), "the purge still ran");
	}

	@Test
	void aReminderThatFailsAtTheDatabaseIsMarkedFiredWithoutANotificationOrAPush() {
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		Reminder failing = commit(reminder(owner, "Fails at the database", minutesAgo(2), null));
		Reminder fine = commit(reminder(owner, "Fires", minutesAgo(1), null));
		// the database refuses the notification at the flush, after Skyve's validation has passed it
		sql("alter table ADM_Notification add constraint cockpit_test_notification check (title <> 'Fails at the database')");
		try {
			runJob();
			runJob();
		}
		finally {
			reopen();
			sql("alter table ADM_Notification drop constraint cockpit_test_notification");
		}

		Persistence p = CORE.getPersistence();
		assertNotNull(reminder(p, failing).getFiredTime(), "marked fired, so not tried again");
		assertNotNull(reminder(p, fine).getFiredTime());
		assertEquals("Fires", onlyNotificationOf(owner).getTitle());
		assertEquals(1, receiver.messages.size(), "the failed reminder neither counted nor pushed");
	}

	@Test
	void aPurgeThatFailsIsRolledBackWhole() {
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 90;
		User owner = cockpitUser("alice", null);
		Reminder due = commit(reminder(owner, "Fires", minutesAgo(1), null));
		Notification readLongAgo = commit(notification(owner, "read 31 days ago", daysAgo(40), daysAgo(31)));
		Notification unreadLongAgo = commit(notification(owner, "unread for 91 days", daysAgo(91), null));
		Reminder firedLongAgo = commit(reminder(owner, "fired 31 days ago", daysAgo(40), daysAgo(31)));
		// a row that refers to the old fired reminder, so the database refuses the purge's last delete
		sql("create table cockpit_test_reference (reminder varchar(36) references ADM_Reminder(bizId))");
		try {
			sql("insert into cockpit_test_reference values ('" + firedLongAgo.getBizId() + "')");
			runJob();
		}
		finally {
			reopen();
			sql("drop table cockpit_test_reference");
		}

		Persistence p = CORE.getPersistence();
		assertNotNull(reminder(p, due).getFiredTime(), "the reminders fired before the purge stay fired");
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, firedLongAgo.getBizId()));
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readLongAgo.getBizId()),
						"the read delete is rolled back with the last");
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, unreadLongAgo.getBizId()),
						"the unread delete is rolled back with the last");
	}

	@Test
	void aFailedReminderThatCannotBeMarkedFiredIsTriedAgainAndTheRestStillRun() {
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		User owner = cockpitUser("alice", null);
		Reminder stuck = commit(reminder(owner, "Stuck", minutesAgo(2), null));
		Reminder later = commit(reminder(owner, "Later", minutesAgo(1), null));
		Notification readLongAgo = commit(notification(owner, "read 31 days ago", daysAgo(40), daysAgo(31)));
		// the reminder can be neither fired nor marked fired
		sql("alter table ADM_Notification add constraint cockpit_test_notification check (title <> 'Stuck')");
		sql("alter table ADM_Reminder add constraint cockpit_test_reminder check (firedTime is null or text <> 'Stuck')");
		try {
			runJob();
			runJob();
		}
		finally {
			reopen();
			sql("alter table ADM_Reminder drop constraint cockpit_test_reminder");
			sql("alter table ADM_Notification drop constraint cockpit_test_notification");
		}

		Persistence p = CORE.getPersistence();
		assertNull(reminder(p, stuck).getFiredTime(), "still unfired, so it is tried at the next run");
		assertNotNull(reminder(p, later).getFiredTime());
		assertNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readLongAgo.getBizId()), "the purge ran");

		// once the fault is gone, the next run fires it
		runJob();
		p = reopen();
		assertNotNull(reminder(p, stuck).getFiredTime());
		assertEquals(2L, count(p, NOTIFICATIONS, owner), "Later's notification, and now Stuck's");
	}

	@Test
	void threeFailuresInARowStopTheCustomersRunAndSkipItsPurgeAndTheNextCustomerStillRuns() {
		UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
		// the failing customer is the one the job runs first, so that the next one's run shows it carried on
		List<String> customers = CockpitJob.getCockpitCustomerNames();
		assertTrue(customers.size() > 1, customers.toString());
		UserImpl owner = cockpitUser("alice", null);
		moveToCustomer(owner, customers.get(0));
		UserImpl nextOwner = cockpitUser("dave", null);
		moveToCustomer(nextOwner, customers.get(1));
		List<Reminder> failing = new ArrayList<>();
		for (int i = 1; i <= CockpitJob.MAX_FAILURES_IN_A_ROW; i++) {
			failing.add(commit(reminder(owner, "Fails " + i, minutesAgo(10L - i), null)));
		}
		Reminder later = commit(reminder(owner, "Later", minutesAgo(1), null));
		Notification readLongAgo = commit(notification(owner, "read 31 days ago", daysAgo(40), daysAgo(31)));
		Reminder next = commit(reminder(nextOwner, "In the next customer", minutesAgo(1), null));
		sql("alter table ADM_Notification add constraint cockpit_test_notification check (title not like 'Fails%')");
		try {
			runJob();
		}
		finally {
			reopen();
			sql("alter table ADM_Notification drop constraint cockpit_test_notification");
		}

		Persistence p = CORE.getPersistence();
		for (Reminder reminder : failing) {
			assertNotNull(reminder(p, reminder).getFiredTime(), "each failure is marked fired");
		}
		assertNull(reminder(p, later).getFiredTime(), "the customer's run stopped, so it waits for the next run");
		assertNotNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.NOTIFICATION_DOCUMENT_NAME, readLongAgo.getBizId()),
						"the stopped run skipped its purge");
		assertNotNull(reminder(p, next).getFiredTime(), "the next customer still ran");
	}

	@Test
	void aFailureOutsideOneReminderEndsOnlyThatCustomersRun() {
		List<String> customers = CockpitJob.getCockpitCustomerNames();
		assertTrue(customers.size() > 1, customers.toString());
		UserImpl owner = cockpitUser("alice", null);
		moveToCustomer(owner, customers.get(0));
		UserImpl nextOwner = cockpitUser("dave", null);
		moveToCustomer(nextOwner, customers.get(1));
		Reminder first = commit(reminder(owner, "Pushed to a broken receiver", minutesAgo(2), null));
		Reminder later = commit(reminder(owner, "Later", minutesAgo(1), null));
		Reminder next = commit(reminder(nextOwner, "In the next customer", minutesAgo(1), null));
		// the push after the first reminder's commit throws, which is not one reminder's failure
		PushMessage.RECEIVERS.add(new PushMessageReceiver() {
			@Override
			public String forUserId() {
				return owner.getId();
			}

			@Override
			public void sendMessage(PushMessage message) {
				throw new IllegalStateException("a broken receiver");
			}
		});

		runJob();

		Persistence p = reopen();
		assertNotNull(reminder(p, first).getFiredTime(), "committed before its push");
		assertNull(reminder(p, later).getFiredTime(), "the customer's run ended at the failure");
		assertNotNull(reminder(p, next).getFiredTime(), "the next customer still ran");
	}

	@Test
	void aReminderChangedWhileItFiresNeitherCountsAsAFailureNorResetsTheCount() {
		User owner = cockpitUser("alice", null);
		commit(reminder(owner, "Fails 1", minutesAgo(9), null));
		commit(reminder(owner, "Saved meanwhile 1", minutesAgo(8), null));
		commit(reminder(owner, "Fails 2", minutesAgo(7), null));
		Reminder afterTwo = commit(reminder(owner, "Fires after two", minutesAgo(6), null));
		commit(reminder(owner, "Fails 3", minutesAgo(5), null));
		commit(reminder(owner, "Fails 4", minutesAgo(4), null));
		commit(reminder(owner, "Saved meanwhile 2", minutesAgo(3), null));
		commit(reminder(owner, "Fails 5", minutesAgo(2), null));
		Reminder afterThree = commit(reminder(owner, "Waits after three", minutesAgo(1), null));
		sql("alter table ADM_Notification add constraint cockpit_test_notification check (title not like 'Fails%')");
		sql("create trigger cockpit_test_owner_saves before insert on ADM_Notification for each row call \"" + OwnerSaves.class.getName() + "\"");
		try {
			runJob();
		}
		finally {
			reopen();
			sql("drop trigger cockpit_test_owner_saves");
			sql("alter table ADM_Notification drop constraint cockpit_test_notification");
		}

		Persistence p = CORE.getPersistence();
		assertNotNull(reminder(p, afterTwo).getFiredTime(), "failure, change, failure is two failures, not three");
		assertNull(reminder(p, afterThree).getFiredTime(), "failure, failure, change, failure is three in a row");
	}

	@Test
	void aSuccessResetsTheCountOfFailuresInARow() {
		User owner = cockpitUser("alice", null);
		commit(reminder(owner, "Fails 1", minutesAgo(9), null));
		commit(reminder(owner, "Fires 1", minutesAgo(8), null));
		commit(reminder(owner, "Fails 2", minutesAgo(7), null));
		commit(reminder(owner, "Fails 3", minutesAgo(6), null));
		Reminder last = commit(reminder(owner, "Fires 2", minutesAgo(5), null));
		sql("alter table ADM_Notification add constraint cockpit_test_notification check (title not like 'Fails%')");
		try {
			runJob();
		}
		finally {
			reopen();
			sql("alter table ADM_Notification drop constraint cockpit_test_notification");
		}

		assertNotNull(reminder(CORE.getPersistence(), last).getFiredTime(), "two failures in a row after a success do not stop the run");
		assertEquals(2L, count(CORE.getPersistence(), NOTIFICATIONS, owner));
	}

	@Test
	void aReminderMovedAfterItsIdWasReadIsNeitherFiredNorMarkedAndFiresAtItsNewTime() {
		User owner = cockpitUser("alice", null);
		Reminder moved = commit(reminder(owner, "Moved", minutesAgo(1), null));
		assertEquals(List.of(moved.getBizId()), DefaultCockpit.getDueReminderIds(CockpitJob.MAX_REMINDERS_PER_RUN));
		// the owner moves it to tomorrow before the job reaches it
		Persistence p = CORE.getPersistence();
		p.newSQL("update ADM_Reminder set dueTime = :due where bizId = :bizId")
			.putParameter("due", minutesAgo(-24 * 60))
			.putParameter("bizId", moved.getBizId(), false)
			.execute();
		p.commit(false);
		p.evictAllCached();
		p.begin();

		assertNull(DefaultCockpit.fireReminder(moved.getBizId(), new java.util.HashMap<>()));
		assertEquals(0, DefaultCockpit.markFiredWithoutNotification(moved.getBizId()));
		p.commit(false);
		p.evictAllCached();
		p.begin();
		assertNull(reminder(p, moved).getFiredTime());
		assertEquals(0L, count(p, NOTIFICATIONS, owner));

		// its new time comes
		sql("update ADM_Reminder set dueTime = dateadd(minute, -1, current_timestamp) where bizId = '" + moved.getBizId() + "'");
		runJob();
		assertNotNull(reminder(reopen(), moved).getFiredTime());
		assertEquals("Moved", onlyNotificationOf(owner).getTitle());
	}

	@Test
	void aReminderItsOwnerSavesWhileItFiresIsLeftAsTheOwnerSavedIt() {
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		Reminder saved = commit(reminder(owner, "Saved meanwhile", minutesAgo(1), null));
		// as the job's notification is inserted, the owner's own save commits on another connection
		sql("create trigger cockpit_test_owner_saves before insert on ADM_Notification for each row call \"" + OwnerSaves.class.getName() + "\"");
		try {
			runJob();
		}
		finally {
			reopen();
			sql("drop trigger cockpit_test_owner_saves");
		}

		Reminder after = reminder(CORE.getPersistence(), saved);
		assertEquals("Changed by its owner", after.getText(), "the owner's version stands");
		assertNull(after.getFiredTime(), "not marked fired, though still due: the lock failure is not the reminder's failure");
		assertEquals(0L, count(CORE.getPersistence(), NOTIFICATIONS, owner));
		assertTrue(receiver.messages.isEmpty());

		// the next run fires it once, as its owner left it
		runJob();
		reopen();
		assertEquals("Changed by its owner", onlyNotificationOf(owner).getTitle());
		assertNotNull(reminder(CORE.getPersistence(), saved).getFiredTime());
		assertEquals(1, receiver.messages.size());
	}

	/**
	 * An H2 trigger that, when the notification of a reminder whose text starts "Saved meanwhile" is inserted, saves that reminder as
	 * its owner would, on a connection of its own: new text and a new version. It stays due, so a failure that was
	 * treated as the reminder's would mark it fired.
	 */
	public static final class OwnerSaves implements org.h2.api.Trigger {
		@Override
		public void fire(java.sql.Connection connection, Object[] oldRow, Object[] newRow) throws java.sql.SQLException {
			String saved = null;
			for (Object value : newRow) {
				if ((value instanceof String title) && title.startsWith("Saved meanwhile")) {
					saved = title;
				}
			}
			if (saved != null) {
				try (java.sql.Connection owners = java.sql.DriverManager.getConnection("jdbc:h2:mem:test", "user", "password");
						java.sql.PreparedStatement statement = owners.prepareStatement("update ADM_Reminder set text = 'Changed by its owner', " +
																							"bizVersion = bizVersion + 1 where text = ?")) {
					statement.setString(1, saved);
					statement.executeUpdate();
				}
			}
		}
	}

	@Test
	void aDueReminderWithLongTextFiresWithItsTitleAndTextShortened() {
		User owner = cockpitUser("alice", null);
		Reminder reminder = reminder(owner, "r".repeat(300), minutesAgo(1), null);
		reminder.setAboutModuleName(AppConstants.ADMIN_MODULE_NAME);
		reminder.setAboutDocumentName(Contact.DOCUMENT_NAME);
		reminder.setAboutBizId(UUID.randomUUID().toString());
		reminder.setAboutBizKey("k".repeat(1024));
		commit(reminder);

		runJob();

		reopen();
		Notification notification = onlyNotificationOf(owner);
		assertEquals("r".repeat(199) + '…', notification.getTitle());
		assertEquals("k".repeat(499) + '…', notification.getText());
	}

	@Test
	void oneRunFiresTheRemindersOfEveryCustomerWithCockpitRoles() {
		User bizhubOwner = cockpitUser("alice", null);
		UserImpl demoOwner = cockpitUser("dave", null);
		moveToCustomer(demoOwner, "demo");
		Reminder bizhubReminder = commit(reminder(bizhubOwner, "In bizhub", minutesAgo(1), null));
		Reminder demoReminder = commit(reminder(demoOwner, "In demo", minutesAgo(1), null));
		assertEquals("demo", demoReminder.getBizCustomer());

		runJob();

		Persistence p = reopen();
		assertNotNull(reminder(p, bizhubReminder).getFiredTime());
		assertNotNull(reminder(p, demoReminder).getFiredTime());
		// the super user's queries see only its own customer, so count demo's by SQL
		Number demoNotifications = p.newSQL("select count(*) from ADM_Notification where recipientUserId = :userId and bizCustomer = 'demo'")
										.putParameter("userId", demoOwner.getId(), false)
										.scalarResult(Number.class);
		assertEquals(1, Objects.requireNonNull(demoNotifications).intValue());
		assertEquals(CUSTOMER, onlyNotificationOf(bizhubOwner).getBizCustomer());
	}

	@Test
	void anInstallationForOneCustomerRunsOnlyThatCustomer() {
		String originalCustomer = UtilImpl.CUSTOMER;
		try {
			UtilImpl.CUSTOMER = CUSTOMER;
			assertEquals(List.of(CUSTOMER), CockpitJob.getCockpitCustomerNames());
			cockpitRoles.remove(COCKPIT_ROLE);
			assertEquals(List.of(), CockpitJob.getCockpitCustomerNames());
		}
		finally {
			UtilImpl.CUSTOMER = originalCustomer;
		}
	}

	@Test
	void everyTextFieldIsShortenedToTheLengthItsDocumentDeclares() {
		User owner = cockpitUser("alice", null);
		Bean longNamed = mock(Bean.class);
		when(longNamed.getBizModule()).thenReturn("m".repeat(200));
		when(longNamed.getBizDocument()).thenReturn("d".repeat(200));
		when(longNamed.getBizId()).thenReturn(UUID.randomUUID().toString());
		when(longNamed.getBizKey()).thenReturn("k".repeat(2000));
		UserImpl sender = cockpitUser("bobby", null);
		sender.setContactName("n".repeat(300));

		EXT.getCockpit().notify(owner).title("t".repeat(300)).text("x".repeat(600)).link(longNamed).from(sender).send();
		EXT.getCockpit().remind(owner).at(minutesAgo(-60)).text("r".repeat(600)).about(longNamed).save();

		Notification notification = onlyNotificationOf(owner);
		assertEquals("t".repeat(199) + '\u2026', notification.getTitle());
		assertEquals("x".repeat(499) + '\u2026', notification.getText());
		assertEquals("n".repeat(199) + '\u2026', notification.getFromName());
		assertEquals("m".repeat(127) + '\u2026', notification.getLinkModuleName());
		assertEquals("d".repeat(127) + '\u2026', notification.getLinkDocumentName());
		Reminder reminder = CORE.getPersistence().newBizQL("select bean from " + REMINDERS + " where bean.ownerUserId = :userId")
										.putParameter("userId", owner.getId())
										.beanResult();
		assertNotNull(reminder);
		assertEquals("r".repeat(499) + '\u2026', reminder.getText());
		assertEquals("m".repeat(127) + '\u2026', reminder.getAboutModuleName());
		assertEquals("d".repeat(127) + '\u2026', reminder.getAboutDocumentName());
		assertEquals("k".repeat(1023) + '\u2026', reminder.getAboutBizKey());
	}

	private static Reminder reminder(Persistence p, Reminder reminder) {
		return Objects.requireNonNull(p.retrieve(AppConstants.ADMIN_MODULE_NAME, AppConstants.REMINDER_DOCUMENT_NAME, reminder.getBizId()));
	}

	/**
	 * Runs a statement in the thread's persistence and commits it.
	 */
	private static void sql(String statement) {
		Persistence p = CORE.getPersistence();
		p.newSQL(statement).execute();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	@Test
	void oneRunFiresAtMostItsCapOfRemindersAndTheNextRunTheRest() {
		User owner = cockpitUser("alice", null);
		Persistence p = CORE.getPersistence();
		Timestamp due = minutesAgo(1);
		for (int i = 0; i <= CockpitJob.MAX_REMINDERS_PER_RUN; i++) {
			p.save(reminder(owner, "Reminder " + i, due, null));
		}
		p.commit(false);
		p.evictAllCached();
		p.begin();

		runJob();
		assertEquals(1L, unfired(reopen(), owner), "one more than the cap waits for the next run");

		runJob();
		p = reopen();
		assertEquals(0L, unfired(p, owner));
		assertEquals(CockpitJob.MAX_REMINDERS_PER_RUN + 1L, count(p, NOTIFICATIONS, owner));
	}

	/**
	 * Plan decision 64: a user's unfired reminders and the reminder notifications they got in the last 24 hours count
	 * towards the cap; a reminder notification a minute older than that does not.
	 */
	@Test
	void theUnfiredRemindersAndTheReminderNotificationsOfTheLast24HoursCountTowardsTheCap() {
		User owner = cockpitUser("alice", null);
		Persistence p = CORE.getPersistence();
		Timestamp due = minutesAgo(-60);
		for (int i = 0; i < Cockpit.MAX_UNFIRED_REMINDERS - 1; i++) {
			p.save(reminder(owner, "Reminder " + i, due, null));
		}
		Notification inTheWindow = p.save(reminderNotification(owner, "A minute inside the window", minutesAgo((24 * 60) - 1)));
		p.save(reminderNotification(owner, "A minute before the window", minutesAgo((24 * 60) + 1)));
		// another kind of notification does not count
		p.save(notification(owner, "A system notice", minutesAgo(1), null));
		p.commit(false);
		p.evictAllCached();
		p.begin();

		ValidationException e = assertThrows(ValidationException.class, EXT.getCockpit().remind(owner).at(due).text("One too many")::save);

		assertEquals("You have 200 reminders, counting those that fired in the last 24 hours. Delete one, or wait, before adding another.",
						e.getMessages().get(0).getText());
		assertEquals(Cockpit.MAX_UNFIRED_REMINDERS - 1, unfired(CORE.getPersistence(), owner));

		// once that notification is older than the window, there is room
		Notification older = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME,
																					AppConstants.NOTIFICATION_DOCUMENT_NAME,
																					inTheWindow.getBizId()));
		older.setCreatedTime(minutesAgo((24 * 60) + 1));
		commit(older);
		EXT.getCockpit().remind(owner).at(due).text("Now there is room").save();
		assertEquals(Cockpit.MAX_UNFIRED_REMINDERS, unfired(CORE.getPersistence(), owner));
	}

	/**
	 * Plan decision 64: deleting a reminder that fired frees no place, as its notification is what counts.
	 */
	@Test
	void deletingAFiredReminderFreesNoPlace() {
		User owner = cockpitUser("alice", null);
		Persistence p = CORE.getPersistence();
		Timestamp due = minutesAgo(-60);
		for (int i = 0; i < Cockpit.MAX_UNFIRED_REMINDERS - 1; i++) {
			p.save(reminder(owner, "Reminder " + i, due, null));
		}
		Reminder fired = commit(reminder(owner, "Due a minute ago", minutesAgo(1), null));
		runJob();
		reopen();
		assertEquals(1L, count(CORE.getPersistence(), NOTIFICATIONS, owner), "it fired");

		assertTrue(CockpitStaticSingleton.get().deleteReminder(owner, fired.getBizId()));
		reopen();

		assertThrows(ValidationException.class, EXT.getCockpit().remind(owner).at(due).text("Into the deleted one's place")::save);
	}

	/**
	 * Updating a reminder does not count it against itself: at the cap, an unfired reminder can still be moved.
	 */
	@Test
	void anUpdateAtTheCapDoesNotCountTheReminderItself() {
		User owner = cockpitUser("alice", null);
		Persistence p = CORE.getPersistence();
		Timestamp due = minutesAgo(-60);
		Reminder unfired = null;
		for (int i = 0; i < Cockpit.MAX_UNFIRED_REMINDERS - 1; i++) {
			unfired = p.save(reminder(owner, "Reminder " + i, due, null));
		}
		p.save(reminderNotification(owner, "Fired an hour ago", minutesAgo(60)));
		p.commit(false);
		p.evictAllCached();
		p.begin();

		Reminder moved = Objects.requireNonNull(CockpitStaticSingleton.get().getReminder(owner, Objects.requireNonNull(unfired).getBizId()));
		moved.setDueTime(minutesAgo(-90));
		CockpitStaticSingleton.get().saveReminder(owner, moved);

		assertEquals(Cockpit.MAX_UNFIRED_REMINDERS - 1, unfired(CORE.getPersistence(), owner));
		assertThrows(ValidationException.class, EXT.getCockpit().remind(owner).at(due).text("One too many")::save);
	}

	/**
	 * Plan decision 64: a reminder is saved only when it is due in the future, on create and on update, so saving a
	 * fired reminder cannot re-arm it to fire again at once.
	 */
	@Test
	void aReminderNotDueInTheFutureIsRefusedOnCreateAndUpdate() {
		User owner = cockpitUser("alice", null);
		Receiver receiver = receiver(owner);
		Reminder unfired = commit(reminder(owner, "Unfired", minutesAgo(-60), null));
		Reminder fired = commit(reminder(owner, "Fired", minutesAgo(10), minutesAgo(9)));

		InternalCockpit cockpit = CockpitStaticSingleton.get();

		ValidationException create = assertThrows(ValidationException.class, EXT.getCockpit().remind(owner).at(minutesAgo(1)).text("Past")::save);
		Reminder movedBack = Objects.requireNonNull(cockpit.getReminder(owner, unfired.getBizId()));
		movedBack.setDueTime(minutesAgo(1));
		ValidationException update = assertThrows(ValidationException.class, () -> cockpit.saveReminder(owner, movedBack));
		Reminder rearmed = Objects.requireNonNull(cockpit.getReminder(owner, fired.getBizId()));
		rearmed.setFiredTime(null);
		ValidationException refire = assertThrows(ValidationException.class, () -> cockpit.saveReminder(owner, rearmed));

		for (ValidationException e : List.of(create, update, refire)) {
			assertEquals("A reminder must be due in the future.", e.getMessages().get(0).getText());
		}
		assertTrue(receiver.messages.isEmpty());
	}

	@Test
	void savingAnotherUsersReminderIsRefused() {
		User alice = cockpitUser("alice", null);
		User bob = cockpitUser("bobby", null);
		Reminder bobs = reminder(bob, "Bob's", minutesAgo(-60), null);
		InternalCockpit cockpit = CockpitStaticSingleton.get();

		assertThrows(IllegalArgumentException.class, () -> cockpit.saveReminder(alice, bobs));
		assertEquals(0L, count(CORE.getPersistence(), REMINDERS, bob));
	}

	@Test
	void savingTheReminderOfTheSameUserIdInAnotherCustomerIsRefused() {
		User alice = cockpitUser("alice", null);
		UserImpl elsewhere = cockpitUser("alice in demo", null);
		elsewhere.setId(alice.getId());
		elsewhere.setCustomerName("demo");
		Reminder theirs = reminder(elsewhere, "Elsewhere", minutesAgo(-60), null);
		InternalCockpit cockpit = CockpitStaticSingleton.get();

		assertThrows(IllegalArgumentException.class, () -> cockpit.saveReminder(alice, theirs));
		assertEquals(0L, count(CORE.getPersistence(), REMINDERS, alice));
	}

	@Test
	void fromIsTheUsersNameWhenTheyHaveNoContactName() {
		User recipient = cockpitUser("alice", null);
		UserImpl sender = cockpitUser("bobby", null);
		sender.setContactName(null);

		EXT.getCockpit().notify(recipient).title("From a user with no contact").from(sender).send();

		assertEquals("bobby", onlyNotificationOf(recipient).getFromName());
	}

	@Test
	void sendingOrSavingWithoutAPersistenceUserFailsClearly() throws Exception {
		User recipient = cockpitUser("alice", null);
		AbstractPersistence caller = AbstractPersistence.get();
		var notify = EXT.getCockpit().notify(recipient).title("No user");
		var remind = EXT.getCockpit().remind(recipient).at(new Timestamp()).text("No user");
		Field threadLocal = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		threadLocal.setAccessible(true);
		AbstractHibernatePersistence noUser = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
		try {
			// no persistence on the thread
			((ThreadLocal<?>) threadLocal.get(null)).remove();
			assertThrows(IllegalStateException.class, notify::send);
			// a persistence on the thread, with no user
			noUser.setForThread();
			assertThrows(IllegalStateException.class, remind::save);
		}
		finally {
			caller.setForThread();
			noUser.close();
		}
		assertEquals(0L, count(caller, NOTIFICATIONS, recipient));
		assertEquals(0L, count(caller, REMINDERS, recipient));
	}

	private static long unfired(Persistence p, User owner) {
		Number result = p.newBizQL("select count(bean) from " + REMINDERS + " where bean.ownerUserId = :userId and bean.firedTime is null")
							.putParameter("userId", owner.getId())
							.scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	/**
	 * Makes a user's security user the customer's public user, committed so that the repository's own connection sees
	 * it.
	 */
	private static void makePublicUser(UserImpl user) {
		UserExtension publicUser = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME,
																							AppConstants.USER_DOCUMENT_NAME,
																							user.getId()));
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		commit(configuration);
	}

	/**
	 * Takes an interceptor out of a customer again, which has no method to do so.
	 */
	@SuppressWarnings("java:S3011") // the customer's interceptors have no remover; tests must leave the customer as it was
	private static void removeInterceptor(CustomerImpl customer, InterceptorMetaDataImpl interceptor) throws Exception {
		Field interceptors = CustomerImpl.class.getDeclaredField("interceptors");
		interceptors.setAccessible(true);
		((Map<?, ?>) interceptors.get(customer)).remove(interceptor.getClassName());
		Field reversed = CustomerImpl.class.getDeclaredField("reversedInterceptors");
		reversed.setAccessible(true);
		((List<?>) reversed.get(customer)).remove(interceptor);
	}

	/**
	 * Re-establishes the thread's persistence as the super user after the job closed it.
	 */
	private Persistence reopen() {
		AbstractPersistence result = AbstractPersistence.get();
		result.setUser(superUser);
		result.begin();
		return result;
	}

	private static Timestamp minutesAgo(long minutes) {
		return new Timestamp(System.currentTimeMillis() - TimeUnit.MINUTES.toMillis(minutes));
	}

	private static Timestamp daysAgo(long days) {
		return new Timestamp(System.currentTimeMillis() - TimeUnit.DAYS.toMillis(days));
	}

	private static Notification notification(User recipient, String title, Timestamp created, Timestamp read) {
		Notification result = Notification.newInstance(recipient);
		result.setRecipientUserId(recipient.getId());
		result.setKind(Kind.system);
		result.setTitle(title);
		result.setCreatedTime(created);
		result.setReadTime(read);
		return result;
	}

	/**
	 * A reminder notification for a user, created at the time given, as the job makes when a reminder fires.
	 */
	private static Notification reminderNotification(User recipient, String title, Timestamp created) {
		Notification result = notification(recipient, title, created, null);
		result.setKind(Kind.reminder);
		return result;
	}

	private static Reminder reminder(User owner, String text, Timestamp due, Timestamp fired) {
		Reminder result = CockpitStaticSingleton.get().newReminder(owner);
		result.setText(text);
		result.setDueTime(due);
		result.setFiredTime(fired);
		return result;
	}

	/**
	 * Saves and commits a bean in the thread's persistence, so that other transactions see it.
	 */
	private static <T extends PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	private static long count(Persistence p, String from, User user) {
		String userBinding = from.startsWith("{admin.Notification}") ? "recipientUserId" : "ownerUserId";
		Number result = p.newBizQL("select count(bean) from " + from + " where bean." + userBinding + " = :userId")
							.putParameter("userId", user.getId())
							.scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	private static Notification onlyNotificationOf(User recipient) {
		List<Notification> result = CORE.getPersistence().newBizQL("select bean from " + NOTIFICATIONS + " where bean.recipientUserId = :userId")
																.putParameter("userId", recipient.getId())
																.beanResults();
		assertEquals(1, result.size());
		return result.get(0);
	}

	private UserImpl cockpitUser(String name, String dataGroupId) {
		return user(name, dataGroupId, true);
	}

	/**
	 * A user, saved as a security user too (see {@link #persist(UserImpl, String)}), so their name must be a valid user
	 * name: at least 4 characters (hence "bobby"), and unique in the test.
	 */
	private UserImpl user(String name, String dataGroupId, boolean cockpitRole) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName(name);
		result.setId(UUID.randomUUID().toString());
		result.setContactName(name + " Contact");
		result.setDataGroupId(dataGroupId);
		if (cockpitRole) {
			result.addRole((RoleImpl) Objects.requireNonNull(superUser.getCustomer().getModule(AppConstants.ADMIN_MODULE_NAME).getRole("BasicUser")));
		}
		persist(result, cockpitRole ? COCKPIT_ROLE : "admin.ContactViewer");
		return result;
	}

	/**
	 * Saves and commits a security user with the user's id and name and one role, as the job loads a reminder's owner
	 * from the database to see whether they can still use the cockpit.
	 */
	private static UserExtension persist(UserImpl user, String roleName) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setBizId(user.getId());
		result.setUserName(user.getName());
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(roleName);
		result.addRolesElement(role);
		return commit(result);
	}

	/**
	 * Moves a user's security user to another customer, so that the job finds them as an owner there.
	 */
	private void moveToCustomer(UserImpl user, String customerName) {
		user.setCustomerName(customerName);
		movedUserIds.add(user.getId());
		sql("update ADM_SecurityUser set bizCustomer = '" + customerName + "' where bizId = '" + user.getId() + "'");
	}

	/**
	 * Runs the job as Quartz does, with the customers that have cockpit roles worked out as at startup.
	 */
	private static void runJob() {
		runJob(CockpitJob.getCockpitCustomerNames());
	}

	/**
	 * Runs the job as Quartz does, for the customers given in its data.
	 */
	private static void runJob(List<String> customerNames) {
		JobDataMap data = new JobDataMap();
		data.put(CockpitJob.CUSTOMER_NAMES, customerNames);
		JobExecutionContext context = mock(JobExecutionContext.class);
		when(context.getMergedJobDataMap()).thenReturn(data);
		new CockpitJob().execute(context);
	}

	private Receiver receiver(User user) {
		Receiver result = new Receiver(user.getId());
		PushMessage.RECEIVERS.add(result);
		return result;
	}

	/**
	 * A push receiver that records each message and, when it arrives, how many of its user's notifications and
	 * reminders another transaction can see, which shows whether the push came after the commit.
	 */
	private final class Receiver implements PushMessageReceiver {
		private final String userId;
		private final List<PushMessage> messages = new ArrayList<>();
		private final List<Long> committedNotifications = new ArrayList<>();
		private final List<Long> committedReminders = new ArrayList<>();

		private Receiver(String userId) {
			this.userId = userId;
		}

		@Override
		public String forUserId() {
			return userId;
		}

		@Override
		public void sendMessage(PushMessage message) {
			messages.add(message);
			AbstractHibernatePersistence other = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
			try {
				other.setUser(superUser);
				other.begin();
				UserImpl user = new UserImpl();
				user.setId(userId);
				committedNotifications.add(Long.valueOf(count(other, NOTIFICATIONS, user)));
				committedReminders.add(Long.valueOf(count(other, REMINDERS, user)));
				other.rollback();
			}
			finally {
				other.close();
			}
		}
	}

	/**
	 * Skyve's persistence, recording whether its transaction is still active when it is closed, and failing the close
	 * when told to.
	 */
	public static class RecordingPersistence extends HibernateContentPersistence {
		private static final long serialVersionUID = 1L;

		/** For each close, whether the transaction was still active. */
		static final List<Boolean> ACTIVE_AT_CLOSE = new ArrayList<>();
		/** Whether a close fails, after closing. */
		static boolean failClose = false;

		static void reset() {
			ACTIVE_AT_CLOSE.clear();
			failClose = false;
		}

		@Override
		@SuppressWarnings("resource") // the persistence owns its entity manager
		public void close() {
			ACTIVE_AT_CLOSE.add(Boolean.valueOf(getEntityManager().getTransaction().isActive()));
			super.close();
			if (failClose) {
				throw new IllegalStateException("test: the close fails");
			}
		}
	}

	/**
	 * Skyve's dynamic persistence, failing every rollback, which a commit of a rollback-only transaction asks for.
	 */
	public static class FailingRollbackDynamicPersistence extends RDBMSDynamicPersistence {
		private static final long serialVersionUID = 1L;

		/** How many rollbacks were asked for. */
		static final AtomicInteger rollbacks = new AtomicInteger();

		@Override
		public void rollback() {
			rollbacks.incrementAndGet();
			throw new IllegalStateException("test: the rollback fails");
		}
	}

	/**
	 * Makes the transaction rollback-only, without throwing, when a notification is saved.
	 */
	public static class RollbackOnlyInterceptor extends Interceptor {
		@Override
		public boolean beforeSave(Document document, PersistentBean bean) {
			if (bean instanceof Notification) {
				CORE.getPersistence().setRollbackOnly();
			}
			return false;
		}
	}
}
