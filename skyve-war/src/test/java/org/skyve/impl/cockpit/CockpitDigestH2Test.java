package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.time.Instant;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.owasp.encoder.Encode;
import org.quartz.JobDataMap;
import org.quartz.JobExecutionContext;
import org.skyve.CORE;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.app.admin.MessageThread;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Notification.Kind;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.mail.CaptureMailService;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.customer.CustomerModuleRoleMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerRoleMetaData;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.Mail;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.Group.GroupExtension;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;
import modules.admin.domain.Group;
import modules.admin.domain.GroupRole;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Tests the cockpit's email digest of unread messages through the real job ({@code CockpitJob.execute}), with mail
 * captured by {@link CaptureMailService}: who gets a digest and who is skipped, what it says and how it encodes what
 * users typed, its links and language, the cap per run, the cadence per customer, and what is marked when.
 *
 * <p>The notifications, users, contacts and roles are real rows in H2. The digest reads each recipient's threads,
 * messages and preference through {@link CockpitMessages}, whose implementation is built in another stream, so these
 * tests give the cockpit a {@link FakeMessages} that answers those three calls from data the test sets, in the shapes
 * {@link CockpitMessages} fixes, and refuses every other call.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class CockpitDigestH2Test extends AbstractH2TestTruncate {
	private static final String COCKPIT_ROLE = "admin.BasicUser";
	private static final String OTHER_ROLE = "admin.ContactViewer";
	private static final String NOTIFICATIONS = "{admin.Notification} as bean";
	private static final String HOME_URL = "https://skyve.test/app/";

	private final CaptureMailService capture = new CaptureMailService();
	private final FakeMessages messages = new FakeMessages();
	private User superUser;
	private Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private int originalInterval;
	private int originalDelay;
	private boolean originalIncludesText;
	private String originalServerUrl;
	private String originalContext;
	private String originalHomeUri;
	/** The ids of the security users this test moved to another customer. */
	private final List<String> movedUserIds = new ArrayList<>();

	@BeforeEach
	void switchTheCockpitOn() throws ReflectiveOperationException {
		superUser = CORE.getPersistence().getUser();
		cockpitRoles = ((CustomerImpl) superUser.getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
		originalInterval = UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES;
		originalDelay = UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES;
		originalIncludesText = UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT;
		originalServerUrl = UtilImpl.SERVER_URL;
		originalContext = UtilImpl.SKYVE_CONTEXT;
		originalHomeUri = UtilImpl.HOME_URI;
		UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES = 15;
		UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES = 30;
		UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT = true;
		UtilImpl.SERVER_URL = "https://skyve.test";
		UtilImpl.SKYVE_CONTEXT = "/app";
		UtilImpl.HOME_URI = "/";
		// as at start-up: no customer's digest has run
		lastDigestRuns().clear();
		PushMessage.RECEIVERS.clear();
		capture.install();
		CockpitStaticSingleton.set(new DefaultCockpit() {
			@Override
			public @Nonnull CockpitMessages messages() {
				return messages;
			}
		});
	}

	@AfterEach
	void switchTheCockpitOff() {
		CockpitStaticSingleton.setDefault();
		capture.uninstall();
		PushMessage.RECEIVERS.clear();
		UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES = originalInterval;
		UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES = originalDelay;
		UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT = originalIncludesText;
		UtilImpl.SERVER_URL = originalServerUrl;
		UtilImpl.SKYVE_CONTEXT = originalContext;
		UtilImpl.HOME_URI = originalHomeUri;
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
		// the job closes the thread's persistence, so the truncate after each test needs another
		Persistence p = reopen();
		// back to the test's customer, so that the truncate deletes them with their contacts
		for (String userId : movedUserIds) {
			putInCustomer(p, userId, CUSTOMER);
		}
	}

	/**
	 * A recipient with no stream open gets one email about their old unread messages, read as themselves, which marks
	 * the notifications it covers, so a later run does not send them again.
	 */
	@Test
	void anOfflineUserGetsOneDigestOfTheirOldUnreadMessagesWhichMarksThem() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		UserImpl bob = user("bobby", "bob@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(35), alice, bob);
		post(direct, alice, Kind.message, "bobby Contact", "Are you coming to the review?", minutesAgo(40));
		Timestamp latest = minutesAgo(35);
		post(direct, alice, Kind.message, "bobby Contact", "It starts at three.", latest);
		long before = System.currentTimeMillis() - 1000L;

		runJob();

		Mail mail = capture.getLastSent();
		assertEquals(1, capture.getSent().size());
		assertEquals(Set.of("alice@skyve.test"), mail.getRecipientEmailAddresses());
		assertEquals("2 unread messages in Admin", mail.getSubject());
		String body = Objects.requireNonNull(mail.getBody());
		assertTrue(body.contains("<p>You have 2 unread messages in 1 conversation.</p>"), body);
		assertTrue(body.contains("<h3>bobby Contact</h3><p>2 unread</p>"), body);
		assertTrue(body.indexOf("It starts at three.") < body.indexOf("Are you coming to the review?"), "newest first: " + body);
		String time = superUser.getCustomer().getDefaultTimestampConverter().toDisplayValue(latest);
		String zone = DateTimeFormatter.ofPattern("zzz", Locale.ENGLISH).withZone(ZoneId.systemDefault()).format(Instant.ofEpochMilli(latest.getTime()));
		assertTrue(body.contains("<p><b>bobby Contact</b> " + Encode.forHtml(time + ' ' + zone) + "<br>It starts at three.</p>"), body);
		assertTrue(body.contains("<a href=\"" + HOME_URL + "?t=" + direct + "\">Open the conversation</a>"), body);
		assertTrue(body.contains("<p>You get this email because you have unread messages in Admin. To stop these emails, open the Cockpit, " +
									"choose Messages and turn off “Email me a digest of unread messages” at the foot of the list of conversations.</p>"),
					body);
		assertTrue(body.startsWith("<div lang=\"en\" dir=\"ltr\">"), body);
		assertEquals(0L, undigested(alice));
		for (Notification notification : notificationsOf(alice)) {
			assertTrue(Objects.requireNonNull(notification.getDigestedTime()).getTime() >= before, "marked when it was sent");
		}
		// read as alice, and only through the three calls a digest makes
		assertEquals(List.of("preferences " + alice.getId(), "thread " + alice.getId(), "messages " + alice.getId()), messages.calls);
		// each call ran on the job's super user, whose own scopes are customer-wide, so an elevation inside a call that
		// resets the scopes to the persistence user's own cannot narrow the digest's later queries
		assertEquals(3, messages.persistenceUsers.size());
		for (User persistenceUser : messages.persistenceUsers) {
			assertTrue(persistenceUser instanceof SuperUser, persistenceUser.getName());
			assertEquals("cockpitJob", persistenceUser.getName());
			assertEquals(CUSTOMER, persistenceUser.getCustomerName());
		}

		forgetDigestRuns();
		runJob();

		assertEquals(1, capture.getSent().size(), "each notification is in one digest only");
	}

	/**
	 * A recipient with a stream open is online and is not mailed; their notifications are left as they are and go in
	 * a digest once the stream is stale.
	 */
	@Test
	void anOnlineUserIsNotMailedAndTheirNotificationsWaitUntilTheyGoAway() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		post(direct, alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		Stream stream = new Stream(alice.getId());
		PushMessage.RECEIVERS.add(stream);

		runJob();

		assertTrue(capture.getSent().isEmpty());
		assertEquals(1L, undigested(alice));

		stream.stale = true;
		forgetDigestRuns();
		runJob();

		assertEquals(1, capture.getSent().size());
		assertEquals(0L, undigested(alice));
	}

	/**
	 * Nobody is mailed about messages they have read, or about notifications younger than the delay; a digest includes
	 * those once they are old enough.
	 */
	@Test
	void readNotificationsAndThoseYoungerThanTheDelayAreNotMailed() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(10), alice);
		Notification read = post(direct, alice, Kind.message, "bobby Contact", "Seen", minutesAgo(40));
		read.setReadTime(minutesAgo(39));
		commit(read);
		post(direct, alice, Kind.mention, "bobby Contact", "Too young", minutesAgo(10));

		runJob();

		assertTrue(capture.getSent().isEmpty());

		UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES = 5;
		forgetDigestRuns();
		runJob();

		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertEquals("1 unread message in Admin", capture.getLastSent().getSubject());
		assertTrue(body.contains("<p>You have 1 unread message in 1 conversation.</p>"), body);
		assertTrue(body.contains("Too young"), body);
		assertFalse(body.contains("Seen"), body);
	}

	/**
	 * Nobody is mailed who turned the digest off, has no email address, is inactive or holds no cockpit role, and
	 * their notifications are left unmarked; the others are still mailed, whether their cockpit role is their own,
	 * through a group or through a customer role. The recipients' query leaves out those whose column says the digest
	 * is off, those with no email address, the inactive and those with no cockpit role, so they cost no eligibility
	 * check; a notification that links to no thread is not picked either. The preference the cockpit answers is still
	 * obeyed.
	 */
	@Test
	void nobodyIsMailedWithTheDigestOffNoEmailAddressInactiveOrNoCockpitRole() throws ReflectiveOperationException {
		UserImpl off = user("olive", "olive@skyve.test", COCKPIT_ROLE);
		UserImpl columnOff = user("colin", "colin@skyve.test", COCKPIT_ROLE);
		sql(CORE.getPersistence(), "update ADM_SecurityUser set cockpit_digest = false where bizId = '" + columnOff.getId() + "'");
		UserImpl noEmail = user("noemail", "noemail@skyve.test", COCKPIT_ROLE);
		// a user is saved with an email address, but one can be cleared from the contact
		sql(CORE.getPersistence(), "update ADM_Contact set email1 = null where bizId = (select contact_id from ADM_SecurityUser where bizId = '" +
										noEmail.getId() + "')");
		UserImpl noThread = user("nothread", "nothread@skyve.test", COCKPIT_ROLE);
		commit(notification(noThread, Kind.message, null, null, minutesAgo(40)));
		UserImpl noRole = user("norole", "norole@skyve.test", OTHER_ROLE);
		UserImpl inactive = user("inactive", "inactive@skyve.test", COCKPIT_ROLE);
		sql(CORE.getPersistence(), "update ADM_SecurityUser set inactive = true where bizId = '" + inactive.getId() + "'");
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		UserImpl grouped = user("grouped", "grouped@skyve.test", OTHER_ROLE);
		inGroupWith(grouped, COCKPIT_ROLE);
		CustomerImpl customer = (CustomerImpl) superUser.getCustomer();
		String customerRoleName = "Messenger" + System.nanoTime();
		customer.putRole(customerRole(customerRoleName, COCKPIT_ROLE));
		try {
			UserImpl customerRoleHolder = user("messenger", "messenger@skyve.test", customerRoleName);
			messages.digestOff.add(off.getId());
			List<UserImpl> skipped = List.of(off, columnOff, noEmail, noRole, inactive);
			for (UserImpl recipient : skipped) {
				String thread = messages.thread("direct", "bobby Contact", null, minutesAgo(40), recipient);
				post(thread, recipient, Kind.message, "bobby Contact", "For " + recipient.getName(), minutesAgo(40));
			}
			for (UserImpl recipient : List.of(alice, grouped, customerRoleHolder)) {
				String thread = messages.thread("direct", "bobby Contact", null, minutesAgo(40), recipient);
				post(thread, recipient, Kind.message, "bobby Contact", "For " + recipient.getName(), minutesAgo(40));
			}
			ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
			ProvidedRepository watched = spy(original);
			ProvidedRepositoryFactory.set(watched);
			try {
				runJob();
			}
			finally {
				ProvidedRepositoryFactory.set(original);
			}

			assertEquals(Set.of("alice@skyve.test", "grouped@skyve.test", "messenger@skyve.test"), new HashSet<>(sentTo(capture.getSent())));
			for (UserImpl recipient : skipped) {
				assertEquals(1L, undigested(recipient), recipient.getName());
			}
			assertEquals(1L, undigested(noThread));
			// by name: the user given to populatePermissions has no id until it is populated
			Set<String> leftOutInTheQuery = Set.of(columnOff.getName(),
													noEmail.getName(),
													noThread.getName(),
													noRole.getName(),
													inactive.getName());
			verify(watched, never()).populatePermissions(argThat(user -> leftOutInTheQuery.contains(user.getName())));
			assertTrue(messages.calls.contains("preferences " + off.getId()), "the cockpit's answer is the authority");
		}
		finally {
			removeCustomerRole(customer, customerRoleName);
		}
	}

	/**
	 * Gives a user's security user a new group with one role, committed.
	 */
	private static void inGroupWith(UserImpl user, String roleName) {
		GroupExtension group = Group.newInstance();
		group.setName("Group of " + user.getName());
		GroupRole role = GroupRole.newInstance();
		role.setRoleName(roleName);
		group.addRolesElement(role);
		group = commit(group);
		UserExtension security = Objects.requireNonNull(CORE.getPersistence().retrieve(AdminDocument.USER, user.getId()));
		security.addGroupsElement(group);
		commit(security);
	}

	/**
	 * Makes a customer role that includes one module role.
	 */
	static CustomerRoleMetaData customerRole(String name, String moduleDotRoleName) {
		CustomerRoleMetaData result = new CustomerRoleMetaData();
		result.setName(name);
		result.setDescription(name);
		CustomerModuleRoleMetaData moduleRole = new CustomerModuleRoleMetaData();
		int dot = moduleDotRoleName.indexOf('.');
		moduleRole.setModuleName(moduleDotRoleName.substring(0, dot));
		moduleRole.setName(moduleDotRoleName.substring(dot + 1));
		result.getRoles().add(moduleRole);
		return result;
	}

	/**
	 * Takes a customer role this test added out of the customer's metadata again, which has no way to remove one.
	 */
	@SuppressWarnings("unchecked")
	static void removeCustomerRole(CustomerImpl customer, String name) throws ReflectiveOperationException {
		Field roles = CustomerImpl.class.getDeclaredField("roles");
		roles.setAccessible(true);
		((Map<String, CustomerRoleMetaData>) roles.get(customer)).remove(name);
	}

	/**
	 * Plan decision 65: the customer's public user is never mailed, even with a cockpit role and an email address.
	 */
	@Test
	void theCustomersPublicUserIsNeverMailed() {
		UserImpl publicUser = user("public." + System.nanoTime(), "public@skyve.test", COCKPIT_ROLE);
		makePublicUser(publicUser);
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		for (UserImpl recipient : List.of(publicUser, alice)) {
			String thread = messages.thread("direct", "bobby Contact", null, minutesAgo(40), recipient);
			post(thread, recipient, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		}

		runJob();

		assertEquals(1, capture.getSent().size());
		assertEquals(Set.of("alice@skyve.test"), capture.getLastSent().getRecipientEmailAddresses());
		assertEquals(1L, undigested(publicUser));
	}

	/**
	 * When the public user cannot be found out, the customer's digest run is skipped, so nobody is mailed and nothing
	 * is marked; the next run mails them.
	 */
	@Test
	void aPublicUserLookupThatFailsSkipsTheCustomersRun() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String thread = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		post(thread, alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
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

		assertTrue(capture.getSent().isEmpty());
		assertEquals(1L, undigested(alice));

		forgetDigestRuns();
		runJob();

		assertEquals(1, capture.getSent().size());
	}

	/**
	 * Every value a user typed (a message, an author's name, a channel's title) is shown as typed: a character
	 * reference stays a reference, a tag is text, and nothing becomes live markup. Text is cut at 300 characters and
	 * keeps its line breaks.
	 */
	@Test
	void everyUserValueIsShownAsTypedAndTextIsCutAt300Characters() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String typed = "&lt;script&gt; then <script>alert(1)</script> and &amp;\nnext line " + "x".repeat(400);
		String channel = messages.thread("channel", "<script>alert(2)</script> &amp; &lt;b&gt;", null, minutesAgo(40), alice);
		post(channel, alice, Kind.mention, "<script>alert(3)</script> &amp; &lt;i&gt;", typed, minutesAgo(40));

		runJob();

		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertTrue(body.contains("&amp;lt;script&amp;gt; then &lt;script&gt;alert(1)&lt;/script&gt; and &amp;amp;<br>next line xxx"), body);
		assertTrue(body.contains("<h3>&lt;script&gt;alert(2)&lt;/script&gt; &amp;amp; &amp;lt;b&amp;gt;</h3>"), body);
		assertTrue(body.contains("<b>&lt;script&gt;alert(3)&lt;/script&gt; &amp;amp; &amp;lt;i&amp;gt;</b>"), body);
		assertFalse(body.toLowerCase().contains("<script"), body);
		String cut = typed.substring(0, 299) + '…';
		assertTrue(body.contains(Encode.forHtml(cut).replace("\n", "<br>") + "</p>"), "cut at 300 characters, the ellipsis included: " + body);
		assertFalse(body.contains("x".repeat(400)), body);
	}

	/**
	 * A message is shown as the panel reads it now: an edited message with its edited text (not its notification's
	 * old excerpt), and a deleted one (whose notification the delete removed) not at all. Two notifications of one
	 * message count it once. An author who is not known is "Someone", and a thread with no name is named by its kind.
	 */
	@Test
	void aMessageIsShownAsItReadsNowAndADeletedOneNeverAppears() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", null, null, minutesAgo(30), alice);
		Notification edited = post(direct, alice, Kind.message, "bobby Contact", "After the edit", minutesAgo(40));
		edited.setText("Before the edit");
		commit(edited);
		commit(notification(alice, Kind.mention, direct, edited.getLinkMessageId(), minutesAgo(40)));
		String deletedId = messages.message(direct, "bobby Contact", "Deleted text", minutesAgo(35));
		messages.delete(direct, deletedId);
		post(direct, alice, Kind.message, null, "From someone gone", minutesAgo(30));

		runJob();

		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertTrue(body.contains("After the edit"), body);
		assertFalse(body.contains("Before the edit"), body);
		assertFalse(body.contains("Deleted text"), body);
		assertTrue(body.contains("<p><b>Someone</b> "), body);
		assertTrue(body.contains("<h3>Direct message</h3><p>2 unread</p>"), body);
		assertEquals(0L, undigested(alice), "both of the edited message's notifications are covered");
	}

	/**
	 * With {@code cockpit.digestIncludesText} false, the email lists only the conversations and their counts: no text
	 * and no author, and no message is read.
	 */
	@Test
	void withoutTextTheDigestListsOnlyConversationsAndCounts() {
		UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT = false;
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String channel = messages.thread("channel", "Planning", null, minutesAgo(40), alice);
		post(channel, alice, Kind.mention, "Eve Author", "Secret words", minutesAgo(40));
		post(channel, alice, Kind.mention, "Eve Author", "More secret words", minutesAgo(39));

		runJob();

		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertTrue(body.contains("<h3>Planning</h3><p>2 unread</p><p><a href="), body);
		assertFalse(body.contains("Secret words"), body);
		assertFalse(body.contains("Eve Author"), body);
		assertFalse(messages.calls.contains("messages " + alice.getId()), messages.calls.toString());
	}

	/**
	 * A thread's link opens the thread; a record thread's opens the record with the panel on its thread, unless the
	 * record has been deleted, when it opens the thread and names it as a deleted record.
	 */
	@Test
	void linksOpenTheThreadOrTheRecordWithItsThread() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String recordId = UUID.randomUUID().toString();
		String invoice = messages.thread("record", "INV-2291", about(recordId, false), minutesAgo(40), alice);
		String goneId = UUID.randomUUID().toString();
		String gone = messages.thread("record", "INV-1000", about(goneId, true), minutesAgo(41), alice);
		post(invoice, alice, Kind.mention, "bobby Contact", "See this invoice", minutesAgo(40));
		post(gone, alice, Kind.mention, "bobby Contact", "See that invoice", minutesAgo(41));

		runJob();

		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertTrue(body.contains("<a href=\"" + HOME_URL + "?a=e&amp;m=admin&amp;d=Contact&amp;i=" + recordId + "&amp;t=" + invoice + "\">"), body);
		assertTrue(body.contains("<h3>Deleted record: INV-1000</h3>"), body);
		assertTrue(body.contains("<a href=\"" + HOME_URL + "?t=" + gone + "\">"), body);
		assertFalse(body.contains(goneId), "no link to a deleted record");
	}

	/**
	 * Conversations come most recently active first, and each shows the newest three of the messages that notified
	 * the recipient, not other messages of the thread, while its count is all of them.
	 */
	@Test
	void conversationsComeMostRecentlyActiveFirstWithTheNewestThreeNotifiedMessages() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String channel = messages.thread("channel", "Busy channel", null, minutesAgo(40), alice);
		for (int i = 1; i <= 4; i++) {
			post(channel, alice, Kind.mention, "bobby Contact", "Mention " + i, minutesAgo(60L - (5L * i)));
		}
		messages.message(channel, "carol Contact", "Chatter that notified nobody", minutesAgo(43));
		String direct = messages.thread("direct", "dave Contact", null, minutesAgo(31), alice);
		post(direct, alice, Kind.message, "dave Contact", "A direct message", minutesAgo(31));

		runJob();

		Mail mail = capture.getLastSent();
		assertEquals("5 unread messages in Admin", mail.getSubject());
		String body = Objects.requireNonNull(mail.getBody());
		assertTrue(body.contains("<p>You have 5 unread messages in 2 conversations.</p>"), body);
		assertTrue(body.indexOf("<h3>dave Contact</h3>") < body.indexOf("<h3>Busy channel</h3>"), "most recently active first: " + body);
		assertTrue(body.contains("<h3>Busy channel</h3><p>4 unread</p>"), body);
		assertTrue(body.indexOf("Mention 4") < body.indexOf("Mention 3"), body);
		assertTrue(body.indexOf("Mention 3") < body.indexOf("Mention 2"), body);
		assertFalse(body.contains("Mention 1"), "three only: " + body);
		assertFalse(body.contains("Chatter"), body);
		assertEquals(0L, undigested(alice), "all five are covered");
	}

	/**
	 * A thread the recipient can no longer reach is left out, and its notifications are marked unmailed, so that they
	 * stop coming back; when that leaves nothing, nothing is sent, and the next run does not look at them again.
	 */
	@Test
	void aThreadTheRecipientCanNoLongerReachIsLeftOutAndItsNotificationsStopComingBack() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		UserImpl bob = user("bobby", "bob@skyve.test", COCKPIT_ROLE);
		String reachable = messages.thread("channel", "Still a member", null, minutesAgo(40), alice);
		// nobody can reach it now: alice and bob left it after they were notified
		String left = messages.thread("channel", "Left it", null, minutesAgo(40));
		post(reachable, alice, Kind.mention, "carol Contact", "Visible", minutesAgo(40));
		Notification hidden = post(left, alice, Kind.mention, "carol Contact", "Hidden", minutesAgo(40));
		post(left, bob, Kind.mention, "carol Contact", "Only for bob", minutesAgo(40));

		runJob();

		assertEquals(1, capture.getSent().size(), "bob can reach nothing, so he is sent nothing");
		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertTrue(body.contains("Visible"), body);
		assertFalse(body.contains("Left it"), body);
		assertFalse(body.contains("Hidden"), body);
		Notification marked = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME,
																					AppConstants.NOTIFICATION_DOCUMENT_NAME,
																					hidden.getBizId()));
		assertNotNull(marked.getDigestedTime());
		assertEquals(0L, undigested(alice));
		assertEquals(0L, undigested(bob));

		messages.calls.clear();
		forgetDigestRuns();
		runJob();

		assertEquals(1, capture.getSent().size());
		assertEquals(List.of(), messages.calls, "nothing is due, so nobody is looked at again");
	}

	/**
	 * A thread the recipient has muted is never mailed about, not even the messages that notified them before the mute;
	 * its notifications are marked unmailed, and the other threads are mailed. What is marked unmailed is committed
	 * before the send, so no transaction is open while the mail server answers.
	 */
	@Test
	void aMutedThreadIsNeverMailedNotEvenWhatNotifiedBeforeTheMute() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String quiet = messages.thread("channel", "Muted later", null, minutesAgo(40), alice);
		String loud = messages.thread("channel", "Still loud", null, minutesAgo(41), alice);
		Notification beforeTheMute = post(quiet, alice, Kind.mention, "carol Contact", "Before the mute", minutesAgo(40));
		post(loud, alice, Kind.mention, "carol Contact", "Still mailed", minutesAgo(41));
		messages.muted.add(quiet + ' ' + alice.getId());
		List<Boolean> markedBeforeTheSend = new ArrayList<>();
		CaptureMailService watching = new CaptureMailService() {
			@Override
			public void sendMail(@Nonnull Mail mail) {
				// another connection sees only what is committed
				try (java.sql.Connection other = java.sql.DriverManager.getConnection("jdbc:h2:mem:test", "user", "password");
						java.sql.PreparedStatement statement = other.prepareStatement("select digestedTime from ADM_Notification where bizId = ?")) {
					statement.setString(1, beforeTheMute.getBizId());
					try (java.sql.ResultSet rs = statement.executeQuery()) {
						markedBeforeTheSend.add(Boolean.valueOf(rs.next() && (rs.getTimestamp(1) != null)));
					}
				}
				catch (java.sql.SQLException e) {
					throw new IllegalStateException(e);
				}
				super.sendMail(mail);
			}
		};
		capture.uninstall();
		watching.install();
		try {
			runJob();
		}
		finally {
			watching.uninstall();
			capture.install();
		}

		assertEquals(1, watching.getSent().size());
		String body = Objects.requireNonNull(watching.getLastSent().getBody());
		assertTrue(body.contains("Still mailed"), body);
		assertFalse(body.contains("Muted later"), body);
		assertFalse(body.contains("Before the mute"), body);
		assertEquals(List.of(Boolean.TRUE), markedBeforeTheSend);
		assertEquals(0L, undigested(alice));
	}

	/**
	 * A customer that has lost its cockpit roles since start-up (the job still runs for it until a restart) mails
	 * nobody, and its notifications are left as they are: its digest ends before the recipients' query, which would
	 * have no role to look for.
	 */
	@Test
	@SuppressWarnings("resource") // the persistence owns its session and the session factory
	void aCustomerThatLostItsCockpitRolesMailsNobody() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		post(direct, alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		org.hibernate.stat.Statistics statistics = ((org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence) AbstractPersistence.get())
														.getSession().getSessionFactory().getStatistics();
		boolean enabled = statistics.isStatisticsEnabled();
		statistics.setStatisticsEnabled(true);
		statistics.clear();
		Set<String> before = new HashSet<>(cockpitRoles);
		cockpitRoles.clear();
		List<String> recipientQueries = new ArrayList<>();
		try {
			runJob(List.of(CUSTOMER));
			for (String query : statistics.getQueries()) {
				if (query.contains("cockpit.digest")) {
					recipientQueries.add(query);
				}
			}
		}
		finally {
			cockpitRoles.addAll(before);
			statistics.setStatisticsEnabled(enabled);
		}

		assertTrue(capture.getSent().isEmpty());
		assertEquals(1L, undigested(alice));
		assertEquals(List.of(), messages.calls, "nobody is looked at");
		assertEquals(List.of(), recipientQueries, "the recipients' query did not run");
	}

	/**
	 * A thread whose read fails in the database, leaving the transaction rollback-only, is left out with its
	 * notifications unmarked, and the digest is written again without it, so the recipient's other conversations
	 * still go.
	 */
	@Test
	void aThreadWhoseReadSpoilsTheTransactionIsLeftOutAndTheRestAreSent() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String good = messages.thread("channel", "Readable", null, minutesAgo(40), alice);
		String bad = messages.thread("channel", "Unreadable", null, minutesAgo(41), alice);
		post(good, alice, Kind.mention, "bobby Contact", "Fine", minutesAgo(40));
		Notification failed = post(bad, alice, Kind.mention, "bobby Contact", "Lost", minutesAgo(41));
		messages.failingInTheDatabase.add(bad);

		runJob();

		assertEquals(1, capture.getSent().size());
		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertTrue(body.contains("Fine"), body);
		assertFalse(body.contains("Unreadable"), body);
		Notification unmarked = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME,
																						AppConstants.NOTIFICATION_DOCUMENT_NAME,
																						failed.getBizId()));
		assertNull(unmarked.getDigestedTime(), "its read failed: it waits for the next run");
		assertEquals(1L, undigested(alice));
	}

	/**
	 * A recipient's transaction left rollback-only while their digest was written (a failure that something caught)
	 * sends nothing: the commit before the send refuses it, and the notifications wait for the next run.
	 */
	@Test
	void aDigestWhoseTransactionWasLeftRollbackOnlyIsNotSent() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		post(direct, alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		messages.rollbackOnly.add(direct);

		runJob();

		assertTrue(capture.getSent().isEmpty());
		assertEquals(1L, undigested(alice));

		messages.rollbackOnly.clear();
		forgetDigestRuns();
		runJob();

		assertEquals(1, capture.getSent().size());
		assertEquals(0L, undigested(alice));
	}

	/**
	 * Every word is in the recipient's language, which is the customer's when the user has none.
	 */
	@Test
	void theDigestIsInTheRecipientsLanguage() {
		CustomerImpl customer = (CustomerImpl) superUser.getCustomer();
		String originalLanguageTag = customer.getLanguageTag();
		customer.setLanguageTag("de");
		try {
			UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
			String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
			post(direct, alice, Kind.message, "bobby Contact", "Hallo", minutesAgo(41));
			post(direct, alice, Kind.message, "bobby Contact", "Bist du da?", minutesAgo(40));

			runJob();
		}
		finally {
			customer.setLanguageTag(originalLanguageTag);
		}

		Mail mail = capture.getLastSent();
		assertEquals("2 ungelesene Nachrichten in Admin", mail.getSubject());
		String body = Objects.requireNonNull(mail.getBody());
		assertTrue(body.startsWith("<div lang=\"de\" dir=\"ltr\">"), body);
		assertTrue(body.contains("<p>Sie haben 2 ungelesene Nachrichten in 1 Unterhaltung.</p>"), body);
		assertTrue(body.contains("<p>2 ungelesen</p>"), body);
		assertTrue(body.contains(">Unterhaltung öffnen</a>"), body);
		assertTrue(body.contains("„Mir eine Zusammenfassung ungelesener Nachrichten per E-Mail senden“"), body);
		assertEquals("de", messages.users.get(0).getLanguageTag(), "read as the recipient, with their language");
	}

	/**
	 * A run tries at most its cap of emails, counting those that fail, to the recipients with the oldest notifications
	 * first; the others wait for the next run.
	 */
	@Test
	void aRunTriesAtMostItsCapOfEmailsCountingFailedSendsAndTheNextRunTheRest() {
		int recipients = CockpitJob.MAX_DIGEST_RECIPIENTS_PER_RUN + 1;
		Set<String> failingAddresses = new HashSet<>();
		UserImpl last = null;
		for (int i = 0; i < recipients; i++) {
			String address = "user" + i + "@skyve.test";
			last = user(String.format("user%03d", Integer.valueOf(i)), address, COCKPIT_ROLE);
			String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), last);
			// each one's notification is newer than the one before
			post(direct, last, Kind.message, "bobby Contact", "Hello " + i, new Timestamp(minutesAgo(200).getTime() + TimeUnit.SECONDS.toMillis(i)));
			// every other send fails, never three in a row
			if ((i % 2) == 1) {
				failingAddresses.add(address);
			}
		}
		FailingFor failing = installFailing(failingAddresses);
		try {
			runJob();
		}
		finally {
			reinstallCapture(failing);
		}

		assertEquals(CockpitJob.MAX_DIGEST_RECIPIENTS_PER_RUN, failing.attempted.size(), "the failed sends count too");
		assertEquals(CockpitJob.MAX_DIGEST_RECIPIENTS_PER_RUN / 2, failing.getSent().size());
		assertFalse(failing.attempted.contains("user" + (recipients - 1) + "@skyve.test"), "the newest waits");
		assertEquals(1L, undigested(Objects.requireNonNull(last)));

		forgetDigestRuns();
		runJob();

		assertEquals(recipients - (CockpitJob.MAX_DIGEST_RECIPIENTS_PER_RUN / 2), capture.getSent().size(), "the failed and the newest");
		assertEquals(Set.of("user" + (recipients - 1) + "@skyve.test"), capture.getLastSent().getRecipientEmailAddresses());
	}

	/**
	 * When the mail server fails every send, a run stops after three failures in a row, rather than try every
	 * recipient, and leaves every notification for the next run.
	 */
	@Test
	void aRunStopsAfterThreeFailedSendsInARow() {
		List<UserImpl> recipients = new ArrayList<>();
		Set<String> addresses = new HashSet<>();
		for (int i = 0; i < 5; i++) {
			String address = "user" + i + "@skyve.test";
			UserImpl recipient = user("user" + i, address, COCKPIT_ROLE);
			recipients.add(recipient);
			addresses.add(address);
			String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), recipient);
			post(direct, recipient, Kind.message, "bobby Contact", "Hello", minutesAgo(50L - i));
		}
		FailingFor failing = installFailing(addresses);
		try {
			runJob();
		}
		finally {
			reinstallCapture(failing);
		}

		assertEquals(List.of("user0@skyve.test", "user1@skyve.test", "user2@skyve.test"), failing.attempted);
		assertTrue(failing.getSent().isEmpty());
		for (UserImpl recipient : recipients) {
			assertEquals(1L, undigested(recipient), recipient.getName());
		}
	}

	/**
	 * Every customer's reminders fire before any customer's digest is sent, so one customer's emails never delay
	 * another customer's reminders.
	 */
	@Test
	void everyCustomersRemindersFireBeforeAnyDigestIsSent() {
		List<String> events = new ArrayList<>();
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		post(direct, alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		UserImpl dave = user("dave", "dave@skyve.test", COCKPIT_ROLE);
		moveToCustomer(dave, "demo");
		Reminder reminder = CockpitStaticSingleton.get().newReminder(dave);
		reminder.setText("In demo, the second customer");
		reminder.setDueTime(minutesAgo(1));
		commit(reminder);
		PushMessage.RECEIVERS.add(new Stream(dave.getId()) {
			@Override
			public void sendMessage(@Nonnull PushMessage message) {
				events.add("demo's reminder");
			}
		});
		capture.uninstall();
		CaptureMailService recording = new CaptureMailService() {
			@Override
			public void sendMail(@Nonnull Mail mail) {
				events.add("bizhub's digest");
				super.sendMail(mail);
			}
		};
		recording.install();
		try {
			runJob(List.of(CUSTOMER, "demo"));
		}
		finally {
			recording.uninstall();
			capture.install();
		}

		assertEquals(List.of("demo's reminder", "bizhub's digest"), events);
	}

	/**
	 * Each customer's digest runs on its own cadence: the first run after start-up is due, a run a minute short of
	 * {@code cockpit.digestIntervalMinutes} since the customer's last is not, and one less than the grace short of it
	 * is, whatever the other customers' times.
	 */
	@Test
	void eachCustomerHasItsOwnCadenceAndItsFirstRunAfterStartUpIsDue() throws ReflectiveOperationException {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		UserImpl dave = user("dave", "dave@skyve.test", COCKPIT_ROLE);
		moveToCustomer(dave, "demo");
		String alicesThread = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		String davesThread = messages.thread("direct", "bobby Contact", null, minutesAgo(40), dave);
		post(alicesThread, alice, Kind.message, "bobby Contact", "First", minutesAgo(40));
		post(davesThread, dave, Kind.message, "bobby Contact", "In demo", minutesAgo(40));

		runJob(List.of(CUSTOMER));
		assertEquals(1, capture.getSent().size());

		post(alicesThread, alice, Kind.message, "bobby Contact", "Second", minutesAgo(39));
		runJob(List.of(CUSTOMER, "demo"));

		assertEquals(2, capture.getSent().size(), "demo's first run is due; bizhub ran a moment ago");
		assertEquals(Set.of("dave@skyve.test"), capture.getLastSent().getRecipientEmailAddresses());

		Map<String, Instant> lastRuns = lastDigestRuns();
		lastRuns.put(CUSTOMER, Instant.now().minus(UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES - 1L, ChronoUnit.MINUTES));
		runJob(List.of(CUSTOMER, "demo"));
		assertEquals(2, capture.getSent().size(), "a minute short of the interval");

		lastRuns.put(CUSTOMER, Instant.now().minus(UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES, ChronoUnit.MINUTES).plus(CockpitJob.DIGEST_GRACE).minusSeconds(5));
		runJob(List.of(CUSTOMER, "demo"));
		assertEquals(3, capture.getSent().size(), "within the grace of the interval");
		assertEquals(Set.of("alice@skyve.test"), capture.getLastSent().getRecipientEmailAddresses());
		assertTrue(Objects.requireNonNull(capture.getLastSent().getBody()).contains("Second"));
	}

	/**
	 * A send that fails leaves that recipient's notifications, and the other recipients still get theirs. The failed
	 * one is not tried again until the customer's interval has passed.
	 */
	@Test
	void aFailedSendLeavesTheNotificationsForTheNextRunAfterTheIntervalAndTheOthersStillGetTheirs() throws ReflectiveOperationException {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		UserImpl bob = user("bobby", "bob@skyve.test", COCKPIT_ROLE);
		// alice's is older, so she is tried first
		String alicesThread = messages.thread("direct", "carol Contact", null, minutesAgo(41), alice);
		post(alicesThread, alice, Kind.message, "carol Contact", "Hello", minutesAgo(41));
		String bobsThread = messages.thread("direct", "carol Contact", null, minutesAgo(40), bob);
		post(bobsThread, bob, Kind.message, "carol Contact", "Hello", minutesAgo(40));
		FailingFor failing = installFailing(Set.of("alice@skyve.test"));
		try {
			runJob();
		}
		finally {
			reinstallCapture(failing);
		}

		assertEquals(List.of("bob@skyve.test"), sentTo(failing.getSent()));
		assertEquals(1L, undigested(alice), "left for the next run");
		assertEquals(0L, undigested(bob));

		runJob();
		assertTrue(capture.getSent().isEmpty(), "not before the interval");

		lastDigestRuns().put(CUSTOMER, Instant.now().minus(UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES, ChronoUnit.MINUTES));
		runJob();

		assertEquals(List.of("alice@skyve.test"), sentTo(capture.getSent()));
		assertEquals(0L, undigested(alice));
	}

	/**
	 * When the notifications cannot be marked after the email went, the email is not taken back and they stay unmarked,
	 * so the next digest run sends them again.
	 */
	@Test
	void aMarkThatFailsAfterTheSendLeavesTheNotificationsToBeSentAgain() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		post(direct, alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		sql(CORE.getPersistence(), "alter table ADM_Notification add constraint cockpit_digest_mark_test check (digestedTime is null)");
		try {
			runJob();
		}
		finally {
			sql(CORE.getPersistence(), "alter table ADM_Notification drop constraint cockpit_digest_mark_test");
		}

		assertEquals(1, capture.getSent().size());
		assertEquals(1L, undigested(alice));

		forgetDigestRuns();
		runJob();

		assertEquals(2, capture.getSent().size(), "sent again");
		assertEquals(0L, undigested(alice));
	}

	/**
	 * A customer's digest that fails is logged, and the next customer's digest still runs.
	 */
	@Test
	void aCustomersDigestThatFailsEndsThereAndTheNextCustomersStillRuns() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		UserImpl dave = user("dave", "dave@skyve.test", COCKPIT_ROLE);
		moveToCustomer(dave, "demo");
		post(messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice), alice, Kind.message, "bobby Contact", "In bizhub", minutesAgo(40));
		post(messages.thread("direct", "bobby Contact", null, minutesAgo(40), dave), dave, Kind.message, "bobby Contact", "In demo", minutesAgo(40));
		AtomicInteger asked = new AtomicInteger();
		CockpitStaticSingleton.set(new DefaultCockpit() {
			@Override
			public @Nonnull CockpitMessages messages() {
				// the first customer's digest fails before it reads anyone's threads
				if (asked.incrementAndGet() == 1) {
					throw new IllegalStateException("test: the messages cannot be reached");
				}
				return messages;
			}
		});

		runJob(List.of(CUSTOMER, "demo"));

		assertEquals(List.of("dave@skyve.test"), sentTo(capture.getSent()));
		assertEquals(1L, undigested(alice));
	}

	/**
	 * A recipient whose digest cannot be written is skipped, with their notifications unmarked, and the others still get
	 * theirs.
	 */
	@Test
	void aRecipientWhoseDigestCannotBeWrittenIsSkippedAndTheOthersStillGetTheirs() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		UserImpl bob = user("bobby", "bob@skyve.test", COCKPIT_ROLE);
		post(messages.thread("direct", "carol Contact", null, minutesAgo(41), alice), alice, Kind.message, "carol Contact", "Hello", minutesAgo(41));
		post(messages.thread("direct", "carol Contact", null, minutesAgo(40), bob), bob, Kind.message, "carol Contact", "Hello", minutesAgo(40));
		messages.preferencesFailing.add(alice.getId());

		runJob();

		assertEquals(List.of("bob@skyve.test"), sentTo(capture.getSent()));
		assertEquals(1L, undigested(alice));
	}

	/**
	 * A recipient whose email address is cleared after the recipients were found is not mailed.
	 */
	@Test
	void anAddressClearedAfterTheRecipientsWereFoundIsNotMailed() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		post(messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice), alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		ProvidedRepository original = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepository clearing = spy(original);
		// while alice's eligibility is checked, someone clears her address and commits
		doAnswer(invocation -> {
			try (java.sql.Connection other = java.sql.DriverManager.getConnection("jdbc:h2:mem:test", "user", "password");
					java.sql.PreparedStatement statement = other.prepareStatement("update ADM_Contact set email1 = null where bizId = " +
																					"(select contact_id from ADM_SecurityUser where bizId = ?)")) {
				statement.setString(1, alice.getId());
				statement.executeUpdate();
			}
			return invocation.callRealMethod();
		// the user given to populatePermissions has no id yet: populating gives it one
		}).when(clearing).populatePermissions(argThat(user -> "alice".equals(user.getName())));
		ProvidedRepositoryFactory.set(clearing);
		try {
			runJob();
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}

		assertTrue(capture.getSent().isEmpty());
		assertEquals(1L, undigested(alice));
		assertFalse(messages.calls.contains("preferences " + alice.getId()), messages.calls.toString());
	}

	/**
	 * A thread whose read fails is left out, with its notifications unmarked, and the recipient still gets the rest.
	 */
	@Test
	void aThreadWhoseReadFailsIsLeftOutAndTheRestAreSent() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String good = messages.thread("channel", "Readable", null, minutesAgo(40), alice);
		String bad = messages.thread("channel", "Unreadable", null, minutesAgo(41), alice);
		post(good, alice, Kind.mention, "bobby Contact", "Fine", minutesAgo(40));
		Notification failed = post(bad, alice, Kind.mention, "bobby Contact", "Lost", minutesAgo(41));
		messages.failing.add(bad);

		runJob();

		String body = Objects.requireNonNull(capture.getLastSent().getBody());
		assertTrue(body.contains("Fine"), body);
		assertFalse(body.contains("Unreadable"), body);
		Notification unmarked = Objects.requireNonNull(CORE.getPersistence().retrieve(AppConstants.ADMIN_MODULE_NAME,
																						AppConstants.NOTIFICATION_DOCUMENT_NAME,
																						failed.getBizId()));
		assertNull(unmarked.getDigestedTime());
	}

	/**
	 * When three reminders fail in a row and stop the customer's run, its digest is skipped too, and runs at the next
	 * run, which is due as the skipped one did not count.
	 */
	@Test
	void aRunThatTheRemindersStopSkipsTheDigestUntilTheNextRun() {
		UserImpl alice = user("alice", "alice@skyve.test", COCKPIT_ROLE);
		String direct = messages.thread("direct", "bobby Contact", null, minutesAgo(40), alice);
		post(direct, alice, Kind.message, "bobby Contact", "Hello", minutesAgo(40));
		for (int i = 1; i <= CockpitJob.MAX_FAILURES_IN_A_ROW; i++) {
			Reminder reminder = CockpitStaticSingleton.get().newReminder(alice);
			reminder.setText("Fails " + i);
			reminder.setDueTime(minutesAgo(10L - i));
			commit(reminder);
		}
		Persistence p = CORE.getPersistence();
		sql(p, "alter table ADM_Notification add constraint cockpit_digest_test check (title not like 'Fails%')");
		try {
			runJob();
		}
		finally {
			sql(CORE.getPersistence(), "alter table ADM_Notification drop constraint cockpit_digest_test");
		}

		assertTrue(capture.getSent().isEmpty());

		runJob();

		assertEquals(1, capture.getSent().size());
	}

	/**
	 * Returns the job's map of when each customer's digest last ran, which it keeps in a private field for the life
	 * of the node.
	 */
	@SuppressWarnings({"unchecked", "java:S3011"}) // the job keeps the times privately; tests start from start-up and move a customer's time
	private static Map<String, Instant> lastDigestRuns() throws ReflectiveOperationException {
		Field field = CockpitJob.class.getDeclaredField("LAST_DIGEST_RUNS");
		field.setAccessible(true);
		return (Map<String, Instant>) field.get(null);
	}

	/**
	 * Forgets when each customer's digest last ran, as a restart does, so that the next run's digest is due.
	 */
	private static void forgetDigestRuns() {
		try {
			lastDigestRuns().clear();
		}
		catch (ReflectiveOperationException e) {
			throw new IllegalStateException(e);
		}
	}

	/**
	 * Puts a mail service in place of the capture that fails to send to some addresses.
	 */
	private FailingFor installFailing(Set<String> addresses) {
		capture.uninstall();
		FailingFor result = new FailingFor(addresses);
		result.install();
		return result;
	}

	/**
	 * Puts the capture back in place of a failing mail service.
	 */
	private void reinstallCapture(FailingFor failing) {
		failing.uninstall();
		capture.install();
	}

	private static List<String> sentTo(List<Mail> mails) {
		List<String> result = new ArrayList<>();
		for (Mail mail : mails) {
			result.addAll(mail.getRecipientEmailAddresses());
		}
		return result;
	}

	private static Map<String, Object> about(String bizId, boolean deleted) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("module", AppConstants.ADMIN_MODULE_NAME);
		result.put("document", AppConstants.CONTACT_DOCUMENT_NAME);
		result.put("bizId", bizId);
		result.put("bizKey", "INV");
		result.put("deleted", Boolean.valueOf(deleted));
		return result;
	}

	/**
	 * Posts a message to a thread of the fake, and gives a recipient its notification, committed.
	 */
	private Notification post(String threadId, UserImpl recipient, Kind kind, String authorName, String text, Timestamp created) {
		String messageId = messages.message(threadId, authorName, text, created);
		return commit(notification(recipient, kind, threadId, messageId, created));
	}

	/**
	 * A notification of a message, as posting makes one: its excerpt is the text the digest must not rely on.
	 */
	private static Notification notification(UserImpl recipient, Kind kind, @Nullable String threadId, @Nullable String messageId, Timestamp created) {
		Notification result = Notification.newInstance(recipient);
		result.setRecipientUserId(recipient.getId());
		result.setKind(kind);
		result.setTitle("The thread's name when it was posted");
		result.setText("The notification's excerpt");
		result.setLinkThreadId(threadId);
		result.setLinkMessageId(messageId);
		result.setCreatedTime(created);
		return result;
	}

	private static long undigested(User recipient) {
		Number result = CORE.getPersistence().newSQL("select count(*) from ADM_Notification where recipientUserId = :userId and digestedTime is null")
												.putParameter("userId", recipient.getId(), false)
												.scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	private static List<Notification> notificationsOf(User recipient) {
		return CORE.getPersistence().newBizQL("select bean from " + NOTIFICATIONS + " where bean.recipientUserId = :userId")
										.putParameter("userId", recipient.getId())
										.beanResults();
	}

	/**
	 * A user with an email address on their contact and one role, saved and committed as a security user so that the
	 * digest resolves them from the database. User names have at least 4 characters and are unique in a test.
	 */
	private static UserImpl user(String name, String email, String roleName) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName(name);
		result.setId(UUID.randomUUID().toString());
		result.setContactName(name + " Contact");
		UserExtension security = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		security.setBizId(result.getId());
		security.setUserName(name);
		security.setInactive(Boolean.FALSE);
		security.setDataGroup(null);
		security.getGroups().clear();
		security.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(roleName);
		security.addRolesElement(role);
		// the fixture builds the user's contact
		Contact contact = Objects.requireNonNull(security.getContact());
		contact.setName(result.getContactName());
		contact.setEmail1(email);
		commit(security);
		return result;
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
	 * Moves a user's security user and contact to another customer, so that the digest finds them there.
	 */
	private void moveToCustomer(UserImpl user, String customerName) {
		user.setCustomerName(customerName);
		movedUserIds.add(user.getId());
		putInCustomer(CORE.getPersistence(), user.getId(), customerName);
	}

	/**
	 * Puts a security user, their roles and their contact in a customer, committed.
	 */
	private static void putInCustomer(Persistence p, String userId, String customerName) {
		sql(p, "update ADM_SecurityUserRole set bizCustomer = '" + customerName + "' where parent_id = '" + userId + "'");
		sql(p, "update ADM_Contact set bizCustomer = '" + customerName + "' where bizId = (select contact_id from ADM_SecurityUser where bizId = '" +
				userId + "')");
		sql(p, "update ADM_SecurityUser set bizCustomer = '" + customerName + "' where bizId = '" + userId + "'");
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

	/**
	 * Runs a statement and commits it.
	 */
	private static void sql(Persistence p, String statement) {
		p.newSQL(statement).execute();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	private static Timestamp minutesAgo(long minutes) {
		return new Timestamp(System.currentTimeMillis() - TimeUnit.MINUTES.toMillis(minutes));
	}

	/**
	 * Runs the job as Quartz runs one scheduled by hand, working out the customers with cockpit roles itself, and
	 * re-establishes the thread's persistence as the super user, as the job closes it.
	 */
	private void runJob() {
		new CockpitJob().execute(null);
		reopen();
	}

	/**
	 * Runs the job as Quartz does, for the customers given in its data, and re-establishes the thread's persistence.
	 */
	private void runJob(List<String> customerNames) {
		JobDataMap data = new JobDataMap();
		data.put(CockpitJob.CUSTOMER_NAMES, customerNames);
		JobExecutionContext context = mock(JobExecutionContext.class);
		when(context.getMergedJobDataMap()).thenReturn(data);
		new CockpitJob().execute(context);
		reopen();
	}

	private Persistence reopen() {
		AbstractPersistence result = AbstractPersistence.get();
		result.setUser(superUser);
		result.begin();
		return result;
	}

	/**
	 * A push stream of a user, which is stale when told.
	 */
	private static class Stream implements PushMessageReceiver {
		private final String userId;
		private boolean stale = false;

		Stream(String userId) {
			this.userId = userId;
		}

		@Override
		public @Nonnull String forUserId() {
			return userId;
		}

		@Override
		public void sendMessage(@Nonnull PushMessage message) {
			// the digest pushes nothing
		}

		@Override
		public boolean isStale() {
			return stale;
		}
	}

	/**
	 * Captures mail, but fails to send to some addresses, as an SMTP server that refuses them; records every address
	 * it was asked to send to.
	 */
	private static final class FailingFor extends CaptureMailService {
		private final Set<String> addresses;
		private final List<String> attempted = new ArrayList<>();

		private FailingFor(Set<String> addresses) {
			this.addresses = addresses;
		}

		@Override
		public void sendMail(@Nonnull Mail mail) {
			Set<String> to = mail.getRecipientEmailAddresses();
			attempted.addAll(to);
			for (String address : to) {
				if (addresses.contains(address)) {
					throw new IllegalStateException("test: the server refuses " + address);
				}
			}
			super.sendMail(mail);
		}
	}

	/**
	 * Answers the three calls the digest makes ({@link #thread}, {@link #messages} and {@link #preferences}) from
	 * threads and messages the test sets up, in {@link CockpitMessages}' shapes, as the real service would for a member:
	 * a thread is reachable only by its readers, messages page newest first strictly before {@code (before, beforeId)},
	 * a deleted message has no text, and the digest is on unless turned off. Records each call with the user's id.
	 * Every other call fails, as the digest must not make one.
	 */
	private static final class FakeMessages implements CockpitMessages {
		private final Map<String, Map<String, Object>> threads = new HashMap<>();
		private final Map<String, Set<String>> readers = new HashMap<>();
		private final Map<String, List<Map<String, Object>>> threadMessages = new HashMap<>();
		private final Set<String> digestOff = new HashSet<>();
		/** The threads whose read throws, as a fault that is not a refusal. */
		private final Set<String> failing = new HashSet<>();
		/** The users whose preferences cannot be read. */
		private final Set<String> preferencesFailing = new HashSet<>();
		/** The threads muted by a user, as {@code threadId userId}. */
		private final Set<String> muted = new HashSet<>();
		/** The threads whose read leaves the transaction rollback-only and answers, as a caught failure would. */
		private final Set<String> rollbackOnly = new HashSet<>();
		/** The threads whose read fails in the database, which leaves the transaction rollback-only. */
		private final Set<String> failingInTheDatabase = new HashSet<>();
		private final List<String> calls = new ArrayList<>();
		private final List<User> users = new ArrayList<>();
		/** The thread persistence's user during each call, seen from inside an elevation, as the real service elevates. */
		private final List<User> persistenceUsers = new ArrayList<>();

		/**
		 * Adds a thread that the readers can reach, and returns its id.
		 */
		String thread(String kind, @Nullable String name, @Nullable Map<String, Object> about, Timestamp last, UserImpl... threadReaders) {
			String id = UUID.randomUUID().toString();
			Map<String, Object> thread = new LinkedHashMap<>();
			thread.put("id", id);
			thread.put("kind", kind);
			thread.put("name", name);
			thread.put("members", Integer.valueOf(threadReaders.length));
			thread.put("member", Boolean.TRUE);
			thread.put("owner", Boolean.FALSE);
			thread.put("unread", Integer.valueOf(0));
			thread.put("muted", Boolean.FALSE);
			thread.put("notifyAll", Boolean.FALSE);
			thread.put("last", Instant.ofEpochMilli(last.getTime()).toString());
			thread.put("about", about);
			threads.put(id, thread);
			Set<String> ids = new HashSet<>();
			for (UserImpl reader : threadReaders) {
				ids.add(reader.getId());
			}
			readers.put(id, ids);
			threadMessages.put(id, new ArrayList<>());
			return id;
		}

		/**
		 * Adds a message to a thread, and returns its id.
		 */
		String message(String threadId, @Nullable String authorName, String text, Timestamp created) {
			String id = UUID.randomUUID().toString();
			Map<String, Object> author = new LinkedHashMap<>();
			author.put("id", UUID.randomUUID().toString());
			author.put("name", authorName);
			Map<String, Object> message = new LinkedHashMap<>();
			message.put("id", id);
			message.put("thread", threadId);
			message.put("author", author);
			message.put("text", text);
			message.put("mentions", List.of());
			message.put("about", null);
			message.put("created", Instant.ofEpochMilli(created.getTime()).toString());
			message.put("edited", null);
			message.put("deleted", Boolean.FALSE);
			message.put("editableUntil", null);
			threadMessages.get(threadId).add(message);
			return id;
		}

		/**
		 * Marks a message deleted, as a member reads it: no text.
		 */
		void delete(String threadId, String messageId) {
			for (Map<String, Object> message : threadMessages.get(threadId)) {
				if (messageId.equals(message.get("id"))) {
					message.put("text", null);
					message.put("deleted", Boolean.TRUE);
				}
			}
		}

		private void called(String call, User user) {
			calls.add(call + ' ' + user.getId());
			users.add(user);
			Function<Persistence, User> persistenceUser = Persistence::getUser;
			persistenceUsers.add(CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, persistenceUser));
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> thread(@Nonnull User user, @Nonnull String threadId) {
			called("thread", user);
			if (failing.contains(threadId)) {
				throw new IllegalStateException("test: the thread cannot be read");
			}
			if (rollbackOnly.contains(threadId)) {
				CORE.getPersistence().setRollbackOnly();
			}
			if (failingInTheDatabase.contains(threadId)) {
				CORE.getPersistence().newSQL("select x from cockpit_test_no_such_table").scalarResult(Number.class);
			}
			Set<String> threadReaders = readers.get(threadId);
			if ((threadReaders == null) || (! threadReaders.contains(user.getId()))) {
				return CockpitResult.refused(404, "That conversation was not found.");
			}
			Map<String, Object> result = new LinkedHashMap<>(threads.get(threadId));
			result.put("muted", Boolean.valueOf(muted.contains(threadId + ' ' + user.getId())));
			return CockpitResult.answered(result);
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> messages(@Nonnull User user,
																		@Nonnull String threadId,
																		@Nullable Timestamp before,
																		@Nullable String beforeId,
																		int limit) {
			called("messages", user);
			if (((before == null) != (beforeId == null)) || (limit < 1) || (limit > MessageLimits.MAX_PAGE_SIZE)) {
				throw new IllegalArgumentException("a bad page");
			}
			if (! readers.get(threadId).contains(user.getId())) {
				return CockpitResult.refused(404, "That conversation was not found.");
			}
			Comparator<Map<String, Object>> newestFirst = Comparator.comparing((Map<String, Object> m) -> Instant.parse((String) m.get("created")))
																		.thenComparing(m -> (String) m.get("id"))
																		.reversed();
			List<Map<String, Object>> older = new ArrayList<>();
			for (Map<String, Object> message : threadMessages.get(threadId)) {
				Instant created = Instant.parse((String) message.get("created"));
				Instant start = (before == null) ? null : Instant.ofEpochMilli(before.getTime());
				if ((start == null) ||
						created.isBefore(start) ||
						(created.equals(start) && (((String) message.get("id")).compareTo(Objects.requireNonNull(beforeId)) < 0))) {
					older.add(message);
				}
			}
			older.sort(newestFirst);
			Map<String, Object> result = new LinkedHashMap<>();
			result.put("items", new ArrayList<>(older.subList(0, Math.min(limit, older.size()))));
			result.put("more", Boolean.valueOf(older.size() > limit));
			result.put("readUpTo", null);
			return CockpitResult.answered(result);
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> preferences(@Nonnull User user) {
			called("preferences", user);
			if (preferencesFailing.contains(user.getId())) {
				throw new IllegalStateException("test: the preferences cannot be read");
			}
			Map<String, Object> result = new LinkedHashMap<>();
			result.put("digest", Boolean.valueOf(! digestOff.contains(user.getId())));
			return CockpitResult.answered(result);
		}

		@Override
		public long countUnreadMessages(@Nonnull User user) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> threads(@Nonnull User user, @Nullable String q, @Nullable Timestamp before, @Nullable String beforeId, int limit) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> recordThread(@Nonnull User user, @Nonnull RecordReference about) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> createThread(@Nonnull User user, @Nonnull MessageThread.Kind kind, @Nullable String title, @Nonnull List<String> userIds) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> markRead(@Nonnull User user, @Nonnull String threadId) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> post(@Nonnull User user,
																	@Nullable String threadId,
																	@Nullable RecordReference about,
																	@Nonnull String text,
																	@Nonnull List<String> mentionedUserIds,
																	@Nullable RecordReference link) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> edit(@Nonnull User user, @Nonnull String messageId, @Nonnull String text) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> delete(@Nonnull User user, @Nonnull String messageId) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> settings(@Nonnull User user, @Nonnull String threadId, @Nullable Boolean muted, @Nullable Boolean notifyAll) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> join(@Nonnull User user, @Nonnull String threadId) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> leave(@Nonnull User user, @Nonnull String threadId) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> members(@Nonnull User user, @Nonnull String threadId) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> changeMembers(@Nonnull User user, @Nonnull String threadId, @Nonnull List<String> add, @Nonnull List<String> remove) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> handOver(@Nonnull User user, @Nonnull String threadId, @Nonnull String newOwnerUserId) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> users(@Nonnull User user, @Nullable String q, @Nullable String threadId, @Nullable RecordReference about) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull CockpitResult<Map<String, Object>> changePreferences(@Nonnull User user, boolean digest) {
			throw notTheDigests();
		}

		@Override
		public @Nonnull MessageAuditService audit(@Nonnull User auditor) {
			throw notTheDigests();
		}

		private static UnsupportedOperationException notTheDigests() {
			return new UnsupportedOperationException("The digest makes no such call");
		}
	}
}
